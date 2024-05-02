use bevy_app::{App, Plugin, Update};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{
	component::Component,
	entity::Entity,
	schedule::IntoSystemConfigs,
	system::{Commands, Query, Res},
};
use bevy_utils::HashMap;
use gramatika::Token as _;
use lsp_types::Url;
use parser::{utils::ToRange, Span, Spanned, Token, TokenKind};

use crate::{
	documents::{
		DocumentIntakeSystem, DocumentUri, DocumentsMap, ImportedSymbols, ModulePathsMap,
		PendingUris, WgslAst, WgslScopes, WgslTokens,
	},
	references::TokenReferences,
	utils,
};

pub struct DeclarationsPlugin;

impl Plugin for DeclarationsPlugin {
	fn build(&self, app: &mut App) {
		// FIXME: Wait until all shader modules have been parsed before trying to run this
		app.add_systems(Update, map_all_token_references.after(DocumentIntakeSystem));
	}
}

/// A map of every identifier token in a given document to the URI and span
/// where that identifier is first declared.
#[derive(Component, Clone, Debug, Default, Deref, DerefMut)]
pub struct TokenDeclarations(pub HashMap<Token, SrcLocation>);

#[allow(clippy::too_many_arguments)]
fn map_all_token_references(
	mut cmd: Commands,
	r_pending: Res<PendingUris>,
	r_documents: Res<DocumentsMap>,
	r_module_paths: Res<ModulePathsMap>,
	// TODO: Filter by change detection
	q_docs: Query<(Entity, &DocumentUri, &WgslTokens)>,
	q_trees: Query<(&WgslAst, &WgslScopes)>,
	q_imports: Query<&ImportedSymbols>,
	mut q_token_refs: Query<&mut TokenReferences>,
) {
	if !r_pending.is_empty() {
		return;
	}

	// FIXME: Can we avoid building these from scratch every update?
	for mut token_refs in q_token_refs.iter_mut() {
		for refs in token_refs.values_mut() {
			refs.clear();
		}
	}

	for (entity, uri, tokens) in q_docs.iter() {
		let idents = tokens.iter().filter(|token| {
			matches!(
				token.kind(),
				TokenKind::Ident
					| TokenKind::Function
					| TokenKind::Module | TokenKind::Struct
					| TokenKind::Type
			)
		});

		let mut token_decls = TokenDeclarations::default();

		// TODO:
		// Currently the tokens at the tail-end of import paths are being counted
		// as references here, but we don't really want those imports showing up
		// in the list of references or in the code-lens reference counts.
		//
		// Separately, we don't currently have a way to mark the _imports
		// themselves_ as unused when there are no active references to an
		// imported symbol in a given document, which would be nice to have.
		for token in idents {
			if let Some((decl_name, decl_uri)) = utils::find_decl(
				token,
				uri,
				&r_documents,
				&r_module_paths,
				&q_trees,
				&q_imports,
				false,
			) {
				let target_entity = if decl_uri == **uri {
					Some(entity)
				} else {
					r_documents.get(&decl_uri).copied()
				};

				// Update reference count and reference locations for the declaration span
				if let Some(entity) = target_entity {
					if let Ok(mut token_refs) = q_token_refs.get_mut(entity) {
						if let Some(refs) = token_refs.get_mut(&decl_name) {
							refs.push(SrcLocation((**uri).clone(), token.span()));
						} else {
							token_refs.insert(decl_name.clone(), vec![SrcLocation(
								(**uri).clone(),
								token.span(),
							)]);
						}
					} else {
						eprintln!("Failed to find ReferenceCounts component for URI: {decl_uri}");
					}
				}

				token_decls.insert(token.clone(), SrcLocation(decl_uri, decl_name.span()));
			}
		}

		cmd.entity(entity).insert(token_decls);
	}
}

// TODO: Move this somewhere else
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct SrcLocation(pub Url, pub Span);

impl SrcLocation {
	pub fn uri(&self) -> &Url {
		&self.0
	}
}

impl Spanned for SrcLocation {
	fn span(&self) -> Span {
		self.1
	}
}

impl From<SrcLocation> for lsp_types::Location {
	fn from(value: SrcLocation) -> Self {
		Self {
			uri: value.0,
			range: value.1.to_range(),
		}
	}
}

impl From<&SrcLocation> for lsp_types::Location {
	fn from(value: &SrcLocation) -> Self {
		Self {
			uri: value.0.clone(),
			range: value.1.to_range(),
		}
	}
}
