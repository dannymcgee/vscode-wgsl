use bevy_app::{App, Plugin, PostUpdate};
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
		DocumentUri, DocumentsMap, ImportedSymbols, ModulePathsMap, WgslAst, WgslScopes, WgslTokens,
	},
	references::TokenReferences,
	utils,
	validation::{NagaModule, ValidationSystem},
};

pub struct DeclarationsPlugin;

impl Plugin for DeclarationsPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(PostUpdate, map_all_token_references.after(ValidationSystem));
	}
}

/// A map of every identifier token in a given document to the URI and span
/// where that identifier is first declared.
#[derive(Component, Clone, Debug, Default, Deref, DerefMut)]
pub struct TokenDeclarations(pub HashMap<Token, SrcLocation>);

#[allow(clippy::too_many_arguments)]
fn map_all_token_references(
	mut cmd: Commands,
	r_documents: Res<DocumentsMap>,
	r_module_paths: Res<ModulePathsMap>,
	// TODO: Filter by change detection
	q_docs: Query<(Entity, &DocumentUri, &WgslTokens)>,
	q_trees: Query<(&WgslAst, &WgslScopes)>,
	q_imports: Query<&ImportedSymbols>,
	q_modules: Query<&NagaModule>,
	mut q_token_refs: Query<&mut TokenReferences>,
) {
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

		let mut decls = TokenDeclarations::default();

		// TODO:
		// Currently the tokens at the tail-end of import paths are being counted
		// as references here, but we don't really want those imports showing up
		// in the list of references or in the code-lens reference counts.
		//
		// Separately, we don't currently have a way to mark the _imports
		// themselves_ as unused when there are no active references to an
		// imported symbol in a given document, which would be nice to have.
		for token in idents {
			if let Some(found) = utils::find_decl(
				token,
				uri,
				&r_documents,
				&r_module_paths,
				&q_trees,
				&q_imports,
				&q_modules,
				false,
			) {
				let decl_uri = match found.source_module {
					Some((source_uri, _)) => source_uri,
					None => (**uri).clone(),
				};
				let decl_name = found.decl.name();

				let target_entity = if decl_uri == **uri {
					Some(entity)
				} else {
					r_documents.get(&decl_uri).copied()
				};

				// Update reference count and reference locations for the declaration span
				if let Some(entity) = target_entity {
					if let Ok(mut token_refs) = q_token_refs.get_mut(entity) {
						if let Some(refs) = token_refs.get_mut(decl_name) {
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

				decls.insert(token.clone(), SrcLocation(decl_uri, decl_name.span()));
			}
		}

		if !decls.is_empty() {
			cmd.entity(entity).insert(decls);
		}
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
