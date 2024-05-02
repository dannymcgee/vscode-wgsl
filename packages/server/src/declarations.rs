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
	utils,
	validation::{NagaModule, ValidationSystem},
};

pub struct DeclarationsPlugin;

impl Plugin for DeclarationsPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(PostUpdate, find_all_decl_locations.after(ValidationSystem));
	}
}

/// A map of every identifier token in a given document to the URI and span
/// where that identifier is first declared.
#[derive(Component, Clone, Debug, Default, Deref, DerefMut)]
pub struct TokenDeclarations(pub HashMap<Token, SrcLocation>);

fn find_all_decl_locations(
	mut cmd: Commands,
	r_documents: Res<DocumentsMap>,
	r_module_paths: Res<ModulePathsMap>,
	// TODO: Filter by change detection
	q_docs: Query<(Entity, &DocumentUri, &WgslTokens)>,
	q_trees: Query<(&WgslAst, &WgslScopes)>,
	q_imports: Query<&ImportedSymbols>,
	q_modules: Query<&NagaModule>,
) {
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

				decls.insert(
					token.clone(),
					SrcLocation(decl_uri, found.decl.name().span()),
				);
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
