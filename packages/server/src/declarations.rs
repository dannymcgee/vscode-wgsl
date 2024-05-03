use bevy_app::{App, Plugin, Update};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{
	change_detection::DetectChanges,
	component::Component,
	entity::{Entity, EntityHashSet},
	query::Without,
	schedule::{IntoSystemConfigs, SystemSet},
	system::{Commands, Local, Query, Res},
	world::Ref,
};
use bevy_utils::HashMap;
use gramatika::Token as _;
use lsp_types::Url;
use parser::{utils::ToRange, Span, Spanned, Token, TokenKind};

use crate::{
	dependencies::{CollectRecursive, Dependencies, DependencyMappingSystem, Dependents},
	documents::{
		DocumentIntakeSystem, DocumentUri, DocumentsMap, ImportedSymbols, ModulePathsMap,
		PendingUris, WgslAst, WgslScopes, WgslSource, WgslTokens,
	},
	references::TokenReferences,
	utils,
};

pub struct DeclarationsPlugin;

impl Plugin for DeclarationsPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(
			Update,
			(
				initialize_token_references
					.after(DocumentIntakeSystem)
					.in_set(SymbolResolutionSystem),
				update_token_references.after(DependencyMappingSystem),
			),
		);
	}
}

/// A map of every identifier token in a given document to the URI and span
/// where that identifier is first declared.
#[derive(Component, Clone, Debug, Default, Deref, DerefMut)]
pub struct TokenDeclarations(pub HashMap<Token, SrcLocation>);

#[derive(SystemSet, Clone, Copy, Debug, Default, PartialEq, Eq, Hash)]
pub struct SymbolResolutionSystem;

#[allow(clippy::too_many_arguments)]
fn initialize_token_references(
	mut cmd: Commands,
	r_pending: Res<PendingUris>,
	r_documents: Res<DocumentsMap>,
	r_module_paths: Res<ModulePathsMap>,
	q_docs: Query<(Entity, &DocumentUri, &WgslTokens), Without<Dependencies>>,
	q_trees: Query<(&WgslAst, &WgslScopes)>,
	q_imports: Query<&ImportedSymbols>,
	mut q_token_refs: Query<&mut TokenReferences>,
) {
	if !r_pending.is_empty() {
		return;
	}

	for (entity, _, _) in q_docs.iter() {
		if let Ok(mut token_refs) = q_token_refs.get_mut(entity) {
			for refs in token_refs.values_mut() {
				refs.clear();
			}
		}
	}

	for (entity, uri, tokens) in q_docs.iter() {
		let token_decls = map_token_references(
			entity,
			uri,
			tokens,
			&r_documents,
			&r_module_paths,
			&q_trees,
			&q_imports,
			&mut q_token_refs,
		);

		cmd.entity(entity).insert(token_decls);
	}
}

#[allow(clippy::too_many_arguments)]
fn update_token_references(
	mut cmd: Commands,
	r_pending: Res<PendingUris>,
	r_documents: Res<DocumentsMap>,
	r_module_paths: Res<ModulePathsMap>,
	q_src: Query<Ref<WgslSource>>,
	q_deps: Query<(Entity, &Dependencies, &Dependents)>,
	q_docs: Query<(&DocumentUri, &WgslTokens)>,
	q_trees: Query<(&WgslAst, &WgslScopes)>,
	q_imports: Query<&ImportedSymbols>,
	mut q_token_refs: Query<&mut TokenReferences>,
	mut l_changed_entities: Local<EntityHashSet>,
) {
	if !r_pending.is_empty() {
		return;
	}

	l_changed_entities.clear();

	for (entity, dependencies, dependents) in q_deps.iter() {
		let Ok(src) = q_src.get(entity) else {
			continue;
		};

		if !src.is_changed()
			&& !dependencies.have_changes(&q_src)
			&& !dependents.have_changes(&q_src)
		{
			continue;
		}

		l_changed_entities.insert(entity);
		if let Ok(mut token_refs) = q_token_refs.get_mut(entity) {
			token_refs.clear();
		}

		// TODO: For some reason rust-analyzer can't resolve `q_deps.collect_recursive(entity)`
		let recursive_deps = CollectRecursive::collect_recursive(&q_deps, entity);
		l_changed_entities.extend(recursive_deps.iter());
		for &entity in recursive_deps.iter() {
			if let Ok(mut token_refs) = q_token_refs.get_mut(entity) {
				token_refs.clear();
			}
		}
	}

	for &entity in l_changed_entities.iter() {
		let Ok((uri, tokens)) = q_docs.get(entity) else {
			continue;
		};

		let token_decls = map_token_references(
			entity,
			uri,
			tokens,
			&r_documents,
			&r_module_paths,
			&q_trees,
			&q_imports,
			&mut q_token_refs,
		);

		cmd.entity(entity).insert(token_decls);
	}
}

#[allow(clippy::too_many_arguments)]
fn map_token_references(
	entity: Entity,
	uri: &Url,
	tokens: &WgslTokens,
	documents: &DocumentsMap,
	module_paths: &ModulePathsMap,
	q_trees: &Query<(&WgslAst, &WgslScopes)>,
	q_imports: &Query<&ImportedSymbols>,
	q_token_refs: &mut Query<&mut TokenReferences>,
) -> TokenDeclarations {
	let idents = tokens.iter().filter(|token| {
		matches!(
			token.kind(),
			TokenKind::Ident
				| TokenKind::Function
				| TokenKind::Module
				| TokenKind::Struct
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
			documents,
			module_paths,
			q_trees,
			q_imports,
			false,
		) {
			let target_entity = if decl_uri == *uri {
				Some(entity)
			} else {
				documents.get(&decl_uri).copied()
			};

			// Update reference count and reference locations for the declaration span
			if let Some(entity) = target_entity {
				if let Ok(mut token_refs) = q_token_refs.get_mut(entity) {
					if let Some(refs) = token_refs.get_mut(&decl_name) {
						refs.push(SrcLocation((*uri).clone(), token.span()));
					} else {
						token_refs.insert(decl_name.clone(), vec![SrcLocation(
							(*uri).clone(),
							token.span(),
						)]);
					}
				} else {
					eprintln!("Failed to find TokenReferences for document: {entity:?} {decl_uri}");
				}
			}

			token_decls.insert(token.clone(), SrcLocation(decl_uri, decl_name.span()));
		}
	}

	token_decls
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
