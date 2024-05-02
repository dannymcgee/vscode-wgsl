use bevy_app::{App, Plugin, Update};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{
	change_detection::DetectChanges,
	component::Component,
	entity::{Entity, EntityHashSet},
	query::Changed,
	schedule::{IntoSystemConfigs, SystemSet},
	system::{Commands, Query, Res},
	world::Ref,
};
use bevy_utils::HashSet;
use lsp_types::Url;

use crate::{
	declarations::{SymbolResolutionSystem, TokenDeclarations},
	documents::{DocumentUri, DocumentsMap, PendingUris},
};

pub struct DependenciesPlugin;

impl Plugin for DependenciesPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(
			Update,
			(map_dependencies, map_dependents)
				.chain()
				.after(SymbolResolutionSystem),
		);
	}
}

#[derive(Component, Clone, Debug, Default, Deref, DerefMut)]
pub struct Dependencies(pub EntityHashSet);

#[derive(Component, Clone, Debug, Default, Deref, DerefMut)]
pub struct Dependents(pub EntityHashSet);

#[derive(Component, Clone, Debug, Default, Deref, DerefMut)]
pub struct DependencyUris(pub HashSet<Url>); // TODO: Debug

#[derive(SystemSet, Clone, Copy, Debug, Default, PartialEq, Eq, Hash)]
pub struct DependencyMappingSystem;

impl Dependencies {
	pub fn have_changes<C: Component>(&self, query: &Query<Ref<C>>) -> bool {
		self.iter().any(|&entity| {
			let Ok(value) = query.get(entity) else {
				return false;
			};
			value.is_changed()
		})
	}

	pub fn collect_recursive(&self, query: &Query<(Entity, &Dependencies)>) -> EntityHashSet {
		let mut result = EntityHashSet::default();
		let mut visited = HashSet::default();
		self.collect_recursive_internal(query, &mut result, &mut visited);

		result
	}

	fn collect_recursive_internal(
		&self,
		query: &Query<(Entity, &Dependencies)>,
		accum: &mut EntityHashSet,
		visited: &mut HashSet<*const Dependencies>,
	) {
		for entity in self.iter().copied() {
			accum.insert(entity);
			visited.insert(self as *const _);

			if let Ok((_, deps)) = query.get(entity) {
				if !visited.contains(&(deps as *const _)) {
					deps.collect_recursive_internal(query, accum, visited);
				}
			}
		}
	}
}

// TODO: Clean up the copypasta
impl Dependents {
	pub fn have_changes<C: Component>(&self, query: &Query<Ref<C>>) -> bool {
		self.iter().any(|&entity| {
			let Ok(value) = query.get(entity) else {
				return false;
			};
			value.is_changed()
		})
	}

	pub fn collect_recursive(&self, query: &Query<(Entity, &Dependents)>) -> EntityHashSet {
		let mut result = EntityHashSet::default();
		let mut visited = HashSet::default();
		self.collect_recursive_internal(query, &mut result, &mut visited);

		result
	}

	fn collect_recursive_internal(
		&self,
		query: &Query<(Entity, &Dependents)>,
		accum: &mut EntityHashSet,
		visited: &mut HashSet<*const Dependents>,
	) {
		for entity in self.iter().copied() {
			accum.insert(entity);
			visited.insert(self as *const _);

			if let Ok((_, deps)) = query.get(entity) {
				if !visited.contains(&(deps as *const _)) {
					deps.collect_recursive_internal(query, accum, visited);
				}
			}
		}
	}
}

fn map_dependencies(
	mut cmd: Commands,
	r_pending: Res<PendingUris>,
	r_documents: Res<DocumentsMap>,
	q_docs: Query<(Entity, &DocumentUri, &TokenDeclarations), Changed<TokenDeclarations>>,
) {
	if !r_pending.is_empty() {
		return;
	}

	for (entity, uri, token_decls) in q_docs.iter() {
		let dep_uris = token_decls
			.values()
			.filter_map(|src_loc| {
				if src_loc.uri() == &**uri {
					None
				} else {
					Some(src_loc.uri().clone())
				}
			})
			.collect::<HashSet<_>>();

		let deps = dep_uris
			.iter()
			.filter_map(|uri| r_documents.get(uri).copied())
			.collect::<EntityHashSet>();

		cmd.entity(entity)
			.insert((DependencyUris(dep_uris), Dependencies(deps.clone())));

		for dependency in deps.iter().copied() {
			cmd.entity(dependency).insert(Dependents::default());
		}
	}
}

fn map_dependents(
	r_pending: Res<PendingUris>,
	q_dependencies: Query<(Entity, &Dependencies)>,
	mut q_dependents: Query<&mut Dependents>,
) {
	if !r_pending.is_empty() {
		return;
	}

	for (dependent, dependencies) in q_dependencies.iter() {
		for dependency in dependencies.iter().copied() {
			if let Ok(mut dependents) = q_dependents.get_mut(dependency) {
				dependents.insert(dependent);
			}
		}
	}
}
