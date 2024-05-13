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
	documents::{DocumentUri, DocumentsMap, PendingPreprocessing, PendingReads},
};

pub struct DependenciesPlugin;

impl Plugin for DependenciesPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(
			Update,
			(map_dependencies, map_dependents)
				.chain()
				.in_set(DependencyMappingSystem)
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
}

impl Dependents {
	pub fn have_changes<C: Component>(&self, query: &Query<Ref<C>>) -> bool {
		self.iter().any(|&entity| {
			let Ok(value) = query.get(entity) else {
				return false;
			};
			value.is_changed()
		})
	}
}

pub trait CollectRecursive {
	fn collect_recursive(&self, entity: Entity) -> EntityHashSet;
}

impl<'w, 's> CollectRecursive for Query<'w, 's, (Entity, &Dependencies, &Dependents)> {
	fn collect_recursive(&self, entity: Entity) -> EntityHashSet {
		let mut result = EntityHashSet::default();
		let mut visited = HashSet::default();
		let Ok((_, dependencies, dependents)) = self.get(entity) else {
			return result;
		};

		collect_recursive((dependencies, dependents), self, &mut result, &mut visited);

		result
	}
}

fn collect_recursive(
	(dependencies, dependents): (&Dependencies, &Dependents),
	query: &Query<(Entity, &Dependencies, &Dependents)>,
	accum: &mut EntityHashSet,
	visited: &mut HashSet<usize>,
) {
	let mut next = EntityHashSet::default();

	if !visited.contains(&((dependencies as *const _) as usize)) {
		next.extend(dependencies.iter());
	}
	if !visited.contains(&((dependents as *const _) as usize)) {
		next.extend(dependents.iter());
	}

	visited.insert((dependencies as *const _) as usize);
	visited.insert((dependents as *const _) as usize);

	for entity in next.iter().copied() {
		accum.insert(entity);

		if let Ok((_, dependencies, dependents)) = query.get(entity) {
			collect_recursive((dependencies, dependents), query, accum, visited);
		}
	}
}

fn map_dependencies(
	mut cmd: Commands,
	r_pending_reads: Res<PendingReads>,
	r_pending_prepro: Res<PendingPreprocessing>,
	r_documents: Res<DocumentsMap>,
	q_docs: Query<(Entity, &DocumentUri, &TokenDeclarations), Changed<TokenDeclarations>>,
) {
	if !r_pending_reads.is_empty() || !r_pending_prepro.is_empty() {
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
	r_pending_reads: Res<PendingReads>,
	r_pending_prepro: Res<PendingPreprocessing>,
	q_dependencies: Query<(Entity, &Dependencies)>,
	mut q_dependents: Query<&mut Dependents>,
) {
	if !r_pending_reads.is_empty() || !r_pending_prepro.is_empty() {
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
