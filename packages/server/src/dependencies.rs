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
		app.add_systems(Update, map_dependencies.after(SymbolResolutionSystem));
	}
}

#[derive(Component, Clone, Debug, Default, Deref, DerefMut)]
pub struct Dependencies(pub EntityHashSet);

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
			.insert((DependencyUris(dep_uris), Dependencies(deps)));
	}
}
