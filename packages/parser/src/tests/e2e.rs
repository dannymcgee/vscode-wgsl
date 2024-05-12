use snapshot::{begin_snapshots, snapshot, snapshot_test};

use crate::{
	utils::{WithComments, WithErrors, WithTokens},
	SyntaxTree,
};

begin_snapshots!();

#[snapshot_test]
fn bevy_mesh_expanded() {
	snapshot! {
		SyntaxTree(WithComments, WithErrors, WithTokens)
		include_str!("../../test-files/mesh.wgsl")
	};
}

#[snapshot_test]
fn bevy_pbr_shadows() {
	snapshot! {
		SyntaxTree(WithComments, WithErrors, WithTokens)
		include_str!("../../test-files/modules/pbr_shadows.wgsl")
	};
}
