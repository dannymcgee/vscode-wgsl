use snapshot::{begin_snapshots, snapshot, snapshot_test};

use crate::SyntaxTree;

begin_snapshots!();

#[snapshot_test]
fn bevy_mesh_expanded() {
	snapshot!(SyntaxTree include_str!("../../test-files/mesh.wgsl"));
}
