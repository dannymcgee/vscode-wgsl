use snapshot::{begin_snapshots, snapshot, snapshot_test};

use crate::common::AttributeList;

begin_snapshots!();

#[snapshot_test]
fn attributes() {
	snapshot!(AttributeList "@fragment");
	snapshot!(AttributeList "@builtin(position)");
	snapshot!(AttributeList "@group(0) @binding(0)");
}
