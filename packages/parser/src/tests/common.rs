use snapshot::{begin_snapshots, snapshot, snapshot_test};

use crate::{common::AttributeList, utils::WithTokens};

begin_snapshots!();

#[snapshot_test]
fn attributes() {
	snapshot!(AttributeList(WithTokens) "@fragment");
	snapshot!(AttributeList(WithTokens) "@builtin(position)");
	snapshot!(AttributeList(WithTokens) "@group(0) @binding(0)");
}
