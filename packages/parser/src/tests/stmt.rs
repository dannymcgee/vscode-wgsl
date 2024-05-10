use snapshot::{begin_snapshots, snapshot, snapshot_test};

use crate::{stmt::Stmt, SyntaxTree};

begin_snapshots!();

#[snapshot_test]
fn if_stmt() {
	snapshot!(Stmt r#"
		if true {
			discard;
		} else {}
	"#);

	snapshot!(Stmt r#"
		if 0 != 1 {}
	"#);

	snapshot!(Stmt r#"
		if false {
			return;
		} else if true {
			return;
		} else if 2 + 2 == 5 {
			return;
		} else {}
	"#);
}

#[snapshot_test]
fn switch_stmt() {
	// FIXME: This needs some updates: https://www.w3.org/TR/WGSL/#switch-statement
	snapshot!(Stmt r#"
		switch 3 {
			case 0, 1: {
				pos = 0.0;
			}
			case 2: {
				pos = 1.0;
				fallthrough;
			}
			case 3: {}
			default: {
				pos = 3.0;
			}
		}
	"#);
}

#[snapshot_test]
fn loop_stmt() {
	snapshot!(SyntaxTree r#"
		fn main() {
			var a: i32 = 2;
			var i: i32 = 0;
			loop {
				if i >= 4 { break; }

				a *= 2;
				i++;
			}
		}
	"#);

	// With `continue`
	snapshot!(SyntaxTree r#"
		fn main() {
			var a: i32 = 2;
			var i: i32 = 0;
			loop {
				if i >= 4 { break; }

				let step: i32 = 1;
				i += step;
				if i % 2 == 0 { continue; }

				a *= 2;
			}
		}
	"#);

	// With `continue` and `continuing`
	snapshot!(SyntaxTree r#"
		fn main() {
			var a: i32 = 2;
			var i: i32 = 0;
			loop {
				if i >= 4 { break; }

				let step: i32 = 1;

				if i % 2 == 0 { continue; }

				a *= 2;

				continuing {
					i += step;
				}
			}
		}
	"#);
}

#[snapshot_test]
fn for_stmt() {
	snapshot!(Stmt r#"
		for (var i: i32 = 0; i < 4; i++) {
			a += 2;
		}
	"#);

	snapshot!(Stmt r#"
		for (var i: i32 = 0; i < 4; i += 1) {
			a = a + 2;
		}
	"#);

	snapshot!(Stmt r#"
		for (var i: i32 = 0; i < 4; i = i + 1) {
			a = a + 2;
		}
	"#);

	snapshot!(Stmt r#"
		for (; foo.iter < 4; foo.iter++) {
			foo.value += 2;
		}
	"#);

	snapshot!(Stmt r#"
		for(;;) {
			break;
		}
	"#);
}

#[snapshot_test]
fn var_stmt() {
	snapshot!(Stmt "var i: i32 = 0;");
}
