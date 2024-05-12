use snapshot::{begin_snapshots, snapshot, snapshot_test};

use crate::pre::PreParsed;

begin_snapshots!();

#[snapshot_test]
fn ifdef() {
	snapshot!(PreParsed r#"
    #ifdef FOO
        // FOO is defined
    #endif
    "#);

	snapshot!(PreParsed r#"
    #ifdef FOO_BAR_BAZ
        // FOO_BAR_BAZ is defined
    #else
        // FOO_BAR_BAZ is _not_ defined
    #endif
    "#);

	snapshot!(PreParsed r#"
    #ifdef FOO
        // FOO is defined
    #else ifdef BAR
        // BAR is defined
    #else ifdef BAZ
        // BAZ is defined
    #else
        // None of FOO, BAR, or BAZ are defined
    #endif
    "#);

	// No unconditional `#else` blocks
	snapshot!(PreParsed r#"
    #ifdef FOO
        // FOO is defined
    #else ifdef BAR
        // BAR is defined
    #else ifdef BAZ
        // BAZ is defined
    #endif
    "#);

	// Multi-line blocks
	snapshot!(PreParsed r#"
    fn main() {
        const c = 2;
        var a: i32;
        let x: i32 = generateValue();
        switch x {
    #ifdef FOO
            case 0: {
                a = #{FOO};
            }
            case 1, c {
                a = #{FOO} * 6;
            }
            case 3, default {
                a = #{FOO} * 8;
            }
    #else
            case 0: {
                a = 1;
            }
            case 1, c {
                a = 3;
            }
            case 3, default {
                a = 4;
            }
    #endif
        }
    }
    "#);
}

#[snapshot_test]
fn ifndef() {
	snapshot!(PreParsed r#"
    #ifndef FOO
        // FOO is not defined
    #endif
    "#);

	snapshot!(PreParsed r#"
    #ifndef FOO_BAR_BAZ
        // FOO_BAR_BAZ is not defined
    #else
        // FOO_BAR_BAZ _is_ defined
    #endif
    "#);

	snapshot!(PreParsed r#"
    #ifndef FOO
        // FOO is not defined
    #else ifndef BAR
        // FOO is defined, but BAR is not
    #else ifndef BAZ
        // FOO and BAR are defined, but BAZ is not
    #else
        // All of FOO, BAR, and BAZ are defined
    #endif
    "#);

	// No unconditional `#else` blocks
	snapshot!(PreParsed r#"
    #ifndef FOO
        // FOO is not defined
    #else ifndef BAR
        // FOO is defined, but BAR is not
    #else ifndef BAZ
        // FOO and BAR are defined, but BAZ is not
    #endif
    "#);

	// Multi-line blocks
	snapshot!(PreParsed r#"
    fn main() {
        const c = 2;
        var a: i32;
        let x: i32 = generateValue();
        switch x {
    #ifndef FOO
            case 0: {
                a = 1;
            }
            case 1, c {
                a = 3;
            }
            case 3, default {
                a = 4;
            }
    #else
            case 0: {
                a = #{FOO};
            }
            case 1, c {
                a = #{FOO} * 6;
            }
            case 3, default {
                a = #{FOO} * 8;
            }
    #endif
        }
    }
    "#);
}

#[snapshot_test]
fn if_expr() {
	snapshot!(PreParsed r#"
    #ifdef FOO
    #if FOO > 2
        // FOO is defined and is greater than 2
    #else if FOO < 0
        // FOO is defined and is < 0
    #else
        // FOO is defined in the range [0, 2]
    #endif
    #endif // #ifdef FOO
    "#);
}
