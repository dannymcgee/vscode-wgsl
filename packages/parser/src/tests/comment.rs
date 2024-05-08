use gramatika::ParseStreamer;

use crate::{ParseStream, SyntaxTree};

#[test]
fn line_comment() {
	// TODO: assertion
	let input = r#"
// Here's a line comment
const PI: f32 = 3.14159;
	"#;
	let mut parser = ParseStream::from(input);
	match parser.parse::<SyntaxTree>() {
		Ok(_) => {
			let (_, _, comments) = parser.into_inner();
			for comment in comments {
				eprintln!("{comment:#?}");
			}
		}
		Err(error) => {
			panic!("{error}");
		}
	}
}

#[test]
fn block_comment() {
	// TODO: assertion
	let input = r#"
/*
Here's a block comment
it spans
a few lines
 */
const PI: f32 = 3.14159;
	"#;
	let mut parser = ParseStream::from(input);
	match parser.parse::<SyntaxTree>() {
		Ok(_) => {
			let (_, _, comments) = parser.into_inner();
			for comment in comments {
				eprintln!("{comment:#?}");
			}
		}
		Err(error) => {
			panic!("{error}");
		}
	}
}

#[test]
fn nested_block_comment() {
	// TODO: assertion
	let input = r#"
/*
Here's a /* nested block comment */
it spans
a few lines
 */
const PI: f32 = 3.14159;
	"#;
	let mut parser = ParseStream::from(input);
	match parser.parse::<SyntaxTree>() {
		Ok(_) => {
			let (_, _, comments) = parser.into_inner();
			for comment in comments {
				eprintln!("{comment:#?}");
			}
		}
		Err(error) => {
			panic!("{error}");
		}
	}
}
