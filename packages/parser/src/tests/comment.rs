use std::fmt::{self, Write};

use gramatika::{Parse, ParseStreamer};
use snapshot::{begin_snapshots, snapshot, snapshot_test};

use crate::{ParseResult, ParseStream, SyntaxTree};

begin_snapshots!();

#[snapshot_test]
fn line_comment() {
	snapshot!(SyntaxTree r#"
		// Here's a line comment
		const PI: f32 = 3.14159;
	"#);

	snapshot!(SyntaxTree r#"
		// Here is
		// a sequence
		// of line comments
		// back to back
		const PI: f32 = 3.14159; // And here's another
		// for good measure
		//
	"#);
}

#[snapshot_test]
fn block_comment() {
	snapshot!(SyntaxTree r#"
		/*
		Here's a block comment
		it spans
		a few lines
		*/
		const PI: f32 = 3.14159;
	"#);

	snapshot!(SyntaxTree "/**/");

	snapshot!(SyntaxTree r#"
		/*
		Here's a /* nested block comment */
		it spans // (this is not a nested comment)
		a few lines
		*/
		const PI: f32 = 3.14159;
	"#);
}

fn assert_matches<P>(source: &str, expected_tree: &str, expected_comments: &str)
where P: Parse<Stream = crate::ParseStream> + fmt::Debug {
	let mut parser = ParseStream::from(source);
	let result = match parser.parse::<P>() {
		Ok(tree) => format!("{tree:#?}"),
		Err(err) => {
			panic!("{err}");
		}
	};
	let expected = expected_tree.trim().replace('\t', "  ");
	assert_eq!(result, expected, "\n{}", super::diff(&result, &expected));

	let ParseResult { comments, .. } = parser.into_inner();
	let result = comments
		.into_iter()
		.fold(String::new(), |mut accum, comment| {
			writeln!(&mut accum, "{comment:#?}").unwrap();
			accum
		});
	let result = result.trim();
	let expected = expected_comments.trim().replace('\t', "  ");
	assert_eq!(result, expected, "\n{}", super::diff(result, &expected));
}
