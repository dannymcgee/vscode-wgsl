use std::fmt::{self, Write};

use gramatika::{Parse, ParseStreamer};

use crate::{ParseResult, ParseStream, SyntaxTree};

#[test]
fn line_comment() {
	if matches!(
		std::env::var("WGSL_UPDATE_SNAPSHOTS")
			.as_ref()
			.map(|var| var.as_str()),
		Ok("true"),
	) {
		panic!("It's working!");
	}

	let input = r#"
// Here's a line comment
const PI: f32 = 3.14159;
	"#;

	assert_matches::<SyntaxTree>(
		input,
		r#"
(SyntaxTree
	inner: [
		(Decl::Const (VarDecl
			storage: `const` (Keyword (3:1..3:6)),
			name: `PI` (Ident (3:7..3:9)),
			ty: (TypeDecl
				annotator: `:` (Punct (3:9..3:10)),
				name: (IdentExpr::Leaf `f32` (Type (3:11..3:14))),
			),
			assignment: (Expr::Primary (PrimaryExpr
				expr: (Expr::Literal `3.14159` (FloatLiteral (3:17..3:24))),
			)),
			semicolon: `;` (Punct (3:24..3:25)),
		)),
	],
)
		"#,
		r#"
(Comment::Line (LineComment
	start: `//` (CommentStart (2:1..2:3)),
	text: (Text
		`Here's a line comment` (2:4..2:25)
	),
))
		"#,
	);
}

#[test]
fn sequential_line_comments() {
	let input = r#"
// Here is
// a sequence
// of line comments
// back to back
const PI: f32 = 3.14159; // And here's another
// for good measure
//
	"#;

	assert_matches::<SyntaxTree>(
		input,
		r#"
(SyntaxTree
	inner: [
		(Decl::Const (VarDecl
			storage: `const` (Keyword (6:1..6:6)),
			name: `PI` (Ident (6:7..6:9)),
			ty: (TypeDecl
				annotator: `:` (Punct (6:9..6:10)),
				name: (IdentExpr::Leaf `f32` (Type (6:11..6:14))),
			),
			assignment: (Expr::Primary (PrimaryExpr
				expr: (Expr::Literal `3.14159` (FloatLiteral (6:17..6:24))),
			)),
			semicolon: `;` (Punct (6:24..6:25)),
		)),
	],
)
		"#,
		r#"
(Comment::Line (LineComment
	start: `//` (CommentStart (2:1..2:3)),
	text: (Text
		`Here is` (2:4..2:11)
	),
))
(Comment::Line (LineComment
	start: `//` (CommentStart (3:1..3:3)),
	text: (Text
		`a sequence` (3:4..3:14)
	),
))
(Comment::Line (LineComment
	start: `//` (CommentStart (4:1..4:3)),
	text: (Text
		`of line comments` (4:4..4:20)
	),
))
(Comment::Line (LineComment
	start: `//` (CommentStart (5:1..5:3)),
	text: (Text
		`back to back` (5:4..5:16)
	),
))
(Comment::Line (LineComment
	start: `//` (CommentStart (6:26..6:28)),
	text: (Text
		`And here's another` (6:29..6:47)
	),
))
(Comment::Line (LineComment
	start: `//` (CommentStart (7:1..7:3)),
	text: (Text
		`for good measure` (7:4..7:20)
	),
))
(Comment::Line (LineComment
	start: `//` (CommentStart (8:1..8:3)),
	text: (Text
		`` (8:3..8:3)
	),
))
		"#,
	);
}

#[test]
fn block_comment() {
	let input = r#"
/*
Here's a block comment
it spans
a few lines
 */
const PI: f32 = 3.14159;
	"#;

	assert_matches::<SyntaxTree>(
		input,
		r#"
(SyntaxTree
	inner: [
		(Decl::Const (VarDecl
			storage: `const` (Keyword (7:1..7:6)),
			name: `PI` (Ident (7:7..7:9)),
			ty: (TypeDecl
				annotator: `:` (Punct (7:9..7:10)),
				name: (IdentExpr::Leaf `f32` (Type (7:11..7:14))),
			),
			assignment: (Expr::Primary (PrimaryExpr
				expr: (Expr::Literal `3.14159` (FloatLiteral (7:17..7:24))),
			)),
			semicolon: `;` (Punct (7:24..7:25)),
		)),
	],
)
		"#,
		r#"
(Comment::Block (BlockComment
	start: `/*` (CommentStart (2:1..2:3)),
	children: [
		(BlockCommentChild::Text (Text """
		   3 | Here's a block comment
		   4 | it spans
		   5 | a few lines
		""")),
	],
	end: `*/` (CommentEnd (6:2..6:4)),
))
		"#,
	);
}

#[test]
fn empty_block_comment() {
	let input = "/**/";

	assert_matches::<SyntaxTree>(
		input,
		r#"
(SyntaxTree
	inner: [
	],
)
		"#,
		r#"
(Comment::Block (BlockComment
	start: `/*` (CommentStart (1:1..1:3)),
	children: [
	],
	end: `*/` (CommentEnd (1:3..1:5)),
))
		"#,
	);
}

#[test]
fn nested_block_comment() {
	let input = r#"
/*
Here's a /* nested block comment */
it spans // (this is not a nested comment)
a few lines
 */
const PI: f32 = 3.14159;
	"#;

	assert_matches::<SyntaxTree>(
		input,
		r#"
(SyntaxTree
	inner: [
		(Decl::Const (VarDecl
			storage: `const` (Keyword (7:1..7:6)),
			name: `PI` (Ident (7:7..7:9)),
			ty: (TypeDecl
				annotator: `:` (Punct (7:9..7:10)),
				name: (IdentExpr::Leaf `f32` (Type (7:11..7:14))),
			),
			assignment: (Expr::Primary (PrimaryExpr
				expr: (Expr::Literal `3.14159` (FloatLiteral (7:17..7:24))),
			)),
			semicolon: `;` (Punct (7:24..7:25)),
		)),
	],
)
		"#,
		r#"
(Comment::Block (BlockComment
	start: `/*` (CommentStart (2:1..2:3)),
	children: [
		(BlockCommentChild::Text (Text
			`Here's a` (3:1..3:9)
		)),
		(BlockCommentChild::Comment (BlockComment
			start: `/*` (CommentStart (3:10..3:12)),
			children: [
				(BlockCommentChild::Text (Text
					`nested block comment` (3:13..3:33)
				)),
			],
			end: `*/` (CommentEnd (3:34..3:36)),
		)),
		(BlockCommentChild::Text (Text """
		   4 | it spans // (this is not a nested comment)
		   5 | a few lines
		""")),
	],
	end: `*/` (CommentEnd (6:2..6:4)),
))
		"#,
	);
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
