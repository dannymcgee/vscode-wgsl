use gramatika::{arcstr::literal_substr, Lexer as _, Span, Token as _};

use crate::{tests, token, Token, TokenKind};

macro_rules! match_tokens {
	($ttype:ident, [$($input:literal),+$(,)?]) => {{
		let inputs = &[$($input),+];

		for input in inputs {
			assert_eq!(
				lex(*input)
					.iter()
					.map(|tok| tok.as_matchable())
					.collect::<Vec<_>>(),
				vec![(
					TokenKind::$ttype,
					*input,
					Span::new((0,0), (0,input.len()))
				)],
			);
		}
	}}
}

#[test]
fn two_char_tokens() {
	match_tokens!(Operator, [
		"&&", "||", "--", "++", "==", ">>", "<<", "!=", "<=", ">=", "->",
	]);
	match_tokens!(Punct, ["::"]);
}

#[test]
fn one_char_tokens() {
	match_tokens!(Operator, [
		"&", "|", "-", "+", "=", ">", "<", "!", "%", "*", "/", "~", "^"
	]);
	match_tokens!(Brace, ["[", "]", "{", "}", "(", ")"]);
	match_tokens!(Punct, [";", ",", ".", ";"]);
}

#[test]
fn unrecognized_input() {
	match_tokens!(Unrecognized, ["'", "$"]);
}

// TODO: Figure out a way to optionally discard comments
// #[test]
// fn comment() {
// 	match_tokens!(Comment, ["// This is a line comment"]);
// }

// TODO: Figure out a way to optionally discard comments
// #[test]
// fn comment_with_follow() {
// 	use Token::*;

// 	let input = r#"
// // This is a line comment
// ;
// "#;

// 	assert_eq!(lex(input), vec![
// 		Comment(
// 			literal_substr!("// This is a line comment"),
// 			span![1:0...1:25]
// 		),
// 		Punct(literal_substr!(";"), span![2:0...2:1]),
// 	])
// }

#[test]
fn decimal_float_literal() {
	match_tokens!(FloatLiteral, [
		"42.42",
		"-42.42",
		".42",
		"42.",
		"-42.",
		"-.42",
		"42.42e10",
		"42.42e-10",
		"42.42e+10",
		"42.e10",
		"42.e-10",
		"42.e+10",
		".42e10",
		".42e-10",
		".42e+10",
	]);
}

#[test]
fn hex_float_literal() {
	match_tokens!(FloatLiteral, [
		"0x42a.42",
		"-0x42a.42",
		"0x.42a",
		"0x42a.",
		"-0x42a.",
		"-0x.42a",
		"-0x42a.42p10",
		"0x42a.42p-10",
		"0x42a.42p+10",
		"0x42a.p10",
		"0x42a.p-10",
		"0x42a.p+10",
		"0x.42Ap10",
		"0x.42Ap-10",
		"0x.42Ap+10",
		"0x42Ap10",
		"0x42Ap-10",
		"0x42Ap+10",
	]);
}

#[test]
fn int_literal() {
	match_tokens!(IntLiteral, [
		"0", "42", "-42", "0x42a", "-0x42a", "0u", "0i", "42u", "-42u", "42i", "-42i", "0x42Au",
		"-0x42Au", "0x42Ai", "-0x42Ai",
	]);
}

#[test]
fn path() {
	match_tokens!(Path, [
		r#""foo""#,
		r#""./foo""#,
		r#""./foo/bar/baz/foo-bar""#,
		r#""./My Documents/Lorem Ipsum""#,
	]);
}

#[test]
fn types() {
	match_tokens!(Type, [
		"array",
		"atomic",
		"bool",
		"f32",
		"i32",
		"u32",
		"mat2x2",
		"mat2x3",
		"mat2x4",
		"mat3x2",
		"mat3x3",
		"mat3x4",
		"mat4x2",
		"mat4x3",
		"mat4x4",
		"ptr",
		"sampler",
		"sampler_comparison",
		"vec2",
		"vec3",
		"vec4",
		"texture_multisampled_2d",
		"texture_external",
		"texture_depth_2d",
		"texture_depth_2d_array",
		"texture_depth_cube",
		"texture_depth_cube_array",
		"texture_1d",
		"texture_2d",
		"texture_2d_array",
		"texture_3d",
		"texture_cube",
		"texture_cube_array",
		"texture_storage_1d",
		"texture_storage_2d",
		"texture_storage_2d_array",
		"texture_storage_3d",
	]);
}

#[test]
fn keywords() {
	match_tokens!(Keyword, [
		"fn",
		"let",
		"struct",
		"type",
		"var",
		"export",
		"function",
		"private",
		"read",
		"read_write",
		"storage",
		"uniform",
		"workgroup",
		"write",
		"break",
		"case",
		"continue",
		"continuing",
		"default",
		"else",
		"fallthrough",
		"for",
		"if",
		"loop",
		"return",
		"switch",
		"from",
		"true",
		"false",
		"bitcast",
		"discard",
		"enable",
		"import",
	]);
}

#[test]
fn identifiers() {
	match_tokens!(Ident, [
		"foo",
		"bar",
		"baz",
		"foo_bar",
		"foo2",
		"loremIpsumDolor",
		"SitAmet",
		"LOUD_NOISES",
	]);
}

#[test]
fn kitchen_sink() {
	use Token::*;

	let input = "var<uniform> uniforms: Uniforms;";
	let result = lex(input);
	#[rustfmt::skip]
	let expected = vec![
		Keyword( literal_substr!("var"),      span![1:1..1:4]),
		Operator(literal_substr!("<"),        span![1:4..1:5]),
		Keyword( literal_substr!("uniform"),  span![1:5..1:12]),
		Operator(literal_substr!(">"),        span![1:12..1:13]),
		Ident(   literal_substr!("uniforms"), span![1:14..1:22]),
		Punct(   literal_substr!(":"),        span![1:22..1:23]),
		Ident(   literal_substr!("Uniforms"), span![1:24..1:32]),
		Punct(   literal_substr!(";"),        span![1:32..1:33]),
	];
	assert_eq!(
		result,
		expected,
		"\n{}",
		tests::diff(&format!("{:#?}", &result), &format!("{:#?}", &expected))
	);

	let input = "@group(0) @binding(0) var t_diffuse: texture_2d<f32>;";
	let result = lex(input);
	#[rustfmt::skip]
	let expected = vec![
		Punct(     literal_substr!("@"),          span![1:1..1:2]),
		Ident(     literal_substr!("group"),      span![1:2..1:7]),
		Brace(     literal_substr!("("),          span![1:7..1:8]),
		IntLiteral(literal_substr!("0"),          span![1:8..1:9]),
		Brace(     literal_substr!(")"),          span![1:9..1:10]),
		Punct(     literal_substr!("@"),          span![1:11..1:12]),
		Ident(     literal_substr!("binding"),    span![1:12..1:19]),
		Brace(     literal_substr!("("),          span![1:19..1:20]),
		IntLiteral(literal_substr!("0"),          span![1:20..1:21]),
		Brace(     literal_substr!(")"),          span![1:21..1:22]),
		Keyword(   literal_substr!("var"),        span![1:23..1:26]),
		Ident(     literal_substr!("t_diffuse"),  span![1:27..1:36]),
		Punct(     literal_substr!(":"),          span![1:36..1:37]),
		Type(      literal_substr!("texture_2d"), span![1:38..1:48]),
		Operator(  literal_substr!("<"),          span![1:48..1:49]),
		Type(      literal_substr!("f32"),        span![1:49..1:52]),
		Operator(  literal_substr!(">"),          span![1:52..1:53]),
		Punct(     literal_substr!(";"),          span![1:53..1:54]),
	];
	assert_eq!(
		result,
		expected,
		"\n{}",
		tests::diff(&format!("{:#?}", &result), &format!("{:#?}", &expected))
	);

	let input = r#"
// Here's a comment describing the next line
@group(0) @binding(0)
var t_diffuse: texture_2d<f32>;
	"#;
	let result = lex(input);
	#[rustfmt::skip]
	let expected = vec![
		// Line 1
		// TODO: Figure out a way to optionally discard comments
		// Comment(literal_substr!("// Here's a comment describing the next line"), span![1:0...1:44]),
		// Line 2
		Punct(     literal_substr!("@"),       span![3:1..3:2]),
		Ident(     literal_substr!("group"),   span![3:2..3:7]),
		Brace(     literal_substr!("("),       span![3:7..3:8]),
		IntLiteral(literal_substr!("0"),       span![3:8..3:9]),
		Brace(     literal_substr!(")"),       span![3:9..3:10]),
		Punct(     literal_substr!("@"),       span![3:11..3:12]),
		Ident(     literal_substr!("binding"), span![3:12..3:19]),
		Brace(     literal_substr!("("),       span![3:19..3:20]),
		IntLiteral(literal_substr!("0"),       span![3:20..3:21]),
		Brace(     literal_substr!(")"),       span![3:21..3:22]),
		// Line 3
		Keyword( literal_substr!("var"),        span![4:1..4:4]),
		Ident(   literal_substr!("t_diffuse"),  span![4:5..4:14]),
		Punct(   literal_substr!(":"),          span![4:14..4:15]),
		Type(    literal_substr!("texture_2d"), span![4:16..4:26]),
		Operator(literal_substr!("<"),          span![4:26..4:27]),
		Type(    literal_substr!("f32"),        span![4:27..4:30]),
		Operator(literal_substr!(">"),          span![4:30..4:31]),
		Punct(   literal_substr!(";"),          span![4:31..4:32]),
	];
	assert_eq!(
		result,
		expected,
		"\n{}",
		tests::diff(&format!("{:#?}", &result), &format!("{:#?}", &expected))
	);
}

fn lex(input: &str) -> Vec<Token> {
	token::Lexer::new(input.into()).scan()
}
