use gramatika::{arcstr::literal_substr, ParseStreamer, Spanned, Token as _};

use crate::{decl::Decl, scopes, ParseStream, SyntaxTree, Token};

const PROGRAM: &str = include_str!("../../test-files/shader.wgsl");

#[test]
fn scopes() {
	let tree = ParseStream::from(PROGRAM).parse::<SyntaxTree>().unwrap();
	let root = scopes::build(&tree);

	let test_token = Token::Ident(literal_substr!("ambient_strength"), span![78:36..78:52]);
	if let Some(found) = root.find_decl(&test_token, false) {
		eprintln!("{:#?}", found.as_ref());
	} else {
		panic!();
	}
}

#[test]
fn resolves_pipeline_overrides_as_constants() {
	let mut parser = ParseStream::from(
		"@id(0) override width: u32;
		override height = 2u;
		fn area() -> u32 { return width * height; }",
	);
	let tree = parser.parse::<SyntaxTree>().unwrap();
	let result = parser.into_inner();
	assert!(result.errors.is_empty());
	let root = scopes::build(&tree);

	for decl in &tree.inner[..2] {
		let usage = result
			.tokens
			.iter()
			.rfind(|token| token.lexeme() == decl.name().lexeme())
			.unwrap();
		assert_ne!(usage.span(), decl.name().span());
		let found = root.find_decl(usage, false).unwrap();
		assert!(matches!(found.as_ref(), Decl::Const(_)));
		assert_eq!(found.name(), decl.name());
	}
}
