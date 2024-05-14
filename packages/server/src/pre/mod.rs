use std::sync::Arc;

use bevy_utils::HashMap;
use gramatika::{ArcStr, SpannedError};
use lsp_types::Url;
use parser::{
	comment::Comment,
	pre::{self, traversal::Walk},
	scopes::Scope,
	ParseResult, ParseStreamer, Span, SyntaxTree, Token,
};
use ropey::Rope;

use crate::{documents::WgslDocumentBundle, pre::pruner::Pruner};

mod interpreter;
mod pruner;

pub fn process(
	uri: &Url,
	source: ArcStr,
	defs: &HashMap<String, String>,
) -> gramatika::Result<(
	ArcStr,
	String,
	Vec<Token>,
	Vec<Comment>,
	Vec<SpannedError>,
	Vec<Span>,
	Arc<Scope>,
	SyntaxTree,
)> {
	eprintln!("  Preprocessing {uri}");

	let (parsed, source, pre_parse_errors) = pre::parse(source);

	let mut pruner = Pruner::new(source, defs.clone());
	parsed.walk(&mut pruner);

	let pruned_source = pruner.write_output();

	eprintln!("  Pruned source for {uri}:");
	for (idx, line) in pruned_source.lines().enumerate() {
		eprintln!("  {:>4} | {line}", idx + 1);
	}

	let mut parser = parser::ParseStream::from(&pruned_source);
	let tree = parser.parse::<SyntaxTree>()?;
	let ParseResult {
		tokens,
		comments,
		mut errors,
		..
	} = parser.into_inner();

	errors.extend(pre_parse_errors);
	errors.extend(pruner.errors);

	Ok((
		// uri,
		pruner.source,
		pruned_source,
		tokens,
		comments,
		errors,
		pruner.inactive_branches,
		parser::scopes::build(&tree),
		tree,
	))

	// Ok(WgslDocumentBundle {
	// 	uri: uri.into(),
	// 	rope: Rope::new().into(),
	// 	source: pruner.source.into(),
	// 	tokens: tokens.into(),
	// 	comments: comments.into(),
	// 	errors: errors.into(),
	// 	scopes: parser::scopes::build(&tree).into(),
	// 	ast: tree.into(),
	// 	token_refs: Default::default(),
	// })

	// match WgslDocumentBundle::new(&text, uri.clone()) {
	// 	Ok(mut bundle) => {
	// 		bundle.source = pruner.source.into();
	// 		bundle.errors.extend(pre_parse_errors);
	// 		bundle.errors.extend(pruner.errors);

	// 		Ok(bundle)
	// 	}
	// 	Err(error) => match error {
	// 		IntakeError::NeedsPreprocessing(_, _, errors) => {
	// 			Err(errors.into_iter().next().unwrap())
	// 		}
	// 	},
	// }
}
