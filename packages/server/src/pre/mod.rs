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

pub struct PruneResult {
	pub original: ArcStr,
	pub pruned: String,
	pub inactive_spans: Vec<Span>,
	pub errors: Vec<SpannedError>,
}

pub fn prune(uri: &Url, source: ArcStr, defs: &HashMap<String, String>) -> PruneResult {
	eprintln!("  Preprocessing {uri}");

	let (parsed, source, mut errors) = pre::parse(source);

	let mut pruner = Pruner::new(source, defs.clone());
	parsed.walk(&mut pruner);

	let pruned = pruner.write_output();

	eprintln!("  Pruned source for {uri}:");
	for (idx, line) in pruned.lines().enumerate() {
		eprintln!("  {:>4} | {line}", idx + 1);
	}

	errors.extend(pruner.errors);

	PruneResult {
		original: pruner.source,
		pruned,
		inactive_spans: pruner.inactive_spans,
		errors,
	}

	// #[derive(Bundle)]
	// pub struct WgslDocumentBundle {
	// 	pub uri: DocumentUri,
	// 	pub source: WgslSource,
	// 	pub tokens: WgslTokens,
	// 	pub comments: WgslComments,
	// 	pub errors: ParseErrors,
	// 	pub ast: WgslAst,
	// 	pub rope: WgslRope,
	// 	pub scopes: WgslScopes,
	// 	pub token_refs: TokenReferences,
	// 	pub inactive_ranges: InactiveRanges,
	// }

	// let mut parser = parser::ParseStream::from(&pruned_source);
	// let tree = parser.parse::<SyntaxTree>()?;
	// let ParseResult {
	// 	tokens,
	// 	comments,
	// 	mut errors,
	// 	..
	// } = parser.into_inner();

	// errors.extend(pre_parse_errors);
	// errors.extend(pruner.errors);

	// Ok((
	// 	// uri,
	// 	pruner.source,
	// 	pruned_source,
	// 	tokens,
	// 	comments,
	// 	errors,
	// 	pruner.inactive_branches,
	// 	parser::scopes::build(&tree),
	// 	tree,
	// ))
}
