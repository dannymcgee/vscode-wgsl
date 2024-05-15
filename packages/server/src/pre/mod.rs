use bevy_utils::HashMap;
use gramatika::{ArcStr, SpannedError};
use lsp_types::Url;
use parser::{
	pre::{self, traversal::Walk},
	Span,
};

use crate::pre::pruner::Pruner;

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
}
