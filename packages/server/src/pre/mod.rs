use bevy_utils::HashMap;
use gramatika::{SpannedError, Substr};
use lsp_types::Url;
use parser::{
	pre::{self, traversal::Walk},
	Span,
};

use crate::pre::pruner::Pruner;

pub use self::{interpolation::SourceReplacement, mapping::SourceMap};

mod interpolation;
mod interpreter;
mod mapping;
mod pruner;

pub struct PruneResult {
	pub original: Substr,
	pub pruned: String,
	pub source_map: SourceMap,
	pub inactive_spans: Vec<Span>,
	pub prune_errors: Vec<SpannedError>,
	pub replacements: Vec<SourceReplacement>,
	pub replacement_errors: Vec<SpannedError>,
}

pub fn prune(uri: &Url, source: Substr, defs: &HashMap<String, String>) -> PruneResult {
	eprintln!("  Preprocessing {uri}");

	let (parsed, source, _pre_parse_errors) = pre::parse(source);

	let mut pruner = Pruner::new(source, defs.clone());
	parsed.walk(&mut pruner);

	let (pruned, source_map, replacements, replacement_errors) = pruner.write_output();

	eprintln!("Pruned source for {uri}:");
	for (idx, line) in pruned.lines().enumerate() {
		eprintln!("  {:>4} | {line}", idx + 1);
	}

	eprintln!("Source map for {uri}:");
	eprintln!("{source_map:#?}");

	PruneResult {
		original: pruner.source,
		pruned,
		source_map,
		inactive_spans: pruner.inactive_spans,
		prune_errors: pruner.errors,
		replacements,
		replacement_errors,
	}
}
