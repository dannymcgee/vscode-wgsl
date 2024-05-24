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

pub fn prune(uri: &Url, source: Substr, defs: HashMap<String, String>) -> PruneResult {
	log::info!("    Preprocessing \"{uri}\"");

	let (parsed, source, _pre_parse_errors) = pre::parse(source);

	let mut pruner = Pruner::new(source, defs);
	parsed.walk(&mut pruner);

	let (pruned, source_map, replacements, replacement_errors) = pruner.write_output();

	log::debug!("Pruned source for {uri}:");
	for (idx, line) in pruned.lines().enumerate() {
		log::debug!("  {:>4} | {line}", idx + 1);
	}

	log::debug!("Source map for \"{uri}\":");
	let source_map_dbg = format!("{source_map:#?}");
	for line in source_map_dbg.lines() {
		log::debug!("{line}");
	}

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
