use bevy_utils::HashMap;
use gramatika::ArcStr;
use lsp_types::Url;
use parser::pre::{self, traversal::Walk};

use crate::{
	documents::{IntakeError, WgslDocumentBundle},
	pre::pruner::Pruner,
};

mod interpreter;
mod pruner;

pub fn process(
	uri: Url,
	source: ArcStr,
	defs: &HashMap<String, String>,
) -> gramatika::Result<WgslDocumentBundle> {
	eprintln!("  Preprocessing {uri}");

	let (parsed, source, pre_parse_errors) = pre::parse(source);

	let mut pruner = Pruner::new(source, defs.clone());
	parsed.walk(&mut pruner);

	let text = pruner.write_output();

	eprintln!("  Pruned source for {uri}:");
	for (idx, line) in text.lines().enumerate() {
		eprintln!("  {:>4} | {line}", idx + 1);
	}

	match WgslDocumentBundle::new(&text, uri.clone()) {
		Ok(mut bundle) => {
			bundle.errors.extend(pre_parse_errors);
			bundle.errors.extend(pruner.errors);

			Ok(bundle)
		}
		Err(error) => match error {
			IntakeError::NeedsPreprocessing(_, _, errors) => {
				Err(errors.into_iter().next().unwrap())
			}
		},
	}
}
