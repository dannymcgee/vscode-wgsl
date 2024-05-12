mod chunk;
mod directive;
mod parser;

use gramatika::{ArcStr, SpannedError};

pub use self::{
	chunk::Chunk,
	directive::Directive,
	parser::{Branch, PreParsed, Section},
};

pub fn parse<S>(input: S) -> gramatika::Result<(PreParsed, ArcStr, Vec<SpannedError>)>
where S: Into<ArcStr> {
	use gramatika::ParseStreamer;

	let input = input.into();
	let mut parser = parser::ParseStream::from(input);
	let parsed = parser.parse()?;
	let (source, errors) = parser.into_inner();

	Ok((parsed, source, errors))
}
