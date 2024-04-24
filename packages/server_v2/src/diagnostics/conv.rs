use lsp_types::{Diagnostic, DiagnosticSeverity, Range};
use naga::{
	front::wgsl::ParseError as NagaParseError,
	valid::{FunctionError, ValidationError as NagaValidationError},
	WithSpan,
};
use parser_v2::utils::ToRange;
use serde::{Deserialize, Serialize};

use crate::diagnostics::builder::DiagnosticBuilder;

#[derive(Clone, Copy, Debug, Serialize, Deserialize, PartialEq)]
pub enum ErrorKind {
	Parse,
	NagaParse,
	NagaValidation,
}

pub trait IntoDiagnostics {
	type Data: ?Sized;

	fn into_diagnostics(self, kind: ErrorKind, data: &Self::Data) -> Vec<Diagnostic>;
}

impl IntoDiagnostics for WithSpan<NagaValidationError> {
	type Data = str;

	fn into_diagnostics(self, kind: ErrorKind, src: &str) -> Vec<Diagnostic> {
		use FunctionError::*;
		use NagaValidationError::*;

		let range = self
			.location(src)
			.map(|source_loc| source_loc.as_range(Some(src)))
			.unwrap_or_default();

		let outer_msg = format!("{}", &self);
		let inner_msg = match self.into_inner() {
			InvalidHandle(inner) => inner.to_string(),
			Layouter(inner) => inner.to_string(),
			Type { source, .. } => source.to_string(),
			Constant { source, .. } => source.to_string(),
			ConstExpression { source, .. } => source.to_string(),
			GlobalVariable { source, .. } => source.to_string(),
			Function { source, .. } => match &source {
				fn_source @ Expression { source, .. } => format!("{fn_source}: {source}"),
				fn_source @ LocalVariable { source, .. } => format!("{fn_source}: {source}"),
				fn_source @ InvalidCall { error, .. } => format!("{fn_source}: {error}"),
				_ => source.to_string(),
			},
			EntryPoint { source, .. } => source.to_string(),
			Corrupted => "".into(),
		};

		let message = if !inner_msg.is_empty() {
			format!("ValidationError: {}: {}", outer_msg, inner_msg)
		} else {
			format!("ValidationError: {}", outer_msg)
		};

		vec![DiagnosticBuilder::new(kind)
			.range(range)
			.severity(DiagnosticSeverity::ERROR)
			.source("naga::validation")
			.message(message)
			.build()]
	}
}

impl IntoDiagnostics for NagaParseError {
	type Data = str;

	fn into_diagnostics(self, kind: ErrorKind, source: &str) -> Vec<Diagnostic> {
		let range = self
			.location(source)
			.map(|source_loc| source_loc.as_range(Some(source)))
			.unwrap_or_default();

		vec![DiagnosticBuilder::new(kind)
			.range(range)
			.severity(DiagnosticSeverity::ERROR)
			.source("naga::parse")
			.message(format!("ParseError: {self}"))
			.build()]
	}
}

pub trait AsRange {
	fn as_range(&self, src: Option<&str>) -> Range;
}

impl AsRange for gramatika::Span {
	fn as_range(&self, _: Option<&str>) -> Range {
		self.to_range()
	}
}

impl AsRange for naga::Span {
	fn as_range(&self, src: Option<&str>) -> Range {
		let std::ops::Range { start, end } = self.to_range().unwrap();
		let mut span = gramatika::Span::default();

		for (idx, c) in src.unwrap().chars().enumerate() {
			match (idx, c) {
				(i, '\n') if i <= start => {
					span.start.line += 1;
					span.start.character = 0;
					span.end = span.start;
				}
				(i, _) if i <= start => {
					span.start.character += 1;
					span.end = span.start;
				}
				(i, '\n') if i < end => {
					span.end.line += 1;
					span.end.character = 0;
				}
				(i, _) if i < end => {
					span.end.character += 1;
				}
				(_, _) => break,
			}
		}

		span.to_range()
	}
}

impl AsRange for naga::SourceLocation {
	fn as_range(&self, src: Option<&str>) -> Range {
		let start = lsp_types::Position {
			line: self.line_number - 1,
			character: self.line_position - 1,
		};

		let mut end = start;
		for (idx, c) in src.unwrap()[(self.offset as usize)..].chars().enumerate() {
			match (idx, c) {
				(i, '\n') if i < (self.length as usize) => {
					end.line += 1;
					end.character = 0;
				}
				(i, _) if i < (self.length as usize) => {
					end.character += 1;
				}
				(_, _) => break,
			}
		}

		Range { start, end }
	}
}
