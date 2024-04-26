use lsp_types::{
	Diagnostic, DiagnosticRelatedInformation, DiagnosticSeverity, DiagnosticTag, Range,
};

use super::conv::ErrorKind;

#[derive(Debug)]
pub(super) struct DiagnosticBuilder {
	kind: ErrorKind,
	range: Option<Range>,
	severity: Option<DiagnosticSeverity>,
	source: Option<String>,
	message: Option<String>,
	related_information: Option<Vec<DiagnosticRelatedInformation>>,
	tags: Option<Vec<DiagnosticTag>>,
}

impl DiagnosticBuilder {
	pub fn new(kind: ErrorKind) -> Self {
		Self {
			kind,
			range: None,
			severity: None,
			source: None,
			message: None,
			related_information: None,
			tags: None,
		}
	}

	pub fn range(mut self, range: Range) -> Self {
		self.range = Some(range);
		self
	}
	pub fn severity(mut self, severity: DiagnosticSeverity) -> Self {
		self.severity = Some(severity);
		self
	}
	pub fn source<S: Into<String>>(mut self, source: S) -> Self {
		self.source = Some(source.into());
		self
	}
	pub fn message<S: Into<String>>(mut self, message: S) -> Self {
		self.message = Some(message.into());
		self
	}
	#[allow(dead_code)] // TODO
	pub fn related_information(mut self, info: Vec<DiagnosticRelatedInformation>) -> Self {
		self.related_information = Some(info);
		self
	}
	#[allow(dead_code)] // TODO
	pub fn tags(mut self, tags: Vec<DiagnosticTag>) -> Self {
		self.tags = Some(tags);
		self
	}
	pub fn build(self) -> Diagnostic {
		Diagnostic {
			range: self.range.expect("`range` field is uninitialized"),
			severity: self.severity,
			code: None,
			code_description: None,
			source: self.source.or_else(|| Some("vscode.wgsl".into())),
			message: self.message.expect("`message` field is uninitialized"),
			related_information: self.related_information,
			tags: self.tags,
			data: Some(serde_json::to_value(self.kind).unwrap()),
		}
	}
}
