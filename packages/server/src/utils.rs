use core::fmt;
use std::cmp::Ordering;

use lsp_types::Url;
use parser::{utils::ToRange, Span, Spanned};

pub fn log_error<E: fmt::Display>(result: Result<(), E>) {
	if let Err(err) = result {
		log::error!("{err}");
	}
}

pub trait Canonicalize {
	fn into_canonical(self) -> Self;
}

impl Canonicalize for Url {
	fn into_canonical(self) -> Self {
		if self.scheme() == "file" {
			let Ok(file_path) = self.to_file_path() else {
				return self;
			};
			let Ok(result) = Self::from_file_path(file_path) else {
				return self;
			};
			result
		} else {
			self
		}
	}
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct SrcLocation(pub Url, pub Span);

impl SrcLocation {
	pub fn uri(&self) -> &Url {
		&self.0
	}
}

impl Spanned for SrcLocation {
	fn span(&self) -> Span {
		self.1
	}
}

impl From<SrcLocation> for lsp_types::Location {
	fn from(value: SrcLocation) -> Self {
		Self {
			uri: value.0,
			range: value.1.to_range(),
		}
	}
}

impl From<&SrcLocation> for lsp_types::Location {
	fn from(value: &SrcLocation) -> Self {
		Self {
			uri: value.0.clone(),
			range: value.1.to_range(),
		}
	}
}

pub trait FindBySpan<T> {
	fn find_by_span(&self, span: Span) -> Option<&T>;
}

impl<T> FindBySpan<T> for [T]
where T: Spanned
{
	fn find_by_span(&self, needle: Span) -> Option<&T> {
		self.binary_search_by(|item| {
			let span = item.span();

			if span.contains(needle) {
				Ordering::Equal
			} else {
				span.cmp(&needle)
			}
		})
		.ok()
		.map(|idx| &self[idx])
	}
}
