use gramatika::{Substr, Token as _};
use lsp_types::{Diagnostic, DiagnosticSeverity, Range};
use naga::{
	front::wgsl::ParseError as NagaParseError,
	valid::{EntryPointError, FunctionError, ValidationError as NagaValidationError},
	ShaderStage, WithSpan,
};
use parser::{
	decl::{Decl, FunctionDecl},
	traversal::{FlowControl, Visitor, Walk},
	utils::ToRange,
	Spanned, TokenKind,
};
use serde::{Deserialize, Serialize};

use crate::{
	documents::{WgslAst, WgslScopes, WgslTokens},
	validation::builder::DiagnosticBuilder,
};

#[derive(Clone, Copy, Debug, Serialize, Deserialize, PartialEq)]
pub enum ErrorKind {
	Parse,
	Prune,
	NagaParse,
	NagaValidation,
	Inactive,
}

pub trait IntoDiagnostics<'a> {
	type Data: ?Sized;

	fn into_diagnostics(self, kind: ErrorKind, data: &'a Self::Data) -> Vec<Diagnostic>;
}

impl<'a> IntoDiagnostics<'a> for WithSpan<NagaValidationError> {
	type Data = (
		&'a naga::Module,
		Substr,
		&'a WgslTokens,
		&'a WgslAst,
		&'a WgslScopes,
	);

	fn into_diagnostics(self, kind: ErrorKind, data: &'a Self::Data) -> Vec<Diagnostic> {
		use NagaValidationError::*;

		log::debug!("Converting naga validation error:");
		let self_dbg = format!("{self:#?}");
		for line in self_dbg.lines() {
			log::debug!("{}", line.replace("    ", "  "));
		}

		let (module, src, tokens, ast, scopes) = data;

		let outer_range = self
			.location(src)
			.map(|source_loc| source_loc.as_range(Some(src)))
			.unwrap_or_default();

		let outer_msg = format!("{}", &self);

		// TODO: Maybe consider using regex to replace [<handle index>] references
		//       in messages by looking up the names associated with those handles
		//       in the module? Seems fraught, tbh
		let (inner_range, inner_msg) = match self.into_inner() {
			InvalidHandle(inner) => (None, inner.to_string()),
			Layouter(inner) => (None, inner.to_string()),
			Type { source, .. } => (None, source.to_string()),
			Constant { source, .. } => (None, source.to_string()),
			ConstExpression { source, .. } => (None, source.to_string()),
			GlobalVariable { source, .. } => (None, source.to_string()),
			Function { source, handle, .. } => {
				let func = &module.functions[handle];
				let func_range = module.functions.get_span(handle).as_range(Some(src));
				let func_name = func.name.as_deref().unwrap();
				let func_ident = tokens.iter().find(|token| {
					let range = token.span().to_range();

					token.kind() == TokenKind::Function
						&& range.start > func_range.start
						&& range.end < func_range.end
						&& token.lexeme() == func_name
				});
				let func_decl = func_ident
					.and_then(|token| scopes.find_decl(token, false))
					.and_then(|decl| {
						let Decl::Function(func_decl) = decl.as_ref() else {
							return None;
						};
						Some(func_decl.clone())
					});

				if let Some(func_decl) = func_decl {
					source.range_and_message(&(src, func, &func_decl))
				} else {
					(None, source.to_string())
				}
			}
			EntryPoint { source, stage, .. } => {
				use EntryPointError::*;

				let mut finder = EntryPointFinder::new(stage);
				ast.walk(&mut finder);
				let entry_points = finder.result.clone();

				match &source {
					Argument(index, error) => {
						let range = entry_points.first().and_then(|decl| {
							let param = decl.params.get((*index) as usize)?;
							Some(param.span().to_range())
						});

						(range, error.to_string())
					}
					Function(source) => {
						let func = module.entry_points.iter().find_map(|ep| {
							if ep.stage == stage {
								Some(&ep.function)
							} else {
								None
							}
						});

						if let (Some(func), Some(func_decl)) = (func, entry_points.first()) {
							source.range_and_message(&(src, func, func_decl))
						} else {
							(None, source.to_string())
						}
					}
					_ => (None, source.to_string()),
				}
			}
			Corrupted => (None, "".into()),
		};

		let range = inner_range.unwrap_or(outer_range);
		let message = if !inner_msg.is_empty() {
			format!("ValidationError: {inner_msg}")
		} else {
			format!("ValidationError: {outer_msg}")
		};

		vec![DiagnosticBuilder::new(kind)
			.range(range)
			.severity(DiagnosticSeverity::ERROR)
			.source("naga::validation")
			.message(message)
			.build()]
	}
}

impl<'a> IntoDiagnostics<'a> for NagaParseError {
	type Data = str;

	fn into_diagnostics(self, kind: ErrorKind, source: &'a str) -> Vec<Diagnostic> {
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
					if i < start {
						span.start.character += 1;
					}
					span.end = span.start;
				}
				(i, '\n') if i <= end => {
					span.end.line += 1;
					span.end.character = 0;
				}
				(i, _) if i <= end => {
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

trait ExtractRangeAndMessage<'a> {
	type Data: ?Sized;

	fn range_and_message(&self, data: &'a Self::Data) -> (Option<Range>, String);
}

impl<'a> ExtractRangeAndMessage<'a> for FunctionError {
	type Data = (&'a str, &'a naga::Function, &'a FunctionDecl);

	fn range_and_message(&self, (src, func, func_decl): &'a Self::Data) -> (Option<Range>, String) {
		use FunctionError::*;

		match self {
			Expression { source, handle } => {
				let span = func.expressions.get_span(*handle);
				let span = if span.is_defined() { Some(span) } else { None };
				(span.map(|a| a.as_range(Some(src))), source.to_string())
			}
			LocalVariable { source, handle, .. } => {
				let span = func.local_variables.get_span(*handle);
				let span = if span.is_defined() { Some(span) } else { None };
				(span.map(|a| a.as_range(Some(src))), source.to_string())
			}
			InvalidArgumentType { index, .. } => {
				let range = func_decl
					.params
					.get(*index)
					.map(|param| param.span().to_range());

				(range, self.to_string())
			}
			NonConstructibleReturnType => {
				let range = func_decl
					.return_ty
					.as_ref()
					.map(|return_ty| return_ty.span().to_range());

				(range, self.to_string())
			}
			InvalidReturnType(expr) => {
				let expr_range =
					expr.map(|handle| func.expressions.get_span(handle).as_range(Some(src)));
				let return_ty_range = func_decl
					.return_ty
					.as_ref()
					.map(|return_ty| return_ty.span().to_range());

				(expr_range.or(return_ty_range), self.to_string())
			}
			InvalidCall { error, .. } => (None, error.to_string()),
			_ => (None, self.to_string()),
		}
	}
}

// TODO: Move this somewhere more sensible, probably?
struct EntryPointFinder {
	needle: &'static str,
	result: Vec<FunctionDecl>,
}

impl EntryPointFinder {
	fn new(target: ShaderStage) -> Self {
		let needle = match target {
			ShaderStage::Compute => "compute",
			ShaderStage::Fragment => "fragment",
			ShaderStage::Vertex => "vertex",
		};

		Self {
			needle,
			result: vec![],
		}
	}
}

impl Visitor for EntryPointFinder {
	fn visit_decl(&mut self, _: &Decl) -> FlowControl {
		FlowControl::Continue
	}

	fn visit_func_decl(&mut self, decl: &FunctionDecl) -> FlowControl {
		if let Some(attrs) = &decl.attributes {
			if attrs
				.attributes
				.iter()
				.any(|attr| attr.name.lexeme() == self.needle)
			{
				self.result.push(decl.clone());
			}
		}

		FlowControl::Break
	}

	fn visit_struct_decl(&mut self, _: &parser::decl::StructDecl) -> FlowControl {
		FlowControl::Break
	}

	fn visit_var_decl(&mut self, _: &parser::decl::VarDecl) -> FlowControl {
		FlowControl::Break
	}
}
