use std::{fmt::Write, sync::Arc};

use bevy_utils::HashMap;
use gramatika::{ArcStr, Span, Spanned, SpannedError, Substr, Token as _};
use parser::{
	expr::{Expr, IdentExpr},
	pre::{
		traversal::{Visitor, Walk as _},
		Branch, DirectiveKind,
	},
	traversal::{FlowControl, Walk as _},
	Text,
};

use crate::pre::interpreter::{Interpreter, Value};

use super::{
	interpolation::{InterpolationStream, SourceReplacement, SourceSlice},
	mapping::SourceMap,
};

pub struct Pruner {
	defs: HashMap<String, String>,
	pub source: ArcStr,
	pub pruned: Vec<(Substr, Span)>,
	pub inactive_spans: Vec<Span>,
	pub errors: Vec<SpannedError>,
}

impl Pruner {
	pub fn new(source: ArcStr, defs: HashMap<String, String>) -> Self {
		Self {
			defs,
			source,
			pruned: vec![],
			inactive_spans: vec![],
			errors: vec![],
		}
	}

	pub fn write_output(&self) -> (String, SourceMap, Vec<SourceReplacement>, Vec<SpannedError>) {
		let mut text = String::new();
		let mut map = SourceMap::default();
		let mut cursor = Span::default();
		let mut prev = Span::default();
		let mut replacements = vec![];

		let mut stream = InterpolationStream::new(self.source.clone(), &self.pruned, &self.defs);
		for slice in &mut stream {
			match slice {
				SourceSlice::Verbatim(substr, span) => {
					if span.start.line > prev.end.line {
						cursor.start.line += 1;
						cursor.start.character = 0;
						cursor.end = cursor.start;
						writeln!(&mut text).unwrap();
					}

					let line_inc = span.end.line - span.start.line;
					let char_inc = match line_inc {
						0 => span.end.character - span.start.character,
						_ => span.end.character,
					};

					cursor.end.line += line_inc;
					if line_inc > 0 {
						cursor.end.character = char_inc;
					} else {
						cursor.end.character += char_inc;
					}

					map.define(cursor, span);
					write!(&mut text, "{substr}").unwrap();

					cursor.start = cursor.end;
					prev = span;
				}
				SourceSlice::Replacement(replacement) => {
					replacements.push(replacement.clone());

					let (_, span) = replacement.original;
					let replacement = replacement.replacement;

					cursor.end.character += replacement.len();

					map.define(cursor, span);
					write!(&mut text, "{replacement}").unwrap();

					cursor.start = cursor.end;
					prev = span;
				}
			}
		}

		(text, map, replacements, stream.into_inner())
	}
}

impl Visitor for Pruner {
	fn visit_definition(&mut self, Text(text, span): &Text) {
		let text = text.trim();
		debug_assert!(text.starts_with("#define"));

		let rem = &text[7..];

		let Some(def_start) = rem.find(|c: char| !c.is_whitespace()) else {
			self.errors.push(SpannedError {
				message: "Expected `#define <ident> [<value>]`".into(),
				source: self.source.clone(),
				span: Some(*span),
			});
			return;
		};

		let rem = &rem[def_start..];

		if let Some(ws_start) = rem.find(|c: char| c.is_whitespace()) {
			let def = &rem[..ws_start];
			let rem = &rem[ws_start..];

			if let Some(value_start) = rem.find(|c: char| !c.is_whitespace()) {
				let rem = &rem[value_start..];

				let value = if let Some(value_end) = rem.find(|c: char| c.is_whitespace()) {
					&rem[value_start..value_end]
				} else {
					rem
				};

				eprintln!("Defining `{def}` = `{value}`");
				self.defs.insert(def.into(), value.into());
			} else {
				eprintln!("Defining `{def}`");
				self.defs.insert(def.into(), String::new());
			}
		} else {
			eprintln!("Defining `{rem}`");
			self.defs.insert(rem.into(), String::new());
		}
	}

	fn visit_branch(&mut self, branch: &Branch) -> FlowControl {
		use DirectiveKind::*;

		let eval = 'eval: {
			match branch.directive.kind() {
				directive @ (IfDef | IfNDef | ElseIfDef | ElseIfNDef) => {
					let symbol = match branch.condition.as_ref() {
						Some(Expr::Ident(IdentExpr::Leaf(token))) => token.lexeme(),
						Some(Expr::Primary(inner)) => match inner.expr.as_ref() {
							Expr::Ident(IdentExpr::Leaf(token)) => token.lexeme(),
							other => {
								self.errors.push(SpannedError {
									message: format!("Expected identifier, found {other:?}"),
									source: self.source.clone(),
									span: Some(branch.directive.span()),
								});

								break 'eval Value::Bool(false);
							}
						},
						Some(other) => {
							self.errors.push(SpannedError {
								message: format!("Expected identifier, found {other:?}"),
								source: self.source.clone(),
								span: Some(branch.directive.span()),
							});

							break 'eval Value::Bool(false);
						}
						None => {
							self.errors.push(SpannedError {
								message: "ifdef must be followed by an identifier".into(),
								source: self.source.clone(),
								span: Some(branch.directive.span()),
							});

							break 'eval Value::Bool(false);
						}
					};
					let is_defined = self.defs.contains_key(symbol.as_str());

					match directive {
						IfDef | ElseIfDef => Value::Bool(is_defined),
						IfNDef | ElseIfNDef => Value::Bool(!is_defined),
						_ => unreachable!(),
					}
				}
				Else => {
					// If we've made it here, it's because the corresponding #if[n?def]
					// evaluation was `false`
					Value::Bool(true)
				}
				If | ElseIf => {
					if let Some(condition) = branch.condition.as_ref() {
						let mut interpreter = Interpreter::with_defs(
							self.source.clone(),
							Arc::new(self.defs.clone()),
						);
						condition.walk(&mut interpreter);

						match interpreter.result {
							Some(Ok(value)) => value,
							Some(Err(err)) => {
								self.errors.push(err);

								Value::Bool(false)
							}
							None => {
								self.errors.push(SpannedError {
									message: "Failed to evaluate expression".into(),
									source: self.source.clone(),
									span: Some(branch.directive.span()),
								});

								Value::Bool(false)
							}
						}
					} else {
						self.errors.push(SpannedError {
							message: "Expected expression".into(),
							source: self.source.clone(),
							span: Some(branch.directive.span()),
						});

						Value::Bool(false)
					}
				}
				Endif => {
					self.errors.push(SpannedError {
						message: "Unexpected `#endif`".into(),
						source: self.source.clone(),
						span: Some(branch.directive.span()),
					});

					return FlowControl::Break;
				}
			}
		};

		let coerced = match eval {
			Value::Bool(value) => value,
			Value::Float(f) if f == 0.0 => false,
			Value::Int(0) | Value::Uint(0) => false,
			_ => true,
		};

		if coerced {
			if let Some(else_branch) = &branch.else_ {
				if !else_branch.body.is_empty() {
					let start = else_branch.body.first().unwrap().span();
					let end = else_branch.body.last().unwrap().span();

					self.inactive_spans.push(start.through(end));
				}
			}

			for section in branch.body.iter() {
				section.walk(self);
			}
		} else {
			if !branch.body.is_empty() {
				let start = branch.body.first().unwrap().span();
				let end = branch.body.last().unwrap().span();

				self.inactive_spans.push(start.through(end));
			}

			if let Some(else_branch) = &branch.else_ {
				else_branch.walk(self);
			}
		}

		FlowControl::Break
	}

	fn visit_text(&mut self, Text(text, span): &Text) {
		self.pruned.push((text.clone(), *span));
	}
}
