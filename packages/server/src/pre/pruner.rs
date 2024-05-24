use std::{fmt::Write, sync::Arc};

use bevy_utils::HashMap;
use gramatika::{Span, Spanned, SpannedError, Substr, Token as _};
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
	pub source: Substr,
	pub pruned: Vec<(Substr, Span)>,
	pub inactive_spans: Vec<Span>,
	pub errors: Vec<SpannedError>,
}

impl Pruner {
	pub fn new(source: Substr, defs: HashMap<String, String>) -> Self {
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

	fn eval_branch(&mut self, branch: &Branch) -> Value {
		use DirectiveKind::*;

		match branch.directive.kind() {
			directive @ (IfDef | IfNDef | ElseIfDef | ElseIfNDef) => {
				let is_defined = match branch.condition.as_ref() {
					Some(expr) => self.eval_is_defined(expr),
					None => {
						self.errors.push(SpannedError {
							message: "ifdef must be followed by an identifier".into(),
							source: self.source.clone(),
							span: Some(branch.directive.span()),
						});

						return Value::Bool(false);
					}
				};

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
					self.eval_expr(condition)
				} else {
					self.errors.push(SpannedError {
						message: "if must be followed by an expression".into(),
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

				Value::Bool(false)
			}
		}
	}

	fn eval_is_defined(&mut self, expr: &Expr) -> bool {
		let symbol = match expr {
			Expr::Ident(IdentExpr::Leaf(token)) => token.lexeme(),
			Expr::Primary(inner) => match inner.expr.as_ref() {
				Expr::Ident(IdentExpr::Leaf(token)) => token.lexeme(),
				other => {
					self.errors.push(SpannedError {
						message: "Expected identifier. \
							This expression will always evaluate to `false`."
							.into(),
						source: self.source.clone(),
						span: Some(other.span()),
					});

					return false;
				}
			},
			other => {
				self.errors.push(SpannedError {
					message: "Expected identifier. \
						This expression will always evaluate to `false`."
						.into(),
					source: self.source.clone(),
					span: Some(other.span()),
				});

				return false;
			}
		};

		self.defs.contains_key(symbol.as_str())
	}

	fn eval_expr(&mut self, expr: &Expr) -> Value {
		let mut interpreter =
			Interpreter::with_defs(self.source.clone(), Arc::new(self.defs.clone()));
		expr.walk(&mut interpreter);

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
					span: Some(expr.span()),
				});

				Value::Bool(false)
			}
		}
	}

	fn mark_inactive_recursive(&mut self, branch: &Branch) {
		self.mark_body_inactive(branch);

		if let Some(else_branch) = &branch.else_ {
			self.mark_inactive_recursive(else_branch);
		}
	}

	fn mark_body_inactive(&mut self, branch: &Branch) {
		if !branch.body.is_empty() {
			let start = branch.body.first().unwrap().span();
			let end = branch.body.last().unwrap().span();

			self.inactive_spans.push(start.through(end));
		}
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

				// eprintln!("Defining `{def}` = `{value}`");
				self.defs.insert(def.into(), value.into());
			} else {
				// eprintln!("Defining `{def}`");
				self.defs.insert(def.into(), String::new());
			}
		} else {
			// eprintln!("Defining `{rem}`");
			self.defs.insert(rem.into(), String::new());
		}
	}

	fn visit_branch(&mut self, branch: &Branch) -> FlowControl {
		let eval = self.eval_branch(branch);
		let coerced = match eval {
			Value::Bool(value) => value,
			Value::Float(f) if f == 0.0 => false,
			Value::Int(0) | Value::Uint(0) => false,
			_ => true,
		};

		if coerced {
			if let Some(else_branch) = &branch.else_ {
				self.mark_inactive_recursive(else_branch);
			}

			for section in branch.body.iter() {
				section.walk(self);
			}
		} else {
			self.mark_body_inactive(branch);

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
