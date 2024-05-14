use std::fmt::Write;

use bevy_utils::HashMap;
use gramatika::{span, ArcStr, Span, Spanned, SpannedError, Substr, Token as _};
use parser::{
	expr::{Expr, IdentExpr},
	pre::{
		traversal::{Visitor, Walk},
		Branch, DirectiveKind,
	},
	traversal::FlowControl,
	Text,
};

use crate::pre::interpreter::Value;

pub struct Pruner {
	defs: HashMap<String, String>,
	pub source: ArcStr,
	pub pruned: Vec<(Substr, Span)>,
	pub inactive_branches: Vec<Span>,
	pub errors: Vec<SpannedError>,
}

impl Pruner {
	pub fn new(source: ArcStr, defs: HashMap<String, String>) -> Self {
		Self {
			defs,
			source,
			pruned: vec![],
			inactive_branches: vec![],
			errors: vec![],
		}
	}

	pub fn write_output(&self) -> String {
		let mut text = String::new();
		for (idx, (substr, span)) in self.pruned.iter().enumerate() {
			let prev = if idx > 0 {
				self.pruned[idx - 1].1
			} else {
				span!(1:1..1:1)
			};

			if prev.end.line < span.start.line {
				for _ in prev.end.line..span.start.line {
					text.push('\n');
				}
				for _ in 0..span.start.character {
					text.push(' ');
				}
			} else {
				for _ in prev.end.character..span.start.character {
					text.push(' ');
				}
			}

			write!(&mut text, "{}", substr).unwrap();
		}

		text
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
					eprintln!(
						"  WARN: Skipping evaluation of expression: {:?}",
						branch.condition
					);
					Value::Bool(false)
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

					self.inactive_branches.push(start.through(end));
				}
			}

			for section in branch.body.iter() {
				section.walk(self);
			}
		} else {
			if !branch.body.is_empty() {
				let start = branch.body.first().unwrap().span();
				let end = branch.body.last().unwrap().span();

				self.inactive_branches.push(start.through(end));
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
