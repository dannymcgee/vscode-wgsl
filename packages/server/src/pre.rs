use std::{fmt::Write, sync::Arc};

use bevy_utils::HashMap;
use gramatika::{ArcStr, Spanned, SpannedError, Substr, Token as _};
use lsp_types::Url;
use parser::{
	expr::{BinaryExpr, Expr, IdentExpr, UnaryPostExpr, UnaryPreExpr},
	pre::{self, Branch, DirectiveKind, Section},
	traversal::{FlowControl, Visitor, Walk},
	Span, Text, Token,
};

use crate::documents::{IntakeError, WgslDocumentBundle};

pub fn process(
	uri: Url,
	source: ArcStr,
	defs: &HashMap<String, String>,
) -> gramatika::Result<WgslDocumentBundle> {
	eprintln!("  Preprocessing {uri}");

	let (parsed, source, pre_parse_errors) = pre::parse(source);

	let mut pruned = vec![];
	prune_sections(&parsed.sections, source, defs, &mut pruned)?;

	let mut text = String::new();
	for (idx, (substr, span)) in pruned.iter().enumerate() {
		if idx > 0 {
			let prev = pruned[idx - 1].1;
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
		}
		write!(&mut text, "{}", substr).unwrap();
	}

	eprintln!("  Pruned source for {uri}:");
	for (idx, line) in text.lines().enumerate() {
		eprintln!("  {:>4} | {line}", idx + 1);
	}

	match WgslDocumentBundle::new(&text, uri.clone()) {
		Ok(mut bundle) => {
			bundle.errors.extend(pre_parse_errors);

			Ok(bundle)
		}
		Err(error) => match error {
			IntakeError::NeedsPreprocessing(_, _, errors) => {
				Err(errors.into_iter().next().unwrap())
			}
		},
	}
}

fn prune_sections(
	sections: &[Section],
	source: ArcStr,
	defs: &HashMap<String, String>,
	pruned: &mut Vec<(Substr, Span)>,
) -> gramatika::Result<()> {
	for section in sections.iter() {
		match section {
			Section::Text(Text(text, span)) => {
				pruned.push((text.clone(), *span));
			}
			Section::Branch(ref branch) => {
				prune_branch(branch.as_ref(), source.clone(), defs, pruned)?;
			}
		}
	}

	Ok(())
}

fn prune_branch(
	branch: &Branch,
	source: ArcStr,
	defs: &HashMap<String, String>,
	pruned: &mut Vec<(Substr, Span)>,
) -> gramatika::Result<()> {
	use DirectiveKind::*;

	let eval = match branch.directive.kind() {
		directive @ (IfDef | IfNDef | ElseIfDef | ElseIfNDef) => {
			let symbol = match branch.condition.as_ref() {
				Some(Expr::Ident(IdentExpr::Leaf(token))) => token.lexeme(),
				Some(Expr::Primary(inner)) => match inner.expr.as_ref() {
					Expr::Ident(IdentExpr::Leaf(token)) => token.lexeme(),
					other => {
						return Err(SpannedError {
							message: format!("Expected identifier, found {other:?}"),
							source: source.clone(),
							span: Some(branch.directive.span()),
						});
					}
				},
				Some(other) => {
					return Err(SpannedError {
						message: format!("Expected identifier, found {other:?}"),
						source: source.clone(),
						span: Some(branch.directive.span()),
					});
				}
				None => {
					return Err(SpannedError {
						message: "ifdef must be followed by an identifier".into(),
						source: source.clone(),
						span: Some(branch.directive.span()),
					})
				}
			};
			let is_defined = defs.contains_key(symbol.as_str());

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
			return Err(SpannedError {
				message: "Unexpected `#endif`".into(),
				source: source.clone(),
				span: Some(branch.directive.span()),
			});
		}
	};

	let coerced = match eval {
		Value::Bool(value) => value,
		Value::Float(f) if f == 0.0 => false,
		Value::Int(0) | Value::Uint(0) => false,
		_ => true,
	};

	if coerced {
		prune_sections(&branch.body, source, defs, pruned)
	} else if let Some(else_branch) = &branch.else_ {
		prune_branch(else_branch.as_ref(), source, defs, pruned)
	} else {
		Ok(())
	}
}

#[derive(Clone, Copy, Debug, PartialEq)]
enum Value {
	Float(f32),
	Uint(usize),
	Int(isize),
	Bool(bool),
}

#[rustfmt::skip]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum BinOp {
	Math(BinMath),
	Bitwise(BinBitwise),
	Logical(BinLogic),
}

#[rustfmt::skip]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum BinMath { Add, Sub, Mul, Div, Mod }

#[rustfmt::skip]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum BinBitwise { Or, Xor, And, LShift, RShift, }

#[rustfmt::skip]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum BinLogic { Or, And, Eq, NotEq, LessEq, Less, GreaterEq, Greater }

#[rustfmt::skip]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum PreOp { Neg, LogicNot, BitNot, Deref, Ref }

#[rustfmt::skip]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum PostOp { Inc, Dec }

impl TryFrom<&Token> for BinMath {
	type Error = ();
	fn try_from(value: &Token) -> Result<Self, ()> {
		match &value.lexeme()[..] {
			"+" => Ok(Self::Add),
			"-" => Ok(Self::Sub),
			"*" => Ok(Self::Mul),
			"/" => Ok(Self::Div),
			"%" => Ok(Self::Mod),
			_ => Err(()),
		}
	}
}

impl TryFrom<&Token> for BinBitwise {
	type Error = ();
	fn try_from(value: &Token) -> Result<Self, Self::Error> {
		match &value.lexeme()[..] {
			"|" => Ok(Self::Or),
			"^" => Ok(Self::Xor),
			"&" => Ok(Self::And),
			"<<" => Ok(Self::LShift),
			">>" => Ok(Self::RShift),
			_ => Err(()),
		}
	}
}

impl TryFrom<&Token> for BinLogic {
	type Error = ();
	fn try_from(value: &Token) -> Result<Self, Self::Error> {
		match &value.lexeme()[..] {
			"||" => Ok(Self::Or),
			"&&" => Ok(Self::And),
			"==" => Ok(Self::Eq),
			"!=" => Ok(Self::NotEq),
			"<=" => Ok(Self::LessEq),
			"<" => Ok(Self::Less),
			">=" => Ok(Self::GreaterEq),
			">" => Ok(Self::Greater),
			_ => Err(()),
		}
	}
}

impl TryFrom<&Token> for BinOp {
	type Error = SpannedError;

	fn try_from(value: &Token) -> Result<Self, Self::Error> {
		BinLogic::try_from(value)
			.map(Self::Logical)
			.or_else(|_| BinMath::try_from(value).map(Self::Math))
			.or_else(|_| BinBitwise::try_from(value).map(Self::Bitwise))
			.map_err(|_| SpannedError {
				message: "Invalid binary operator".into(),
				source: value.lexeme().parent().clone(),
				span: Some(value.span()),
			})
	}
}

impl TryFrom<&Token> for PreOp {
	type Error = SpannedError;
	fn try_from(value: &Token) -> Result<Self, Self::Error> {
		match &value.lexeme()[..] {
			"-" => Ok(Self::Neg),
			"!" => Ok(Self::LogicNot),
			"~" => Ok(Self::BitNot),
			"*" => Ok(Self::Deref),
			"&" => Ok(Self::Ref),
			_ => Err(SpannedError {
				message: "Invalid prefix operator".into(),
				source: value.lexeme().parent().clone(),
				span: Some(value.span()),
			}),
		}
	}
}

impl TryFrom<&Token> for PostOp {
	type Error = SpannedError;
	fn try_from(value: &Token) -> Result<Self, Self::Error> {
		match &value.lexeme()[..] {
			"++" => Ok(Self::Inc),
			"--" => Ok(Self::Dec),
			_ => Err(SpannedError {
				message: "Invalid postfix operator".into(),
				source: value.lexeme().parent().clone(),
				span: Some(value.span()),
			}),
		}
	}
}

struct Interpreter {
	source: ArcStr,
	defs: Arc<HashMap<String, String>>,
	result: Option<gramatika::Result<Value>>,
}

impl Interpreter {
	fn eval(&self, expr: &Expr) -> gramatika::Result<Value> {
		let mut fork = self.fork();
		expr.walk(&mut fork);

		fork.result.unwrap()
	}

	fn fork(&self) -> Self {
		Self {
			source: self.source.clone(),
			defs: self.defs.clone(),
			result: None,
		}
	}
}

impl Visitor for Interpreter {
	fn visit_unary_pre_expr(&mut self, expr: &UnaryPreExpr) -> FlowControl {
		if self.result.is_some() {
			return FlowControl::Break;
		}

		let op = match PreOp::try_from(&expr.op) {
			Ok(op) => op,
			Err(err) => {
				self.result = Some(Err(err));
				return FlowControl::Break;
			}
		};

		let expr_result = self.eval(expr.expr.as_ref());

		let result = expr_result.and_then(|value| match value {
			Value::Bool(value) => match op {
				PreOp::LogicNot => Ok(Value::Bool(!value)),
				_ => Err(SpannedError {
					message: format!("Invalid operator {} for type bool", expr.op),
					source: self.source.clone(),
					span: Some(expr.op.span()),
				}),
			},
			Value::Float(value) => match op {
				PreOp::Neg => Ok(Value::Float(-value)),
				PreOp::Ref | PreOp::Deref => Ok(Value::Float(value)),
				PreOp::LogicNot => Ok(Value::Bool(value == 0.0)),
				_ => Err(SpannedError {
					message: format!("Invalid operator {} for floating point value", expr.op),
					source: self.source.clone(),
					span: Some(expr.op.span()),
				}),
			},
			Value::Uint(value) => match op {
				PreOp::Neg if value <= (isize::MAX as usize) => Ok(Value::Int(-(value as isize))),
				PreOp::BitNot => Ok(Value::Uint(!value)),
				PreOp::LogicNot => Ok(Value::Bool(value == 0)),
				PreOp::Ref | PreOp::Deref => Ok(Value::Uint(value)),
				PreOp::Neg => Err(SpannedError {
					message: "Value is too large to negate without overflow".into(),
					source: self.source.clone(),
					span: Some(expr.expr.span()),
				}),
			},
			Value::Int(value) => match op {
				PreOp::Neg => Ok(Value::Int(-value)),
				PreOp::BitNot => Ok(Value::Int(!value)),
				PreOp::LogicNot => Ok(Value::Bool(value == 0)),
				PreOp::Ref | PreOp::Deref => Ok(Value::Int(value)),
			},
		});

		self.result = Some(result);

		FlowControl::Break
	}

	fn visit_unary_post_expr(&mut self, expr: &UnaryPostExpr) -> FlowControl {
		if self.result.is_some() {
			return FlowControl::Break;
		}

		self.result = Some(Err(SpannedError {
			message: "Cannot mutate values at compile time".into(),
			source: self.source.clone(),
			span: Some(expr.op.span()),
		}));

		FlowControl::Break
	}

	fn visit_binary_expr(&mut self, expr: &BinaryExpr) -> FlowControl {
		if self.result.is_some() {
			return FlowControl::Break;
		}

		let lhs = match self.eval(&expr.lhs) {
			Ok(value) => value,
			Err(err) => {
				self.result = Some(Err(err));
				return FlowControl::Break;
			}
		};
		let rhs = match self.eval(&expr.rhs) {
			Ok(value) => value,
			Err(err) => {
				self.result = Some(Err(err));
				return FlowControl::Break;
			}
		};
		let op = match BinOp::try_from(&expr.op) {
			Ok(op) => op,
			Err(err) => {
				self.result = Some(Err(err));
				return FlowControl::Break;
			}
		};

		use Value::*;

		let result = match (lhs, op, rhs) {
			(lhs, BinOp::Logical(op), rhs) => {
				use BinLogic::*;
				match (lhs, op, rhs) {
					// Booleans
					(Bool(lhs), Eq, Bool(rhs)) => Ok(Bool(lhs == rhs)),
					(Bool(lhs), NotEq, Bool(rhs)) => Ok(Bool(lhs != rhs)),
					(Bool(lhs), Or, Bool(rhs)) => Ok(Bool(lhs || rhs)),
					(Bool(lhs), And, Bool(rhs)) => Ok(Bool(lhs && rhs)),
					(Bool(_), _, _) | (_, _, Bool(_)) => Err(SpannedError {
						message: format!("Cannot use operator {} to compare booleans", expr.op),
						source: self.source.clone(),
						span: Some(expr.op.span()),
					}),
					_ => todo!(),
				}
			}
			_ => todo!(),
		};

		FlowControl::Break
	}
}
