use std::sync::Arc;

use bevy_utils::HashMap;
use gramatika::{ArcStr, Spanned, SpannedError, Token as _};
use parser::{
	expr::{BinaryExpr, BitcastExpr, Expr, FnCallExpr, IdentExpr, UnaryPostExpr, UnaryPreExpr},
	traversal::{FlowControl, Visitor, Walk},
	Token, TokenKind,
};

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Value {
	Float(f32),
	Uint(usize),
	Int(isize),
	Bool(bool),
}

#[rustfmt::skip]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BinOp {
	Math(BinMath),
	Bitwise(BinBitwise),
	Logical(BinLogic),
}

#[rustfmt::skip]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BinMath { Add, Sub, Mul, Div, Mod }

#[rustfmt::skip]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BinBitwise { Or, Xor, And, LShift, RShift, }

#[rustfmt::skip]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BinLogic { Or, And, Eq, NotEq, LessEq, Less, GreaterEq, Greater }

#[rustfmt::skip]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PreOp { Neg, LogicNot, BitNot, Deref, Ref }

#[rustfmt::skip]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PostOp { Inc, Dec }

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

impl From<BinMath> for BinOp {
	fn from(value: BinMath) -> Self {
		BinOp::Math(value)
	}
}

impl From<BinBitwise> for BinOp {
	fn from(value: BinBitwise) -> Self {
		BinOp::Bitwise(value)
	}
}

impl From<BinLogic> for BinOp {
	fn from(value: BinLogic) -> Self {
		BinOp::Logical(value)
	}
}

pub struct Interpreter {
	source: ArcStr,
	defs: Arc<HashMap<String, String>>,
	result: Option<gramatika::Result<Value>>,
}

impl Interpreter {
	pub fn new(source: ArcStr) -> Self {
		Self {
			source,
			defs: Default::default(),
			result: None,
		}
	}

	pub fn with_defs(source: ArcStr, defs: Arc<HashMap<String, String>>) -> Self {
		Self {
			source,
			defs,
			result: None,
		}
	}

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

	fn eval_binary_expr(
		&self,
		lhs: Value,
		op: BinOp,
		rhs: Value,
		op_token: &Token,
	) -> gramatika::Result<Value> {
		use Value::*;

		match (lhs, op, rhs) {
			// lhs ( `&&` | `||` | `==` | `!=` | `<=` | `<` | `>=` | `>` ) rhs
			(lhs, BinOp::Logical(op), rhs) => {
				use BinLogic::*;
				match (lhs, op, rhs) {
					// bool ( `&&` | `||` ) bool
					(Bool(lhs), And, Bool(rhs)) => Ok(Bool(lhs && rhs)),
					(Bool(lhs), Or, Bool(rhs)) => Ok(Bool(lhs || rhs)),
					// any ( `&&` | `||` ) any
					(lhs, And, rhs) | (lhs, Or, rhs) => {
						let lhs = coerce_bool(lhs);
						let rhs = coerce_bool(rhs);
						self.eval_binary_expr(Bool(lhs), op.into(), Bool(rhs), op_token)
					}
					// bool ( `==` | `!=` ) bool
					(Bool(lhs), Eq, Bool(rhs)) => Ok(Bool(lhs == rhs)),
					(Bool(lhs), NotEq, Bool(rhs)) => Ok(Bool(lhs != rhs)),
					// bool ( `<=` | `<` | `>=` | `>` ) rhs
					// lhs ( `<=` | `<` | `>=` | `>` ) bool
					(Bool(_), LessEq | Less | GreaterEq | Greater, _)
					| (_, LessEq | Less | GreaterEq | Greater, Bool(_)) => Err(SpannedError {
						message: format!("Cannot use operator {} to compare a boolean", op_token),
						source: self.source.clone(),
						span: Some(op_token.span()),
					}),
					// Happy-path numerics
					// ==
					(Int(lhs), Eq, Int(rhs)) => Ok(Bool(lhs == rhs)),
					(Uint(lhs), Eq, Uint(rhs)) => Ok(Bool(lhs == rhs)),
					(Float(lhs), Eq, Float(rhs)) => Ok(Bool(lhs == rhs)),
					// !=
					(Int(lhs), NotEq, Int(rhs)) => Ok(Bool(lhs != rhs)),
					(Uint(lhs), NotEq, Uint(rhs)) => Ok(Bool(lhs != rhs)),
					(Float(lhs), NotEq, Float(rhs)) => Ok(Bool(lhs != rhs)),
					// <=
					(Int(lhs), LessEq, Int(rhs)) => Ok(Bool(lhs <= rhs)),
					(Uint(lhs), LessEq, Uint(rhs)) => Ok(Bool(lhs <= rhs)),
					(Float(lhs), LessEq, Float(rhs)) => Ok(Bool(lhs <= rhs)),
					// <
					(Int(lhs), Less, Int(rhs)) => Ok(Bool(lhs < rhs)),
					(Uint(lhs), Less, Uint(rhs)) => Ok(Bool(lhs < rhs)),
					(Float(lhs), Less, Float(rhs)) => Ok(Bool(lhs < rhs)),
					// >=
					(Int(lhs), GreaterEq, Int(rhs)) => Ok(Bool(lhs >= rhs)),
					(Uint(lhs), GreaterEq, Uint(rhs)) => Ok(Bool(lhs >= rhs)),
					(Float(lhs), GreaterEq, Float(rhs)) => Ok(Bool(lhs >= rhs)),
					// >
					(Int(lhs), Greater, Int(rhs)) => Ok(Bool(lhs > rhs)),
					(Uint(lhs), Greater, Uint(rhs)) => Ok(Bool(lhs > rhs)),
					(Float(lhs), Greater, Float(rhs)) => Ok(Bool(lhs > rhs)),
					// Numerics requiring coercion
					// Int == rhs
					(Int(lhs), Eq, Uint(rhs)) => {
						if lhs < 0 {
							Ok(Bool(false))
						} else {
							Ok(Bool((lhs as usize) == rhs))
						}
					}
					(Int(lhs), Eq, Float(rhs)) => {
						if rhs.fract().abs() == 0.0 {
							Ok(Bool(lhs == (rhs.trunc() as isize)))
						} else {
							Ok(Bool(false))
						}
					}
					// Uint == rhs
					(Uint(lhs), Eq, Int(rhs)) => {
						if rhs < 0 {
							Ok(Bool(false))
						} else {
							Ok(Bool(lhs == (rhs as usize)))
						}
					}
					(Uint(lhs), Eq, Float(rhs)) => {
						if rhs < 0.0 {
							Ok(Bool(false))
						} else if rhs.fract() == 0.0 {
							Ok(Bool(lhs == (rhs.trunc() as usize)))
						} else {
							Ok(Bool(false))
						}
					}
					// other == other
					(lhs, Eq, rhs) => self.eval_binary_expr(rhs, Eq.into(), lhs, op_token),
					// any != any
					(lhs, NotEq, rhs) => {
						let Bool(eq) = self.eval_binary_expr(lhs, Eq.into(), rhs, op_token)? else {
							unreachable!();
						};
						Ok(Bool(!eq))
					}
					// Uint cannot be < 0
					(Uint(_), Less, Int(rhs)) if rhs < 0 => Ok(Bool(false)),
					(Int(lhs), Less, Uint(_)) if lhs < 0 => Ok(Bool(true)),
					(Uint(_), Less, Float(rhs)) if rhs < 0.0 => Ok(Bool(false)),
					(Float(lhs), Less, Uint(_)) if lhs < 0.0 => Ok(Bool(true)),
					// Uint < Int
					(Uint(lhs), Less, Int(rhs)) => Ok(Bool(lhs < (rhs as usize))),
					// Int < Uint
					(Int(lhs), Less, Uint(rhs)) => Ok(Bool((lhs as usize) < rhs)),
					// Float < rhs
					(Float(lhs), Less, rhs) => {
						let rhs = Float(coerce_f32(rhs));
						self.eval_binary_expr(Float(lhs), Less.into(), rhs, op_token)
					}
					// lhs < Float
					(lhs, Less, Float(rhs)) => {
						let lhs = Float(coerce_f32(lhs));
						self.eval_binary_expr(lhs, Less.into(), Float(rhs), op_token)
					}
					// lhs > rhs -> rhs < lhs
					(lhs, Greater, rhs) => self.eval_binary_expr(rhs, Less.into(), lhs, op_token),
					// lhs <= rhs -> (lhs == rhs) || (lhs < rhs)
					(lhs, LessEq, rhs) => {
						if let Ok(Bool(true)) = self.eval_binary_expr(lhs, Eq.into(), rhs, op_token)
						{
							Ok(Bool(true))
						} else {
							self.eval_binary_expr(lhs, Less.into(), rhs, op_token)
						}
					}
					// lhs >= rhs -> rhs <= lhs
					(lhs, GreaterEq, rhs) => {
						self.eval_binary_expr(rhs, LessEq.into(), lhs, op_token)
					}
				}
			}
			_ => todo!(),
		}
	}
}

impl<S> From<S> for Interpreter
where S: Into<ArcStr>
{
	fn from(value: S) -> Self {
		Self::new(value.into())
	}
}

impl Visitor for Interpreter {
	fn visit_assignment_expr(&mut self, expr: &BinaryExpr) -> FlowControl {
		if self.result.is_some() {
			return FlowControl::Break;
		}

		self.result = Some(Err(SpannedError {
			message: "Cannot evaluate assignment at compile time".into(),
			source: self.source.clone(),
			span: Some(expr.span()),
		}));

		FlowControl::Break
	}

	fn visit_fn_call_expr(&mut self, expr: &FnCallExpr) -> FlowControl {
		if self.result.is_some() {
			return FlowControl::Break;
		}

		self.result = Some(Err(SpannedError {
			message: "Cannot evaluate function call at compile time".into(),
			source: self.source.clone(),
			span: Some(expr.span()),
		}));

		FlowControl::Break
	}

	fn visit_bitcast_expr(&mut self, expr: &BitcastExpr) -> FlowControl {
		if self.result.is_some() {
			return FlowControl::Break;
		}

		self.result = Some(Err(SpannedError {
			message: "Cannot evaluate bitcasts at compile time".into(),
			source: self.source.clone(),
			span: Some(expr.span()),
		}));

		FlowControl::Break
	}

	fn visit_literal_expr(&mut self, token: &Token) {
		if self.result.is_some() {
			return;
		}

		use TokenKind::*;

		let lexeme = token.lexeme();
		let result = match token.kind() {
			IntLiteral if lexeme.ends_with('u') => {
				match &lexeme[..lexeme.len() - 1].parse::<usize>() {
					Ok(value) => Ok(Value::Uint(*value)),
					Err(err) => Err(SpannedError {
						message: format!("{err}"),
						source: self.source.clone(),
						span: Some(token.span()),
					}),
				}
			}
			IntLiteral if lexeme.ends_with('i') => {
				match &lexeme[..lexeme.len() - 1].parse::<isize>() {
					Ok(value) => Ok(Value::Int(*value)),
					Err(err) => Err(SpannedError {
						message: format!("{err}"),
						source: self.source.clone(),
						span: Some(token.span()),
					}),
				}
			}
			IntLiteral => match lexeme.parse::<usize>() {
				Ok(value) => Ok(Value::Uint(value)),
				Err(err) => Err(SpannedError {
					message: format!("{err}"),
					source: self.source.clone(),
					span: Some(token.span()),
				}),
			},
			FloatLiteral if lexeme.ends_with('f') || lexeme.ends_with('h') => {
				match &lexeme[..lexeme.len() - 1].parse::<f32>() {
					Ok(value) => Ok(Value::Float(*value)),
					Err(err) => Err(SpannedError {
						message: format!("{err}"),
						source: self.source.clone(),
						span: Some(token.span()),
					}),
				}
			}
			FloatLiteral => match lexeme.parse::<f32>() {
				Ok(value) => Ok(Value::Float(value)),
				Err(err) => Err(SpannedError {
					message: format!("{err}"),
					source: self.source.clone(),
					span: Some(token.span()),
				}),
			},
			Keyword if lexeme == "true" => Ok(Value::Bool(true)),
			Keyword if lexeme == "false" => Ok(Value::Bool(false)),
			other => Err(SpannedError {
				message: format!("Unexpected {other:?} token in literal expression"),
				source: self.source.clone(),
				span: Some(token.span()),
			}),
		};

		self.result = Some(result);
	}

	fn visit_ident_expr(&mut self, expr: &IdentExpr) {
		if self.result.is_some() {
			return;
		}

		match expr {
			IdentExpr::Namespaced(_) => {
				self.result = Some(Err(SpannedError {
					message: "Cannot resolve a namespaced identifier during pre-parsing".into(),
					source: self.source.clone(),
					span: Some(expr.span()),
				}));
			}
			IdentExpr::Leaf(ident) => {
				let lexeme = ident.lexeme();

				if self.defs.contains_key(lexeme.as_str()) {
					let value = &self.defs[lexeme.as_str()];

					if value.is_empty() {
						self.result = Some(Err(SpannedError {
							message: "Cannot evaluate an empty definition".into(),
							source: self.source.clone(),
							span: Some(expr.span()),
						}));

						return;
					}

					if value == "true" {
						self.result = Some(Ok(Value::Bool(true)));
						return;
					}
					if value == "false" {
						self.result = Some(Ok(Value::Bool(false)));
						return;
					}

					let matched = None
						.or_else(|| Token::match_float_literal(value))
						.or_else(|| Token::match_int_literal(value));

					if let Some((start, end, kind)) = matched {
						if (end - start) == value.len() {
							let token = match kind {
								TokenKind::FloatLiteral => {
									Token::FloatLiteral(value.into(), ident.span())
								}
								TokenKind::IntLiteral => {
									Token::IntLiteral(value.into(), ident.span())
								}
								_ => unreachable!(),
							};

							self.visit_literal_expr(&token);
							return;
						}
					}

					self.result = Some(Err(SpannedError {
						message: format!("Failed to parse defined value `{lexeme}`"),
						source: self.source.clone(),
						span: Some(ident.span()),
					}));
				} else {
					self.result = Some(Err(SpannedError {
						message: format!("`{ident}` is undefined"),
						source: self.source.clone(),
						span: Some(ident.span()),
					}));
				}
			}
		}
	}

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

		self.result = Some(self.eval_binary_expr(lhs, op, rhs, &expr.op));

		FlowControl::Break
	}
}

fn coerce_bool(value: Value) -> bool {
	match value {
		Value::Bool(value) => value,
		Value::Float(f) if f == 0.0 => false,
		Value::Int(0) | Value::Uint(0) => false,
		_ => true,
	}
}

/// Panics if `value` is a `Value::Bool`
fn coerce_f32(value: Value) -> f32 {
	match value {
		Value::Float(value) => value,
		Value::Int(value) => value as f32,
		Value::Uint(value) => value as f32,
		Value::Bool(_) => panic!("Attempted to coerce a boolean to an f32"),
	}
}

#[cfg(test)]
mod tests {
	use gramatika::arcstr;

	use crate::testing::token;

	use super::{BinLogic, Interpreter, Value};

	macro_rules! eval {
		($expr:literal) => {
			eval!($expr, defs!())
		};
		($expr:literal, $defs:expr) => {{
			use ::gramatika::ParseStreamer;
			use ::parser::traversal::Walk;

			let source = ::gramatika::arcstr::literal!($expr);
			let mut parser = ::parser::ParseStream::from(source.clone());
			let expr = parser.parse::<::parser::expr::Expr>().unwrap();

			let mut interpreter =
				super::Interpreter::with_defs(source, ::std::sync::Arc::new($defs));
			expr.walk(&mut interpreter);

			interpreter.result.unwrap()
		}};
	}

	macro_rules! defs {
		($( $key:literal : $value:literal ),* $(,)?) => {{
			#[allow(unused_mut)]
			let mut defs = ::bevy_utils::HashMap::default();
			$( defs.insert($key.to_string(), $value.to_string()); )*

			defs
		}}
	}

	macro_rules! assert_matches {
		($( $tt:tt )*) => {
			::std::assert!(::std::matches!( $($tt)* ))
		}
	}

	#[test]
	fn eval_logical_binary_expressions() {
		assert_matches!(eval!("4 > 2"), Ok(Value::Bool(true)));
		assert_matches!(eval!("2 == 2"), Ok(Value::Bool(true)));
		assert_matches!(eval!("2 != 2"), Ok(Value::Bool(false)));
		assert_matches!(eval!("2.5 > 2"), Ok(Value::Bool(true)));
		assert_matches!(eval!("-2.5 < -2"), Ok(Value::Bool(true)));
		assert_matches!(eval!("-2.0 <= -2"), Ok(Value::Bool(true)));
	}

	#[test]
	fn eval_logical_binary_expression_with_defs() {
		assert_matches!(
			eval!("AVAILABLE_STORAGE_BUFFER_BINDINGS >= 3", defs! {
				"AVAILABLE_STORAGE_BUFFER_BINDINGS": "8",
			}),
			Ok(Value::Bool(true)),
		);
	}

	mod eval_binary_expr {
		use super::*;

		#[test]
		fn four_greater_two() {
			use BinLogic::*;
			use Value::*;

			let source = arcstr::literal!("4 > 2");
			let op_token = token!(Operator ">" (1:2..1:3));
			let interpreter = Interpreter::from(source);

			assert_matches!(
				interpreter.eval_binary_expr(Uint(4), Greater.into(), Uint(2), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Int(4), Greater.into(), Int(2), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Float(4.), Greater.into(), Float(2.), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Uint(4), Greater.into(), Int(2), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Int(4), Greater.into(), Uint(2), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Float(4.), Greater.into(), Int(2), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Int(4), Greater.into(), Float(2.), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Float(4.), Greater.into(), Uint(2), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Uint(4), Greater.into(), Float(2.), &op_token),
				Ok(Bool(true)),
			);
		}

		#[test]
		fn two_eq_two() {
			use BinLogic::*;
			use Value::*;

			let source = arcstr::literal!("2 == 2");
			let op_token = token!(Operator "==" (1:2..1:4));
			let interpreter = Interpreter::from(source);

			assert_matches!(
				interpreter.eval_binary_expr(Uint(2), Eq.into(), Uint(2), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Int(2), Eq.into(), Int(2), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Float(2.), Eq.into(), Float(2.), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Uint(2), Eq.into(), Int(2), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Int(2), Eq.into(), Uint(2), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Float(2.), Eq.into(), Int(2), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Int(2), Eq.into(), Float(2.), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Float(2.), Eq.into(), Uint(2), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Uint(2), Eq.into(), Float(2.), &op_token),
				Ok(Bool(true)),
			);
		}

		#[test]
		fn two_neq_two() {
			use BinLogic::*;
			use Value::*;

			let source = arcstr::literal!("2 != 2");
			let op_token = token!(Operator "!=" (1:2..1:4));
			let interpreter = Interpreter::from(source);

			assert_matches!(
				interpreter.eval_binary_expr(Uint(2), NotEq.into(), Uint(2), &op_token),
				Ok(Bool(false)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Int(2), NotEq.into(), Int(2), &op_token),
				Ok(Bool(false)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Float(2.), NotEq.into(), Float(2.), &op_token),
				Ok(Bool(false)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Uint(2), NotEq.into(), Int(2), &op_token),
				Ok(Bool(false)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Int(2), NotEq.into(), Uint(2), &op_token),
				Ok(Bool(false)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Float(2.), NotEq.into(), Int(2), &op_token),
				Ok(Bool(false)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Int(2), NotEq.into(), Float(2.), &op_token),
				Ok(Bool(false)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Float(2.), NotEq.into(), Uint(2), &op_token),
				Ok(Bool(false)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Uint(2), NotEq.into(), Float(2.), &op_token),
				Ok(Bool(false)),
			);
		}

		#[test]
		fn float_cmp_int() {
			use BinLogic::*;
			use Value::*;

			let source = arcstr::literal!("2.5 > 2");
			let op_token = token!(Operator ">" (1:4..1:5));
			let interpreter = Interpreter::from(source);

			assert_matches!(
				interpreter.eval_binary_expr(Float(2.5), Greater.into(), Float(2.), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Float(2.5), Greater.into(), Int(2), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Float(2.5), Greater.into(), Uint(2), &op_token),
				Ok(Bool(true)),
			);

			let source = arcstr::literal!("-2.5 < -2");
			let op_token = token!(Operator "<" (1:6..1:7));
			let interpreter = Interpreter::from(source);

			assert_matches!(
				interpreter.eval_binary_expr(Float(-2.5), Less.into(), Float(-2.), &op_token),
				Ok(Bool(true)),
			);
			assert_matches!(
				interpreter.eval_binary_expr(Float(-2.5), Less.into(), Int(-2), &op_token),
				Ok(Bool(true)),
			);
		}
	}
}
