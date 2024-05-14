use std::sync::Arc;

use bevy_utils::HashMap;
use gramatika::{ArcStr, Spanned, SpannedError, Token as _};
use parser::{
	expr::{BinaryExpr, Expr, UnaryPostExpr, UnaryPreExpr},
	traversal::{FlowControl, Visitor, Walk},
	Token,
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

pub struct Interpreter {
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
