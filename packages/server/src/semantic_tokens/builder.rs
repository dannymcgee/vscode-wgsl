use std::sync::Arc;

use bevy_utils::HashMap;
use gramatika::Token as _;
use parser::{
	common::TypeDecl,
	decl::{Decl, VarDecl},
	expr::{Accessor, Expr, FnCallExpr, IdentExpr, PostfixExpr},
	scopes::Scope,
	traversal::{FlowControl, Visitor, Walk},
	Token, TokenKind,
};

use super::{TokenMod, TokenType};

pub struct SemanticTokensBuilder {
	scopes: Arc<Scope>,
	result: HashMap<Token, (TokenType, TokenMod)>,
}

impl SemanticTokensBuilder {
	pub fn new(scopes: Arc<Scope>) -> Self {
		Self {
			scopes,
			result: HashMap::default(),
		}
	}

	pub fn build(self) -> HashMap<Token, (TokenType, TokenMod)> {
		self.result
	}
}

impl Visitor for SemanticTokensBuilder {
	fn visit_decl(&mut self, decl: &Decl) -> FlowControl {
		if let Some((ttype, tmod)) = match decl {
			Decl::Var(_) => Some((TokenType::Variable, TokenMod::DECL)),
			Decl::Const(_) => Some((TokenType::Variable, TokenMod::DECL | TokenMod::READONLY)),
			Decl::TypeAlias(_) => Some((TokenType::Type, TokenMod::DECL)),
			Decl::Struct(_) => Some((TokenType::Struct, TokenMod::DECL)),
			Decl::Field(_) => Some((TokenType::Property, TokenMod::DECL)),
			Decl::Function(_) => Some((TokenType::Function, TokenMod::DECL)),
			Decl::Param(_) => Some((TokenType::Parameter, TokenMod::DECL)),
			Decl::Extension(_) => Some((TokenType::Namespace, TokenMod::DECL)),
			Decl::ImportPath(_) => None, // TODO
			Decl::Import(_) => None,
			Decl::Module(_) => Some((TokenType::Namespace, TokenMod::DECL)),
			Decl::Error(_) => None,
		} {
			self.result.insert(decl.name().clone(), (ttype, tmod));
		}

		FlowControl::Continue
	}

	fn visit_type(&mut self, decl: &TypeDecl) -> FlowControl {
		// If this is a generic type (e.g. `vec3<f32>`), we need to register the component
		// type here. We also mark the parent type as a built-in struct (struct because it
		// has fields, and built-in because it's not currently possible for users to define
		// generic types).
		if let Some(ty) = decl.child_ty.as_ref() {
			let IdentExpr::Leaf(name) = &decl.name else {
				unreachable!();
			};

			self.result
				.insert(name.clone(), (TokenType::Struct, TokenMod::BUILTIN));

			// To avoid re-visiting the ident, we recursively visit the child type
			// instead of directly returning FlowControl::Continue here
			self.visit_type(ty.as_ref())
		} else {
			FlowControl::Continue
		}
	}

	fn visit_var_decl(&mut self, decl: &VarDecl) -> FlowControl {
		// This implementation is necessary for variable statements, which wrap a `VarDecl`
		// struct directly, but if it's a top-level declaration then `visit_decl` will have
		// already handled it.
		if self.result.contains_key(&decl.name) {
			return FlowControl::Continue;
		}

		// Without the `Decl` enum wrapper, we need to check the storage keyword to
		// determine the mutability modifier.
		let tmod = match decl.storage.lexeme().as_str() {
			"let" => TokenMod::DECL | TokenMod::READONLY,
			"var" => TokenMod::DECL,
			_ => unreachable!(),
		};
		self.result
			.insert(decl.name.clone(), (TokenType::Variable, tmod));

		FlowControl::Continue
	}

	fn visit_fn_call_expr(&mut self, expr: &FnCallExpr) -> FlowControl {
		self.visit_ident_expr(&expr.ident);

		if let IdentExpr::Leaf(name) = &expr.ident {
			self.result
				.entry(name.clone())
				// If `visit_ident_expr` didn't register a token for this, it means it couldn't
				// find a declaration in scope for the identifier -- that means it's either
				// invalid or a built-in function, so we'll assume the latter.
				.or_insert((TokenType::Function, TokenMod::BUILTIN));
		}

		// We break here to avoid re-visiting the ident, so walk the arguments manually.
		for arg in expr.arguments.arguments.iter() {
			arg.walk(self);
		}

		FlowControl::Break
	}

	fn visit_postfix_expr(&mut self, expr: &PostfixExpr) -> FlowControl {
		// A bracketed postfix ident will be correctly handled by `visit_ident_expr`.
		if matches!(expr.accessor, Accessor::Index(_)) {
			return FlowControl::Continue;
		}

		// If the postfix expression is a function call, it'll be handled by
		// `visit_fn_call_expr`. Otherwise, it's a field. Looking up a field declaration is
		// tricky with the current implementation, so we can skip a few extra steps by
		// registering it here instead.
		if let Expr::Primary(ref inner) = expr.expr.as_ref() {
			if let Expr::Ident(IdentExpr::Leaf(name)) = inner.expr.as_ref() {
				self.result
					.insert(name.clone(), (TokenType::Property, TokenMod::NONE));
			}
		}

		FlowControl::Continue
	}

	fn visit_ident_expr(&mut self, expr: &IdentExpr) {
		// Avoid overwriting our work if one of the previous special-case handlers already
		// handled this expression.
		if let IdentExpr::Leaf(name) = expr {
			if self.result.contains_key(name) {
				return;
			}
		}

		// If it's a namespaced identifier, we need to look up the declaration in the
		// dependency's source document.
		match expr {
			IdentExpr::Namespaced(_namespaced) => {
				// TODO
				// self.result
				// 	.insert(namespace.clone(), (TokenType::Namespace, TokenMod::NONE));

				// let name = &expr.name;
				// if let Some(document) = self.deps.get(&namespace.lexeme()) {
				// 	if let Some(decl) = document
				// 		.ast
				// 		.inner
				// 		.iter()
				// 		.find(|decl| decl.name().lexeme() == name.lexeme())
				// 	{
				// 		let ttype = match decl {
				// 			Decl::Struct(_) => TokenType::Struct,
				// 			Decl::TypeAlias(_) => TokenType::Type,
				// 			Decl::Function(_) => TokenType::Function,
				// 			// Only the above declarations support being exported
				// 			_ => unreachable!(),
				// 		};

				// 		self.result.insert(name.clone(), (ttype, TokenMod::NONE));
				// 	}
				// }
			}
			IdentExpr::Leaf(name) => {
				if name.kind() == TokenKind::Ident {
					let sem_tok = self.scopes.find_decl(name, true, false).and_then(|decl| {
						match decl.as_ref() {
							Decl::Struct(_) => Some((TokenType::Struct, TokenMod::NONE)),
							Decl::TypeAlias(_) => Some((TokenType::Type, TokenMod::NONE)),
							Decl::Function(_) => Some((TokenType::Function, TokenMod::NONE)),
							Decl::Var(_) => Some((TokenType::Variable, TokenMod::NONE)),
							Decl::Const(_) => Some((TokenType::Variable, TokenMod::READONLY)),
							Decl::Param(_) => Some((TokenType::Parameter, TokenMod::NONE)),
							Decl::Extension(_) => Some((TokenType::Namespace, TokenMod::NONE)),
							Decl::ImportPath(_) => None,
							Decl::Import(_) => None, // TODO
							Decl::Module(_) => Some((TokenType::Namespace, TokenMod::NONE)),
							Decl::Error(_) => None,
							// Field declarations are not directly represented in the scope tree
							Decl::Field(_) => unreachable!(),
						}
					});

					if let Some((ttype, tmod)) = sem_tok {
						self.result.insert(name.clone(), (ttype, tmod));
					}
				} else {
					let sem_tok = match name {
						Token::Type(_, _) => Some((TokenType::Type, TokenMod::BUILTIN)),
						Token::Attribute(_, _) => Some((TokenType::Macro, TokenMod::NONE)),
						Token::Function(_, _) => {
							if self.scopes.find_decl(name, true, false).is_some() {
								Some((TokenType::Function, TokenMod::NONE))
							} else {
								Some((TokenType::Function, TokenMod::BUILTIN))
							}
						}
						Token::Field(_, _) => Some((TokenType::Property, TokenMod::NONE)),
						_ => None,
					};

					if let Some((ttype, tmod)) = sem_tok {
						self.result.insert(name.clone(), (ttype, tmod));
					}
				}
			}
		}
	}
}
