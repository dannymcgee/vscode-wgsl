use core::fmt;
use std::sync::Arc;

use parser::{
	decl::{Decl, FieldDecl, StructDecl, VarDecl},
	expr::{Expr, IdentExpr, PrimaryExpr},
	scopes::Scope,
	stmt::Stmt,
	traversal::{FlowControl, Visitor, Walk},
	Spanned, Token,
};

use crate::documents::{WgslAst, WgslScopes};

pub fn log_error<E: fmt::Display>(result: Result<(), E>) {
	if let Err(err) = result {
		eprintln!("{err}");
	}
}

pub fn find_decl(needle: Token, tree: &WgslAst, scopes: &WgslScopes) -> Option<FindDeclResult> {
	let mut finder = DeclFinder::new((**scopes).clone(), needle);
	tree.walk(&mut finder);

	finder.result()
}

pub struct FindDeclResult {
	pub source_module: Option<Arc<Decl>>,
	pub decl: Arc<Decl>,
	pub parent: Option<Arc<Decl>>,
}

struct DeclFinder {
	scope: Arc<Scope>,
	needle: Token,
	result: Option<FindDeclResult>,
}

impl DeclFinder {
	pub fn new(scope: Arc<Scope>, needle: Token) -> Self {
		Self {
			scope,
			needle,
			result: None,
		}
	}

	pub fn result(&mut self) -> Option<FindDeclResult> {
		self.result.take()
	}
}

impl Visitor for DeclFinder {
	fn visit_decl(&mut self, decl: &Decl) -> FlowControl {
		if decl.name().span() == self.needle.span() {
			// The needle is the declaration itself
			if let Some(decl) = self.scope.find_decl(&self.needle) {
				self.result = Some(FindDeclResult {
					source_module: None,
					decl,
					parent: None,
				});

				FlowControl::Break
			} else {
				FlowControl::Continue
			}
		} else if decl.span().contains(self.needle.span()) {
			FlowControl::Continue
		} else {
			FlowControl::Break
		}
	}

	fn visit_var_decl(&mut self, decl: &VarDecl) -> FlowControl {
		if decl.name.span() == self.needle.span() {
			if let Some(decl) = self.scope.find_decl(&self.needle) {
				self.result = Some(FindDeclResult {
					source_module: None,
					decl,
					parent: None,
				});
			}

			FlowControl::Break
		} else if decl.span().contains(self.needle.span()) {
			FlowControl::Continue
		} else {
			FlowControl::Break
		}
	}

	fn visit_struct_decl(&mut self, decl: &StructDecl) -> FlowControl {
		for field in decl.body.fields.iter() {
			if field.name().span() == self.needle.span() {
				let parent = self.scope.find_decl(&decl.name);
				self.result = self
					.scope
					.find_field_decl(&self.needle, &decl.name)
					.map(|decl| FindDeclResult {
						source_module: None,
						decl,
						parent,
					});

				return FlowControl::Break;
			} else if field.span().contains(self.needle.span()) {
				return FlowControl::Continue;
			}
		}

		FlowControl::Break
	}

	fn visit_field_decl(&mut self, decl: &FieldDecl) -> FlowControl {
		if decl.name.span() == self.needle.span() {
			self.result = Some(FindDeclResult {
				source_module: None,
				decl: Arc::new(Decl::Field(decl.clone())),
				parent: None,
			});

			FlowControl::Break
		} else if decl.span().contains(self.needle.span()) {
			FlowControl::Continue
		} else {
			FlowControl::Break
		}
	}

	fn visit_stmt(&mut self, stmt: &Stmt) -> FlowControl {
		if stmt.span().contains(self.needle.span()) {
			FlowControl::Continue
		} else {
			FlowControl::Break
		}
	}

	fn visit_expr(&mut self, expr: &Expr) -> FlowControl {
		if expr.span().contains(self.needle.span()) {
			FlowControl::Continue
		} else {
			FlowControl::Break
		}
	}

	// Special handling for dot-accessed fields of a struct instance
	fn visit_primary_expr(&mut self, expr: &PrimaryExpr) -> FlowControl {
		// If this isn't an ident expression, or if it's a namespaced ident, return early
		// for processing by other `visit` methods. Otherwise, capture the ident name.
		let var_name = match expr.expr.as_ref() {
			Expr::Ident(IdentExpr::Leaf(name)) => name.clone(),
			_ => {
				return FlowControl::Continue;
			}
		};

		#[allow(clippy::blocks_in_conditions)]
		let (field_name, struct_name) = match expr
			.postfix
			.as_ref()
			// If the postfix contains the needle, then the needle is our field name
			.and_then(|postfix| {
				if postfix.span().contains(self.needle.span())
					&& postfix.expr.span().start == self.needle.span().start
				{
					Some(self.needle.clone())
				} else {
					None
				}
			})
			// Find the struct name by looking up the declaration of the variable being dot-
			// accessed and reading its type
			.and_then(|field_name| {
				let struct_name =
					self.scope
						.find_decl(&var_name)
						.and_then(|decl| match decl.as_ref() {
							Decl::Var(inner) | Decl::Const(inner) => {
								inner.ty.as_ref().map(|ty| ty.name.clone())
							}
							Decl::Param(inner) => Some(inner.ty.name.clone()),
							_ => None,
						})?;

				Some((field_name, struct_name))
			}) {
			// This is basically an `unwrap_or` with an early-return for the `None` case
			Some((field_name, struct_name)) => (field_name, struct_name),
			None => return FlowControl::Continue,
		};

		match &struct_name {
			IdentExpr::Namespaced(_namespaced) => {
				// TODO
				// // Look up the module declaration for inclusion in the result
				// let module = self
				// 	.scope
				// 	.find_decl(&namespace)
				// 	.and_then(|decl| match decl.as_ref() {
				// 		Decl::Module(_) => Some(decl),
				// 		_ => None,
				// 	});

				// // Look up the struct declaration
				// let name = struct_name.name;
				// if let Some(document) = self.deps.get(&namespace.lexeme()) {
				// 	if let Some(struct_decl) = document
				// 		.ast
				// 		.inner
				// 		.iter()
				// 		.find(|decl| decl.name().lexeme() == name.lexeme())
				// 	{
				// 		// Look up the matching field name
				// 		self.result = match struct_decl {
				// 			Decl::Struct(inner) => inner
				// 				.body
				// 				.fields
				// 				.iter()
				// 				.find(|decl| decl.name().lexeme() == field_name.lexeme()),
				// 			_ => None,
				// 		}
				// 		// Map to the final result
				// 		.map(|field_decl| FindDeclResult {
				// 			source_module: module,
				// 			decl: Arc::new(field_decl.clone()),
				// 			parent: Some(Arc::new(struct_decl.clone())),
				// 		});
				// 	}
				// }
			}
			IdentExpr::Leaf(struct_name) => {
				// The struct is local to this module, so we can look it up directly
				let parent = self.scope.find_decl(struct_name);

				self.result = self
					.scope
					.find_field_decl(&field_name, struct_name)
					.map(|decl| FindDeclResult {
						source_module: None,
						decl,
						parent,
					});
			}
		}

		FlowControl::Break
	}

	fn visit_ident_expr(&mut self, expr: &IdentExpr) {
		// Early return if we've already found the needle or if the needle isn't in this node
		if self.result.is_some() || !expr.span().contains(self.needle.span()) {
			return;
		}

		match expr {
			// Handle namespaced idents
			IdentExpr::Namespaced(_namespaced) => {
				// TODO
				// // The namespace is the needle
				// if namespace.span() == self.needle.span() {
				// 	self.result = self.scope.find_decl(namespace).map(|decl| FindDeclResult {
				// 		source_module: None,
				// 		decl: Arc::clone(&decl),
				// 		parent: None,
				// 	});
				// }
				// // The name is the needle, so we need to look up the source module
				// else if expr.name.span() == self.needle.span() {
				// 	self.result = self.deps.get(&namespace.lexeme()).and_then(|document| {
				// 		// Look up the matching declaration in the source module's AST

				// 		// NOTE: This will find the matching declaration even if it isn't `export`
				// 		// -- this is probably desirable behavior for this module, but it does
				// 		// represent an error in the user's code which should be flagged by
				// 		// diagnostics
				// 		document.ast.inner.iter().find_map(|decl| {
				// 			if decl.name().lexeme() == self.needle.lexeme() {
				// 				let module =
				// 					self.scope.find_decl(namespace).and_then(|decl| {
				// 						match decl.as_ref() {
				// 							Decl::Module(_) => Some(decl),
				// 							_ => None,
				// 						}
				// 					});
				// 				Some(FindDeclResult {
				// 					source_module: module,
				// 					decl: Arc::new(decl.clone()),
				// 					parent: None,
				// 				})
				// 			} else {
				// 				None
				// 			}
				// 		})
				// 	});
				// }
			}
			IdentExpr::Leaf(name) if name.span() == self.needle.span() => {
				self.result = self.scope.find_decl(name).map(|decl| FindDeclResult {
					source_module: None,
					decl,
					parent: None,
				});
			}
			_ => {}
		}
	}
}
