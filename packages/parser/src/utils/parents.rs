use gramatika::{Span, Spanned};

use crate::{
	decl::Decl,
	expr::Expr,
	stmt::Stmt,
	traversal::{FlowControl, Visitor, Walk},
	SyntaxTree,
};

use super::{GetSyntaxKind, SyntaxKind, SyntaxNode};

pub fn find_parent<T>(tree: &SyntaxTree, target: Span) -> Option<T>
where T: GetSyntaxKind + Clone {
	let mut finder = ParentFinder::<T>::new(target);
	tree.walk(&mut finder);

	finder.parents.pop()
}

pub fn find_parents<T>(tree: &SyntaxTree, target: Span) -> Vec<T>
where T: GetSyntaxKind + Clone {
	let mut finder = ParentFinder::<T>::new(target);
	tree.walk(&mut finder);

	finder.parents.reverse();
	finder.parents
}

struct ParentFinder<T>
where T: GetSyntaxKind + Clone
{
	target: Span,
	parents: Vec<T>,
}

impl<T> ParentFinder<T>
where T: GetSyntaxKind + Clone
{
	fn new(target: Span) -> Self {
		Self {
			target,
			parents: vec![],
		}
	}
}

impl<T> Visitor for ParentFinder<T>
where T: GetSyntaxKind + Clone
{
	fn visit_decl(&mut self, decl: &Decl) -> FlowControl {
		let span = decl.span();

		if span != self.target && span.contains(self.target) {
			if !T::KIND.contains(Decl::KIND) {
				if T::KIND.contains(SyntaxKind::STMT) || T::KIND.contains(SyntaxKind::EXPR) {
					return FlowControl::Continue;
				} else {
					return FlowControl::Break;
				}
			}

			// TODO: This is basically just a type assertion, so it should be safe,
			//       but it is 1) ugly and 2) more expensive than it needs to be
			//       for the `SyntaxNode` case because of the `borrow.clone()`. Not
			//       sure if there's a better way to do this, but worth
			//       investigating.
			let node = unsafe {
				if T::KIND == Decl::KIND {
					let ptr = decl as *const _;
					let borrow = &(*(ptr as *const T));
					borrow.clone()
				} else {
					let node = &SyntaxNode::Decl(decl.clone());
					let ptr = node as *const _;
					let borrow = &*(ptr as *const T);
					borrow.clone()
				}
			};
			self.parents.push(node);

			FlowControl::Continue
		} else {
			FlowControl::Break
		}
	}

	fn visit_stmt(&mut self, stmt: &Stmt) -> FlowControl {
		let span = stmt.span();

		if span != self.target && span.contains(self.target) {
			if !T::KIND.contains(Stmt::KIND) {
				if T::KIND.contains(Expr::KIND) {
					return FlowControl::Continue;
				} else {
					return FlowControl::Break;
				}
			}

			let node = unsafe {
				if T::KIND == Stmt::KIND {
					let ptr = stmt as *const _;
					let borrow = &*(ptr as *const T);
					borrow.clone()
				} else {
					let node = &SyntaxNode::Stmt(stmt.clone());
					let ptr = node as *const _;
					let borrow = &*(ptr as *const T);
					borrow.clone()
				}
			};
			self.parents.push(node);

			FlowControl::Continue
		} else {
			FlowControl::Break
		}
	}

	fn visit_expr(&mut self, expr: &Expr) -> FlowControl {
		if !T::KIND.contains(Expr::KIND) {
			return FlowControl::Break;
		}

		let span = expr.span();

		if span != self.target && span.contains(self.target) {
			let node = unsafe {
				if T::KIND == Expr::KIND {
					let ptr = expr as *const _;
					let borrow = &*(ptr as *const T);
					borrow.clone()
				} else {
					let node = &SyntaxNode::Expr(expr.clone());
					let ptr = node as *const _;
					let borrow = &*(ptr as *const T);
					borrow.clone()
				}
			};
			self.parents.push(node);

			FlowControl::Continue
		} else {
			FlowControl::Break
		}
	}
}
