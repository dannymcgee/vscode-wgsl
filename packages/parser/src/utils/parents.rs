use std::marker::PhantomData;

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
where T: GetSyntaxKind + Clone + From<SyntaxNode> {
	let mut finder = ParentFinder::<T>::new(target);
	tree.walk(&mut finder);

	finder.parents.pop().map(T::from)
}

pub fn find_parents<T>(tree: &SyntaxTree, target: Span) -> Vec<T>
where T: GetSyntaxKind + Clone + From<SyntaxNode> {
	let mut finder = ParentFinder::<T>::new(target);
	tree.walk(&mut finder);

	finder.parents.reverse();
	finder.parents.into_iter().map(T::from).collect()
}

struct ParentFinder<T>
where T: GetSyntaxKind + Clone
{
	target: Span,
	parents: Vec<SyntaxNode>,
	_marker: PhantomData<T>,
}

impl<T> ParentFinder<T>
where T: GetSyntaxKind + Clone
{
	fn new(target: Span) -> Self {
		Self {
			target,
			parents: vec![],
			_marker: Default::default(),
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

			self.parents.push(SyntaxNode::Decl(decl.clone()));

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

			self.parents.push(SyntaxNode::Stmt(stmt.clone()));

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
			self.parents.push(SyntaxNode::Expr(expr.clone()));

			FlowControl::Continue
		} else {
			FlowControl::Break
		}
	}
}
