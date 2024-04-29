use gramatika::{Span, Spanned};

use crate::{
	decl::Decl,
	expr::Expr,
	stmt::Stmt,
	traversal::{FlowControl, Visitor, Walk},
	SyntaxTree,
};

use super::{GetSyntaxKind, SyntaxKind, SyntaxNode};

pub fn find_parent<Filter>(tree: &SyntaxTree, target: Span) -> Option<Filter>
where Filter: GetSyntaxKind + Clone {
	let mut finder = ParentFinder::<Filter>::new(target);
	tree.walk(&mut finder);

	finder.parents.pop()
}

pub fn find_parents<Filter>(tree: &SyntaxTree, target: Span) -> Vec<Filter>
where Filter: GetSyntaxKind + Clone {
	let mut finder = ParentFinder::<Filter>::new(target);
	tree.walk(&mut finder);

	finder.parents.reverse();
	finder.parents
}

struct ParentFinder<Filter>
where Filter: GetSyntaxKind + Clone
{
	target: Span,
	parents: Vec<Filter>,
}

impl<Filter> ParentFinder<Filter>
where Filter: GetSyntaxKind + Clone
{
	fn new(target: Span) -> Self {
		Self {
			target,
			parents: vec![],
		}
	}
}

impl<Filter> Visitor for ParentFinder<Filter>
where Filter: GetSyntaxKind + Clone
{
	fn visit_decl(&mut self, decl: &Decl) -> FlowControl {
		let span = decl.span();

		if span != self.target && span.contains(self.target) {
			if !Filter::KIND.contains(Decl::KIND) {
				if Filter::KIND.contains(SyntaxKind::STMT)
					|| Filter::KIND.contains(SyntaxKind::EXPR)
				{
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
				if Filter::KIND == Decl::KIND {
					let ptr = decl as *const _;
					let borrow = &(*(ptr as *const Filter));
					borrow.clone()
				} else {
					let node = &SyntaxNode::Decl(decl.clone());
					let ptr = node as *const _;
					let borrow = &*(ptr as *const Filter);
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
			if !Filter::KIND.contains(Stmt::KIND) {
				if Filter::KIND.contains(Expr::KIND) {
					return FlowControl::Continue;
				} else {
					return FlowControl::Break;
				}
			}

			let node = unsafe {
				if Filter::KIND == Stmt::KIND {
					let ptr = stmt as *const _;
					let borrow = &*(ptr as *const Filter);
					borrow.clone()
				} else {
					let node = &SyntaxNode::Stmt(stmt.clone());
					let ptr = node as *const _;
					let borrow = &*(ptr as *const Filter);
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
		if !Filter::KIND.contains(Expr::KIND) {
			return FlowControl::Break;
		}

		let span = expr.span();

		if span != self.target && span.contains(self.target) {
			let node = unsafe {
				if Filter::KIND == Expr::KIND {
					let ptr = expr as *const _;
					let borrow = &*(ptr as *const Filter);
					borrow.clone()
				} else {
					let node = &SyntaxNode::Expr(expr.clone());
					let ptr = node as *const _;
					let borrow = &*(ptr as *const Filter);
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
