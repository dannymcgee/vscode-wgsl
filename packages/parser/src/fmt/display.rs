use std::fmt;

use itertools::Itertools;

use crate::{
	common::{Attribute, AttributeList, TypeDecl},
	decl::{Decl, FieldDecl},
	expr::{Expr, IdentExpr, NamespacedIdent, PrimaryExpr},
};

use super::Tooltip;

impl fmt::Display for TypeDecl {
	fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
		write!(f, "{}", self.name)?;

		if let Some(ref child_ty) = self.child_ty {
			write!(f, "<{}>", child_ty)?;
		}

		Ok(())
	}
}

impl fmt::Display for Attribute {
	fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
		write!(f, "@{}", self.name)?;

		if let Some(ref params) = self.params {
			#[allow(clippy::print_in_format_impl)]
			let Expr::Group(group) = params
			else {
				eprintln!("WARNING: Unable to pretty-print attribute params: {params:?}");
				return Ok(());
			};

			let Some(inner) = (match group.expr.as_ref() {
				Expr::Primary(PrimaryExpr {
					expr,
					postfix: None,
				}) => match expr.as_ref() {
					Expr::Literal(token) => Some(token),
					Expr::Ident(IdentExpr::Leaf(name)) => Some(name),
					_ => None,
				},
				_ => None,
			}) else {
				#[allow(clippy::print_in_format_impl)]
				{
					eprintln!(
						"WARNING: Unable to pretty-print inner expression of attribute params: {:?}",
						group.expr.as_ref()
					);
					return Ok(());
				};
			};

			write!(f, "{}{inner}{}", group.brace_open, group.brace_close)?;
		}

		Ok(())
	}
}

impl fmt::Display for AttributeList {
	fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
		let inner = self.attributes.iter().join(" ");

		write!(f, "{}", inner)
	}
}

// FIXME
impl fmt::Display for Decl {
	fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
		Tooltip::fmt(self, f)
	}
}

impl fmt::Display for FieldDecl {
	fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
		if let Some(ref attributes) = self.attributes {
			write!(f, "{} ", attributes)?;
		}
		write!(f, "{}: {}{}", self.name, self.ty, self.semicolon)
	}
}

impl fmt::Display for IdentExpr {
	fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
		let mut this = self;
		while let IdentExpr::Namespaced(NamespacedIdent { namespace, ident }) = this {
			write!(f, "{namespace}::")?;
			this = ident.as_ref();
		}

		let IdentExpr::Leaf(name) = this else {
			unreachable!();
		};

		write!(f, "{name}")
	}
}
