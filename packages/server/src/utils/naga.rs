#![allow(unused)]

use gramatika::{Spanned, Token as _};
use parser::{decl::Decl, scopes::Scope, SyntaxTree, Token};

trait ModuleExt {
	fn find_parent_func(&self, token: &Token) -> Option<&naga::Function>;
}

impl ModuleExt for naga::Module {
	fn find_parent_func(&self, token: &Token) -> Option<&naga::Function> {
		let token_range = token.lexeme().range();
		eprintln!("find_parent_func token_range: {token_range:?}");

		self.functions.iter().find_map(|(handle, func)| {
			let range = self.functions.get_span(handle).to_range()?;
			eprintln!("  checking function {:?} {range:?}", func.name);

			if range.start <= token_range.start && range.end >= token_range.end {
				Some(func)
			} else {
				None
			}
		})
	}
}

fn find_parent_func<'a>(
	token: &Token,
	module: &'a naga::Module,
	tree: &SyntaxTree,
) -> Option<&'a naga::Function> {
	if let Some(func) = module.find_parent_func(token) {
		return Some(func);
	}

	let parent_decl = parser::utils::find_parent::<Decl>(tree, token.span())?;
	let attrs = parent_decl.attributes()?;
	let stage = attrs.attributes.iter().find_map(|attr| {
		if matches!(
			attr.name.lexeme().as_str(),
			"compute" | "fragment" | "vertex"
		) {
			Some(attr.name.lexeme())
		} else {
			None
		}
	})?;

	let stage = match stage.as_str() {
		"compute" => naga::ShaderStage::Compute,
		"fragment" => naga::ShaderStage::Fragment,
		"vertex" => naga::ShaderStage::Vertex,
		_ => unreachable!(),
	};

	module
		.entry_points
		.iter()
		.find(|ep| ep.stage == stage)
		.map(|ep| &ep.function)
}

// FIXME: This doesn't really work for most cases
fn type_of(
	token: &Token,
	module: &naga::Module,
	tree: &SyntaxTree,
	scope: &Scope,
) -> Option<naga::Handle<naga::Type>> {
	eprintln!("type_of {token:?}");
	let parent_func = find_parent_func(token, module, tree)?;

	if let Some(result) = type_of_expr(token.lexeme().range(), module, parent_func) {
		return Some(result);
	}

	let decl = scope.find_decl(token, true, false)?;
	let needle = decl.name();

	type_of_expr(needle.lexeme().range(), module, parent_func)
}

fn type_of_expr(
	target_range: std::ops::Range<usize>,
	module: &naga::Module,
	parent_func: &naga::Function,
) -> Option<naga::Handle<naga::Type>> {
	let expr = parent_func.expressions.iter().find_map(|(handle, expr)| {
		let range = parent_func.expressions.get_span(handle).to_range()?;
		eprintln!("  checking expression: {handle:?} {expr:?} ({range:?})");

		if range.start <= target_range.start && range.end >= target_range.end {
			Some(expr)
		} else {
			None
		}
	})?;

	match expr {
		naga::Expression::GlobalVariable(handle) => module
			.global_variables
			.try_get(*handle)
			.ok()
			.map(|var_| var_.ty),
		naga::Expression::LocalVariable(handle) => parent_func
			.local_variables
			.try_get(*handle)
			.ok()
			.map(|var_| var_.ty),
		_ => None,
	}
}
