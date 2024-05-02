use core::fmt;
use std::sync::Arc;

use bevy_ecs::system::Query;
use gramatika::{Substr, Token as _};
use lsp_types::Url;
use parser::{
	decl::Decl,
	expr::{BinaryExpr, Expr, IdentExpr, NamespacedIdent},
	Span, Spanned, Token, TokenKind,
};

use crate::{
	documents::{DocumentsMap, ImportedSymbols, ModulePathsMap, WgslAst, WgslScopes},
	validation::NagaModule,
};

pub fn log_error<E: fmt::Display>(result: Result<(), E>) {
	if let Err(err) = result {
		eprintln!("{err}");
	}
}

#[allow(clippy::too_many_arguments)]
pub fn find_decl(
	needle: &Token,
	uri: &Url,
	documents: &DocumentsMap,
	module_paths: &ModulePathsMap,
	q_docs: &Query<(&WgslAst, &WgslScopes)>,
	q_imports: &Query<&ImportedSymbols>,
	q_modules: &Query<&NagaModule>,
	debug: bool, // TODO
) -> Option<FindDeclResult> {
	let &entity = documents.get(uri)?;
	let (tree, scopes) = q_docs.get(entity).ok()?;

	if needle.kind() != TokenKind::Field {
		if let Some(result) = find_in_document(needle, tree, scopes, debug) {
			return Some(result);
		}
	}

	let imports = q_imports.get(entity).ok();

	let Some(parent_expr) = parser::utils::find_parent::<Expr>(tree, needle.span()) else {
		if debug {
			eprintln!("Failed to find parent expression for needle");
		}
		let qualified_path = imports?.get(&needle.lexeme())?;
		if debug {
			eprintln!("Found import: {qualified_path:?}");
		}
		return find_directly_imported(
			needle,
			qualified_path,
			documents,
			module_paths,
			q_docs,
			debug,
		);
	};

	if debug {
		eprintln!("Parent expression: {parent_expr:#?}");
	}

	if needle.kind() == TokenKind::Field {
		let module = q_modules.get(entity).ok()?;
		return find_for_field_access(needle, &parent_expr, tree, scopes, module, debug);
	}

	let ident = find_ident_expr(needle, &parent_expr, debug)?;

	if let IdentExpr::Leaf(_) = ident {
		let qualified_path = imports?.get(&needle.lexeme())?;
		return find_directly_imported(
			needle,
			qualified_path,
			documents,
			module_paths,
			q_docs,
			debug,
		);
	}

	let (namespace_tokens, leaf) = decompose_ident_expr(ident);
	if debug {
		eprintln!("Decomposed...");
		eprintln!("  namespace: {namespace_tokens:?}");
		eprintln!("  leaf: {leaf:?}");
	}

	if let Some(result) = find_for_imported_namespace(
		needle,
		&namespace_tokens,
		&leaf,
		imports?,
		documents,
		module_paths,
		q_docs,
		debug,
	) {
		return Some(result);
	}

	find_for_fully_qualified_ident(
		needle,
		&namespace_tokens,
		&leaf,
		documents,
		module_paths,
		q_docs,
	)
}

fn find_in_document(
	needle: &Token,
	tree: &WgslAst,
	scopes: &WgslScopes,
	debug: bool,
) -> Option<FindDeclResult> {
	if debug {
		eprintln!("find_in_document {needle:?}");
	}

	scopes.find_decl(needle, false).map(|decl| FindDeclResult {
		source_module: None,
		decl: decl.clone(),
		parent: parser::utils::find_parent::<Decl>(tree, decl.span()),
	})
}

fn find_directly_imported(
	needle: &Token,
	qualified_path: &[Substr],
	documents: &DocumentsMap,
	module_paths: &ModulePathsMap,
	q_docs: &Query<(&WgslAst, &WgslScopes)>,
	debug: bool,
) -> Option<FindDeclResult> {
	if debug {
		eprintln!("find_directly_imported {needle:?}");
	}

	let mut end = qualified_path.len();
	let mut module_uri: Option<&Url> = None;

	while end >= 1 && module_uri.is_none() {
		module_uri = module_paths.get(&qualified_path[0..end]);
		end -= 1;
	}

	let module_uri = module_uri?;
	let &entity = documents.get(module_uri)?;
	let (tree, _) = q_docs.get(entity).ok()?;

	let decl = tree.inner.iter().find(|decl| {
		decl.name().lexeme() == needle.lexeme()
			&& (needle.kind() == decl.name().kind() || !matches!(decl, Decl::ImportPath(_)))
	})?;

	let parent = parser::utils::find_parent::<Decl>(tree, decl.span());
	let source_module = tree.inner.iter().find_map(|decl| match decl {
		Decl::ImportPath(_) => Some(Arc::new(decl.clone())),
		_ => None,
	});

	Some(FindDeclResult {
		decl: Arc::new(decl.clone()),
		parent,
		source_module: source_module.map(|decl| (module_uri.clone(), decl)),
	})
}

// FIXME:
// This doesn't actually work for many cases.
//
// 1) It won't currently find the parent function if it's an entry-point.
// 2) Even if the above issue is worked around, it doesn't seem possible to
//    reliably find the Naga expression we're looking for by iterating and
//    checking ranges like we're trying to do currently.
//
//    Looking over the logs, it seems that recursive expressions are skipped by
//    the Arena iterator (e.g., it will iterate over a top-level binary
//    expression, but not the LHS and RHS expressions within that expression),
//    but that may not even be the true underlying cause.
fn find_for_field_access(
	needle: &Token,
	parent_expr: &Expr,
	tree: &WgslAst,
	scopes: &WgslScopes,
	module: &NagaModule,
	debug: bool,
) -> Option<FindDeclResult> {
	let mut parent_expr = Box::new(parent_expr.clone());
	let Expr::Primary(primary_expr) = parent_expr.as_ref() else {
		if debug {
			eprintln!("Failed to convert parent expression to primary expression");
		}
		return None;
	};

	let mut primary_expr = primary_expr;
	while !primary_expr
		.postfix
		.as_ref()?
		.span()
		.contains(needle.span())
	{
		*parent_expr.as_mut() = parser::utils::find_parent::<Expr>(tree, primary_expr.span())?;
		let Expr::Primary(primary) = parent_expr.as_ref() else {
			return None;
		};
		primary_expr = primary;
	}

	if debug {
		eprintln!("Processing: {primary_expr:#?}");
	}

	let lhs_ident = match primary_expr.expr.as_ref() {
		Expr::Ident(IdentExpr::Leaf(ident)) => ident.clone(),
		_ => {
			if debug {
				eprintln!("NOT FOUND: Failed to convert primary expression LHS to identifier");
			}
			return None;
		}
	};

	let Some(parent_func) = parser::utils::find_parents::<Decl>(tree, primary_expr.span())
		.into_iter()
		.find_map(|decl| match decl {
			Decl::Function(inner) => Some(inner),
			_ => None,
		})
	else {
		if debug {
			eprintln!("NOT FOUND: Failed to find parent function declaration");
		}
		return None;
	};

	let fn_range = std::ops::Range {
		start: parent_func.storage.lexeme().range().start,
		end: parent_func.body.brace_close.lexeme().range().end,
	};
	if debug {
		eprintln!("Found parent function with range: {fn_range:?}");
	}

	let naga_func = module.functions.iter().find(|(handle, func)| {
		let naga_fn_range = module.functions.get_span(*handle).to_range();
		if debug {
			eprintln!("Checking function {:?} {naga_fn_range:?}", func.name);
		}
		let Some(naga_fn_range) = naga_fn_range else {
			return false;
		};
		// TODO: It looks like the Naga function range doesn't include the
		//       body's closing brace for some reason
		naga_fn_range.start == fn_range.start
	});

	let Some((_, naga_func)) = naga_func else {
		if debug {
			eprintln!("NOT FOUND: Failed to find parent naga function");
		}
		return None;
	};
	if debug {
		eprintln!("Found Naga function {:?}", naga_func.name);
	}

	let lhs_ident_range = lhs_ident.lexeme().range();
	if debug {
		eprintln!("LHS identifier: {lhs_ident} ({lhs_ident_range:?})");
	}

	let naga_expr = naga_func.expressions.iter().find(|(handle, expr)| {
		let range = naga_func.expressions.get_span(*handle).to_range();
		if debug {
			eprintln!("Checking Naga expression: {expr:?} {range:?}");
		}
		let Some(range) = range else {
			return false;
		};
		range.start <= lhs_ident_range.start && range.end >= lhs_ident_range.end
	});
	let Some((expr_handle, naga_expr)) = naga_expr else {
		if debug {
			eprintln!("Failed to find Naga expression");
		}
		return None;
	};
	if debug {
		eprintln!("Found Naga expression {expr_handle:?} {naga_expr:?}");
	}

	let type_handle = match naga_expr {
		naga::Expression::GlobalVariable(handle) => module.global_variables[*handle].ty,
		naga::Expression::LocalVariable(handle) => naga_func.local_variables[*handle].ty,
		_ => {
			if debug {
				eprintln!("NOT FOUND: Failed to find variable declaration for `{lhs_ident}`");
			}
			return None;
		}
	};

	let Some(type_name) = &module.types[type_handle].name else {
		if debug {
			eprintln!("NOT FOUND: Failed to find type declaration for variable `{lhs_ident}`");
		}
		return None;
	};

	if debug {
		eprintln!("Type name: `{type_name}`");
	}

	let decl = scopes.find_field_decl(
		needle,
		&Token::Struct(Substr::full(type_name.into()), Span::default()),
	)?;
	let parent = parser::utils::find_parent::<Decl>(tree, decl.span());

	Some(FindDeclResult {
		decl,
		parent,
		source_module: None, // TODO
	})
}

/// Namespaced idents where the namespace itself is imported, e.g.:
///
/// ```wgsl
/// #import bevy_pbr::mesh_functions
///
/// fn foo() {
///     let bar = mesh_functions::get_model_matrix(...)
/// }
/// ```
#[allow(clippy::too_many_arguments)]
fn find_for_imported_namespace(
	needle: &Token,
	namespace_tokens: &[Token],
	leaf: &Token,
	imports: &ImportedSymbols,
	documents: &DocumentsMap,
	module_paths: &ModulePathsMap,
	q_docs: &Query<(&WgslAst, &WgslScopes)>,
	debug: bool,
) -> Option<FindDeclResult> {
	if debug {
		eprintln!("find_symbol_for_imported_namespace {needle:?}");
	}

	let [namespace] = &namespace_tokens else {
		return None;
	};
	let qualified_path = imports.get(&namespace.lexeme())?;
	if debug {
		eprintln!("import: {qualified_path:?}");
	}

	let module_uri = module_paths.get(qualified_path)?;
	if debug {
		eprintln!("Module URI: {module_uri}");
	}

	let &entity = documents.get(module_uri)?;
	let (tree, _) = q_docs.get(entity).ok()?;

	if needle == leaf {
		// The needle is some member of the imported module:
		//
		// ```wgsl
		// #import bevy_pbr::mesh_functions
		//
		// fn foo() {
		//     let bar = mesh_functions::get_model_matrix(...)
		//                               ^^^^^^^^^^^^^^^^
		// }
		// ```
		let decl = tree.inner.iter().find(|decl| {
			decl.name().lexeme() == needle.lexeme()
				&& (needle.kind() == decl.name().kind() || !matches!(decl, Decl::ImportPath(_)))
		})?;

		let parent = parser::utils::find_parent::<Decl>(tree, decl.span());
		let source_module = tree.inner.iter().find_map(|decl| match decl {
			Decl::ImportPath(_) => Some(Arc::new(decl.clone())),
			_ => None,
		});

		Some(FindDeclResult {
			decl: Arc::new(decl.clone()),
			parent,
			source_module: source_module.map(|decl| (module_uri.clone(), decl)),
		})
	} else {
		// The namespace itself is the needle:
		//
		// ```wgsl
		// #import bevy_pbr::mesh_functions
		//
		// fn foo() {
		//     let bar = mesh_functions::get_model_matrix(...)
		//               ^^^^^^^^^^^^^^
		// }
		// ```
		let decl = tree.inner.iter().find_map(|decl| match decl {
			Decl::ImportPath(_) => Some(Arc::new(decl.clone())),
			_ => None,
		})?;

		Some(FindDeclResult {
			decl: decl.clone(),
			parent: None,
			source_module: Some((module_uri.clone(), decl)),
		})
	}
}

/// Fully-qualified namespaced idents where no part of the namespace is
/// actually imported, e.g.:
///
/// ```wgsl
/// fn foo() {
///     let bar = bevy_pbr::morph::layer_count();
///               ^^^^^^^^^^^^^^^ where this is registered as an import path
/// }
/// ```
fn find_for_fully_qualified_ident(
	needle: &Token,
	namespace_tokens: &[Token],
	leaf: &Token,
	documents: &DocumentsMap,
	module_paths: &ModulePathsMap,
	q_docs: &Query<(&WgslAst, &WgslScopes)>,
) -> Option<FindDeclResult> {
	let namespace_path = namespace_tokens
		.iter()
		.map(|token| token.lexeme())
		.collect::<Vec<_>>();

	let module_uri = module_paths.get(&namespace_path[..])?;

	let &entity = documents.get(module_uri)?;
	let (tree, _) = q_docs.get(entity).ok()?;

	let source_module = tree.inner.iter().find_map(|decl| match decl {
		Decl::ImportPath(_) => Some(Arc::new(decl.clone())),
		_ => None,
	});

	if needle == leaf {
		let decl = tree.inner.iter().find(|decl| {
			decl.name().lexeme() == needle.lexeme()
				&& (needle.kind() == decl.name().kind() || !matches!(decl, Decl::ImportPath(_)))
		})?;

		let parent = parser::utils::find_parent::<Decl>(tree, decl.span());

		Some(FindDeclResult {
			decl: Arc::new(decl.clone()),
			parent,
			source_module: source_module.map(|decl| (module_uri.clone(), decl)),
		})
	} else {
		let decl = source_module?;

		Some(FindDeclResult {
			decl: decl.clone(),
			parent: None,
			source_module: Some((module_uri.clone(), decl)),
		})
	}
}

fn find_ident_expr<'a>(needle: &Token, expr: &'a Expr, debug: bool) -> Option<&'a IdentExpr> {
	if debug {
		eprintln!("find_ident_expr {expr:#?}");
	}

	match expr {
		Expr::Primary(inner) => find_ident_expr(needle, inner.expr.as_ref(), debug),
		Expr::Ident(inner) => Some(inner),
		Expr::FnCall(inner) => Some(&inner.ident),
		Expr::Binary(BinaryExpr { lhs, rhs, .. }) => {
			if lhs.span().contains(needle.span()) {
				find_ident_expr(needle, lhs.as_ref(), debug)
			} else {
				find_ident_expr(needle, rhs.as_ref(), debug)
			}
		}
		_ => None,
	}
}

/// Returns the namespace path and the leaf identifier from an `IdentExpr`.
///
/// E.g., given the following `IdentExpr`:
/// ```wgsl
/// bevy_pbr::morph::layer_count
/// ```
/// The return value will be `([bevy_pbr, morph], layer_count)`
fn decompose_ident_expr(expr: &IdentExpr) -> (Vec<Token>, Token) {
	let mut namespace_path = vec![];
	let mut ident_expr = expr;
	while let IdentExpr::Namespaced(NamespacedIdent { namespace, ident }) = ident_expr {
		namespace_path.push(namespace.clone());
		ident_expr = ident.as_ref();
	}

	let IdentExpr::Leaf(leaf) = ident_expr else {
		unreachable!();
	};

	(namespace_path, leaf.clone())
}

pub struct FindDeclResult {
	pub source_module: Option<(Url, Arc<Decl>)>,
	pub decl: Arc<Decl>,
	pub parent: Option<Decl>,
}
