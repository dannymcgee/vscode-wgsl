use core::fmt;
use std::sync::Arc;

use bevy_ecs::system::Query;
use gramatika::{Substr, Token as _};
use lsp_types::Url;
use parser::{
	decl::Decl,
	expr::{Expr, IdentExpr, NamespacedIdent},
	Spanned, Token,
};

use crate::documents::{DocumentsMap, ImportedSymbols, ModulePathsMap, WgslAst, WgslScopes};

pub fn log_error<E: fmt::Display>(result: Result<(), E>) {
	if let Err(err) = result {
		eprintln!("{err}");
	}
}

pub fn find_decl(
	needle: &Token,
	uri: &Url,
	documents: &DocumentsMap,
	module_paths: &ModulePathsMap,
	q_docs: &Query<(&WgslAst, &WgslScopes)>,
	q_imports: &Query<&ImportedSymbols>,
	debug: bool, // TODO
) -> Option<FindDeclResult> {
	let &entity = documents.get(uri)?;
	let (tree, scopes) = q_docs.get(entity).ok()?;

	if let Some(result) = find_in_document(needle, tree, scopes, debug) {
		return Some(result);
	}

	let imports = q_imports.get(entity).ok()?;

	let Some(parent_expr) = parser::utils::find_parent::<Expr>(tree, needle.span()) else {
		let qualified_path = imports.get(&needle.lexeme())?;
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

	if let Expr::Primary(primary_expr) = &parent_expr {
		if primary_expr.postfix.is_some()
			&& primary_expr
				.postfix
				.as_ref()
				.unwrap()
				.span()
				.contains(needle.span())
		{
			return find_field_of_imported_type();
		}
	}

	let ident = find_ident_expr(&parent_expr, debug)?;

	if let IdentExpr::Leaf(_) = ident {
		let qualified_path = imports.get(&needle.lexeme())?;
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
		imports,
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
		debug,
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

	scopes
		.find_decl(needle, true, false)
		.map(|decl| FindDeclResult {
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
	let (tree, scopes) = q_docs.get(entity).ok()?;

	let decl = scopes.find_decl(needle, false, false)?;
	let parent = parser::utils::find_parent::<Decl>(tree, decl.span());
	let source_module = tree.inner.iter().find_map(|decl| match decl {
		Decl::ImportPath(_) => Some(Arc::new(decl.clone())),
		_ => None,
	});

	Some(FindDeclResult {
		decl,
		parent,
		source_module: source_module.map(|decl| (module_uri.clone(), decl)),
	})
}

fn find_field_of_imported_type() -> Option<FindDeclResult> {
	// TODO: Field access on idents declared as imported types, e.g.:
	//       ```
	//       #import bevy_pbr::forward_io::Veretx
	//
	//       fn foo(in: Vertex) {
	//           let bar = in.position;
	//                        ^^^^^^^^
	//       }
	//       ```
	None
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
	let (tree, scopes) = q_docs.get(entity).ok()?;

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
		let decl = scopes.find_decl(needle, false, debug)?;
		let parent = parser::utils::find_parent::<Decl>(tree, decl.span());
		let source_module = tree.inner.iter().find_map(|decl| match decl {
			Decl::ImportPath(_) => Some(Arc::new(decl.clone())),
			_ => None,
		});

		Some(FindDeclResult {
			decl,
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
	debug: bool,
) -> Option<FindDeclResult> {
	let namespace_path = namespace_tokens
		.iter()
		.map(|token| token.lexeme())
		.collect::<Vec<_>>();

	let module_uri = module_paths.get(&namespace_path[..])?;

	let &entity = documents.get(module_uri)?;
	let (tree, scopes) = q_docs.get(entity).ok()?;

	let source_module = tree.inner.iter().find_map(|decl| match decl {
		Decl::ImportPath(_) => Some(Arc::new(decl.clone())),
		_ => None,
	});

	if needle == leaf {
		let decl = scopes.find_decl(needle, false, debug)?;
		let parent = parser::utils::find_parent::<Decl>(tree, decl.span());

		Some(FindDeclResult {
			decl,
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

fn find_ident_expr(expr: &Expr, debug: bool) -> Option<&IdentExpr> {
	if debug {
		eprintln!("find_ident_expr {expr:#?}");
	}

	match expr {
		Expr::Primary(inner) => find_ident_expr(inner.expr.as_ref(), debug),
		Expr::Ident(inner) => Some(inner),
		Expr::FnCall(inner) => Some(&inner.ident),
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
