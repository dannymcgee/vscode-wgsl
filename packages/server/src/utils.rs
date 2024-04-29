use core::fmt;
use std::sync::Arc;

use bevy_ecs::system::Query;
use gramatika::{Substr, Token as _};
use lsp_types::Url;
use parser::{
	decl::Decl,
	expr::{Expr, IdentExpr, NamespacedIdent},
	Spanned, Token, TokenKind,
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

	if let Some(qualified_path) = imports.get(&needle.lexeme()) {
		return match needle.kind() {
			TokenKind::Module => {
				let module_uri = module_paths.get(qualified_path)?;
				let &entity = documents.get(module_uri)?;
				let (tree, _) = q_docs.get(entity).ok()?;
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
			_ => find_directly_imported(
				needle,
				qualified_path,
				documents,
				module_paths,
				q_docs,
				debug,
			),
		};
	}

	// TODO: Field access on idents declared as imported types, e.g.:
	//       ```
	//       #import bevy_pbr::forward_io::Veretx
	//
	//       fn foo(in: Vertex) {
	//           let bar = in.position;
	//                        ^^^^^^^^
	//       }
	//       ```

	// TODO: Fully-qualified namespaced idents where no part of the namespace is
	//       actually imported, e.g.:
	//       ```
	//       fn foo() {
	//           let bar = bevy_pbr::morph::layer_count();
	//                     ^^^^^^^^^^^^^^^ where this is registered as an import path
	//       }
	//       ```

	let parent_expr = parser::utils::find_parent::<Expr>(tree, needle.span())?;
	let ident = find_ident_expr(&parent_expr, debug)?;
	if debug {
		eprintln!("Found: {ident:#?}");
	}

	let mut namespace_path = vec![];
	let mut ident_expr = ident;
	while let IdentExpr::Namespaced(NamespacedIdent { namespace, ident }) = ident_expr {
		namespace_path.push(namespace.lexeme());
		ident_expr = ident.as_ref();
	}

	let qualified_path = imports.get(namespace_path.last()?)?;
	let module_uri = module_paths.get(qualified_path)?;
	let IdentExpr::Leaf(needle) = ident_expr else {
		unreachable!();
	};

	let &entity = documents.get(module_uri)?;
	let (tree, scopes) = q_docs.get(entity).ok()?;

	match needle.kind() {
		TokenKind::Module => {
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
		_ => {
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
		}
	}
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

pub struct FindDeclResult {
	pub source_module: Option<(Url, Arc<Decl>)>,
	pub decl: Arc<Decl>,
	pub parent: Option<Decl>,
}
