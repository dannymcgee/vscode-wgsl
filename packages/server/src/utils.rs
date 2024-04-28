use core::fmt;
use std::{fmt::Write, sync::Arc};

use bevy_ecs::system::Query;
use gramatika::{DebugLisp, Token as _};
use lsp_types::Url;
use parser::{decl::Decl, utils::SyntaxNode, Spanned, Token};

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

	if let Some(decl) = scopes.find_decl(needle, true, debug) {
		if debug {
			eprintln!("Found in same module: {decl:#?}");
		}

		let parent =
			parser::utils::find_parent(tree, decl.span()).and_then(|parent| match parent {
				SyntaxNode::Decl(inner) => Some(Arc::new(inner)),
				_ => None,
			});

		return Some(FindDeclResult {
			source_module: None,
			decl,
			parent,
		});
	}

	let Some(imports) = q_imports.get(entity).ok() else {
		if debug {
			eprintln!("NOT FOUND: No imports in source module");
		}
		return None;
	};

	let Some(qualified_path) = imports.get(&needle.lexeme()) else {
		if debug {
			let imports = imports
				.iter()
				.fold(String::new(), |mut accum, (key, value)| {
					writeln!(&mut accum, "  `{key}` -> {value:?}").unwrap();
					accum
				});

			eprintln!(
				"NOT FOUND: No entry for `{}` in imports:\n{imports}",
				needle.lexeme()
			);
		}
		return None;
	};

	let mut end = qualified_path.len();
	let mut module_uri: Option<&Url> = None;

	while end >= 1 && module_uri.is_none() {
		if debug {
			eprintln!("Looking up qualified path: {:?}", &qualified_path[0..end]);
		}
		module_uri = module_paths.get(&qualified_path[0..end]);
		end -= 1;
	}

	let Some(uri) = module_uri else {
		if debug {
			eprintln!("NOT FOUND: Failed to find source module");
		}
		return None;
	};

	// let uri = module_uri?;
	if debug {
		eprintln!("Checking source module: {uri}");
	}

	let Some(&entity) = documents.get(uri) else {
		if debug {
			eprintln!("NOT FOUND: No entity for URI");
		}
		return None;
	};

	let (tree, scopes) = q_docs.get(entity).ok()?;

	let Some(decl) = scopes.find_decl(needle, false, debug) else {
		if debug {
			eprintln!(
				"NOT FOUND: No declaration found in module scope:\n{:#?}",
				scopes.0
			);
		}
		return None;
	};

	let parent = parser::utils::find_parent(tree, decl.span()).and_then(|parent| match parent {
		SyntaxNode::Decl(inner) => Some(Arc::new(inner)),
		_ => None,
	});
	let source_module = tree.inner.iter().find_map(|decl| match decl {
		Decl::ImportPath(_) => Some(Arc::new(decl.clone())),
		_ => None,
	});

	Some(FindDeclResult {
		decl,
		parent,
		source_module,
	})
}

#[derive(DebugLisp)]
pub struct FindDeclResult {
	pub source_module: Option<Arc<Decl>>,
	pub decl: Arc<Decl>,
	pub parent: Option<Arc<Decl>>,
}
