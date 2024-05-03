use bevy_app::{App, Plugin, Update};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{
	change_detection::DetectChanges,
	component::Component,
	entity::{Entity, EntityHashSet},
	query::Without,
	schedule::{IntoSystemConfigs, SystemSet},
	system::{Commands, Local, Query, Res},
	world::Ref,
};
use bevy_utils::HashMap;
use gramatika::{Substr, Token as _};
use lsp_types::Url;
use parser::{
	common::TypeDecl,
	decl::{Decl, FunctionDecl, ParamDecl},
	expr::{BinaryExpr, Expr, IdentExpr, NamespacedIdent},
	Spanned, Token, TokenKind,
};

use crate::{
	dependencies::{CollectRecursive, Dependencies, DependencyMappingSystem, Dependents},
	documents::{
		DocumentIntakeSystem, DocumentUri, DocumentsMap, ImportedSymbols, ModulePathsMap,
		PendingUris, WgslAst, WgslScopes, WgslSource, WgslTokens,
	},
	references::TokenReferences,
	utils::SrcLocation,
};

// --- Plugin ------------------------------------------------------------------

pub struct DeclarationsPlugin;

impl Plugin for DeclarationsPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(
			Update,
			(
				initialize_token_maps
					.after(DocumentIntakeSystem)
					.in_set(SymbolResolutionSystem),
				update_token_maps.after(DependencyMappingSystem),
			),
		);
	}
}

// --- Components --------------------------------------------------------------

/// A map of every identifier token in a given document to the [`SrcLocation`]
/// where that identifier is first declared.
#[derive(Component, Clone, Debug, Default, Deref, DerefMut)]
pub struct TokenDeclarations(pub HashMap<Token, SrcLocation>);

// --- Systems -----------------------------------------------------------------

#[derive(SystemSet, Clone, Copy, Debug, Default, PartialEq, Eq, Hash)]
pub struct SymbolResolutionSystem;

#[allow(clippy::too_many_arguments)]
fn initialize_token_maps(
	mut cmd: Commands,
	r_pending: Res<PendingUris>,
	r_documents: Res<DocumentsMap>,
	r_module_paths: Res<ModulePathsMap>,
	q_docs: Query<(Entity, &DocumentUri, &WgslTokens), Without<Dependencies>>,
	q_trees: Query<(&WgslAst, &WgslScopes)>,
	q_imports: Query<&ImportedSymbols>,
	mut q_token_refs: Query<&mut TokenReferences>,
) {
	if !r_pending.is_empty() {
		return;
	}

	for (entity, _, _) in q_docs.iter() {
		if let Ok(mut token_refs) = q_token_refs.get_mut(entity) {
			for refs in token_refs.values_mut() {
				refs.clear();
			}
		}
	}

	for (entity, uri, tokens) in q_docs.iter() {
		let token_decls = map_token_references(
			entity,
			uri,
			tokens,
			&r_documents,
			&r_module_paths,
			&q_trees,
			&q_imports,
			&mut q_token_refs,
		);

		cmd.entity(entity).insert(token_decls);
	}
}

#[allow(clippy::too_many_arguments)]
fn update_token_maps(
	mut cmd: Commands,
	r_pending: Res<PendingUris>,
	r_documents: Res<DocumentsMap>,
	r_module_paths: Res<ModulePathsMap>,
	q_src: Query<Ref<WgslSource>>,
	q_deps: Query<(Entity, &Dependencies, &Dependents)>,
	q_docs: Query<(&DocumentUri, &WgslTokens)>,
	q_trees: Query<(&WgslAst, &WgslScopes)>,
	q_imports: Query<&ImportedSymbols>,
	mut q_token_refs: Query<&mut TokenReferences>,
	mut l_changed_entities: Local<EntityHashSet>,
) {
	if !r_pending.is_empty() {
		return;
	}

	l_changed_entities.clear();

	for (entity, dependencies, dependents) in q_deps.iter() {
		let Ok(src) = q_src.get(entity) else {
			continue;
		};

		if !src.is_changed()
			&& !dependencies.have_changes(&q_src)
			&& !dependents.have_changes(&q_src)
		{
			continue;
		}

		l_changed_entities.insert(entity);
		if let Ok(mut token_refs) = q_token_refs.get_mut(entity) {
			token_refs.clear();
		}

		// TODO: For some reason rust-analyzer can't resolve `q_deps.collect_recursive(entity)`
		let recursive_deps = CollectRecursive::collect_recursive(&q_deps, entity);
		l_changed_entities.extend(recursive_deps.iter());
		for &entity in recursive_deps.iter() {
			if let Ok(mut token_refs) = q_token_refs.get_mut(entity) {
				token_refs.clear();
			}
		}
	}

	for &entity in l_changed_entities.iter() {
		let Ok((uri, tokens)) = q_docs.get(entity) else {
			continue;
		};

		let token_decls = map_token_references(
			entity,
			uri,
			tokens,
			&r_documents,
			&r_module_paths,
			&q_trees,
			&q_imports,
			&mut q_token_refs,
		);

		cmd.entity(entity).insert(token_decls);
	}
}

// --- Helpers -----------------------------------------------------------------

#[allow(clippy::too_many_arguments)]
fn map_token_references(
	entity: Entity,
	uri: &Url,
	tokens: &WgslTokens,
	documents: &DocumentsMap,
	module_paths: &ModulePathsMap,
	q_trees: &Query<(&WgslAst, &WgslScopes)>,
	q_imports: &Query<&ImportedSymbols>,
	q_token_refs: &mut Query<&mut TokenReferences>,
) -> TokenDeclarations {
	let idents = tokens.iter().filter(|token| {
		matches!(
			token.kind(),
			TokenKind::Ident
				| TokenKind::Function
				| TokenKind::Module
				| TokenKind::Struct
				| TokenKind::Type
		)
	});

	let mut token_decls = TokenDeclarations::default();

	// TODO:
	// Currently the tokens at the tail-end of import paths are being counted
	// as references here, but we don't really want those imports showing up
	// in the list of references or in the code-lens reference counts.
	//
	// Separately, we don't currently have a way to mark the _imports
	// themselves_ as unused when there are no active references to an
	// imported symbol in a given document, which would be nice to have.
	for token in idents {
		if let Some((decl_name, decl_uri)) = find(
			token,
			uri,
			documents,
			module_paths,
			q_trees,
			q_imports,
			false,
		) {
			let target_entity = if decl_uri == *uri {
				Some(entity)
			} else {
				documents.get(&decl_uri).copied()
			};

			// Update reference count and reference locations for the declaration span
			if let Some(entity) = target_entity {
				if let Ok(mut token_refs) = q_token_refs.get_mut(entity) {
					if let Some(refs) = token_refs.get_mut(&decl_name) {
						refs.push(SrcLocation((*uri).clone(), token.span()));
					} else {
						token_refs.insert(decl_name.clone(), vec![SrcLocation(
							(*uri).clone(),
							token.span(),
						)]);
					}
				} else {
					eprintln!("Failed to find TokenReferences for document: {entity:?} {decl_uri}");
				}
			}

			token_decls.insert(token.clone(), SrcLocation(decl_uri, decl_name.span()));
		}
	}

	token_decls
}

// TODO: This function shouldn't really be public, but it's used in `crate::tests`.
//       And as I'm typing this, I have just realized why Rust test modules are
//       usually children of the modules they're testing.
#[allow(clippy::too_many_arguments)]
pub fn find(
	needle: &Token,
	uri: &Url,
	documents: &DocumentsMap,
	module_paths: &ModulePathsMap,
	q_docs: &Query<(&WgslAst, &WgslScopes)>,
	q_imports: &Query<&ImportedSymbols>,
	debug: bool, // TODO
) -> Option<(Token, Url)> {
	let &entity = documents.get(uri)?;
	let (tree, scopes) = q_docs.get(entity).ok()?;

	if needle.kind() != TokenKind::Field {
		if let Some(decl) = scopes.find_decl(needle, debug) {
			return Some((decl.name().clone(), uri.clone()));
		}
	}

	let imports = q_imports.get(entity).ok();

	let parent_expr = parser::utils::find_parent::<Expr>(tree, needle.span());
	if parent_expr.is_none() && needle.kind() != TokenKind::Struct {
		if debug {
			eprintln!("Failed to find parent expression for needle");
		}

		if let Some(qualified_path) = imports?.get(&needle.lexeme()) {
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
		}
	};

	if needle.kind() == TokenKind::Field {
		// FIXME
		return None;
	}

	let parent_decl = parser::utils::find_parent::<Decl>(tree, needle.span());

	let ident = if let Some(parent_expr) = parent_expr.as_ref() {
		if debug {
			eprintln!("Parent expression: {parent_expr:#?}");
		}
		find_ident_expr_in_parent_expr(needle, parent_expr, debug)?
	} else if let Some(parent_decl) = parent_decl.as_ref() {
		if debug {
			eprintln!("Parent declaration: {parent_decl:#?}");
		}
		find_ident_expr_in_parent_decl(needle, parent_decl, debug)?
	} else {
		return None;
	};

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

fn find_directly_imported(
	needle: &Token,
	qualified_path: &[Substr],
	documents: &DocumentsMap,
	module_paths: &ModulePathsMap,
	q_docs: &Query<(&WgslAst, &WgslScopes)>,
	debug: bool,
) -> Option<(Token, Url)> {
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

	let decl = tree.find_exported_symbol(needle)?;
	Some((decl.name().clone(), module_uri.clone()))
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
// fn find_for_field_access(
// 	needle: &Token,
// 	parent_expr: &Expr,
// 	tree: &WgslAst,
// 	scopes: &WgslScopes,
// 	module: &NagaModule,
// 	debug: bool,
// ) -> Option<(Token, Url)> {
// 	let mut parent_expr = Box::new(parent_expr.clone());
// 	let Expr::Primary(primary_expr) = parent_expr.as_ref() else {
// 		if debug {
// 			eprintln!("Failed to convert parent expression to primary expression");
// 		}
// 		return None;
// 	};

// 	let mut primary_expr = primary_expr;
// 	while !primary_expr
// 		.postfix
// 		.as_ref()?
// 		.span()
// 		.contains(needle.span())
// 	{
// 		*parent_expr.as_mut() = parser::utils::find_parent::<Expr>(tree, primary_expr.span())?;
// 		let Expr::Primary(primary) = parent_expr.as_ref() else {
// 			return None;
// 		};
// 		primary_expr = primary;
// 	}

// 	if debug {
// 		eprintln!("Processing: {primary_expr:#?}");
// 	}

// 	let lhs_ident = match primary_expr.expr.as_ref() {
// 		Expr::Ident(IdentExpr::Leaf(ident)) => ident.clone(),
// 		_ => {
// 			if debug {
// 				eprintln!("NOT FOUND: Failed to convert primary expression LHS to identifier");
// 			}
// 			return None;
// 		}
// 	};

// 	let Some(parent_func) = parser::utils::find_parents::<Decl>(tree, primary_expr.span())
// 		.into_iter()
// 		.find_map(|decl| match decl {
// 			Decl::Function(inner) => Some(inner),
// 			_ => None,
// 		})
// 	else {
// 		if debug {
// 			eprintln!("NOT FOUND: Failed to find parent function declaration");
// 		}
// 		return None;
// 	};

// 	let fn_range = std::ops::Range {
// 		start: parent_func.storage.lexeme().range().start,
// 		end: parent_func.body.brace_close.lexeme().range().end,
// 	};
// 	if debug {
// 		eprintln!("Found parent function with range: {fn_range:?}");
// 	}

// 	let naga_func = module.functions.iter().find(|(handle, func)| {
// 		let naga_fn_range = module.functions.get_span(*handle).to_range();
// 		if debug {
// 			eprintln!("Checking function {:?} {naga_fn_range:?}", func.name);
// 		}
// 		let Some(naga_fn_range) = naga_fn_range else {
// 			return false;
// 		};
// 		// TODO: It looks like the Naga function range doesn't include the
// 		//       body's closing brace for some reason
// 		naga_fn_range.start == fn_range.start
// 	});

// 	let Some((_, naga_func)) = naga_func else {
// 		if debug {
// 			eprintln!("NOT FOUND: Failed to find parent naga function");
// 		}
// 		return None;
// 	};
// 	if debug {
// 		eprintln!("Found Naga function {:?}", naga_func.name);
// 	}

// 	let lhs_ident_range = lhs_ident.lexeme().range();
// 	if debug {
// 		eprintln!("LHS identifier: {lhs_ident} ({lhs_ident_range:?})");
// 	}

// 	let naga_expr = naga_func.expressions.iter().find(|(handle, expr)| {
// 		let range = naga_func.expressions.get_span(*handle).to_range();
// 		if debug {
// 			eprintln!("Checking Naga expression: {expr:?} {range:?}");
// 		}
// 		let Some(range) = range else {
// 			return false;
// 		};
// 		range.start <= lhs_ident_range.start && range.end >= lhs_ident_range.end
// 	});
// 	let Some((expr_handle, naga_expr)) = naga_expr else {
// 		if debug {
// 			eprintln!("Failed to find Naga expression");
// 		}
// 		return None;
// 	};
// 	if debug {
// 		eprintln!("Found Naga expression {expr_handle:?} {naga_expr:?}");
// 	}

// 	let type_handle = match naga_expr {
// 		naga::Expression::GlobalVariable(handle) => module.global_variables[*handle].ty,
// 		naga::Expression::LocalVariable(handle) => naga_func.local_variables[*handle].ty,
// 		_ => {
// 			if debug {
// 				eprintln!("NOT FOUND: Failed to find variable declaration for `{lhs_ident}`");
// 			}
// 			return None;
// 		}
// 	};

// 	let Some(type_name) = &module.types[type_handle].name else {
// 		if debug {
// 			eprintln!("NOT FOUND: Failed to find type declaration for variable `{lhs_ident}`");
// 		}
// 		return None;
// 	};

// 	if debug {
// 		eprintln!("Type name: `{type_name}`");
// 	}

// 	let decl = scopes.find_field_decl(
// 		needle,
// 		&Token::Struct(Substr::full(type_name.into()), Span::default()),
// 	)?;
// 	let parent = parser::utils::find_parent::<Decl>(tree, decl.span());

// 	Some(FindDeclResult {
// 		decl,
// 		parent,
// 		source_module: None, // TODO
// 	})
// }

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
) -> Option<(Token, Url)> {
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
		let decl = tree.find_exported_symbol(needle)?;
		Some((decl.name().clone(), module_uri.clone()))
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
		let decl = tree.import_path_decl()?;
		let Decl::ImportPath(decl) = decl else {
			unreachable!();
		};
		Some((decl.qualified_name(), module_uri.clone()))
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
) -> Option<(Token, Url)> {
	let namespace_path = namespace_tokens
		.iter()
		.map(|token| token.lexeme())
		.collect::<Vec<_>>();

	let module_uri = module_paths.get(&namespace_path[..])?;

	let &entity = documents.get(module_uri)?;
	let (tree, _) = q_docs.get(entity).ok()?;

	if needle == leaf {
		let decl = tree.find_exported_symbol(needle)?;
		Some((decl.name().clone(), module_uri.clone()))
	} else {
		let decl = tree.import_path_decl()?;
		let Decl::ImportPath(decl) = decl else {
			unreachable!();
		};
		Some((decl.qualified_name(), module_uri.clone()))
	}
}

fn find_ident_expr_in_parent_expr<'a>(
	needle: &Token,
	expr: &'a Expr,
	debug: bool,
) -> Option<&'a IdentExpr> {
	if debug {
		eprintln!("find_ident_expr {expr:#?}");
	}

	match expr {
		Expr::Primary(inner) => find_ident_expr_in_parent_expr(needle, inner.expr.as_ref(), debug),
		Expr::Ident(inner) => Some(inner),
		Expr::FnCall(inner) => Some(&inner.ident),
		Expr::Binary(BinaryExpr { lhs, rhs, .. }) => {
			if lhs.span().contains(needle.span()) {
				find_ident_expr_in_parent_expr(needle, lhs.as_ref(), debug)
			} else {
				find_ident_expr_in_parent_expr(needle, rhs.as_ref(), debug)
			}
		}
		_ => None,
	}
}

fn find_ident_expr_in_parent_decl<'a>(
	needle: &Token,
	decl: &'a Decl,
	debug: bool,
) -> Option<&'a IdentExpr> {
	if debug {
		eprintln!("find_ident_expr_in_parent_decl: {decl:#?}");
	}
	match decl {
		Decl::Param(ParamDecl { ty, .. })
		| Decl::Function(FunctionDecl {
			return_ty: Some(ty),
			..
		}) if ty.span().contains(needle.span()) => find_ident_expr_in_type_decl(needle, ty, debug),
		_ => None,
	}
}

fn find_ident_expr_in_type_decl<'a>(
	needle: &Token,
	ty: &'a TypeDecl,
	debug: bool,
) -> Option<&'a IdentExpr> {
	if debug {
		eprintln!("find_ident_expr_in_type_decl: {ty:#?}");
	}
	if ty.name.span().contains(needle.span()) {
		Some(&ty.name)
	} else if let Some(ty) = &ty.child_ty {
		find_ident_expr_in_type_decl(needle, ty.as_ref(), debug)
	} else {
		None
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
