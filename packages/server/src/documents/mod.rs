use std::{path::Path, sync::Arc};

use anyhow::{anyhow, bail};
use bevy_app::{App, Plugin, Startup, Update};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{
	component::Component,
	entity::Entity,
	event::EventReader,
	schedule::{common_conditions::resource_exists, IntoSystemConfigs, SystemSet},
	system::{Commands, IntoSystem, Query, Res, ResMut, Resource},
};
use bevy_utils::{HashMap, HashSet};
use gramatika::{ArcStr, ParseStreamer, SpannedError, Substr, Token as _};
use lsp_server::{Message, Notification};
use lsp_types::{notification::Notification as _, Url};
use parser::{
	comment::Comment,
	decl::{Decl, ImportPathDecl},
	scopes::Scope,
	ParseResult, ParseStream, Span, SyntaxTree, Token,
};
use ropey::Rope;

use crate::{
	config::Config,
	ipc::{notify, Ipc},
	lsp_extensions::{UnreadDependency, UnreadDependencyParams},
	pre::{self, PruneResult},
	utils,
	workspace::Workspace,
};

pub use intake::WgslDocumentBundle;

mod intake;

// --- Plugin ------------------------------------------------------------------

pub struct DocumentsPlugin;

impl Plugin for DocumentsPlugin {
	fn build(&self, app: &mut App) {
		app.insert_resource(DocumentsMap::default())
			.insert_resource(ModulePathsMap::default())
			.insert_resource(PendingReads::default())
			.insert_resource(PendingPreprocessing::default());

		app.add_systems(Startup, request_all_docs_in_workspace.map(utils::log_error));
		app.add_systems(
			Update,
			(
				intake::read_documents,
				intake::preprocess_pending.run_if(resource_exists::<Config>),
				update_documents
					.map(utils::log_error)
					.run_if(resource_exists::<Config>),
			)
				.in_set(DocumentIntakeSystem),
		);
	}
}

// --- Resources ---------------------------------------------------------------

#[derive(Resource, Clone, Debug, Default, Deref, DerefMut)]
pub struct DocumentsMap(pub HashMap<Url, Entity>);

#[derive(Resource, Clone, Debug, Default, Deref, DerefMut)]
pub struct ModulePathsMap(pub HashMap<Arc<[Substr]>, Url>);

/// Document URIs that have not yet been read.
#[derive(Resource, Clone, Debug, Default, Deref, DerefMut)]
pub struct PendingReads(pub HashSet<Url>);

/// Documents that require pre-processing before they can be fully parsed.
#[derive(Resource, Clone, Debug, Default, Deref, DerefMut)]
pub struct PendingPreprocessing(pub HashMap<Url, ArcStr>);

// --- Components --------------------------------------------------------------

#[derive(Component, Clone, Debug, Deref, DerefMut, Hash)]
pub struct DocumentUri(pub Url);

#[derive(Component, Clone, Debug, Deref, DerefMut)]
pub struct WgslSource(pub ArcStr);

#[derive(Component, Clone, Debug, Deref, DerefMut)]
pub struct WgslPrunedSource(pub ArcStr);

#[derive(Component, Clone, Debug, Deref, DerefMut)]
pub struct WgslTokens(pub Vec<Token>);

#[derive(Component, Debug, Deref, DerefMut)]
pub struct WgslAst(pub SyntaxTree);

#[derive(Component, Debug, Deref, DerefMut)]
pub struct WgslComments(pub Vec<Comment>);

#[derive(Component, Debug, Deref, DerefMut)]
pub struct ParseErrors(pub Vec<SpannedError>);

#[derive(Component, Clone, Debug, Deref, DerefMut)]
pub struct WgslRope(pub Rope);

#[derive(Component, Clone, Debug, Deref, DerefMut)]
pub struct WgslScopes(pub Arc<Scope>);

#[derive(Component, Clone, Debug, Deref, DerefMut)]
pub struct ImportedSymbols(pub HashMap<Substr, Arc<[Substr]>>);

#[derive(Component, Clone, Debug, Default, Deref, DerefMut)]
pub struct InactiveRanges(pub Vec<Span>);

// --- Systems -----------------------------------------------------------------

#[derive(SystemSet, Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct DocumentIntakeSystem;

fn request_all_docs_in_workspace(
	r_workspace: Res<Workspace>,
	mut r_pending: ResMut<PendingReads>,
	r_ipc: Res<Ipc>,
) -> anyhow::Result<()> {
	match &*r_workspace {
		Workspace::Folders(folders) => {
			for folder in folders.iter() {
				if folder.uri.scheme() == "file" {
					let path = folder.uri.to_file_path().map_err(|_| {
						anyhow!("Failed to create URI from file path '{:?}'", folder.uri)
					})?;

					request_docs_in_folder(&r_ipc, &mut r_pending, path)?;
				}
			}
		}
		Workspace::RootUri(uri) => {
			if uri.scheme() == "file" {
				let path = uri
					.to_file_path()
					.map_err(|_| anyhow!("Failed to create URI from file path '{:?}'", uri))?;

				request_docs_in_folder(&r_ipc, &mut r_pending, path)?;
			}
		}
		Workspace::RootPath(path) => {
			request_docs_in_folder(&r_ipc, &mut r_pending, path)?;
		}
	}

	Ok(())
}

#[allow(clippy::too_many_arguments)]
fn update_documents(
	mut cmd: Commands,
	mut r_module_paths: ResMut<ModulePathsMap>,
	r_documents: Res<DocumentsMap>,
	r_config: Res<Config>,
	mut er_doc_change: EventReader<notify::DocumentChange>,
	mut q_ropes: Query<&mut WgslRope>,
	mut q_parse_results: Query<(
		&mut WgslAst,
		&mut WgslSource,
		&mut WgslTokens,
		&mut WgslComments,
		&mut ParseErrors,
		&mut WgslScopes,
	)>,
	// mut q_prune_results: Query<(&mut WgslPrunedSource, &mut InactiveRanges)>,
) -> anyhow::Result<()> {
	for event in er_doc_change.read() {
		eprintln!("  Updating document: {}", &event.text_document.uri);

		let uri = &event.text_document.uri;
		let Some(&entity) = r_documents.get(uri) else {
			bail!(
				"  Failed to find document entity for URI: {}",
				event.text_document.uri,
			);
		};

		let mut rope = q_ropes.get_mut(entity)?;

		for update in event.content_changes.iter() {
			let range = update.range.unwrap();

			let line_start = rope.line_to_char(range.start.line as usize);
			let edit_start = line_start + range.start.character as usize;

			let line_end = rope.line_to_char(range.end.line as usize);
			let edit_end = line_end + range.end.character as usize;

			if edit_end - edit_start > 0 {
				rope.remove(edit_start..edit_end);
			}
			rope.insert(edit_start, &update.text);
		}

		let source = ArcStr::from(rope.to_string());
		let defs = &r_config.preprocessor.global_shader_defs;

		let PruneResult {
			original,
			pruned,
			inactive_spans,
			mut errors,
		} = pre::prune(uri, source, defs);

		let was_pruned = pruned != original;

		let mut parser = if was_pruned {
			ParseStream::from(&pruned)
		} else {
			ParseStream::from(original.clone())
		};

		let tree = match parser.parse::<SyntaxTree>() {
			Ok(tree) => tree,
			Err(err) => {
				errors.push(err);
				SyntaxTree { inner: vec![] }
			}
		};

		let ParseResult {
			comments,
			tokens,
			source: parser_source,
			errors: parse_errors,
		} = parser.into_inner();

		errors.extend(parse_errors);

		let scopes = parser::scopes::build(&tree);

		if let Some(import_path_decl) = find_import_path_decl(&tree) {
			register_module_path(&mut r_module_paths, import_path_decl, uri);
		}

		if let Some(imported_symbols) = collect_imported_symbols(&tree) {
			cmd.entity(entity).insert(ImportedSymbols(imported_symbols));
		}

		let (
			mut doc_ast,
			mut doc_source,
			mut doc_tokens,
			mut doc_comments,
			mut doc_errors,
			mut doc_scopes,
		) = q_parse_results.get_mut(entity)?;

		*doc_ast = tree.into();
		*doc_tokens = tokens.into();
		*doc_comments = comments.into();
		*doc_errors = errors.into();
		*doc_scopes = scopes.into();
		*doc_source = original.into();

		if was_pruned {
			// if let Ok((mut doc_pruned, mut doc_inactives)) = q_prune_results.get_mut(entity) {
			// 	*doc_pruned = WgslPrunedSource(parser_source);
			// 	*doc_inactives = InactiveRanges(inactive_spans);
			// } else {
			cmd.entity(entity).insert((
				WgslPrunedSource(parser_source),
				InactiveRanges(inactive_spans),
			));
			// }
		}

		// if pruned != original {
		// 	let mut parser = ParseStream::from(&pruned);
		// 	let tree = match parser.parse::<SyntaxTree>() {
		// 		Ok(tree) => tree,
		// 		Err(err) => {
		// 			errors.push(err);
		// 			SyntaxTree { inner: vec![] }
		// 		}
		// 	};

		// 	let ParseResult {
		// 		comments,
		// 		tokens,
		// 		errors: parse_errors,
		// 		source: pruned_source,
		// 	} = parser.into_inner();

		// 	errors.extend(parse_errors);

		// 	if let Ok((mut doc_pruned_source, mut doc_inactives)) = q_prune_results.get_mut(entity)
		// 	{
		// 		*doc_pruned_source = WgslPrunedSource(pruned);
		// 	}
		// }

		// let (source, pruned_source, tokens, comments, errors, inactives, scopes, tree) =
		// 	pre::prune(uri, source, &r_config.preprocessor.global_shader_defs)?;

		// let (
		// 	mut doc_ast,
		// 	mut doc_source,
		// 	mut doc_tokens,
		// 	mut doc_comments,
		// 	mut doc_errors,
		// 	mut doc_scopes,
		// ) = q_parse_results.get_mut(entity)?;

		// *doc_ast = tree.into();
		// *doc_source = source.into();
		// *doc_tokens = tokens.into();
		// *doc_comments = comments.into();
		// *doc_errors = errors.into();
		// *doc_scopes = scopes.into();

		// eprintln!("  Inactive ranges: {inactives:#?}");
		// cmd.entity(entity).insert(InactiveRanges(inactives));
	}

	Ok(())
}

// --- Helpers -----------------------------------------------------------------

fn request_docs_in_folder<P: AsRef<Path>>(
	ipc: &Ipc,
	pending: &mut PendingReads,
	path: P,
) -> anyhow::Result<()> {
	for entry in path.as_ref().read_dir()? {
		let entry = entry?;
		let meta = entry.metadata()?;

		if meta.is_file() {
			let path = entry.path();
			let Some(ext) = path.extension() else {
				continue;
			};
			let Some(ext) = ext.to_str() else {
				continue;
			};

			if ext == "wgsl" {
				let uri = Url::from_file_path(&path)
					.map_err(|_| anyhow!("Failed to create URI from file path '{path:?}'"))?;

				pending.insert(uri.clone());

				ipc.send(Message::Notification(Notification {
					method: UnreadDependency::METHOD.into(),
					params: serde_json::to_value(UnreadDependencyParams { dependency: uri })?,
				}))?;
			}
		} else if meta.is_dir() {
			request_docs_in_folder(ipc, pending, entry.path())?;
		}
	}

	Ok(())
}

fn parse<S: Into<ArcStr>>(source: S) -> (SyntaxTree, ParseResult) {
	let mut parser = ParseStream::from(source);
	let result = parser.parse::<SyntaxTree>();
	let mut parse_result = parser.into_inner();

	let tree = match result {
		Ok(tree) => tree,
		Err(err) => {
			parse_result.errors.insert(0, err);
			SyntaxTree { inner: vec![] }
		}
	};

	(tree, parse_result)
}

pub fn find_import_path_decl(tree: &SyntaxTree) -> Option<&ImportPathDecl> {
	tree.inner.iter().find_map(|decl| match decl {
		Decl::ImportPath(decl) => Some(decl),
		_ => None,
	})
}

fn register_module_path(map: &mut ModulePathsMap, import_path_decl: &ImportPathDecl, uri: &Url) {
	let module_path = import_path_decl
		.qualified_path()
		.iter()
		.map(|token| {
			let (substr, _) = token.as_inner();
			substr
		})
		.collect();

	map.insert(module_path, uri.clone());

	eprintln!(
		"  Module paths updated: `{}` -> {}",
		import_path_decl.qualified_name(),
		uri
	);
}

fn collect_imported_symbols(tree: &SyntaxTree) -> Option<HashMap<Substr, Arc<[Substr]>>> {
	let result = tree
		.inner
		.iter()
		.filter_map(|decl| match decl {
			Decl::Import(decl) => Some(decl),
			_ => None,
		})
		.flat_map(|decl| {
			decl.build_imported_symbols().into_iter().map(|symbol| {
				let key = symbol.local_binding.lexeme();
				let value = symbol
					.qualified_path
					.iter()
					.map(|token| token.lexeme())
					.collect::<Arc<[Substr]>>();

				(key, value)
			})
		})
		.collect::<HashMap<_, _>>();

	if result.is_empty() {
		None
	} else {
		Some(result)
	}
}

impl From<Url> for DocumentUri {
	fn from(value: Url) -> Self {
		Self(value)
	}
}

impl From<ArcStr> for WgslSource {
	fn from(value: ArcStr) -> Self {
		Self(value)
	}
}

impl From<Vec<Token>> for WgslTokens {
	fn from(value: Vec<Token>) -> Self {
		Self(value)
	}
}

impl From<Vec<Comment>> for WgslComments {
	fn from(value: Vec<Comment>) -> Self {
		Self(value)
	}
}

impl From<Vec<SpannedError>> for ParseErrors {
	fn from(value: Vec<SpannedError>) -> Self {
		Self(value)
	}
}

impl From<Vec<Span>> for InactiveRanges {
	fn from(value: Vec<Span>) -> Self {
		Self(value)
	}
}

impl From<SyntaxTree> for WgslAst {
	fn from(value: SyntaxTree) -> Self {
		Self(value)
	}
}

impl From<Rope> for WgslRope {
	fn from(value: Rope) -> Self {
		Self(value)
	}
}

impl From<Arc<Scope>> for WgslScopes {
	fn from(value: Arc<Scope>) -> Self {
		Self(value)
	}
}

impl From<HashMap<Substr, Arc<[Substr]>>> for ImportedSymbols {
	fn from(value: HashMap<Substr, Arc<[Substr]>>) -> Self {
		Self(value)
	}
}
