use std::{path::Path, sync::Arc};

use anyhow::{anyhow, bail};
use bevy_app::{App, Plugin, Startup, Update};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{
	bundle::Bundle,
	component::Component,
	entity::Entity,
	event::EventReader,
	schedule::{IntoSystemConfigs, SystemSet},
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
	ParseResult, ParseStream, SyntaxTree, Token,
};
use ropey::Rope;

use crate::{
	ipc::{notify, Ipc},
	lsp_extensions::{UnreadDependency, UnreadDependencyParams},
	references::TokenReferences,
	utils::{self, Canonicalize},
	workspace::Workspace,
};

// --- Plugin ------------------------------------------------------------------

pub struct DocumentsPlugin;

impl Plugin for DocumentsPlugin {
	fn build(&self, app: &mut App) {
		app.insert_resource(DocumentsMap::default())
			.insert_resource(ModulePathsMap::default())
			.insert_resource(PendingUris::default());

		app.add_systems(Startup, request_all_docs_in_workspace.map(utils::log_error));

		app.add_systems(
			Update,
			(
				parse_documents.map(utils::log_error),
				update_documents.map(utils::log_error),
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

#[derive(Resource, Clone, Debug, Default, Deref, DerefMut)]
pub struct PendingUris(pub HashSet<Url>);

// --- Components --------------------------------------------------------------

#[derive(Component, Clone, Debug, Deref, DerefMut, Hash)]
pub struct DocumentUri(pub Url);

#[derive(Component, Clone, Debug, Deref, DerefMut)]
pub struct WgslSource(pub ArcStr);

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

// --- Bundle ------------------------------------------------------------------

#[derive(Bundle)]
pub struct WgslDocumentBundle {
	pub uri: DocumentUri,
	pub source: WgslSource,
	pub tokens: WgslTokens,
	pub comments: WgslComments,
	pub errors: ParseErrors,
	pub ast: WgslAst,
	pub rope: WgslRope,
	pub scopes: WgslScopes,
	pub token_refs: TokenReferences,
}

impl WgslDocumentBundle {
	pub fn new<S: Into<ArcStr>>(source: S, uri: Url) -> anyhow::Result<Self> {
		let (
			ast,
			ParseResult {
				source,
				tokens,
				comments,
				errors,
			},
		) = parse(source)?;

		let rope = Rope::from_str(&source);
		let scopes = parser::scopes::build(&ast);

		Ok(Self {
			uri: uri.into(),
			source: source.into(),
			tokens: tokens.into(),
			comments: comments.into(),
			errors: errors.into(),
			ast: ast.into(),
			rope: rope.into(),
			scopes: scopes.into(),
			token_refs: TokenReferences::default(),
		})
	}
}

// --- Systems -----------------------------------------------------------------

#[derive(SystemSet, Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct DocumentIntakeSystem;

fn request_all_docs_in_workspace(
	r_workspace: Res<Workspace>,
	mut r_pending: ResMut<PendingUris>,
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

fn parse_documents(
	mut cmd: Commands,
	mut r_documents: ResMut<DocumentsMap>,
	mut r_pending: ResMut<PendingUris>,
	mut r_module_paths: ResMut<ModulePathsMap>,
	mut er_doc_open: EventReader<notify::DocumentOpen>,
) -> anyhow::Result<()> {
	for event in er_doc_open.read() {
		eprintln!("  Parsing document: {}", &event.text_document.uri);

		let source = &event.text_document.text;
		let uri = event.text_document.uri.clone();

		let bundle = WgslDocumentBundle::new(source, uri.clone())?;

		if let Some(import_path_decl) = find_import_path_decl(&bundle.ast) {
			register_module_path(&mut r_module_paths, import_path_decl, &uri);
		}

		let entity = match collect_imported_symbols(&bundle.ast) {
			Some(symbols) => cmd.spawn((bundle, ImportedSymbols(symbols))).id(),
			None => cmd.spawn(bundle).id(),
		};

		r_documents.insert(uri.clone(), entity);

		let uri = uri.into_canonical();
		if r_pending.contains(&uri) {
			r_pending.remove(&uri);
		}
	}

	Ok(())
}

fn update_documents(
	r_documents: Res<DocumentsMap>,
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
) -> anyhow::Result<()> {
	for event in er_doc_change.read() {
		eprintln!("  Updating document: {}", &event.text_document.uri);

		let Some(&entity) = r_documents.get(&event.text_document.uri) else {
			bail!(
				"  Failed to find document entity for URI: {}",
				event.text_document.uri,
			);
		};

		let mut rope = q_ropes.get_mut(entity)?;

		for update in event.content_changes.iter() {
			let range = update.range.unwrap();

			let start_line = rope.line_to_char(range.start.line as usize);
			let edit_start = start_line + range.start.character as usize;

			let end_line = rope.line_to_char(range.end.line as usize);
			let edit_end = end_line + range.end.character as usize;

			if edit_end - edit_start > 0 {
				rope.remove(edit_start..edit_end);
			}
			rope.insert(edit_start, &update.text);
		}

		let (
			mut doc_ast,
			mut doc_source,
			mut doc_tokens,
			mut doc_comments,
			mut doc_errors,
			mut doc_scopes,
		) = q_parse_results.get_mut(entity)?;

		let (
			ast,
			ParseResult {
				source,
				tokens,
				comments,
				errors,
			},
		) = parse(rope.to_string())?;

		let scopes = parser::scopes::build(&ast);

		*doc_ast = ast.into();
		*doc_source = source.into();
		*doc_tokens = tokens.into();
		*doc_comments = comments.into();
		*doc_errors = errors.into();
		*doc_scopes = scopes.into();
	}

	Ok(())
}

// --- Helpers -----------------------------------------------------------------

fn request_docs_in_folder<P: AsRef<Path>>(
	ipc: &Ipc,
	pending: &mut PendingUris,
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

fn find_import_path_decl(ast: &WgslAst) -> Option<&ImportPathDecl> {
	ast.inner.iter().find_map(|decl| match decl {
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

fn parse<S: Into<ArcStr>>(source: S) -> anyhow::Result<(SyntaxTree, ParseResult)> {
	let mut parser = ParseStream::from(source);
	let ast = parser.parse::<SyntaxTree>()?;
	let parse_result = parser.into_inner();

	Ok((ast, parse_result))
}

fn collect_imported_symbols(ast: &WgslAst) -> Option<HashMap<Substr, Arc<[Substr]>>> {
	let result = ast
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
