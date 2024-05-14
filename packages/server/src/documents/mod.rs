use std::{path::Path, sync::Arc};

use anyhow::{anyhow, bail};
use bevy_app::{App, Plugin, Startup, Update};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{
	component::Component,
	entity::Entity,
	event::{EventReader, Events},
	schedule::{common_conditions::resource_exists, IntoSystemConfigs, SystemSet},
	system::{Commands, IntoSystem, Query, Res, ResMut, Resource},
};
use bevy_utils::{smallvec::SmallVec, HashMap, HashSet};
use gramatika::{ArcStr, ParseStreamer, Position, SpannedError, Substr};
use lsp_server::{Message, Notification};
use lsp_types::{notification::Notification as _, Url};
use parser::{comment::Comment, scopes::Scope, ParseResult, ParseStream, Span, SyntaxTree, Token};
use ropey::Rope;

use crate::{
	config::Config,
	ipc::{notify, Ipc},
	lsp_extensions::{UnreadDependency, UnreadDependencyParams},
	pre, utils,
	workspace::Workspace,
};

pub use intake::{IntakeError, WgslDocumentBundle};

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
				intake::read_documents.pipe(intake::process_documents),
				intake::preprocess_pending
					.pipe(intake::process_documents)
					.run_if(resource_exists::<Config>),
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

fn update_documents(
	mut cmd: Commands,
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
			let span = Span {
				start: Position {
					line: range.start.line as _,
					character: range.start.character as _,
				},
				end: Position {
					line: range.end.line as _,
					character: range.end.character as _,
				},
			};
			eprintln!("edit range: ({span:?})");

			let line_start = rope.line_to_char(range.start.line as usize);
			eprintln!("line start: {line_start}");
			let edit_start = line_start + range.start.character as usize;
			eprintln!("edit start: {edit_start}");

			let line_end = rope.line_to_char(range.end.line as usize);
			eprintln!("line end: {line_end}");
			let edit_end = line_end + range.end.character as usize;
			eprintln!("edit end: {edit_end}");

			if edit_end - edit_start > 0 {
				rope.remove(edit_start..edit_end);
			}
			rope.insert(edit_start, &update.text);
		}

		let source = ArcStr::from(rope.to_string());
		let (source, pruned_source, tokens, comments, errors, inactives, scopes, tree) =
			pre::process(uri, source, &r_config.preprocessor.global_shader_defs)?;

		let (
			mut doc_ast,
			mut doc_source,
			mut doc_tokens,
			mut doc_comments,
			mut doc_errors,
			mut doc_scopes,
		) = q_parse_results.get_mut(entity)?;

		*doc_ast = tree.into();
		*doc_source = source.into();
		*doc_tokens = tokens.into();
		*doc_comments = comments.into();
		*doc_errors = errors.into();
		*doc_scopes = scopes.into();

		eprintln!("  Inactive ranges: {inactives:#?}");
		cmd.entity(entity).insert(InactiveRanges(inactives));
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
