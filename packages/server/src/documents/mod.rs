use std::{path::Path, sync::Arc};

use anyhow::{anyhow, bail};
use bevy_app::{App, Plugin, Startup, Update};
use bevy_ecs::{
	event::Events,
	schedule::{
		common_conditions::{resource_exists, resource_exists_and_changed},
		IntoSystemConfigs,
	},
	system::{Commands, IntoSystem, Query, Res, ResMut},
};
use bevy_utils::HashMap;
use gramatika::{ParseStreamer, Substr, Token as _};
use lsp_server::{Message, Notification};
use lsp_types::{
	notification::{Notification as _, ShowMessage},
	MessageType, ShowMessageParams, Url,
};
use parser::{
	decl::{Decl, ImportPathDecl},
	ParseResult, ParseStream, SyntaxTree, TokenKind,
};
use ropey::Rope;

use crate::{
	config::Config,
	ipc::{notify, Ipc},
	lsp_extensions::{UnreadDependency, UnreadDependencyParams},
	pre::{self, PruneResult},
	references::TokenReferences,
	utils::{self, Canonicalize},
	workspace::Workspace,
};

pub use ecs_types::*;

mod ecs_types;

// --- Plugin ------------------------------------------------------------------

pub struct DocumentsPlugin;

impl Plugin for DocumentsPlugin {
	fn build(&self, app: &mut App) {
		app.insert_resource(DocumentsMap::default())
			.insert_resource(ModulePathsMap::default())
			.insert_resource(PendingReads::default())
			.insert_resource(PendingDocs::default())
			.insert_resource(OpenDocuments::default());

		app.add_systems(Startup, request_all_docs_in_workspace.map(utils::log_error));
		app.add_systems(
			Update,
			(
				(
					handle_document_closes,
					read_new_documents,
					update_existing_documents.map(utils::log_error),
					handle_config_changes
						.map(utils::log_error)
						.run_if(resource_exists_and_changed::<Config>),
				),
				process_pending_documents.run_if(resource_exists::<Config>),
			)
				.chain()
				.in_set(DocumentIntakeSystem),
		);
	}
}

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

fn read_new_documents(
	mut e_doc_reads: ResMut<Events<notify::DocumentOpen>>,
	mut r_open_documents: ResMut<OpenDocuments>,
	mut r_pending_reads: ResMut<PendingReads>,
	mut r_pending_docs: ResMut<PendingDocs>,
) {
	for event in e_doc_reads.drain() {
		let source = event.0.text_document.text;
		let uri = event.0.text_document.uri;
		log::info!("  reading document \"{uri}\"");

		r_open_documents.insert(uri.clone());

		let canon_uri = uri.clone().into_canonical();
		if r_pending_reads.contains(&canon_uri) {
			r_pending_reads.remove(&canon_uri);
		}

		r_pending_docs.insert(uri, source.into());
	}
}

fn update_existing_documents(
	mut e_doc_changes: ResMut<Events<notify::DocumentChange>>,
	r_documents: Res<DocumentsMap>,
	mut r_pending_docs: ResMut<PendingDocs>,
	mut q_ropes: Query<&mut WgslRope>,
) -> anyhow::Result<()> {
	for event in e_doc_changes.drain() {
		let uri = event.0.text_document.uri;
		log::info!("  updating document \"{uri}\"");

		let Some(&entity) = r_documents.get(&uri) else {
			bail!("  Failed to find document entity for URI: {uri}");
		};

		let mut rope = q_ropes.get_mut(entity)?;

		for update in event.0.content_changes {
			let range = update.range.unwrap();

			let line_start = rope.line_to_char(range.start.line as _);
			let edit_start = line_start + range.start.character as usize;

			let line_end = rope.line_to_char(range.end.line as _);
			let edit_end = line_end + range.end.character as usize;

			if edit_end - edit_start > 0 {
				rope.remove(edit_start..edit_end);
			}
			rope.insert(edit_start, &update.text);
		}

		r_pending_docs.insert(uri, rope.to_string().into());
	}

	Ok(())
}

fn handle_config_changes(
	r_config: Res<Config>,
	r_ipc: Res<Ipc>,
	mut r_pending_reads: ResMut<PendingReads>,
	mut r_pending_docs: ResMut<PendingDocs>,
	q_docs: Query<(&DocumentUri, &WgslSource)>,
) -> anyhow::Result<()> {
	log::info!("  Handling configuration change");

	for (uri, source) in q_docs.iter() {
		if !r_pending_docs.contains_key(&**uri) {
			r_pending_docs.insert(uri.0.clone(), source.0.clone());
		}
	}

	if !r_config.preprocessor.module_search_paths.is_empty() {
		for path_str in r_config.preprocessor.module_search_paths.iter() {
			let path = Path::new(path_str);
			if !path.is_absolute() {
				r_ipc.send(Message::Notification(Notification {
					method: ShowMessage::METHOD.into(),
					params: serde_json::to_value(ShowMessageParams {
						message: format!(
							"Module search paths must be absolute. Failed to process path: \"{path_str}\"",
						),
						typ: MessageType::ERROR,
					})?,
				}))?;

				continue;
			}

			request_docs_in_folder(&r_ipc, &mut r_pending_reads, path)?;
		}
	}

	Ok(())
}

fn process_pending_documents(
	mut cmd: Commands,
	mut r_pending_docs: ResMut<PendingDocs>,
	mut r_documents: ResMut<DocumentsMap>,
	mut r_module_paths: ResMut<ModulePathsMap>,
	r_config: Res<Config>,
) {
	for (uri, source) in r_pending_docs.drain() {
		log::info!("  Processing document \"{uri}\"");

		let entity = if let Some(&entity) = r_documents.get(&uri) {
			log::trace!("    Found entity in DocumentsMap");
			entity
		} else {
			log::trace!("    Spawning new entity");
			let entity = cmd
				.spawn((
					DocumentUri(uri.clone()),
					WgslRope(Rope::from_str(&source)),
					TokenReferences::default(),
				))
				.id();

			r_documents.insert(uri.clone(), entity);

			entity
		};
		log::trace!("    Document entity: {entity:?}");

		let mut parser = ParseStream::from(source);
		let tree = parser.parse::<SyntaxTree>().unwrap();
		log::trace!("    Parsed syntax tree");

		let import_path_decl = find_import_path_decl(&tree);
		if let Some(import_path_decl) = import_path_decl {
			log::trace!(
				"    Found import path declaration: {}",
				import_path_decl.qualified_name()
			);
			register_module_path(&mut r_module_paths, import_path_decl, &uri);
		}

		let ParseResult {
			source,
			tokens,
			comments,
			errors,
		} = parser.into_inner();
		log::trace!("    Extracted ParseResult with:");
		log::trace!("      {} tokens", tokens.len());
		log::trace!("      {} comments", comments.len());
		log::trace!("      {} errors", errors.len());

		let needs_preprocessing = !errors.is_empty()
			&& tokens
				.iter()
				.any(|token| matches!(token.kind(), TokenKind::Pragma));
		log::trace!("    Document needs preprocessing: {needs_preprocessing}");

		if !needs_preprocessing {
			if let Some(imported_symbols) = collect_imported_symbols(&tree) {
				cmd.entity(entity).insert(ImportedSymbols(imported_symbols));
			}

			cmd.entity(entity).insert((
				WgslSource(source),
				WgslTokens(tokens),
				WgslComments(comments),
				ParseErrors(errors),
				WgslScopes(parser::scopes::build(&tree)),
				WgslAst(tree),
			));
		} else {
			let defs = build_module_defs(import_path_decl, &r_config);

			let PruneResult {
				original,
				pruned,
				source_map,
				inactive_spans,
				prune_errors,
				replacements,
				replacement_errors,
			} = pre::prune(&uri, source, defs);

			let mut parser = ParseStream::from(&pruned);
			let tree = parser.parse::<SyntaxTree>().unwrap();
			let scopes = parser::scopes::build(&tree);

			let ParseResult {
				comments,
				tokens,
				errors: parse_errors,
				source: pruned_source,
			} = parser.into_inner();

			if let Some(imported_symbols) = collect_imported_symbols(&tree) {
				cmd.entity(entity).insert(ImportedSymbols(imported_symbols));
			}

			cmd.entity(entity).insert((
				WgslSource(original),
				WgslPrunedSource(pruned_source),
				WgslSourceMap(source_map),
				WgslTokens(tokens),
				WgslComments(comments),
				ParseErrors(parse_errors),
				PruneErrors(prune_errors),
				SourceReplacements(replacements),
				ReplacementErrors(replacement_errors),
				WgslAst(tree),
				WgslScopes(scopes),
				InactiveRanges(inactive_spans),
			));
		}
	}
}

fn handle_document_closes(
	mut r_open_documents: ResMut<OpenDocuments>,
	mut e_document_close: ResMut<Events<notify::DocumentClose>>,
) {
	for event in e_document_close.drain() {
		let uri = &event.text_document.uri;

		log::info!("  removing from open documents: \"{uri}\"");
		r_open_documents.remove(uri);
	}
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

	log::info!(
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

fn build_module_defs(
	import_path_decl: Option<&ImportPathDecl>,
	config: &Config,
) -> HashMap<String, String> {
	let mut defs = config.preprocessor.global_shader_defs.clone();

	if let Some(import_path_decl) = import_path_decl {
		let module_name = import_path_decl.qualified_name().lexeme();
		let module_defs = config.preprocessor.shader_defs.get(module_name.as_str());

		if let Some(module_defs) = module_defs {
			for (key, value) in module_defs {
				defs.insert(key.clone(), value.clone());
			}
		}
	}

	defs
}
