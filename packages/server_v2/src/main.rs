use bevy::{
	app::{App, Startup},
	core::{TaskPoolPlugin, TypeRegistrationPlugin},
	ecs::system::{Res, Resource},
	prelude::{Deref, DerefMut},
	utils::default,
};
use crossbeam::channel::Sender;
use lsp_server::Connection;
use lsp_types::{
	CodeLensOptions, DocumentSymbolOptions, HoverProviderCapability, InitializeParams, OneOf,
	SemanticTokensFullOptions, SemanticTokensOptions, SemanticTokensServerCapabilities,
	ServerCapabilities, TextDocumentSyncCapability, TextDocumentSyncKind, WorkDoneProgressOptions,
};
use serde_json as json;

use crate::{
	code_lens::CodeLensPlugin, debug::DebugPlugin, definition::GotoDefinitionPlugin,
	diagnostics::DiagnosticsPlugin, document_symbols::DocumentSymbolsPlugin,
	documents::DocumentsPlugin, events::EventsPlugin, hover::HoverPlugin,
	references::ReferencesPlugin, semantic_tokens::SemanticTokensPlugin, workspace::Workspace,
};

mod code_lens;
mod debug;
mod definition;
mod diagnostics;
mod document_symbols;
mod documents;
mod events;
mod hover;
mod lsp_extensions;
mod references;
mod semantic_tokens;
mod utils;
mod workspace;

fn main() -> anyhow::Result<()> {
	let (cx, io_threads) = Connection::stdio();

	let server_caps = ServerCapabilities {
		text_document_sync: Some(TextDocumentSyncCapability::Kind(
			TextDocumentSyncKind::INCREMENTAL,
		)),
		code_lens_provider: Some(CodeLensOptions {
			resolve_provider: Some(false),
		}),
		definition_provider: Some(OneOf::Left(true)),
		document_symbol_provider: Some(OneOf::Right(DocumentSymbolOptions {
			label: None,
			work_done_progress_options: WorkDoneProgressOptions::default(),
		})),
		hover_provider: Some(HoverProviderCapability::Simple(true)),
		references_provider: Some(OneOf::Left(true)),
		semantic_tokens_provider: Some(SemanticTokensServerCapabilities::SemanticTokensOptions(
			SemanticTokensOptions {
				full: Some(SemanticTokensFullOptions::Bool(true)),
				range: None,
				legend: semantic_tokens::legend(),
				..default()
			},
		)),
		..default()
	};
	eprintln!("{server_caps:#?}");

	let init_params = cx.initialize(json::to_value(server_caps)?)?;
	let mut init_params = json::from_value::<InitializeParams>(init_params)?;
	eprintln!("{init_params:#?}");

	App::new()
		.add_plugins((
			TaskPoolPlugin::default(),
			TypeRegistrationPlugin,
			EventsPlugin,
			DocumentsPlugin,
			DocumentSymbolsPlugin,
			SemanticTokensPlugin,
			DebugPlugin,
			ReferencesPlugin,
			GotoDefinitionPlugin,
			DiagnosticsPlugin,
			HoverPlugin,
			CodeLensPlugin,
		))
		.insert_resource(Workspace::from(&mut init_params))
		.insert_resource(Ipc(cx.sender.clone()))
		.add_systems(Startup, log_workspace)
		.set_runner(start_runner(cx))
		.run();

	io_threads.join()?;

	Ok(())
}

#[derive(Resource, Clone, Deref, DerefMut)]
pub struct Ipc(pub Sender<lsp_server::Message>);

fn start_runner(cx: Connection) -> impl FnOnce(App) + 'static + Send {
	use lsp_server::Message;

	move |mut app: App| {
		app.update();

		for msg in &cx.receiver {
			match msg {
				Message::Request(request) => {
					if let Err(err) = events::dispatch_request(&mut app.world, request) {
						eprintln!("{err}");
					}
				}
				Message::Response(response) => {
					eprintln!("Response: {response:#?}");
				}
				Message::Notification(notification) => {
					if let Err(err) = events::dispatch_notification(&mut app.world, notification) {
						eprintln!("{err}");
					}
				}
			}

			app.update();
		}
	}
}

fn log_workspace(r_workspace: Res<Workspace>) {
	eprintln!("Workspace: {:#?}", *r_workspace);
}
