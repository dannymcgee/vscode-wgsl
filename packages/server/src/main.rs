use bevy_app::App;
use bevy_core::{TaskPoolPlugin, TypeRegistrationPlugin};
use lsp_server::Connection;

use crate::{
	code_lens::CodeLensPlugin, debug::DebugPlugin, definition::GotoDefinitionPlugin,
	document_symbols::DocumentSymbolsPlugin, documents::DocumentsPlugin, hover::HoverPlugin,
	ipc::IpcPlugin, references::ReferencesPlugin, semantic_tokens::SemanticTokensPlugin,
	validation::DiagnosticsPlugin,
};

mod capabilities;
mod code_lens;
mod debug;
mod definition;
mod document_symbols;
mod documents;
mod hover;
mod ipc;
mod lsp_extensions;
mod references;
mod semantic_tokens;
mod utils;
mod validation;
mod workspace;

fn main() -> anyhow::Result<()> {
	let (cx, io_threads) = Connection::stdio();

	App::new()
		.add_plugins((
			TaskPoolPlugin::default(),
			TypeRegistrationPlugin,
			IpcPlugin::initialize(cx, io_threads)?,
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
		.run();

	Ok(())
}
