use bevy_app::App;
use bevy_core::{TaskPoolPlugin, TypeRegistrationPlugin};
use bevy_utils::tracing::Level;
use config::ConfigPlugin;
use declarations::DeclarationsPlugin;
use dependencies::DependenciesPlugin;
use log::LogPlugin;
use lsp_server::Connection;

use crate::{
	code_lens::CodeLensPlugin, debug::DebugPlugin, definition::GotoDefinitionPlugin,
	document_symbols::DocumentSymbolsPlugin, documents::DocumentsPlugin, hover::HoverPlugin,
	ipc::IpcPlugin, references::ReferencesPlugin, semantic_tokens::SemanticTokensPlugin,
	validation::DiagnosticsPlugin,
};

mod capabilities;
mod code_lens;
mod config;
mod debug;
mod declarations;
mod definition;
mod dependencies;
mod document_symbols;
mod documents;
mod hover;
mod ipc;
mod lsp_extensions;
mod pre;
mod references;
mod semantic_tokens;
mod utils;
mod validation;
mod workspace;

#[cfg(test)]
mod testing;

fn main() -> anyhow::Result<()> {
	let (cx, io_threads) = Connection::stdio();

	let mut app = start();
	app.add_plugins(IpcPlugin::initialize(cx, io_threads)?);
	app.run();

	Ok(())
}

fn start() -> App {
	let mut app = App::new();
	app.add_plugins((
		TaskPoolPlugin::default(),
		TypeRegistrationPlugin,
		LogPlugin {
			level: Level::WARN,
			filter: "warn,server=debug,server::ipc=trace,server::pre=warn".into(),
		},
		ConfigPlugin,
		DocumentsPlugin,
		DeclarationsPlugin,
		DependenciesPlugin,
		DocumentSymbolsPlugin,
		SemanticTokensPlugin,
		DebugPlugin,
		ReferencesPlugin,
		GotoDefinitionPlugin,
		DiagnosticsPlugin,
		HoverPlugin,
		CodeLensPlugin,
	));

	app
}
