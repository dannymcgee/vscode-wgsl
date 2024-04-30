use anyhow::bail;
use bevy_app::{App, Plugin, PostUpdate};
use bevy_ecs::{
	event::EventReader,
	system::{IntoSystem, Query, Res},
};
use lsp_server::{Message, Response};
use lsp_types::{GotoDefinitionResponse, Location};
use parser::{utils::ToRange, Spanned};

use crate::{
	documents::{DocumentsMap, ImportedSymbols, ModulePathsMap, WgslAst, WgslScopes, WgslTokens},
	ipc::{
		request::{self, Request},
		Ipc,
	},
	utils,
	validation::NagaModule,
};

pub struct GotoDefinitionPlugin;

impl Plugin for GotoDefinitionPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(PostUpdate, handle_requests.map(utils::log_error));
	}
}

#[allow(clippy::too_many_arguments)]
fn handle_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	r_module_paths: Res<ModulePathsMap>,
	mut er_requests: EventReader<request::GotoDefinition>,
	q_docs: Query<(&WgslAst, &WgslScopes)>,
	q_tokens: Query<&WgslTokens>,
	q_imports: Query<&ImportedSymbols>,
	q_modules: Query<&NagaModule>,
) -> anyhow::Result<()> {
	for request in er_requests.read() {
		let uri = &request.text_document_position_params.text_document.uri;
		let position = request.text_document_position_params.position;

		let Some(&entity) = r_docs.get(uri) else {
			bail!("Failed to find document entity for URI: {uri}");
		};
		let tokens = q_tokens.get(entity)?;

		let response = tokens
			.iter()
			.find(|token| {
				let range = token.span().to_range();
				position >= range.start && position <= range.end
			})
			.and_then(|needle| {
				utils::find_decl(
					needle,
					uri,
					&r_docs,
					&r_module_paths,
					&q_docs,
					&q_imports,
					&q_modules,
					false,
				)
			})
			.map(|found| {
				let source_uri = found
					.source_module
					.map(|(uri, _)| uri)
					.unwrap_or_else(|| uri.clone());

				GotoDefinitionResponse::Scalar(Location {
					uri: source_uri,
					range: found.decl.name().span().to_range(),
				})
			})
			.unwrap_or_else(|| GotoDefinitionResponse::Array(vec![]));

		let result = Some(serde_json::to_value(response)?);

		r_ipc.send(Message::Response(Response {
			id: request.id(),
			result,
			error: None,
		}))?;
	}

	Ok(())
}
