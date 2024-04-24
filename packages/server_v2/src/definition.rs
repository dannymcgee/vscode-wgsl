use anyhow::bail;
use bevy::{
	app::{App, Plugin, PostUpdate},
	ecs::{
		event::EventReader,
		system::{IntoSystem, Query, Res},
	},
};
use lsp_server::{Message, Response};
use lsp_types::{GotoDefinitionResponse, Location};
use parser_v2::{utils::ToRange, Spanned};

use crate::{
	documents::{DocumentsMap, WgslAst, WgslScopes, WgslTokens},
	events::{GotoDefinitionRequest, LspRequest},
	utils, Ipc,
};

pub struct GotoDefinitionPlugin;

impl Plugin for GotoDefinitionPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(PostUpdate, handle_requests.map(utils::log_error));
	}
}

fn handle_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	mut er_requests: EventReader<GotoDefinitionRequest>,
	q_docs: Query<(&WgslAst, &WgslTokens, &WgslScopes)>,
) -> anyhow::Result<()> {
	for request in er_requests.read() {
		let uri = &request.text_document_position_params.text_document.uri;
		let position = request.text_document_position_params.position;

		let Some(&entity) = r_docs.get(uri) else {
			bail!("Failed to find document entity for URI: {uri}");
		};
		let (ast, tokens, scopes) = q_docs.get(entity)?;

		let response = tokens
			.iter()
			.find(|token| {
				let range = token.span().to_range();
				position >= range.start && position <= range.end
			})
			.and_then(|needle| utils::find_decl(needle.clone(), ast, scopes))
			.map(|found| {
				GotoDefinitionResponse::Scalar(Location {
					uri: uri.clone(),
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
