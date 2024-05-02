use anyhow::bail;
use bevy_app::{App, Plugin, PostUpdate};
use bevy_ecs::{
	event::EventReader,
	system::{IntoSystem, Query, Res},
};
use lsp_server::{Message, Response};
use lsp_types::GotoDefinitionResponse;
use parser::{utils::ToRange, Spanned};

use crate::{
	declarations::TokenDeclarations,
	documents::{DocumentsMap, WgslTokens},
	ipc::{
		request::{self, Request},
		Ipc,
	},
	utils,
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
	mut er_requests: EventReader<request::GotoDefinition>,
	q_tokens_decls: Query<(&WgslTokens, &TokenDeclarations)>,
) -> anyhow::Result<()> {
	for request in er_requests.read() {
		let uri = &request.text_document_position_params.text_document.uri;
		let position = request.text_document_position_params.position;

		let Some(&entity) = r_docs.get(uri) else {
			bail!("Failed to find document entity for URI: {uri}");
		};
		let (tokens, token_decls) = q_tokens_decls.get(entity)?;

		let response = tokens
			.iter()
			.find(|token| {
				let range = token.span().to_range();
				position >= range.start && position <= range.end
			})
			.and_then(|needle| token_decls.get(needle))
			.map(|src_location| GotoDefinitionResponse::Scalar(src_location.into()))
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
