use anyhow::bail;
use bevy::{
	app::{App, Plugin, PostUpdate},
	ecs::{
		event::EventReader,
		system::{IntoSystem, Query, Res},
	},
};
use gramatika::DebugLisp;
use lsp_server::{Message, Response};
use parser_v2::Token;

use crate::{
	documents::{DocumentsMap, WgslAst, WgslTokens},
	events::{DebugAstRequest, DebugTokensRequest, LspRequest},
	utils, Ipc,
};

pub struct DebugPlugin;

impl Plugin for DebugPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(
			PostUpdate,
			(
				handle_ast_requests.map(utils::log_error),
				handle_tokens_requests.map(utils::log_error),
			),
		);
	}
}

fn handle_ast_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	mut er_requests: EventReader<DebugAstRequest>,
	q_ast: Query<&WgslAst>,
) -> anyhow::Result<()> {
	for request in er_requests.read() {
		let Some(&entity) = r_docs.get(&request.text_document.uri) else {
			bail!(
				"Failed to find document entity for URI: {}",
				&request.text_document.uri
			);
		};
		let ast = q_ast.get(entity)?;
		let result = Some(serde_json::to_value(format!("{:#?}", &**ast))?);

		r_ipc.send(Message::Response(Response {
			id: request.id(),
			result,
			error: None,
		}))?;
	}

	Ok(())
}

fn handle_tokens_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	mut er_requests: EventReader<DebugTokensRequest>,
	q_tokens: Query<&WgslTokens>,
) -> anyhow::Result<()> {
	#[derive(DebugLisp)]
	struct Tokens {
		tokens: Vec<Token>,
	}

	for request in er_requests.read() {
		let Some(&entity) = r_docs.get(&request.text_document.uri) else {
			bail!(
				"Failed to find document entity for URI: {}",
				&request.text_document.uri
			);
		};
		let tokens = q_tokens.get(entity)?;
		let printer = Tokens {
			tokens: (**tokens).clone(),
		};
		let result = Some(serde_json::to_value(format!("{printer:#?}"))?);

		r_ipc.send(Message::Response(Response {
			id: request.id(),
			result,
			error: None,
		}))?;
	}

	Ok(())
}
