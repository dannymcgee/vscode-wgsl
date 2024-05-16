use anyhow::bail;
use bevy_app::{App, Plugin, PostUpdate};
use bevy_ecs::{
	event::EventReader,
	system::{IntoSystem, Query, Res},
};
use gramatika::Token as _;
use itertools::Itertools;
use parser::{traversal::Walk, Spanned, Token};

mod builder;
mod deltas;
mod legend;

pub use legend::{legend, TokenMod, TokenType};
use lsp_server::{ErrorCode, Message, Response, ResponseError};
use lsp_types::{SemanticToken, SemanticTokens};

use crate::{
	documents::{DocumentsMap, WgslAst, WgslScopes, WgslSourceMap},
	ipc::{request, HasRequestId, Ipc},
	utils,
};

use self::{
	builder::SemanticTokensBuilder,
	deltas::{Delta, TokenDelta},
};

pub struct SemanticTokensPlugin;

impl Plugin for SemanticTokensPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(PostUpdate, handle_requests.map(utils::log_error));
	}
}

fn handle_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	mut er_requests: EventReader<request::SemanticTokens>,
	q_docs: Query<(&WgslAst, &WgslScopes)>,
	q_source_maps: Query<&WgslSourceMap>,
) -> anyhow::Result<()> {
	for request in er_requests.read() {
		let tokens = match request {
			request::SemanticTokens::Full(params) => {
				let uri = &params.text_document.uri;
				let Some(&entity) = r_docs.get(uri) else {
					r_ipc.send(Message::Response(Response {
						id: request.id(),
						result: None,
						error: Some(ResponseError {
							code: ErrorCode::InternalError as _,
							message: format!("Failed to parse document: {uri}"),
							data: None,
						}),
					}))?;

					return Ok(());
				};
				let (ast, scopes) = q_docs.get(entity)?;
				let source_map = q_source_maps.get(entity).ok();

				get_semantic_tokens(ast, scopes, source_map)
			}
			request::SemanticTokens::Delta(request) => {
				let Some(&entity) = r_docs.get(&request.text_document.uri) else {
					bail!(
						"Failed to get document entity for URI: {}",
						&request.text_document.uri
					);
				};
				let (ast, scopes) = q_docs.get(entity)?;
				let source_map = q_source_maps.get(entity).ok();

				get_semantic_tokens(ast, scopes, source_map)
			}
			request::SemanticTokens::Range(_) => unreachable!(),
		};

		let result = Some(serde_json::to_value(tokens)?);

		r_ipc.send(Message::Response(Response {
			id: request.id(),
			result,
			error: None, // TODO
		}))?;
	}

	Ok(())
}

fn get_semantic_tokens(
	ast: &WgslAst,
	scopes: &WgslScopes,
	source_map: Option<&WgslSourceMap>,
) -> SemanticTokens {
	let mut builder = SemanticTokensBuilder::new((**scopes).clone());
	ast.walk(&mut builder);

	let tokens = builder.build();
	let tokens = tokens.iter().sorted_by_key(|(token, _)| token.span());

	let tokens = match source_map {
		Some(source_map) => tokens
			.filter_map(|(token, sem_token)| {
				let (substr, span) = token.as_inner();
				let src_span = source_map.to_src(span)?;
				let out_token = Token::from((token.kind(), substr, src_span));

				Some((out_token, sem_token))
			})
			.collect_vec(),
		None => tokens
			.map(|(token, sem_token)| (token.to_owned(), sem_token))
			.collect_vec(),
	};

	let data = tokens
		.iter()
		.enumerate()
		.map(|(idx, (token, (ttype, tmod)))| {
			let delta = if idx == 0 {
				TokenDelta {
					delta_line: token.span().start.line as u32,
					delta_start_char: token.span().start.character as u32,
				}
			} else {
				let (prev, _) = &tokens[idx - 1];
				token.delta(prev)
			};

			SemanticToken {
				delta_line: delta.delta_line,
				delta_start: delta.delta_start_char,
				length: token.lexeme().len() as u32,
				token_type: (*ttype) as u32,
				token_modifiers_bitset: tmod.bits(),
			}
		})
		.collect_vec();

	SemanticTokens {
		data,
		result_id: None,
	}
}
