use bevy_app::{App, Plugin, PostUpdate};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{
	component::Component,
	event::EventReader,
	system::{IntoSystem, Query, Res},
};
use bevy_utils::HashMap;
use itertools::Itertools;
use lsp_server::{ErrorCode, Message, Response, ResponseError};
use lsp_types::Location;
use parser::{utils::ToRange, Spanned, Token};

use crate::{
	declarations::SrcLocation,
	documents::{DocumentsMap, WgslTokens},
	ipc::{
		request::{self, Request},
		Ipc,
	},
	utils,
};

pub struct ReferencesPlugin;

impl Plugin for ReferencesPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(PostUpdate, handle_requests.map(utils::log_error));
	}
}

#[derive(Component, Clone, Debug, Default, Deref, DerefMut)]
pub struct TokenReferences(pub HashMap<Token, Vec<SrcLocation>>);

#[allow(clippy::too_many_arguments)]
fn handle_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	mut er_requests: EventReader<request::References>,
	q_tokens_refs: Query<(&WgslTokens, &TokenReferences)>,
) -> anyhow::Result<()> {
	for request in er_requests.read() {
		let uri = &request.text_document_position.text_document.uri;
		let pos = request.text_document_position.position;
		let include_decl = request.context.include_declaration;

		let Some(&entity) = r_docs.get(uri) else {
			eprintln!("Failed to find document entity for URI: {uri}");

			// TODO: Try again next update
			r_ipc.send(Message::Response(Response {
				id: request.id(),
				result: None,
				error: Some(ResponseError {
					code: ErrorCode::InternalError as _,
					message: format!("Document not yet parsed: {uri}"),
					data: None,
				}),
			}))?;

			continue;
		};

		let (tokens, token_refs) = q_tokens_refs.get(entity)?;
		let needle = tokens.iter().find(|token| {
			let range = token.span().to_range();
			pos >= range.start && pos <= range.end
		});

		let Some(needle) = needle else {
			let result: Vec<Location> = vec![];
			let result = Some(serde_json::to_value(result)?);

			r_ipc.send(Message::Response(Response {
				id: request.id(),
				result,
				error: None,
			}))?;

			continue;
		};

		let result = token_refs
			.get(needle)
			.map(|refs| {
				refs.iter()
					.filter_map(|src_loc| {
						if !include_decl && src_loc.uri() == uri && src_loc.span() == needle.span()
						{
							None
						} else {
							Some(Location::from(src_loc))
						}
					})
					.collect_vec()
			})
			.unwrap_or_default();

		r_ipc.send(Message::Response(Response {
			id: request.id(),
			result: Some(serde_json::to_value(result)?),
			error: None,
		}))?;
	}

	Ok(())
}
