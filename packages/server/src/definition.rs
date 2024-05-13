use anyhow::bail;
use bevy_app::{App, Plugin, PostUpdate, Update};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{
	event::{EventReader, EventWriter},
	schedule::IntoSystemConfigs,
	system::{IntoSystem, Query, Res, ResMut, Resource},
};
use bevy_utils::HashMap;
use itertools::Itertools;
use lsp_server::{Message, RequestId, Response};
use lsp_types::GotoDefinitionResponse;
use parser::{utils::ToRange, Spanned};

use crate::{
	declarations::TokenDeclarations,
	documents::{
		DocumentIntakeSystem, DocumentsMap, PendingPreprocessing, PendingReads, WgslTokens,
	},
	ipc::{request, HasRequestId, Ipc},
	utils,
};

pub struct GotoDefinitionPlugin;

impl Plugin for GotoDefinitionPlugin {
	fn build(&self, app: &mut App) {
		app.insert_resource(PendingEvents::default());
		app.add_systems(
			Update,
			(queue_events, dequeue_events).after(DocumentIntakeSystem),
		)
		.add_systems(PostUpdate, handle_requests.map(utils::log_error));
	}
}

#[derive(Resource, Default, Deref, DerefMut)]
struct PendingEvents(HashMap<RequestId, request::GotoDefinition>);

fn queue_events(
	r_pending_reads: Res<PendingReads>,
	r_pending_prepro: Res<PendingPreprocessing>,
	mut er_requests: EventReader<request::GotoDefinition>,
	mut r_pending_events: ResMut<PendingEvents>,
) {
	if !r_pending_reads.is_empty() || !r_pending_prepro.is_empty() {
		for request in er_requests.read() {
			r_pending_events.insert(request.id(), request.clone());
		}
		er_requests.clear();
	}
}

fn dequeue_events(
	r_pending_reads: Res<PendingReads>,
	r_pending_prepro: Res<PendingPreprocessing>,
	mut ew_requests: EventWriter<request::GotoDefinition>,
	mut r_pending_events: ResMut<PendingEvents>,
) {
	if r_pending_reads.is_empty() && r_pending_prepro.is_empty() && !r_pending_events.is_empty() {
		let pending_ids = r_pending_events.keys().cloned().collect_vec();
		for id in pending_ids {
			let request = r_pending_events.remove(&id).unwrap();
			ew_requests.send(request);
		}
	}
}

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
