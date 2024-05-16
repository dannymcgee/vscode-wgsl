use bevy_app::{App, Plugin, PostUpdate, Update};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{
	component::Component,
	event::{EventReader, EventWriter},
	schedule::IntoSystemConfigs,
	system::{IntoSystem, Query, Res, ResMut, Resource},
};
use bevy_utils::HashMap;
use itertools::Itertools;
use lsp_server::{ErrorCode, Message, RequestId, Response, ResponseError};
use lsp_types::Location;
use parser::{utils::ToRange, Span, Spanned, Token};

use crate::{
	documents::{
		DocumentIntakeSystem, DocumentsMap, PendingPreprocessing, PendingReads, WgslSourceMap,
		WgslTokens,
	},
	ipc::{request, HasRequestId, Ipc},
	utils::{self, FindBySpan, SrcLocation},
};

pub struct ReferencesPlugin;

impl Plugin for ReferencesPlugin {
	fn build(&self, app: &mut App) {
		app.insert_resource(PendingEvents::default());
		app.add_systems(
			Update,
			(queue_events, dequeue_events).after(DocumentIntakeSystem),
		)
		.add_systems(PostUpdate, handle_requests.map(utils::log_error));
	}
}

/// A map of declaration name tokens to a list of [`SrcLocation`]s where that
/// declaration is referenced.
#[derive(Component, Clone, Debug, Default, Deref, DerefMut)]
pub struct TokenReferences(pub HashMap<Token, Vec<SrcLocation>>);

#[derive(Resource, Default, Deref, DerefMut)]
struct PendingEvents(HashMap<RequestId, request::References>);

fn queue_events(
	r_pending_reads: Res<PendingReads>,
	r_pending_prepro: Res<PendingPreprocessing>,
	mut er_requests: EventReader<request::References>,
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
	mut ew_requests: EventWriter<request::References>,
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

#[allow(clippy::too_many_arguments)]
fn handle_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	mut er_requests: EventReader<request::References>,
	q_tokens_refs: Query<(&WgslTokens, &TokenReferences)>,
	q_source_maps: Query<&WgslSourceMap>,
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
		let source_map = q_source_maps.get(entity).ok();

		let span = Span::new(
			(pos.line as _, pos.character as _),
			(pos.line as _, pos.character as _),
		);
		let dest_span = source_map.and_then(|map| map.to_dest(span)).unwrap_or(span);

		let needle = tokens.find_by_span(dest_span);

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
							let span = source_map
								.and_then(|map| map.to_src(src_loc.span()))
								.unwrap_or_else(|| src_loc.span());

							Some(Location {
								uri: src_loc.uri().clone(),
								range: span.to_range(),
							})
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
