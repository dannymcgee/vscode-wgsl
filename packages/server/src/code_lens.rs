use bevy_app::{App, Plugin, PostUpdate};
use bevy_ecs::{
	event::EventReader,
	system::{IntoSystem, Query, Res},
};
use gramatika::Token as _;
use itertools::Itertools;
use lsp_server::{ErrorCode, Message, Response, ResponseError};
use lsp_types::{
	CodeLens, Command, Location, Position, ReferenceContext, ReferenceParams,
	TextDocumentPositionParams,
};
use parser::{decl::Decl, utils::ToRange, Spanned};

use crate::{
	documents::{DocumentsMap, WgslAst, WgslSourceMap},
	ipc::{request, HasRequestId, Ipc},
	references::TokenReferences,
	utils,
};

pub struct CodeLensPlugin;

impl Plugin for CodeLensPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(PostUpdate, handle_requests.map(utils::log_error));
	}
}

#[allow(clippy::too_many_arguments)]
fn handle_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	mut er_requests: EventReader<request::CodeLens>,
	q_docs: Query<(&WgslAst, &TokenReferences)>,
	q_source_maps: Query<&WgslSourceMap>,
) -> anyhow::Result<()> {
	for request in er_requests.read() {
		let uri = &request.text_document.uri;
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
		let (ast, token_refs) = q_docs.get(entity)?;

		let lenses = ast
			.inner
			.iter()
			.filter_map(|decl| -> Option<CodeLens> {
				if matches!(decl, Decl::Import(_) | Decl::ImportPath(_)) {
					return None;
				}

				if let Some(attributes) = decl.attributes() {
					if attributes.attributes.iter().any(|attr| {
						matches!(
							attr.name.lexeme().as_ref(),
							"vertex" | "fragment" | "compute"
						)
					}) {
						return None;
					}
				}

				let ident_span = decl.name().span();
				let refs = token_refs
					.get(decl.name())
					.map(|refs| {
						refs.iter()
							.filter_map(|src_loc| {
								if src_loc.uri() == uri && src_loc.span() == ident_span {
									None
								} else {
									Some(Location::from(src_loc))
								}
							})
							.collect_vec()
					})
					.unwrap_or_default();

				let title = if refs.len() == 1 {
					"1 Reference".to_string()
				} else {
					format!("{} References", refs.len())
				};

				let mapped_ident_span = q_source_maps
					.get(entity)
					.ok()
					.and_then(|source_map| source_map.to_src(ident_span))
					.unwrap_or(ident_span);

				let cmd_params = ReferenceParams {
					text_document_position: TextDocumentPositionParams::new(
						request.text_document.clone(),
						Position {
							line: mapped_ident_span.start.line as u32,
							character: mapped_ident_span.start.character as u32,
						},
					),
					context: ReferenceContext {
						include_declaration: false,
					},
					partial_result_params: Default::default(),
					work_done_progress_params: Default::default(),
				};

				let decl_span = if let Some(attributes) = decl.attributes() {
					attributes.span().through(decl.span())
				} else {
					decl.span()
				};

				let mapped_decl_span = q_source_maps
					.get(entity)
					.ok()
					.and_then(|source_map| source_map.to_src(decl_span))
					.unwrap_or(decl_span);

				Some(CodeLens {
					command: Some(Command {
						title,
						command: "wgsl.resolveLensReferences".into(),
						arguments: Some(vec![serde_json::to_value(cmd_params).unwrap()]),
					}),
					data: Some(serde_json::to_value(&refs).unwrap()),
					range: mapped_decl_span.to_range(),
				})
			})
			.collect::<Vec<_>>();

		r_ipc.send(Message::Response(Response {
			id: request.id(),
			result: Some(serde_json::to_value(lenses)?),
			error: None,
		}))?;
	}

	Ok(())
}
