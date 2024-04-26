use anyhow::bail;
use bevy::{
	app::{App, Plugin, PostUpdate},
	ecs::{
		event::EventReader,
		system::{IntoSystem, Query, Res},
	},
};
use gramatika::Token as _;
use lsp_server::{Message, Response};
use lsp_types::{
	CodeLens, Command, Position, ReferenceContext, ReferenceParams, TextDocumentPositionParams,
};
use parser_v2::{utils::ToRange, Spanned};

use crate::{
	documents::{DocumentsMap, WgslAst, WgslScopes, WgslTokens},
	ipc::{
		request::{self, Request},
		Ipc,
	},
	references, utils,
};

pub struct CodeLensPlugin;

impl Plugin for CodeLensPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(PostUpdate, handle_requests.map(utils::log_error));
	}
}

fn handle_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	mut er_requests: EventReader<request::CodeLens>,
	q_docs: Query<(&WgslAst, &WgslScopes, &WgslTokens)>,
) -> anyhow::Result<()> {
	for request in er_requests.read() {
		let uri = &request.text_document.uri;
		let Some(&entity) = r_docs.get(uri) else {
			bail!("Failed to find document entity for URI: {uri}");
		};
		let (ast, _, _) = q_docs.get(entity)?;

		let lenses = ast
			.inner
			.iter()
			.filter_map(|decl| -> Option<CodeLens> {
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
				let pos = Position {
					line: ident_span.start.line as u32,
					character: ident_span.start.character as u32,
				};
				const INCLUDE_DECLARATION: bool = false;
				let refs = references::find_all(uri, &r_docs, &q_docs, pos, INCLUDE_DECLARATION)?;

				let title = if refs.len() == 1 {
					"1 Reference".to_string()
				} else {
					format!("{} References", refs.len())
				};

				let cmd_params = ReferenceParams {
					text_document_position: TextDocumentPositionParams::new(
						request.text_document.clone(),
						pos,
					),
					context: ReferenceContext {
						include_declaration: INCLUDE_DECLARATION,
					},
					partial_result_params: Default::default(),
					work_done_progress_params: Default::default(),
				};

				let range = if let Some(attributes) = decl.attributes() {
					attributes.span().through(decl.span()).to_range()
				} else {
					decl.span().to_range()
				};

				Some(CodeLens {
					command: Some(Command {
						title,
						command: "wgsl.resolveLensReferences".into(),
						arguments: Some(vec![serde_json::to_value(cmd_params).unwrap()]),
					}),
					data: Some(serde_json::to_value(&refs).unwrap()),
					range,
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
