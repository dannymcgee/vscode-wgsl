use std::fmt::Write;

use anyhow::bail;
use bevy_app::{App, Plugin, PostUpdate};
use bevy_ecs::{
	event::EventReader,
	system::{IntoSystem, Query, Res},
};
use lsp_server::{ErrorCode, Message, Response, ResponseError};
use lsp_types::{Hover, HoverContents, MarkedString};
use parser::{decl::Decl, utils::ToRange, Span, Spanned};

use crate::{
	declarations::TokenDeclarations,
	documents::{DocumentsMap, SourceReplacements, WgslAst, WgslSourceMap, WgslTokens},
	ipc::{request, HasRequestId, Ipc},
	utils::{self, FindBySpan, SrcLocation},
};

pub struct HoverPlugin;

impl Plugin for HoverPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(PostUpdate, handle_requests.map(utils::log_error));
	}
}

#[allow(clippy::too_many_arguments)]
fn handle_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	mut er_requests: EventReader<request::Hover>,
	q_trees: Query<&WgslAst>,
	q_tokens_decls: Query<(&WgslTokens, &TokenDeclarations)>,
	q_source_maps: Query<&WgslSourceMap>,
	q_src_replacements: Query<&SourceReplacements>,
) -> anyhow::Result<()> {
	for request in er_requests.read() {
		let uri = &request.text_document_position_params.text_document.uri;
		let pos = request.text_document_position_params.position;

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

		let needle_span = Span::new(
			(pos.line as _, pos.character as _),
			(pos.line as _, pos.character as _),
		);

		if let Ok(replacements) = q_src_replacements.get(entity) {
			if let Some(replacement) = replacements.find_by_span(needle_span) {
				r_ipc.send(Message::Response(Response {
					id: request.id(),
					result: Some(serde_json::to_value(Hover {
						contents: HoverContents::Array(vec![MarkedString::from_language_code(
							"wgsl".into(),
							format!(
								"#define {} {}",
								replacement.def_symbol, replacement.replacement
							),
						)]),
						range: Some(replacement.span().to_range()),
					})?),
					error: None,
				}))?;

				return Ok(());
			}
		}

		let (tokens, token_decls) = q_tokens_decls.get(entity)?;
		let needle_span = q_source_maps
			.get(entity)
			.ok()
			.and_then(|source_map| source_map.to_dest(needle_span))
			.unwrap_or(needle_span);

		let result = tokens
			.find_by_span(needle_span)
			.and_then(|needle| token_decls.get(needle).map(|found| (needle.clone(), found)));

		let message = match result {
			Some((needle, SrcLocation(decl_uri, span))) => {
				let mut contents = vec![];

				let tree = if decl_uri == uri {
					q_trees.get(entity)?
				} else {
					let Some(&entity) = r_docs.get(decl_uri) else {
						bail!("Failed to find document entity for URI: {decl_uri}");
					};
					q_trees.get(entity)?
				};
				let Some(decl) = parser::utils::find_parent::<Decl>(tree, *span) else {
					bail!(
						"Failed to find declaration for source location {decl_uri}:{}:{}",
						span.start.line + 1,
						span.start.character + 1,
					);
				};

				if decl_uri != uri {
					let source_module = tree.import_path_decl().unwrap();
					if source_module.span() != decl.span() {
						contents.push(MarkedString::from_language_code(
							"wgsl".into(),
							format!("{}", source_module),
						));
					}
				}

				// TODO: Inferred types, doc comments

				let parent = parser::utils::find_parent::<Decl>(tree, decl.span());
				let main_content = match parent {
					Some(Decl::Struct(inner)) => {
						let mut f = String::new();

						// `struct`
						write!(&mut f, "{}", inner.storage)?;

						if let Some(modifier) = &inner.storage_modifier {
							// `struct<modifier>`
							write!(&mut f, "<{modifier}>")?;
						}

						let ellipsis = "\u{22ef}";

						// `struct<modifier> Name {`
						writeln!(&mut f, " {} {{", inner.name)?;

						// Preceding ellipsis
						if inner.body.fields.len() > 1 && decl.span() != inner.body.fields[0].span()
						{
							writeln!(&mut f, "\t{ellipsis}")?;
						}
						// Field declaration
						writeln!(&mut f, "\t{decl}")?;
						// Following ellipsis
						if inner.body.fields.len() > 1
							&& decl.span() != inner.body.fields.last().unwrap().span()
						{
							writeln!(&mut f, "\t{ellipsis}")?;
						}
						// `}`
						writeln!(&mut f, "}}")?;

						f
					}
					_ => format!("{decl}"),
				};

				contents.push(MarkedString::from_language_code(
					"wgsl".into(),
					main_content,
				));

				Message::Response(Response {
					id: request.id(),
					result: Some(serde_json::to_value(Hover {
						contents: HoverContents::Array(contents),
						range: Some(needle.span().to_range()),
					})?),
					error: None,
				})
			}
			None => Message::Response(Response {
				id: request.id(),
				result: Some(serde_json::to_value(Hover {
					contents: HoverContents::Array(vec![]),
					range: None,
				})?),
				error: None,
			}),
		};

		r_ipc.send(message)?;
	}

	Ok(())
}
