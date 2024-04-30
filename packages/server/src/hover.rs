use std::fmt::Write;

use anyhow::bail;
use bevy_app::{App, Plugin, PostUpdate};
use bevy_ecs::{
	event::EventReader,
	system::{IntoSystem, Query, Res},
};
use lsp_server::{Message, Response};
use lsp_types::{Hover, HoverContents, MarkedString};
use parser::{decl::Decl, utils::ToRange, Spanned};

use crate::{
	documents::{DocumentsMap, ImportedSymbols, ModulePathsMap, WgslAst, WgslScopes, WgslTokens},
	ipc::{
		request::{self, Request},
		Ipc,
	},
	utils,
	validation::NagaModule,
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
	r_module_paths: Res<ModulePathsMap>,
	mut er_requests: EventReader<request::Hover>,
	q_docs: Query<(&WgslAst, &WgslScopes)>,
	q_tokens: Query<&WgslTokens>,
	q_imports: Query<&ImportedSymbols>,
	q_modules: Query<&NagaModule>,
) -> anyhow::Result<()> {
	for request in er_requests.read() {
		let uri = &request.text_document_position_params.text_document.uri;
		let position = request.text_document_position_params.position;

		let Some(&entity) = r_docs.get(uri) else {
			bail!("Failed to find document entity for URI: {uri}");
		};
		let tokens = q_tokens.get(entity)?;
		let result = tokens
			.iter()
			.find(|token| {
				let range = token.span().to_range();
				position >= range.start && position <= range.end
			})
			.cloned()
			.and_then(|needle| {
				eprintln!("hover {needle:?}");
				utils::find_decl(
					&needle,
					uri,
					&r_docs,
					&r_module_paths,
					&q_docs,
					&q_imports,
					&q_modules,
					true,
				)
				.map(|found| (needle, found))
			});

		let message = match result {
			Some((needle, found)) => {
				let mut contents = vec![];

				if let Some((_, module)) = found.source_module {
					if module.span() != found.decl.span() {
						contents.push(MarkedString::from_language_code(
							"wgsl".into(),
							format!("{}", module.as_ref()),
						));
					}
				}

				// TODO: Inferred types, doc comments
				let main_content = match found.parent {
					Some(Decl::Struct(inner)) => {
						let mut f = String::new();

						// `struct`
						write!(&mut f, "{}", inner.storage)?;

						if let Some(modifier) = &inner.storage_modifier {
							// `struct<modifier>`
							write!(&mut f, "<{}>", modifier)?;
						}

						let ellipsis = "\u{22ef}";

						// `struct<modifier> Name {`
						writeln!(&mut f, " {} {{", inner.name)?;

						// Preceding ellipsis
						if inner.body.fields.len() > 1
							&& found.decl.span() != inner.body.fields[0].span()
						{
							writeln!(&mut f, "\t{ellipsis}")?;
						}
						// Field declaration
						writeln!(&mut f, "\t{}", found.decl.as_ref())?;
						// Following ellipsis
						if inner.body.fields.len() > 1
							&& found.decl.span() != inner.body.fields.last().unwrap().span()
						{
							writeln!(&mut f, "\t{ellipsis}")?;
						}
						// `}`
						writeln!(&mut f, "}}")?;

						f
					}
					_ => format!("{}", found.decl.as_ref()),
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
