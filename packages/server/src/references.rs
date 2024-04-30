use bevy_app::{App, Plugin, PostUpdate};
use bevy_ecs::{
	event::EventReader,
	system::{IntoSystem, Query, Res},
};
use gramatika::Token as _;
use itertools::Itertools;
use lsp_server::{Message, Response};
use lsp_types::{Location, Position, Url};
use parser::{utils::ToRange, Spanned};

use crate::{
	documents::{DocumentsMap, ImportedSymbols, ModulePathsMap, WgslAst, WgslScopes, WgslTokens},
	ipc::{
		request::{self, Request},
		Ipc,
	},
	utils,
	validation::NagaModule,
};

pub struct ReferencesPlugin;

impl Plugin for ReferencesPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(PostUpdate, handle_requests.map(utils::log_error));
	}
}

#[allow(clippy::too_many_arguments)]
fn handle_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	r_module_paths: Res<ModulePathsMap>,
	mut er_requests: EventReader<request::References>,
	q_docs: Query<(&WgslAst, &WgslScopes)>,
	q_tokens: Query<&WgslTokens>,
	q_imports: Query<&ImportedSymbols>,
	q_modules: Query<&NagaModule>,
) -> anyhow::Result<()> {
	for request in er_requests.read() {
		let uri = &request.text_document_position.text_document.uri;
		let pos = request.text_document_position.position;
		let include_decl = request.context.include_declaration;

		let result = find_all(
			uri,
			&r_docs,
			&r_module_paths,
			&q_docs,
			&q_tokens,
			&q_imports,
			&q_modules,
			pos,
			include_decl,
		)
		.unwrap_or_default();
		let result = Some(serde_json::to_value(result)?);

		r_ipc.send(Message::Response(Response {
			id: request.id(),
			result,
			error: None,
		}))?;
	}

	Ok(())
}

#[allow(clippy::too_many_arguments)]
pub fn find_all(
	uri: &Url,
	docs: &DocumentsMap,
	module_paths: &ModulePathsMap,
	q_docs: &Query<(&WgslAst, &WgslScopes)>,
	q_tokens: &Query<&WgslTokens>,
	q_imports: &Query<&ImportedSymbols>,
	q_modules: &Query<&NagaModule>,
	position: Position,
	include_declaration: bool,
) -> Option<Vec<Location>> {
	let entity = *docs.get(uri)?;
	let tokens = q_tokens.get(entity).ok()?;
	let (_, scopes) = q_docs.get(entity).ok()?;

	let needle = tokens.iter().find(|token| {
		let range = token.span().to_range();
		position >= range.start && position <= range.end
	})?;

	let found = utils::find_decl(
		needle,
		uri,
		docs,
		module_paths,
		q_docs,
		q_imports,
		q_modules,
		false,
	)?;
	let needle_decl = found.decl;

	// TODO: External references

	let scope = scopes.find(needle_decl.name())?;
	let mut references = tokens
		.iter()
		.filter_map(|token| {
			if token.span() == needle_decl.name().span() {
				return if include_declaration {
					Some(Location {
						uri: uri.clone(),
						range: token.span().to_range(),
					})
				} else {
					None
				};
			}

			let matches_needle = token.lexeme() == needle.lexeme();
			let decl_in_scope = scope.span().contains(token.span());

			if matches_needle && decl_in_scope {
				let is_reference = match utils::find_decl(
					token,
					uri,
					docs,
					module_paths,
					q_docs,
					q_imports,
					q_modules,
					false,
				) {
					Some(found) => found.decl.span() == needle_decl.span(),
					None => false,
				};

				if is_reference {
					return Some(Location {
						uri: uri.clone(),
						range: token.span().to_range(),
					});
				}
			}

			None
		})
		.collect_vec();

	references.sort_by(|a, b| {
		if a.uri != b.uri {
			a.uri.cmp(&b.uri)
		} else if a.range.start.line != b.range.start.line {
			a.range.start.line.cmp(&b.range.start.line)
		} else {
			a.range.start.character.cmp(&b.range.start.character)
		}
	});

	Some(references)
}
