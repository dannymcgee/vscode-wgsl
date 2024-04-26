use bevy::{
	app::{App, Plugin, PostUpdate},
	ecs::{
		event::EventReader,
		system::{IntoSystem, Query, Res},
	},
};
use gramatika::Token as _;
use itertools::Itertools;
use lsp_server::{Message, Response};
use lsp_types::{Location, Position, Url};
use parser_v2::{utils::ToRange, Spanned};

use crate::{
	documents::{DocumentsMap, WgslAst, WgslScopes, WgslTokens},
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

fn handle_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	mut er_requests: EventReader<request::References>,
	q_docs: Query<(&WgslAst, &WgslScopes, &WgslTokens)>,
) -> anyhow::Result<()> {
	for request in er_requests.read() {
		let uri = &request.text_document_position.text_document.uri;
		let pos = request.text_document_position.position;
		let include_decl = request.context.include_declaration;

		let result = find_all(uri, &r_docs, &q_docs, pos, include_decl).unwrap_or_default();
		let result = Some(serde_json::to_value(result)?);

		r_ipc.send(Message::Response(Response {
			id: request.id(),
			result,
			error: None,
		}))?;
	}

	Ok(())
}

pub fn find_all(
	uri: &Url,
	docs: &DocumentsMap,
	query: &Query<(&WgslAst, &WgslScopes, &WgslTokens)>,
	position: Position,
	include_declaration: bool,
) -> Option<Vec<Location>> {
	let entity = *docs.get(uri)?;
	let (ast, scopes, tokens) = query.get(entity).ok()?;

	let needle = tokens.iter().find(|token| {
		let range = token.span().to_range();
		position >= range.start && position <= range.end
	})?;

	let found = utils::find_decl(needle.clone(), ast, scopes)?;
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

			if token.lexeme() == needle.lexeme()
				&& scope.span().contains(token.span())
				&& match utils::find_decl(token.clone(), ast, scopes) {
					Some(found) => found.decl.span() == needle_decl.span(),
					None => false,
				} {
				return Some(Location {
					uri: uri.clone(),
					range: token.span().to_range(),
				});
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
