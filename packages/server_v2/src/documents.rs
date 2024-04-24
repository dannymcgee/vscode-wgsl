use std::sync::Arc;

use anyhow::bail;
use bevy::{
	app::{Plugin, Update},
	ecs::{
		bundle::Bundle,
		component::Component,
		entity::Entity,
		event::EventReader,
		system::{Commands, IntoSystem, Query, Res, ResMut, Resource},
	},
	prelude::{App, Deref, DerefMut},
	utils::HashMap,
};
use gramatika::{ArcStr, ParseStream, ParseStreamer};
use lsp_types::Url;
use parser_v2::{scopes::Scope, SyntaxTree, Token};
use ropey::Rope;

use crate::{
	events::{DocumentChange, DocumentOpen},
	utils,
};

pub struct DocumentsPlugin;

impl Plugin for DocumentsPlugin {
	fn build(&self, app: &mut App) {
		app.insert_resource(DocumentsMap::default());
		app.add_systems(
			Update,
			(
				parse_documents.map(utils::log_error),
				update_documents.map(utils::log_error),
			),
		);
	}
}

fn parse_documents(
	mut cmd: Commands,
	mut r_documents: ResMut<DocumentsMap>,
	mut er_doc_open: EventReader<DocumentOpen>,
) -> anyhow::Result<()> {
	for event in er_doc_open.read() {
		eprintln!("Parsing document: {}", &event.text_document.uri);

		let source = &event.text_document.text;
		let uri = event.text_document.uri.clone();
		let entity = cmd
			.spawn(WgslDocumentBundle::new(source, uri.clone())?)
			.id();

		r_documents.insert(uri, entity);
	}

	Ok(())
}

fn update_documents(
	r_documents: Res<DocumentsMap>,
	mut er_doc_change: EventReader<DocumentChange>,
	mut q_ropes: Query<&mut WgslRope>,
	mut q_parse_results: Query<(
		&mut WgslAst,
		&mut WgslSource,
		&mut WgslTokens,
		&mut WgslScopes,
	)>,
) -> anyhow::Result<()> {
	for event in er_doc_change.read() {
		eprintln!("Updating document: {}", &event.text_document.uri);

		let Some(&entity) = r_documents.get(&event.text_document.uri) else {
			bail!(
				"Failed to find document entity for URI: {}",
				event.text_document.uri,
			);
		};

		let mut rope = q_ropes.get_mut(entity)?;

		for update in event.content_changes.iter() {
			let range = update.range.unwrap();

			let start_line = rope.line_to_char(range.start.line as usize);
			let edit_start = start_line + range.start.character as usize;

			let end_line = rope.line_to_char(range.end.line as usize);
			let edit_end = end_line + range.end.character as usize;

			if edit_end - edit_start > 0 {
				rope.remove(edit_start..edit_end);
			}
			rope.insert(edit_start, &update.text);
		}

		let (mut doc_ast, mut doc_source, mut doc_tokens, mut doc_scopes) =
			q_parse_results.get_mut(entity)?;

		let (ast, source, tokens) = parse(rope.to_string())?;
		let scopes = parser_v2::scopes::build(&ast);

		*doc_ast = ast.into();
		*doc_source = source.into();
		*doc_tokens = tokens.into();
		*doc_scopes = scopes.into();
	}

	Ok(())
}

#[derive(Resource, Clone, Debug, Default, Deref, DerefMut)]
pub struct DocumentsMap(pub HashMap<Url, Entity>);

#[derive(Component, Clone, Debug, Deref, DerefMut, Hash)]
pub struct DocumentUri(pub Url);

#[derive(Component, Clone, Debug, Deref, DerefMut)]
pub struct WgslSource(pub ArcStr);

#[derive(Component, Clone, Debug, Deref, DerefMut)]
pub struct WgslTokens(pub Vec<Token>);

#[derive(Component, Debug, Deref, DerefMut)]
pub struct WgslAst(pub SyntaxTree);

#[derive(Component, Clone, Debug, Deref, DerefMut)]
pub struct WgslRope(pub Rope);

#[derive(Component, Clone, Debug, Deref, DerefMut)]
pub struct WgslScopes(pub Arc<Scope>);

// TODO: Dependencies & Status

#[derive(Bundle)]
pub struct WgslDocumentBundle {
	pub uri: DocumentUri,
	pub source: WgslSource,
	pub tokens: WgslTokens,
	pub ast: WgslAst,
	pub rope: WgslRope,
	pub scopes: WgslScopes,
}

impl WgslDocumentBundle {
	pub fn new<S: Into<ArcStr>>(source: S, uri: Url) -> anyhow::Result<Self> {
		let (ast, source, tokens) = parse(source)?;
		let rope = Rope::from_str(&source);
		let scopes = parser_v2::scopes::build(&ast);

		Ok(Self {
			uri: uri.into(),
			source: source.into(),
			tokens: tokens.into(),
			ast: ast.into(),
			rope: rope.into(),
			scopes: scopes.into(),
		})
	}
}

fn parse<S: Into<ArcStr>>(source: S) -> anyhow::Result<(SyntaxTree, ArcStr, Vec<Token>)> {
	let mut parser = ParseStream::from(source);
	let ast = parser.parse::<SyntaxTree>()?;
	let (source, tokens) = parser.into_inner();

	Ok((ast, source, tokens))
}

impl From<Url> for DocumentUri {
	fn from(value: Url) -> Self {
		Self(value)
	}
}

impl From<ArcStr> for WgslSource {
	fn from(value: ArcStr) -> Self {
		Self(value)
	}
}

impl From<Vec<Token>> for WgslTokens {
	fn from(value: Vec<Token>) -> Self {
		Self(value)
	}
}

impl From<SyntaxTree> for WgslAst {
	fn from(value: SyntaxTree) -> Self {
		Self(value)
	}
}

impl From<Rope> for WgslRope {
	fn from(value: Rope) -> Self {
		Self(value)
	}
}

impl From<Arc<Scope>> for WgslScopes {
	fn from(value: Arc<Scope>) -> Self {
		Self(value)
	}
}
