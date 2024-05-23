use bevy_app::App;
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{event::Event, world::World};
use lsp_server::RequestId;
use lsp_types::{
	CodeLensParams, DocumentSymbolParams, GotoDefinitionParams, HoverParams, ReferenceParams,
	SemanticTokensDeltaParams, SemanticTokensParams, SemanticTokensRangeParams,
};

use super::GetUri;
use crate::lsp_extensions::{DebugAstRequest, DebugDocumentParams, DebugTokensRequest};

pub fn register_events(app: &mut App) {
	app.add_event::<Hover>()
		.add_event::<SemanticTokens>()
		.add_event::<SemanticTokens>()
		.add_event::<DocumentSymbols>()
		.add_event::<GotoDefinition>()
		.add_event::<DebugAst>()
		.add_event::<DebugTokens>()
		.add_event::<References>()
		.add_event::<CodeLens>();
}

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct Hover(pub RequestId, #[deref] pub HoverParams);

#[derive(Event, Clone, Debug)]
pub enum SemanticTokens {
	Full(SemanticTokensFull),
	Delta(SemanticTokensDelta),
	Range(SemanticTokensRange),
}
#[derive(Clone, Debug, Deref, DerefMut)]
pub struct SemanticTokensFull(pub RequestId, #[deref] pub SemanticTokensParams);

#[derive(Clone, Debug, Deref, DerefMut)]
pub struct SemanticTokensDelta(pub RequestId, #[deref] pub SemanticTokensDeltaParams);

#[derive(Clone, Debug, Deref, DerefMut)]
pub struct SemanticTokensRange(pub RequestId, #[deref] pub SemanticTokensRangeParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct DocumentSymbols(pub RequestId, #[deref] pub DocumentSymbolParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct GotoDefinition(pub RequestId, #[deref] pub GotoDefinitionParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct DebugAst(pub RequestId, #[deref] pub DebugDocumentParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct DebugTokens(pub RequestId, #[deref] pub DebugDocumentParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct References(pub RequestId, #[deref] pub ReferenceParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct CodeLens(pub RequestId, #[deref] pub CodeLensParams);

pub(super) fn dispatch(world: &mut World, r: lsp_server::Request) -> anyhow::Result<()> {
	use lsp_types::request::{
		CodeLensRequest as LspCodeLensRequest, DocumentSymbolRequest as LspDocumentSymbolsRequest,
		GotoDefinition, HoverRequest as LspHoverRequest, References, Request as _,
		SemanticTokensFullDeltaRequest as LspSemanticTokensDeltaRequest,
		SemanticTokensFullRequest as LspSemanticTokensFullRequest,
		SemanticTokensRangeRequest as LspSemanticTokensRangeRequest,
	};
	use SemanticTokens::*;

	// TODO: Figure out how to do proper logging with filters and such
	if let Some(uri) = r.params.uri() {
		log::trace!("[Request] {} [{}] : \"{uri}\"", r.method, r.id);
	} else {
		log::trace!("[Request] {} [{}]", r.method, r.id);
	}

	match &r.method[..] {
		LspHoverRequest::METHOD => {
			let (id, params) = r.extract(LspHoverRequest::METHOD)?;
			world.send_event(Hover(id, params));
		}
		LspSemanticTokensFullRequest::METHOD => {
			let (id, params) = r.extract(LspSemanticTokensFullRequest::METHOD)?;
			world.send_event(Full(SemanticTokensFull(id, params)));
		}
		LspSemanticTokensDeltaRequest::METHOD => {
			let (id, params) = r.extract(LspSemanticTokensDeltaRequest::METHOD)?;
			world.send_event(Delta(SemanticTokensDelta(id, params)));
		}
		LspSemanticTokensRangeRequest::METHOD => {
			let (id, params) = r.extract(LspSemanticTokensRangeRequest::METHOD)?;
			world.send_event(Range(SemanticTokensRange(id, params)));
		}
		LspDocumentSymbolsRequest::METHOD => {
			let (id, params) = r.extract(LspDocumentSymbolsRequest::METHOD)?;
			world.send_event(DocumentSymbols(id, params));
		}
		GotoDefinition::METHOD => {
			let (id, params) = r.extract(GotoDefinition::METHOD)?;
			world.send_event(GotoDefinition(id, params));
		}
		DebugAstRequest::METHOD => {
			let (id, params) = r.extract(DebugAstRequest::METHOD)?;
			world.send_event(DebugAst(id, params));
		}
		DebugTokensRequest::METHOD => {
			let (id, params) = r.extract(DebugTokensRequest::METHOD)?;
			world.send_event(DebugTokens(id, params));
		}
		References::METHOD => {
			let (id, params) = r.extract(References::METHOD)?;
			world.send_event(References(id, params));
		}
		LspCodeLensRequest::METHOD => {
			let (id, params) = r.extract(LspCodeLensRequest::METHOD)?;
			world.send_event(CodeLens(id, params));
		}
		other => {
			return Err(anyhow::anyhow!("Request method not handled: {other}"));
		}
	}

	Ok(())
}
