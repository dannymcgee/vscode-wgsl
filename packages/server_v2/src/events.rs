use bevy::{
	app::Plugin,
	ecs::{event::Event, world::World},
	prelude::{App, Deref, DerefMut},
};
use lsp_server::{Notification, Request, RequestId};
use lsp_types::{
	notification::{
		DidChangeConfiguration, DidChangeTextDocument, DidCloseTextDocument, DidOpenTextDocument,
	},
	CodeLensParams, DidChangeConfigurationParams, DidChangeTextDocumentParams,
	DidCloseTextDocumentParams, DidOpenTextDocumentParams, DocumentSymbolParams,
	GotoDefinitionParams, HoverParams, ReferenceParams, SemanticTokensDeltaParams,
	SemanticTokensParams, SemanticTokensRangeParams,
};
use serde_json as json;

use crate::lsp_extensions::{DebugAst, DebugDocumentParams, DebugTokens};

pub struct EventsPlugin;

impl Plugin for EventsPlugin {
	fn build(&self, app: &mut App) {
		app.add_event::<HoverRequest>()
			.add_event::<SemanticTokensRequest>()
			.add_event::<SemanticTokensRequest>()
			.add_event::<DocumentSymbolsRequest>()
			.add_event::<GotoDefinitionRequest>()
			.add_event::<DebugAstRequest>()
			.add_event::<DebugTokensRequest>()
			.add_event::<ReferencesRequest>()
			.add_event::<CodeLensRequest>();

		app.add_event::<DocumentOpen>()
			.add_event::<DocumentChange>()
			.add_event::<DocumentClose>()
			.add_event::<ConfigChange>();
	}
}

// Request types ///////////////////////////////////////////////////////////////

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct HoverRequest(pub RequestId, #[deref] pub HoverParams);

#[derive(Event, Clone, Debug)]
pub enum SemanticTokensRequest {
	Full(SemanticTokensFullRequest),
	Delta(SemanticTokensDeltaRequest),
	Range(SemanticTokensRangeRequest),
}
#[derive(Clone, Debug, Deref, DerefMut)]
pub struct SemanticTokensFullRequest(pub RequestId, #[deref] pub SemanticTokensParams);

#[derive(Clone, Debug, Deref, DerefMut)]
pub struct SemanticTokensDeltaRequest(pub RequestId, #[deref] pub SemanticTokensDeltaParams);

#[derive(Clone, Debug, Deref, DerefMut)]
pub struct SemanticTokensRangeRequest(pub RequestId, #[deref] pub SemanticTokensRangeParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct DocumentSymbolsRequest(pub RequestId, #[deref] pub DocumentSymbolParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct GotoDefinitionRequest(pub RequestId, #[deref] pub GotoDefinitionParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct DebugAstRequest(pub RequestId, #[deref] pub DebugDocumentParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct DebugTokensRequest(pub RequestId, #[deref] pub DebugDocumentParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct ReferencesRequest(pub RequestId, #[deref] pub ReferenceParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct CodeLensRequest(pub RequestId, #[deref] pub CodeLensParams);

pub fn dispatch_request(world: &mut World, r: Request) -> anyhow::Result<()> {
	use lsp_types::request::{
		CodeLensRequest as LspCodeLensRequest, DocumentSymbolRequest as LspDocumentSymbolsRequest,
		GotoDefinition, HoverRequest as LspHoverRequest, References, Request as _,
		SemanticTokensFullDeltaRequest as LspSemanticTokensDeltaRequest,
		SemanticTokensFullRequest as LspSemanticTokensFullRequest,
		SemanticTokensRangeRequest as LspSemanticTokensRangeRequest,
	};
	use SemanticTokensRequest::*;

	if let Some(uri) = r.params.uri() {
		eprintln!("[Request] {} : {uri}", r.method);
	} else {
		eprintln!("[Request] {}", r.method);
	}

	match &r.method[..] {
		LspHoverRequest::METHOD => {
			let (id, params) = r.extract(LspHoverRequest::METHOD)?;
			world.send_event(HoverRequest(id, params));
		}
		LspSemanticTokensFullRequest::METHOD => {
			let (id, params) = r.extract(LspSemanticTokensFullRequest::METHOD)?;
			world.send_event(Full(SemanticTokensFullRequest(id, params)));
		}
		LspSemanticTokensDeltaRequest::METHOD => {
			let (id, params) = r.extract(LspSemanticTokensDeltaRequest::METHOD)?;
			world.send_event(Delta(SemanticTokensDeltaRequest(id, params)));
		}
		LspSemanticTokensRangeRequest::METHOD => {
			let (id, params) = r.extract(LspSemanticTokensRangeRequest::METHOD)?;
			world.send_event(Range(SemanticTokensRangeRequest(id, params)));
		}
		LspDocumentSymbolsRequest::METHOD => {
			let (id, params) = r.extract(LspDocumentSymbolsRequest::METHOD)?;
			world.send_event(DocumentSymbolsRequest(id, params));
		}
		GotoDefinition::METHOD => {
			let (id, params) = r.extract(GotoDefinition::METHOD)?;
			world.send_event(GotoDefinitionRequest(id, params));
		}
		DebugAst::METHOD => {
			let (id, params) = r.extract(DebugAst::METHOD)?;
			world.send_event(DebugAstRequest(id, params));
		}
		DebugTokens::METHOD => {
			let (id, params) = r.extract(DebugTokens::METHOD)?;
			world.send_event(DebugTokensRequest(id, params));
		}
		References::METHOD => {
			let (id, params) = r.extract(References::METHOD)?;
			world.send_event(ReferencesRequest(id, params));
		}
		LspCodeLensRequest::METHOD => {
			let (id, params) = r.extract(LspCodeLensRequest::METHOD)?;
			world.send_event(CodeLensRequest(id, params));
		}
		other => {
			return Err(anyhow::anyhow!("Request method not handled: {other}"));
		}
	}

	Ok(())
}

pub trait LspRequest {
	fn id(&self) -> RequestId;
}

impl LspRequest for HoverRequest {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

impl LspRequest for SemanticTokensRequest {
	fn id(&self) -> RequestId {
		match self {
			SemanticTokensRequest::Full(inner) => inner.0.clone(),
			SemanticTokensRequest::Delta(inner) => inner.0.clone(),
			SemanticTokensRequest::Range(inner) => inner.0.clone(),
		}
	}
}

impl LspRequest for DocumentSymbolsRequest {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

impl LspRequest for GotoDefinitionRequest {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

impl LspRequest for DebugAstRequest {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

impl LspRequest for DebugTokensRequest {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

impl LspRequest for ReferencesRequest {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

impl LspRequest for CodeLensRequest {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

// Notification types //////////////////////////////////////////////////////////

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct DocumentOpen(pub DidOpenTextDocumentParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct DocumentChange(pub DidChangeTextDocumentParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct DocumentClose(pub DidCloseTextDocumentParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct ConfigChange(pub DidChangeConfigurationParams);

pub fn dispatch_notification(world: &mut World, n: Notification) -> anyhow::Result<()> {
	use lsp_types::notification::Notification as _;

	if let Some(uri) = n.params.uri() {
		eprintln!("[Notification] {} : {uri}", n.method);
	} else {
		eprintln!("[Notification] {}", n.method);
	}

	match &n.method[..] {
		DidOpenTextDocument::METHOD => {
			let params = n.extract(DidOpenTextDocument::METHOD)?;
			world.send_event(DocumentOpen(params));
		}
		DidChangeTextDocument::METHOD => {
			let params = n.extract(DidChangeTextDocument::METHOD)?;
			world.send_event(DocumentChange(params));
		}
		DidCloseTextDocument::METHOD => {
			let params = n.extract(DidCloseTextDocument::METHOD)?;
			world.send_event(DocumentClose(params));
		}
		DidChangeConfiguration::METHOD => {
			let params = n.extract(DidChangeConfiguration::METHOD)?;
			world.send_event(ConfigChange(params));
		}
		other => {
			return Err(anyhow::anyhow!("Notification method not handled: {other}"));
		}
	}

	Ok(())
}

trait GetUri<'a> {
	fn uri(&'a self) -> Option<&'a str>;
}

impl<'a> GetUri<'a> for json::Value {
	fn uri(&'a self) -> Option<&'a str> {
		let json::Value::Object(obj) = self else {
			return None;
		};
		let Some(json::Value::Object(doc)) = obj.get("textDocument") else {
			return None;
		};

		doc.get("uri").and_then(|uri| {
			if let json::Value::String(uri) = uri {
				Some(uri.as_str())
			} else {
				None
			}
		})
	}
}
