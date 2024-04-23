use bevy::{app::Plugin, ecs::event::Event, prelude::App};
use lsp_server::RequestId;
use lsp_types::{
	notification::{
		DidChangeConfiguration, DidChangeTextDocument, DidCloseTextDocument, DidOpenTextDocument,
	},
	request::{
		CodeLensRequest, DocumentSymbolRequest, GotoDefinition, HoverRequest, References,
		SemanticTokensFullRequest,
	},
	CodeLensParams, DidChangeConfigurationParams, DidChangeTextDocumentParams,
	DidCloseTextDocumentParams, DidOpenTextDocumentParams, DocumentSymbolParams,
	GotoDefinitionParams, HoverParams, ReferenceParams, SemanticTokensParams, Url,
};

use crate::lsp_extensions::{DebugAst, DebugDocumentParams, DebugTokens};

pub struct EventsPlugin;

impl Plugin for EventsPlugin {
	fn build(&self, app: &mut App) {
		app.add_event::<LspRequest>();
		app.add_event::<LspNotification>();
	}
}

// TODO: Split these into separate event types
#[derive(Event, Clone, Debug)]
pub enum LspRequest {
	Hover(RequestId, HoverParams),
	SemanticTokens(RequestId, SemanticTokensParams),
	DocumentSymbols(RequestId, DocumentSymbolParams),
	GotoDefinition(RequestId, GotoDefinitionParams),
	DebugAst(RequestId, DebugDocumentParams),
	DebugTokens(RequestId, DebugDocumentParams),
	References(RequestId, ReferenceParams),
	CodeLens(RequestId, CodeLensParams),
}

// TODO: Split these into separate event types
#[derive(Event, Clone, Debug)]
pub enum LspNotification {
	DocumentOpen(DidOpenTextDocumentParams),
	DocumentChange(DidChangeTextDocumentParams),
	DocumentClose(DidCloseTextDocumentParams),
	ConfigChange(DidChangeConfigurationParams),
}

macro_rules! from_request {
	($request:ident, { $($msg_type:ident => $variant:ident),*$(,)? }) => {
		match &$request.method[..] {
			$(<$msg_type as ::lsp_types::request::Request>::METHOD => {
				let (id, params) = $request.extract(
					<$msg_type as ::lsp_types::request::Request>::METHOD,
				)?;
				eprintln!("[Request] {}", <$msg_type as ::lsp_types::request::Request>::METHOD);

				Ok(LspRequest::$variant(id, params))
			})*
			_ => Err($request.anyhow())
		}
	}
}

macro_rules! from_notification {
	($notification:ident, { $($msg_type:ident => $variant:ident),*$(,)? }) => {
		match &$notification.method[..] {
			$(<$msg_type as ::lsp_types::notification::Notification>::METHOD => {
				let params = $notification.extract(
					<$msg_type as ::lsp_types::notification::Notification>::METHOD,
				)?;
				if let Some(uri) = GetUri::uri(&params) {
					eprintln!(
						"[Notification] {} : {}",
						<$msg_type as ::lsp_types::notification::Notification>::METHOD,
						uri,
					);
				} else {
					eprintln!(
						"[Notification] {}",
						<$msg_type as ::lsp_types::notification::Notification>::METHOD,
					);
				}

				Ok(LspNotification::$variant(params))
			})*
			_ => Err($notification.anyhow())
		}
	}
}

impl TryFrom<lsp_server::Request> for LspRequest {
	type Error = anyhow::Error;

	fn try_from(value: lsp_server::Request) -> Result<Self, Self::Error> {
		from_request!(value, {
			HoverRequest => Hover,
			SemanticTokensFullRequest => SemanticTokens,
			DocumentSymbolRequest => DocumentSymbols,
			GotoDefinition => GotoDefinition,
			DebugAst => DebugAst,
			DebugTokens => DebugTokens,
			References => References,
			CodeLensRequest => CodeLens,
		})
	}
}

impl TryFrom<lsp_server::Notification> for LspNotification {
	type Error = anyhow::Error;

	fn try_from(value: lsp_server::Notification) -> Result<Self, Self::Error> {
		from_notification!(value, {
			DidOpenTextDocument => DocumentOpen,
			DidChangeTextDocument => DocumentChange,
			DidCloseTextDocument => DocumentClose,
			DidChangeConfiguration => ConfigChange,
		})
	}
}

trait GetUri<'a> {
	fn uri(&'a self) -> Option<&'a Url>;
}

impl<'a> GetUri<'a> for DidOpenTextDocumentParams {
	fn uri(&'a self) -> Option<&'a Url> {
		Some(&self.text_document.uri)
	}
}

impl<'a> GetUri<'a> for DidChangeTextDocumentParams {
	fn uri(&'a self) -> Option<&'a Url> {
		Some(&self.text_document.uri)
	}
}

impl<'a> GetUri<'a> for DidCloseTextDocumentParams {
	fn uri(&'a self) -> Option<&'a Url> {
		Some(&self.text_document.uri)
	}
}

impl<'a> GetUri<'a> for DidChangeConfigurationParams {
	fn uri(&'a self) -> Option<&'a Url> {
		None
	}
}

trait Anyhow {
	fn anyhow(&self) -> anyhow::Error;
}

impl Anyhow for lsp_server::Request {
	fn anyhow(&self) -> anyhow::Error {
		anyhow::anyhow!("No event handler for request: {}", self.method)
	}
}

impl Anyhow for lsp_server::Notification {
	fn anyhow(&self) -> anyhow::Error {
		anyhow::anyhow!("No event handler for request: {}", self.method)
	}
}
