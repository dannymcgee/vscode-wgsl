use lsp_types::{notification::Notification, request::Request, TextDocumentIdentifier, Url};
use serde::{Deserialize, Serialize};

#[derive(Deserialize, Serialize, Debug)]
#[serde(rename_all = "camelCase")]
pub struct UnreadDependencyParams {
	pub dependency: Url,
	pub dependant: Url,
}

#[allow(unused)] // TODO
pub enum UnreadDependency {}
impl Notification for UnreadDependency {
	type Params = UnreadDependencyParams;
	const METHOD: &'static str = "wgsl/unreadDependency";
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct DebugDocumentParams {
	pub text_document: TextDocumentIdentifier,
}

pub enum DebugAstRequest {}
impl Request for DebugAstRequest {
	type Params = DebugDocumentParams;
	type Result = String;
	const METHOD: &'static str = "wgsl/debugAst";
}

pub enum DebugTokensRequest {}
impl Request for DebugTokensRequest {
	type Params = DebugDocumentParams;
	type Result = String;
	const METHOD: &'static str = "wgsl/debugTokens";
}
