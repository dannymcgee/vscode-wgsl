use lsp_server::RequestId;

use super::{
	request::{
		CodeLens, DebugAst, DebugTokens, DocumentSymbols, GotoDefinition, Hover, References,
		SemanticTokens,
	},
	Response,
};

pub trait HasRequestId {
	fn id(&self) -> RequestId;
}

impl HasRequestId for Hover {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

impl HasRequestId for SemanticTokens {
	fn id(&self) -> RequestId {
		match self {
			SemanticTokens::Full(inner) => inner.0.clone(),
			SemanticTokens::Delta(inner) => inner.0.clone(),
			SemanticTokens::Range(inner) => inner.0.clone(),
		}
	}
}

impl HasRequestId for DocumentSymbols {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

impl HasRequestId for GotoDefinition {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

impl HasRequestId for DebugAst {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

impl HasRequestId for DebugTokens {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

impl HasRequestId for References {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

impl HasRequestId for CodeLens {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}

impl HasRequestId for Response {
	fn id(&self) -> RequestId {
		self.0.clone()
	}
}
