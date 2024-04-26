use bevy::utils::default;
use lsp_types::{
	CodeLensOptions, DocumentSymbolOptions, HoverProviderCapability, OneOf,
	SemanticTokensFullOptions, SemanticTokensOptions, SemanticTokensServerCapabilities,
	ServerCapabilities, TextDocumentSyncCapability, TextDocumentSyncKind, WorkDoneProgressOptions,
};

use crate::semantic_tokens;

pub fn define() -> ServerCapabilities {
	ServerCapabilities {
		text_document_sync: Some(TextDocumentSyncCapability::Kind(
			TextDocumentSyncKind::INCREMENTAL,
		)),
		code_lens_provider: Some(CodeLensOptions {
			resolve_provider: Some(false),
		}),
		definition_provider: Some(OneOf::Left(true)),
		document_symbol_provider: Some(OneOf::Right(DocumentSymbolOptions {
			label: None,
			work_done_progress_options: WorkDoneProgressOptions::default(),
		})),
		hover_provider: Some(HoverProviderCapability::Simple(true)),
		references_provider: Some(OneOf::Left(true)),
		semantic_tokens_provider: Some(SemanticTokensServerCapabilities::SemanticTokensOptions(
			SemanticTokensOptions {
				full: Some(SemanticTokensFullOptions::Bool(true)),
				range: None,
				legend: semantic_tokens::legend(),
				..default()
			},
		)),
		..default()
	}
}
