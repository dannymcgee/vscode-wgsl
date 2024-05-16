use core::fmt;

use bevy_ecs::{
	bundle::Bundle,
	event::Events,
	system::{Commands, Res, ResMut},
};
use bevy_utils::HashMap;
use gramatika::{ArcStr, SpannedError, Token as _};
use lsp_types::Url;
use parser::{ParseResult, ParseStream, ParseStreamer, SyntaxTree, TokenKind};
use ropey::Rope;

use crate::{
	config::Config,
	ipc::notify,
	pre::{self, PruneResult},
	references::TokenReferences,
	utils::Canonicalize,
};

use super::{
	DocumentUri, DocumentsMap, ImportedSymbols, InactiveRanges, ModulePathsMap, ParseErrors,
	PendingPreprocessing, PendingReads, PruneErrors, ReplacementErrors, SourceReplacements,
	WgslAst, WgslComments, WgslPrunedSource, WgslRope, WgslScopes, WgslSource, WgslSourceMap,
	WgslTokens,
};

#[derive(Bundle)]
pub struct WgslDocumentBundle {
	pub uri: DocumentUri,
	pub source: WgslSource,
	pub tokens: WgslTokens,
	pub comments: WgslComments,
	pub errors: ParseErrors,
	pub ast: WgslAst,
	pub rope: WgslRope,
	pub scopes: WgslScopes,
	pub token_refs: TokenReferences,
	pub inactive_ranges: InactiveRanges,
}

#[derive(Debug, Clone)]
pub enum IntakeError {
	NeedsPreprocessing(Url, ArcStr, Vec<SpannedError>),
}

impl fmt::Display for IntakeError {
	fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
		match self {
			IntakeError::NeedsPreprocessing(_, _, errors) => {
				for error in errors {
					write!(f, "{error}")?;
				}
			}
		}

		Ok(())
	}
}

impl std::error::Error for IntakeError {}

type BundleResult = Result<WgslDocumentBundle, IntakeError>;

impl WgslDocumentBundle {
	pub fn new<S: Into<ArcStr>>(source: S, uri: Url) -> BundleResult {
		let (
			ast,
			ParseResult {
				source,
				tokens,
				comments,
				errors,
			},
		) = super::parse(source);

		if !errors.is_empty()
			&& tokens
				.iter()
				.any(|token| matches!(token.kind(), TokenKind::Pragma))
		{
			return Err(IntakeError::NeedsPreprocessing(uri, source, errors));
		}

		let rope = Rope::from_str(&source);
		let scopes = parser::scopes::build(&ast);

		Ok(Self {
			uri: uri.into(),
			source: source.into(),
			tokens: tokens.into(),
			comments: comments.into(),
			errors: errors.into(),
			ast: ast.into(),
			rope: rope.into(),
			scopes: scopes.into(),
			token_refs: TokenReferences::default(),
			inactive_ranges: InactiveRanges::default(),
		})
	}
}

pub(super) fn read_documents(
	mut cmd: Commands,
	mut r_pending_reads: ResMut<PendingReads>,
	mut r_pending_prepro: ResMut<PendingPreprocessing>,
	mut r_documents: ResMut<DocumentsMap>,
	mut r_module_paths: ResMut<ModulePathsMap>,
	r_config: Option<Res<Config>>,
	mut e_doc_reads: ResMut<Events<notify::DocumentOpen>>,
) {
	for event in e_doc_reads.drain() {
		let source = event.0.text_document.text;
		let uri = event.0.text_document.uri;

		let canon_uri = uri.clone().into_canonical();
		if r_pending_reads.contains(&canon_uri) {
			r_pending_reads.remove(&canon_uri);
		}

		match WgslDocumentBundle::new(source, uri) {
			Ok(bundle) => {
				spawn_bundle(bundle, &mut cmd, &mut r_documents, &mut r_module_paths);
			}
			Err(IntakeError::NeedsPreprocessing(uri, source, _)) => {
				eprintln!("  Needs preprocessing: {uri}");
				if let Some(config) = r_config.as_ref() {
					let defs = &config.preprocessor.global_shader_defs;

					spawn_preprocessed(
						uri,
						source,
						&mut cmd,
						&mut r_documents,
						&mut r_module_paths,
						defs,
					);
				} else {
					r_pending_prepro.insert(uri, source);
				}
			}
		}
	}
}

pub(super) fn preprocess_pending(
	mut cmd: Commands,
	mut r_pending_prepro: ResMut<PendingPreprocessing>,
	mut r_documents: ResMut<DocumentsMap>,
	mut r_module_paths: ResMut<ModulePathsMap>,
	r_config: Res<Config>,
) {
	for (uri, source) in r_pending_prepro.drain() {
		let defs = &r_config.preprocessor.global_shader_defs;

		spawn_preprocessed(
			uri,
			source,
			&mut cmd,
			&mut r_documents,
			&mut r_module_paths,
			defs,
		);
	}
}

fn spawn_preprocessed(
	uri: Url,
	source: ArcStr,
	cmd: &mut Commands,
	documents: &mut DocumentsMap,
	module_paths: &mut ModulePathsMap,
	defs: &HashMap<String, String>,
) {
	let PruneResult {
		original,
		pruned,
		source_map,
		inactive_spans,
		prune_errors,
		replacements,
		replacement_errors,
	} = pre::prune(&uri, source, defs);

	let mut parser = ParseStream::from(&pruned);
	let tree = parser.parse::<SyntaxTree>().unwrap();

	let ParseResult {
		comments,
		tokens,
		errors: parse_errors,
		source: pruned_source,
	} = parser.into_inner();

	let scopes = parser::scopes::build(&tree);

	if let Some(import_path_decl) = super::find_import_path_decl(&tree) {
		super::register_module_path(module_paths, import_path_decl, &uri);
	}

	let imported_symbols = super::collect_imported_symbols(&tree);
	let entity = cmd
		.spawn((
			DocumentUri(uri.clone()),
			WgslRope::from(Rope::from_str(&original)),
			WgslSource(original),
			WgslPrunedSource(pruned_source),
			WgslSourceMap(source_map),
			WgslTokens(tokens),
			WgslComments(comments),
			ParseErrors(parse_errors),
			PruneErrors(prune_errors),
			SourceReplacements(replacements),
			ReplacementErrors(replacement_errors),
			WgslAst(tree),
			WgslScopes(scopes),
			TokenReferences::default(),
			InactiveRanges(inactive_spans),
		))
		.id();

	if let Some(imported_symbols) = imported_symbols {
		cmd.entity(entity).insert(ImportedSymbols(imported_symbols));
	}

	documents.insert(uri, entity);
}

fn spawn_bundle(
	bundle: WgslDocumentBundle,
	cmd: &mut Commands,
	documents: &mut DocumentsMap,
	module_paths: &mut ModulePathsMap,
) {
	if let Some(import_path_decl) = super::find_import_path_decl(&bundle.ast) {
		super::register_module_path(module_paths, import_path_decl, &bundle.uri);
	}

	let uri = bundle.uri.0.clone();
	let imported_symbols = super::collect_imported_symbols(&bundle.ast);

	let entity = cmd.spawn(bundle).id();

	if let Some(imported_symbols) = imported_symbols {
		cmd.entity(entity).insert(ImportedSymbols(imported_symbols));
	}

	documents.insert(uri, entity);
}
