use core::fmt;
use std::sync::Arc;

use bevy_ecs::{
	bundle::Bundle,
	event::Events,
	system::{Commands, In, Res, ResMut},
};
use bevy_utils::{smallvec::SmallVec, HashMap};
use gramatika::{ArcStr, SpannedError, Substr, Token as _};
use lsp_types::Url;
use parser::{
	decl::{Decl, ImportPathDecl},
	ParseResult, TokenKind,
};
use ropey::Rope;

use crate::{config::Config, ipc::notify, references::TokenReferences, utils::Canonicalize};

use super::{
	DocumentUri, DocumentsMap, ImportedSymbols, InactiveRanges, ModulePathsMap, ParseErrors,
	PendingPreprocessing, PendingReads, WgslAst, WgslComments, WgslRope, WgslScopes, WgslSource,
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

type Bundles = SmallVec<[WgslDocumentBundle; 1]>;

pub(super) fn read_documents(
	mut r_pending_reads: ResMut<PendingReads>,
	mut e_doc_reads: ResMut<Events<notify::DocumentOpen>>,
	r_config: Option<Res<Config>>,
	mut r_pending_prepro: ResMut<PendingPreprocessing>,
) -> Bundles {
	e_doc_reads
		.drain()
		.filter_map(|event| {
			let source = event.0.text_document.text;
			let uri = event.0.text_document.uri;

			let canon_uri = uri.clone().into_canonical();
			if r_pending_reads.contains(&canon_uri) {
				r_pending_reads.remove(&canon_uri);
			}

			match WgslDocumentBundle::new(source, uri) {
				Ok(bundle) => Some(bundle),
				Err(IntakeError::NeedsPreprocessing(uri, source, _)) => {
					eprintln!("  Needs preprocessing: {uri}");
					match r_config.as_ref() {
						Some(config) => match crate::pre::process(
							&uri,
							source,
							&config.preprocessor.global_shader_defs,
						) {
							Ok((
								source,
								_pruned_source,
								tokens,
								comments,
								errors,
								inactive_ranges,
								scopes,
								tree,
							)) => Some(WgslDocumentBundle {
								comments: comments.into(),
								errors: errors.into(),
								tokens: tokens.into(),
								uri: uri.into(),
								rope: Rope::from_str(&source).into(),
								source: source.into(),
								scopes: scopes.into(),
								ast: tree.into(),
								token_refs: Default::default(),
								inactive_ranges: inactive_ranges.into(),
							}),
							Err(error) => {
								eprintln!("  Preprocessing error in {uri}:\n{error}");
								None
							}
						},
						None => {
							r_pending_prepro.insert(uri, source);
							None
						}
					}
				}
			}
		})
		.collect()
}

pub(super) fn preprocess_pending(
	mut r_pending_prepro: ResMut<PendingPreprocessing>,
	r_config: Res<Config>,
) -> Bundles {
	let result = r_pending_prepro
		.iter()
		.filter_map(|(uri, source)| {
			match crate::pre::process(
				uri,
				source.clone(),
				&r_config.preprocessor.global_shader_defs,
			) {
				Ok((
					source,
					_pruned_source,
					tokens,
					comments,
					errors,
					inactive_ranges,
					scopes,
					tree,
				)) => Some(WgslDocumentBundle {
					comments: comments.into(),
					errors: errors.into(),
					tokens: tokens.into(),
					uri: uri.clone().into(),
					rope: Rope::from_str(&source).into(),
					source: source.into(),
					scopes: scopes.into(),
					ast: tree.into(),
					token_refs: Default::default(),
					inactive_ranges: inactive_ranges.into(),
				}),
				Err(error) => {
					eprintln!("  Preprocessing error in {uri}:\n{error}");
					None
				}
			}
		})
		.collect();

	r_pending_prepro.clear();

	result
}

pub(super) fn process_documents(
	In(bundles): In<Bundles>,
	mut cmd: Commands,
	mut r_documents: ResMut<DocumentsMap>,
	mut r_module_paths: ResMut<ModulePathsMap>,
) {
	for bundle in bundles.into_iter() {
		let uri = bundle.uri.as_ref();
		eprintln!("  Parsed document: {uri}");

		if let Some(import_path_decl) = find_import_path_decl(&bundle.ast) {
			register_module_path(&mut r_module_paths, import_path_decl, &bundle.uri);
		}

		let uri = bundle.uri.0.clone();
		let entity = match collect_imported_symbols(&bundle.ast) {
			Some(symbols) => cmd.spawn((bundle, ImportedSymbols(symbols))).id(),
			None => cmd.spawn(bundle).id(),
		};

		r_documents.insert(uri, entity);
	}
}

pub(super) fn find_import_path_decl(ast: &WgslAst) -> Option<&ImportPathDecl> {
	ast.inner.iter().find_map(|decl| match decl {
		Decl::ImportPath(decl) => Some(decl),
		_ => None,
	})
}

fn register_module_path(map: &mut ModulePathsMap, import_path_decl: &ImportPathDecl, uri: &Url) {
	let module_path = import_path_decl
		.qualified_path()
		.iter()
		.map(|token| {
			let (substr, _) = token.as_inner();
			substr
		})
		.collect();

	map.insert(module_path, uri.clone());

	eprintln!(
		"  Module paths updated: `{}` -> {}",
		import_path_decl.qualified_name(),
		uri
	);
}

fn collect_imported_symbols(ast: &WgslAst) -> Option<HashMap<Substr, Arc<[Substr]>>> {
	let result = ast
		.inner
		.iter()
		.filter_map(|decl| match decl {
			Decl::Import(decl) => Some(decl),
			_ => None,
		})
		.flat_map(|decl| {
			decl.build_imported_symbols().into_iter().map(|symbol| {
				let key = symbol.local_binding.lexeme();
				let value = symbol
					.qualified_path
					.iter()
					.map(|token| token.lexeme())
					.collect::<Arc<[Substr]>>();

				(key, value)
			})
		})
		.collect::<HashMap<_, _>>();

	if result.is_empty() {
		None
	} else {
		Some(result)
	}
}
