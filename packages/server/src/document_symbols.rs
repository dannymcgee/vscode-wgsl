use bevy_app::{App, Plugin, PostUpdate, Update};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{
	event::{EventReader, EventWriter, Events},
	schedule::IntoSystemConfigs,
	system::{IntoSystem, Query, Res, ResMut, Resource},
};
use bevy_utils::HashMap;
use itertools::Itertools;
use lsp_server::{ErrorCode, Message, RequestId, Response, ResponseError};
use lsp_types::{DocumentSymbol, DocumentSymbolResponse, Range, SymbolKind, SymbolTag};
use parser::{
	decl::{Decl, FieldDecl, FunctionDecl, StructBody, StructDecl, VarDecl},
	utils::ToRange,
	Spanned, SyntaxTree,
};

use crate::{
	documents::{
		DocumentIntakeSystem, DocumentsMap, PendingPreprocessing, PendingReads, WgslAst,
		WgslSourceMap,
	},
	ipc::{request, HasRequestId, Ipc},
	utils,
};

pub struct DocumentSymbolsPlugin;

impl Plugin for DocumentSymbolsPlugin {
	fn build(&self, app: &mut App) {
		app.insert_resource(PendingEvents::default());
		app.add_systems(
			Update,
			(queue_events, dequeue_events).after(DocumentIntakeSystem),
		);
		app.add_systems(PostUpdate, handle_requests.map(utils::log_error));
	}
}

#[derive(Resource, Default, Deref, DerefMut)]
struct PendingEvents(HashMap<RequestId, request::DocumentSymbols>);

fn queue_events(
	r_pending_reads: Res<PendingReads>,
	r_pending_prepro: Res<PendingPreprocessing>,
	mut er_requests: ResMut<Events<request::DocumentSymbols>>,
	mut r_pending_events: ResMut<PendingEvents>,
) {
	if !r_pending_reads.is_empty() || !r_pending_prepro.is_empty() {
		for request in er_requests.drain() {
			r_pending_events.insert(request.id(), request);
		}
	}
}

fn dequeue_events(
	r_pending_reads: Res<PendingReads>,
	r_pending_prepro: Res<PendingPreprocessing>,
	mut ew_requests: EventWriter<request::DocumentSymbols>,
	mut r_pending_events: ResMut<PendingEvents>,
) {
	if r_pending_reads.is_empty() && r_pending_prepro.is_empty() && !r_pending_events.is_empty() {
		let pending_ids = r_pending_events.keys().cloned().collect_vec();
		for id in pending_ids {
			let request = r_pending_events.remove(&id).unwrap();
			ew_requests.send(request);
		}
	}
}

fn handle_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	mut er_requests: EventReader<request::DocumentSymbols>,
	q_ast: Query<&WgslAst>,
	q_source_maps: Query<&WgslSourceMap>,
) -> anyhow::Result<()> {
	for request in er_requests.read() {
		let uri = &request.text_document.uri;
		let Some(&entity) = r_docs.get(uri) else {
			r_ipc.send(Message::Response(Response {
				id: request.id(),
				result: None,
				error: Some(ResponseError {
					code: ErrorCode::InternalError as _,
					message: format!("Failed to parse document: {uri}"),
					data: None,
				}),
			}))?;

			return Ok(());
		};

		let ast = q_ast.get(entity)?;
		let source_map = q_source_maps.get(entity).ok();

		let symbols = ast.into_symbols(source_map);
		let response = DocumentSymbolResponse::Nested(symbols);

		let result = Some(serde_json::to_value(response)?);

		r_ipc.send(Message::Response(Response {
			id: request.id(),
			result,
			// TODO: Convert the potential `Err`s here into a `ResponseError`
			error: None,
		}))?;
	}

	Ok(())
}

trait IntoSymbols {
	fn into_symbols(self, source_map: Option<&WgslSourceMap>) -> Vec<DocumentSymbol>;
}

trait AsSymbol {
	fn as_symbol(&self, source_map: Option<&WgslSourceMap>) -> Option<DocumentSymbol>;
}

trait Detail {
	fn detail(&self) -> Option<String>;
}

impl IntoSymbols for &SyntaxTree {
	fn into_symbols(self, source_map: Option<&WgslSourceMap>) -> Vec<DocumentSymbol> {
		self.inner
			.iter()
			.filter_map(|decl| decl.as_symbol(source_map))
			.collect()
	}
}

impl IntoSymbols for &StructBody {
	fn into_symbols(self, source_map: Option<&WgslSourceMap>) -> Vec<DocumentSymbol> {
		self.fields
			.iter()
			.map(|field| {
				let Decl::Field(field) = field else {
					unreachable!();
				};

				let dest_field_span = field.span();
				let src_field_span = source_map
					.and_then(|map| map.to_src(dest_field_span))
					.unwrap_or(dest_field_span);

				let dest_name_span = field.name.span();
				let src_name_span = source_map
					.and_then(|map| map.to_src(dest_name_span))
					.unwrap_or(dest_name_span);

				DocumentSymbolBuilder::new()
					.kind(SymbolKind::FIELD)
					.name(&field.name)
					.detail(Some(&field.ty))
					.range(src_field_span.to_range())
					.selection_range(src_name_span.to_range())
					.build()
			})
			.collect()
	}
}

impl Detail for &VarDecl {
	fn detail(&self) -> Option<String> {
		let attr_detail = self.attributes.as_ref();
		let type_detail = self.ty.as_ref().map(|ty| ty.to_string());
		let combine = |a, b| std::format!("{} {}", a, b);

		attr_detail
			.and_then(|attr| type_detail.as_ref().map(|ty| combine(attr, ty)))
			.or(type_detail)
	}
}

impl Detail for &StructDecl {
	fn detail(&self) -> Option<String> {
		self.attributes
			.as_ref()
			.map(|attributes| attributes.to_string())
	}
}

impl Detail for &FieldDecl {
	fn detail(&self) -> Option<String> {
		self.attributes
			.as_ref()
			.map(|attr| std::format!("{} {}", attr, self.ty))
			.or_else(|| Some(self.ty.to_string()))
	}
}

impl Detail for &FunctionDecl {
	fn detail(&self) -> Option<String> {
		let params = self
			.params
			.iter()
			.map(|param| {
				if let Decl::Param(param) = param {
					std::format!("{}: {}", param.name, param.ty)
				} else {
					unreachable!()
				}
			})
			.join(", ");

		let return_ty = if let Some(return_ty) = self.return_ty.as_ref() {
			std::format!(" -> {}", return_ty)
		} else {
			"".into()
		};

		let sig_detail = std::format!("fn ({}){}", params, return_ty);

		self.attributes
			.as_ref()
			.map(|attr| std::format!("{} {}", attr, sig_detail))
			.or(Some(sig_detail))
	}
}

impl AsSymbol for Decl {
	fn as_symbol(&self, source_map: Option<&WgslSourceMap>) -> Option<DocumentSymbol> {
		use Decl::*;

		let ident = self.name();

		let dest_decl_span = self.span();
		let src_decl_span = source_map
			.and_then(|map| map.to_src(dest_decl_span))
			.unwrap_or(dest_decl_span);

		let dest_ident_span = ident.span();
		let src_ident_span = source_map
			.and_then(|map| map.to_src(dest_ident_span))
			.unwrap_or(dest_ident_span);

		let builder = DocumentSymbolBuilder::new()
			.name(ident)
			.range(src_decl_span.to_range())
			.selection_range(src_ident_span.to_range());

		match self {
			Var(ref inner) => Some(
				builder
					.kind(SymbolKind::VARIABLE)
					.detail(inner.detail())
					.build(),
			),
			Const(ref inner) => Some(
				builder
					.kind(SymbolKind::CONSTANT)
					.detail(inner.detail())
					.build(),
			),
			TypeAlias(ref inner) => Some(
				builder
					.kind(SymbolKind::TYPE_PARAMETER)
					.detail(Some(&inner.value))
					.build(),
			),
			Struct(ref inner) => Some(
				builder
					.kind(SymbolKind::STRUCT)
					.detail(inner.detail())
					.children(inner.body.into_symbols(source_map))
					.build(),
			),
			Function(ref inner) => Some(
				builder
					.kind(SymbolKind::FUNCTION)
					.detail(inner.detail())
					.build(),
			),
			_ => None,
		}
	}
}

#[derive(Debug, Default)]
struct DocumentSymbolBuilder {
	kind: Option<SymbolKind>,
	name: Option<String>,
	range: Option<Range>,
	selection_range: Option<Range>,
	detail: Option<String>,
	tags: Option<Vec<SymbolTag>>,
	children: Option<Vec<DocumentSymbol>>,
}

impl DocumentSymbolBuilder {
	fn new() -> Self {
		Self::default()
	}

	fn kind(mut self, kind: SymbolKind) -> Self {
		self.kind = Some(kind);
		self
	}

	fn name<S>(mut self, name: S) -> Self
	where S: ToString {
		self.name = Some(name.to_string());
		self
	}

	fn range(mut self, range: Range) -> Self {
		self.range = Some(range);
		self
	}

	fn selection_range(mut self, range: Range) -> Self {
		self.selection_range = Some(range);
		self
	}

	fn detail<S>(mut self, detail: Option<S>) -> Self
	where S: ToString {
		self.detail = detail.map(|inner| inner.to_string());
		self
	}

	#[allow(dead_code)]
	fn tags(mut self, tags: Vec<SymbolTag>) -> Self {
		self.tags = Some(tags);
		self
	}

	fn children(mut self, children: Vec<DocumentSymbol>) -> Self {
		self.children = Some(children);
		self
	}

	fn build(self) -> DocumentSymbol {
		if self.kind.is_none() {
			panic!("`kind` field not initialized!");
		}
		if self.name.is_none() {
			panic!("`name` field not initialized!");
		}
		if self.range.is_none() {
			panic!("`range` field not initialized!");
		}
		if self.selection_range.is_none() {
			panic!("`selection_range` field not initialized!");
		}

		self.into()
	}
}

// FIXME: impl TryFrom instead and lose the panicky `DocumentSymbolBuilder::build` method
#[allow(deprecated)]
impl From<DocumentSymbolBuilder> for DocumentSymbol {
	fn from(partial: DocumentSymbolBuilder) -> Self {
		Self {
			kind: partial.kind.unwrap(),
			name: partial.name.unwrap(),
			range: partial.range.unwrap(),
			selection_range: partial.selection_range.unwrap(),
			detail: partial.detail,
			tags: partial.tags,
			deprecated: None,
			children: partial.children,
		}
	}
}
