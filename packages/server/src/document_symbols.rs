use anyhow::bail;
use bevy_app::{App, Plugin, PostUpdate};
use bevy_ecs::{
	event::EventReader,
	system::{IntoSystem, Query, Res},
};
use itertools::Itertools;
use lsp_server::{ErrorCode, Message, Response, ResponseError};
use lsp_types::{DocumentSymbol, DocumentSymbolResponse, Range, SymbolKind, SymbolTag};
use parser::{
	decl::{Decl, FieldDecl, FunctionDecl, StructBody, StructDecl, VarDecl},
	utils::ToRange,
	Spanned, SyntaxTree,
};

use crate::{
	documents::{DocumentsMap, WgslAst},
	ipc::{request, HasRequestId, Ipc},
	utils,
};

pub struct DocumentSymbolsPlugin;

impl Plugin for DocumentSymbolsPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(PostUpdate, handle_requests.map(utils::log_error));
	}
}

fn handle_requests(
	r_ipc: Res<Ipc>,
	r_docs: Res<DocumentsMap>,
	mut er_requests: EventReader<request::DocumentSymbols>,
	q_ast: Query<&WgslAst>,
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
		let symbols = ast.into_symbols();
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
	fn into_symbols(self) -> Vec<DocumentSymbol>;
}

trait AsSymbol {
	fn as_symbol(&self) -> Option<DocumentSymbol>;
}

trait Detail {
	fn detail(&self) -> Option<String>;
}

impl IntoSymbols for &SyntaxTree {
	fn into_symbols(self) -> Vec<DocumentSymbol> {
		self.inner
			.iter()
			.filter_map(|decl| decl.as_symbol())
			.collect()
	}
}

impl IntoSymbols for &StructBody {
	fn into_symbols(self) -> Vec<DocumentSymbol> {
		self.fields
			.iter()
			.map(|field| {
				let Decl::Field(field) = field else {
					unreachable!();
				};
				DocumentSymbolBuilder::new()
					.kind(SymbolKind::FIELD)
					.name(&field.name)
					.detail(Some(&field.ty))
					.range(field.span().to_range())
					.selection_range(field.name.span().to_range())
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
	fn as_symbol(&self) -> Option<DocumentSymbol> {
		use Decl::*;

		let ident = self.name();
		let builder = DocumentSymbolBuilder::new()
			.name(ident)
			.range(self.span().to_range())
			.selection_range(ident.span().to_range());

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
					.children(inner.body.into_symbols())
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
