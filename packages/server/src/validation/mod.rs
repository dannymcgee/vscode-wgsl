use std::sync::Arc;

use bevy_app::{App, Plugin, PostUpdate};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{
	component::Component,
	entity::Entity,
	query::Changed,
	schedule::{common_conditions::resource_changed, IntoSystemConfigs, SystemSet},
	system::{Commands, IntoSystem, Query, Res, ResMut, Resource},
};
use bevy_utils::HashMap;
use lsp_server::{Message, Notification};
use lsp_types::{
	notification::{Notification as _, PublishDiagnostics},
	Diagnostic, DiagnosticSeverity, DiagnosticTag, PublishDiagnosticsParams, Url,
};
use naga::valid::{Capabilities, ValidationFlags, Validator as NagaValidator};
use parser::utils::ToRange;

use crate::{
	documents::{
		DocumentUri, InactiveRanges, ParseErrors, WgslAst, WgslScopes, WgslSource, WgslTokens,
	},
	ipc::Ipc,
	utils,
};

use self::{
	builder::DiagnosticBuilder,
	conv::{ErrorKind, IntoDiagnostics},
};

mod builder;
mod conv;

pub struct DiagnosticsPlugin;

impl Plugin for DiagnosticsPlugin {
	fn build(&self, app: &mut App) {
		app.insert_resource(DiagnosticsCollection::default())
			.insert_resource(Validator::default())
			.add_systems(
				PostUpdate,
				(
					validate_documents.in_set(ValidationSystem),
					publish_diagnostics
						.map(utils::log_error)
						.run_if(resource_changed::<DiagnosticsCollection>),
				)
					.chain(),
			);
	}
}

#[derive(Resource, Clone, Debug, Default, Deref, DerefMut)]
pub struct DiagnosticsCollection(pub HashMap<Url, Vec<Diagnostic>>);

#[derive(Resource, Debug, Deref, DerefMut)]
pub struct Validator(pub NagaValidator);

#[derive(Component, Debug, Deref, DerefMut)]
pub struct NagaModule(pub Arc<naga::Module>);

#[derive(Component, Debug, Deref, DerefMut)]
pub struct NagaModuleInfo(pub Arc<naga::valid::ModuleInfo>);

#[derive(SystemSet, Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct ValidationSystem;

#[allow(clippy::type_complexity)]
fn validate_documents(
	mut cmd: Commands,
	mut r_collection: ResMut<DiagnosticsCollection>,
	mut r_validator: ResMut<Validator>,
	q_documents: Query<
		(
			Entity,
			&DocumentUri,
			&WgslSource,
			&WgslTokens,
			&WgslAst,
			&ParseErrors,
			&WgslScopes,
		),
		Changed<WgslSource>,
	>,
	q_inactive_ranges: Query<&InactiveRanges>,
) {
	for (entity, uri, source, tokens, ast, parse_errors, scopes) in q_documents.iter() {
		if let Some(entry) = r_collection.get_mut(&**uri) {
			entry.clear();
		}

		if let Ok(inactive_ranges) = q_inactive_ranges.get(entity) {
			let diags = inactive_ranges
				.iter()
				.map(|span| span.to_range())
				.map(|range| {
					DiagnosticBuilder::new(ErrorKind::Inactive)
						.range(range)
						.severity(DiagnosticSeverity::HINT)
						.tags(vec![DiagnosticTag::UNNECESSARY])
						.message("Inactive branch")
						.build()
				});

			if let Some(entry) = r_collection.get_mut(&**uri) {
				entry.extend(diags);
			} else {
				r_collection.insert((**uri).clone(), diags.collect());
			}
		}

		if !parse_errors.is_empty() {
			let diags = parse_errors.into_diagnostics(ErrorKind::Parse, &());
			if let Some(entry) = r_collection.get_mut(&**uri) {
				entry.extend(diags);
			} else {
				r_collection.insert((**uri).clone(), diags);
			}
			continue;
		}

		match naga::front::wgsl::parse_str(source) {
			Ok(module) => {
				let module = Arc::new(module);
				cmd.entity(entity).insert(NagaModule(module.clone()));

				match r_validator.validate(&module) {
					Ok(info) => {
						cmd.entity(entity).insert(NagaModuleInfo(Arc::new(info)));
					}
					Err(err) => {
						let data = &(&*module, source.0.clone(), tokens, ast, scopes);
						let diags = err.into_diagnostics(ErrorKind::NagaValidation, data);
						if let Some(entry) = r_collection.get_mut(&**uri) {
							entry.extend(diags);
						} else {
							r_collection.insert((**uri).clone(), diags);
						}
					}
				}
			}
			Err(err) => {
				let diags = err.into_diagnostics(ErrorKind::NagaParse, source);
				if let Some(entry) = r_collection.get_mut(&**uri) {
					entry.extend(diags);
				} else {
					r_collection.insert((**uri).clone(), diags);
				}
			}
		}
	}
}

fn publish_diagnostics(
	r_ipc: Res<Ipc>,
	r_collection: Res<DiagnosticsCollection>,
) -> anyhow::Result<()> {
	for (uri, diags) in r_collection.iter() {
		r_ipc.send(Message::Notification(Notification {
			method: PublishDiagnostics::METHOD.into(),
			params: serde_json::to_value(PublishDiagnosticsParams {
				diagnostics: diags.clone(),
				uri: uri.clone(),
				version: None,
			})?,
		}))?;
	}

	Ok(())
}

impl Default for Validator {
	fn default() -> Self {
		Self(NagaValidator::new(
			ValidationFlags::all(),
			Capabilities::all(),
		))
	}
}

impl<'a> IntoDiagnostics<'a> for &ParseErrors {
	type Data = ();

	fn into_diagnostics(self, kind: ErrorKind, _: &'a ()) -> Vec<Diagnostic> {
		self.iter()
			.map(|err| {
				DiagnosticBuilder::new(kind)
					.range(err.span.unwrap_or_default().to_range())
					.severity(DiagnosticSeverity::ERROR)
					.message(format!("ParseError: {}", &err.message))
					.build()
			})
			.collect()
	}
}
