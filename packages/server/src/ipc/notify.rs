use bevy_app::App;
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{event::Event, world::World};
use lsp_server::{Notification, RequestId};
use lsp_types::{
	notification::{
		Cancel, DidChangeConfiguration, DidChangeTextDocument, DidCloseTextDocument,
		DidOpenTextDocument,
	},
	CancelParams, DidChangeConfigurationParams, DidChangeTextDocumentParams,
	DidCloseTextDocumentParams, DidOpenTextDocumentParams, NumberOrString,
};

// use super::GetUri;

pub fn register_events(app: &mut App) {
	app.add_event::<DocumentOpen>()
		.add_event::<DocumentChange>()
		.add_event::<DocumentClose>()
		.add_event::<ConfigChange>()
		.add_event::<CancelRequest>();
}

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct DocumentOpen(pub DidOpenTextDocumentParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct DocumentChange(pub DidChangeTextDocumentParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct DocumentClose(pub DidCloseTextDocumentParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct ConfigChange(pub DidChangeConfigurationParams);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct CancelRequest(pub RequestId);

pub(super) fn dispatch(world: &mut World, n: Notification) -> anyhow::Result<()> {
	use lsp_types::notification::Notification as _;

	// TODO: Figure out how to do proper logging with filters and such
	// if let Some(uri) = n.params.uri() {
	// 	eprintln!("[Notification] {} : \"{uri}\"", n.method);
	// } else {
	// 	eprintln!("[Notification] {}", n.method);
	// }

	match &n.method[..] {
		DidOpenTextDocument::METHOD => {
			let params: DidOpenTextDocumentParams = n.extract(DidOpenTextDocument::METHOD)?;
			log::info!(
				"[Notification] {} : \"{}\"",
				DidOpenTextDocument::METHOD,
				&params.text_document.uri
			);
			world.send_event(DocumentOpen(params));
		}
		DidChangeTextDocument::METHOD => {
			let params: DidChangeTextDocumentParams = n.extract(DidChangeTextDocument::METHOD)?;
			log::info!(
				"[Notification] {} : \"{}\"",
				DidChangeTextDocument::METHOD,
				&params.text_document.uri
			);
			world.send_event(DocumentChange(params));
		}
		DidCloseTextDocument::METHOD => {
			let params = n.extract(DidCloseTextDocument::METHOD)?;
			world.send_event(DocumentClose(params));
		}
		DidChangeConfiguration::METHOD => {
			let params: DidChangeConfigurationParams = n.extract(DidChangeConfiguration::METHOD)?;
			log::info!("[Notification] {}", DidChangeConfiguration::METHOD);
			world.send_event(ConfigChange(params));
		}
		Cancel::METHOD => {
			let params = n.extract::<CancelParams>(Cancel::METHOD)?;
			let id = match params.id {
				NumberOrString::Number(n) => n.into(),
				NumberOrString::String(s) => s.into(),
			};
			log::info!("[Notification] {} : [{id}]", Cancel::METHOD);
			// TODO: Consider instead using the `&mut World` to try and find the
			//       event with matching ID and remove it from the `Events`
			//       resource if found. Tbh, it's probably not worth the CPU cycles
			//       it would take to find the thing, but that could change if we
			//       end up implementing longer-running request handlers.
			world.send_event(CancelRequest(id));
		}
		other => {
			return Err(anyhow::anyhow!("Notification method not handled: {other}"));
		}
	}

	Ok(())
}
