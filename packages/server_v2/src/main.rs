use bevy::{
	app::{App, Startup},
	core::{TaskPoolPlugin, TypeRegistrationPlugin},
	ecs::system::Res,
	utils::default,
};
use lsp_server::Connection;
use lsp_types::{
	InitializeParams, ServerCapabilities, TextDocumentSyncCapability, TextDocumentSyncKind,
};
use serde_json as json;

use crate::{documents::DocumentsPlugin, events::EventsPlugin, workspace::Workspace};

mod documents;
mod events;
mod lsp_extensions;
mod workspace;

fn main() -> anyhow::Result<()> {
	let (cx, io_threads) = Connection::stdio();

	let server_caps = ServerCapabilities {
		text_document_sync: Some(TextDocumentSyncCapability::Kind(
			TextDocumentSyncKind::INCREMENTAL,
		)),
		..default()
	};
	eprintln!("{server_caps:#?}");

	let init_params = cx.initialize(json::to_value(server_caps)?)?;
	let mut init_params = json::from_value::<InitializeParams>(init_params)?;
	eprintln!("{init_params:#?}");

	App::new()
		.add_plugins((
			TaskPoolPlugin::default(),
			TypeRegistrationPlugin,
			EventsPlugin,
			DocumentsPlugin,
		))
		.insert_resource(Workspace::from(&mut init_params))
		.add_systems(Startup, log_workspace)
		.set_runner(start_runner(cx))
		.run();

	io_threads.join()?;

	Ok(())
}

fn start_runner(cx: Connection) -> impl FnOnce(App) + 'static + Send {
	use crate::events::{LspNotification, LspRequest};
	use lsp_server::Message;

	move |mut app: App| {
		app.update();

		for msg in &cx.receiver {
			match msg {
				Message::Request(request) => match LspRequest::try_from(request) {
					Ok(event) => {
						app.world.send_event(event);
					}
					Err(err) => {
						eprintln!("{err}");
					}
				},
				Message::Response(response) => {
					eprintln!("Response: {response:#?}");
				}
				Message::Notification(notification) => {
					match LspNotification::try_from(notification) {
						Ok(event) => {
							app.world.send_event(event);
						}
						Err(err) => {
							eprintln!("{err}");
						}
					}
				}
			}

			app.update();
		}
	}
}

fn log_workspace(r_workspace: Res<Workspace>) {
	eprintln!("Workspace: {:#?}", *r_workspace);
}
