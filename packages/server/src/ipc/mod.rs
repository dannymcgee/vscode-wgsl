use std::sync::Mutex;

use bevy_app::{App, Plugin};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{event::Event, system::Resource};

use crossbeam::channel::{Receiver, Sender};
use lsp_server::{Connection, IoThreads, Message, RequestId};
use lsp_types::InitializeParams;
use serde_json as json;

use crate::{capabilities, workspace::Workspace};

mod has_request_id;
pub mod notify;
pub mod request;

pub use has_request_id::HasRequestId;

#[derive(Resource, Clone, Deref, DerefMut)]
pub struct Ipc(pub Sender<lsp_server::Message>);

#[derive(Resource, Clone, Copy, Debug, Deref)]
pub struct ClientProcess(pub u32);

#[derive(Resource, Clone, Debug, Deref)]
pub struct ClientCapabilities(pub lsp_types::ClientCapabilities);

#[derive(Resource, Clone, Debug, Deref)]
pub struct ClientInfo(pub lsp_types::ClientInfo);

#[derive(Event, Clone, Debug, Deref, DerefMut)]
pub struct Response(
	pub RequestId,
	#[deref] pub Result<serde_json::Value, lsp_server::ResponseError>,
);

pub struct IpcPlugin {
	connection: Mutex<Option<Connection>>,
	io_threads: Mutex<Option<IoThreads>>,
	init_params: Mutex<Option<InitializeParams>>,
}

impl IpcPlugin {
	pub fn initialize(connection: Connection, io_threads: IoThreads) -> anyhow::Result<Self> {
		let server_caps = capabilities::define();
		// eprintln!("{server_caps:#?}");

		let init_params = connection.initialize(serde_json::to_value(server_caps)?)?;
		let init_params = serde_json::from_value::<InitializeParams>(init_params)?;
		// eprintln!("{init_params:#?}");

		Ok(Self {
			connection: Mutex::new(Some(connection)),
			io_threads: Mutex::new(Some(io_threads)),
			init_params: Mutex::new(Some(init_params)),
		})
	}
}

impl Plugin for IpcPlugin {
	fn build(&self, app: &mut App) {
		request::register_events(app);
		notify::register_events(app);
		app.add_event::<Response>();

		let mut init_params = self.init_params.lock().unwrap().take().unwrap();
		app.insert_resource(Workspace::from(&mut init_params));
		app.insert_resource(ClientCapabilities(init_params.capabilities));

		if let Some(id) = init_params.process_id.take() {
			app.insert_resource(ClientProcess(id));
		}

		if let Some(info) = init_params.client_info.take() {
			app.insert_resource(ClientInfo(info));
		}

		let Connection { receiver, sender } = self.connection.lock().unwrap().take().unwrap();
		let io_threads = self.io_threads.lock().unwrap().take().unwrap();
		app.insert_resource(Ipc(sender));
		app.set_runner(start_event_loop(receiver, io_threads));
	}
}

fn start_event_loop(
	receiver: Receiver<Message>,
	io_threads: IoThreads,
) -> impl FnOnce(App) + 'static + Send {
	move |mut app: App| {
		app.update();

		for msg in &receiver {
			match msg {
				Message::Request(request) => {
					if let Err(err) = request::dispatch(&mut app.world, request) {
						eprintln!("{err}");
					}
				}
				Message::Response(response) => {
					let id = response.id;
					let result = match (response.result, response.error) {
						(Some(result), None) => Ok(result),
						(None, Some(err)) => Err(err),
						(Some(result), Some(err)) => {
							eprintln!("WARNING: Response from client has a result and an error.");
							eprintln!("         Ignoring the error: {err:?}");

							Ok(result)
						}
						(None, None) => {
							eprintln!("WARNING: Response from client has no result and no error.");
							eprintln!("         Ignoring response for request ID: {id}");

							app.update();
							continue;
						}
					};

					app.world.send_event(Response(id, result));
				}
				Message::Notification(notification) => {
					if let Err(err) = notify::dispatch(&mut app.world, notification) {
						eprintln!("{err}");
					}
				}
			}

			app.update();
		}

		io_threads.join().unwrap();
	}
}

#[allow(unused)]
trait GetUri<'a> {
	fn uri(&'a self) -> Option<&'a str>;
}

impl<'a> GetUri<'a> for json::Value {
	fn uri(&'a self) -> Option<&'a str> {
		let json::Value::Object(obj) = self else {
			return None;
		};
		let Some(json::Value::Object(doc)) = obj.get("textDocument") else {
			return None;
		};

		doc.get("uri").and_then(|uri| {
			if let json::Value::String(uri) = uri {
				Some(uri.as_str())
			} else {
				None
			}
		})
	}
}
