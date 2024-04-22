use bevy::{
	app::{App, Startup},
	core::{TaskPoolPlugin, TypeRegistrationPlugin},
	ecs::system::Res,
};
use lsp_server::Connection;
use lsp_types::{InitializeParams, ServerCapabilities};
use serde_json as json;

use crate::workspace::Workspace;

mod workspace;

fn main() -> anyhow::Result<()> {
	let (cx, io_threads) = Connection::stdio();

	let server_caps = ServerCapabilities::default();
	eprintln!("{server_caps:#?}");

	let init_params = cx.initialize(json::to_value(server_caps)?)?;
	let mut init_params = json::from_value::<InitializeParams>(init_params)?;
	eprintln!("{init_params:#?}");

	App::new()
		.add_plugins(TaskPoolPlugin::default())
		.add_plugins(TypeRegistrationPlugin)
		.insert_resource(Workspace::from(&mut init_params))
		.add_systems(Startup, log_workspace)
		.set_runner(start_runner(cx))
		.run();

	io_threads.join()?;

	Ok(())
}

fn start_runner(cx: Connection) -> impl FnOnce(App) + 'static + Send {
	move |mut app: App| {
		app.update();

		for msg in &cx.receiver {
			eprintln!("{msg:#?}");
			app.update();
		}
	}
}

fn log_workspace(r_workspace: Res<Workspace>) {
	eprintln!("Workspace: {:#?}", *r_workspace);
}
