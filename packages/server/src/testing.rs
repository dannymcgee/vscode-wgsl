use std::path::{Path, PathBuf};

use anyhow::anyhow;
use bevy_app::{App, Plugin, PreStartup, PreUpdate, ScheduleRunnerPlugin};
use bevy_derive::{Deref, DerefMut};
use bevy_ecs::{
	event::EventWriter,
	system::{IntoSystem, Res, Resource},
	world::World,
};
use crossbeam::channel::Receiver;
use lsp_server::Message;
use lsp_types::{
	request::{Request, WorkspaceConfiguration},
	ConfigurationParams, DidOpenTextDocumentParams, TextDocumentItem, Url, WorkspaceFolder,
};

use crate::{
	ipc::{self, notify, request, Ipc},
	workspace::Workspace,
};

#[derive(Resource, Clone, Deref, DerefMut)]
pub struct MockClient(pub Receiver<Message>);

#[derive(Default, Deref, DerefMut)]
pub struct RunCount(pub usize);

pub struct TestRunnerPlugin {
	pub run_count: usize,
}

impl TestRunnerPlugin {
	pub fn run(run_count: usize) -> Self {
		Self { run_count }
	}
}

impl Plugin for TestRunnerPlugin {
	fn build(&self, app: &mut App) {
		let run_count = self.run_count;

		app.set_runner(move |mut app| {
			for _ in 0..run_count {
				app.update();
			}
		});
	}
}

pub trait TestUtils {
	fn uri(&self, path: &str) -> anyhow::Result<Url>;
}

impl TestUtils for Workspace {
	fn uri(&self, path: &str) -> anyhow::Result<Url> {
		let Workspace::Folders(folders) = &self else {
			unreachable!();
		};
		let [folder] = folders.as_slice() else {
			unreachable!();
		};

		Ok(folder.uri.join(path)?)
	}
}

pub fn setup_e2e_harness() -> App {
	let (tx, rx) = crossbeam::channel::unbounded();
	let mut app = crate::start();

	notify::register_events(&mut app);
	request::register_events(&mut app);
	app.add_event::<ipc::Response>();

	let root = test_files_root().unwrap();

	app.insert_resource(Ipc(tx))
		.insert_resource(MockClient(rx))
		.insert_resource(Workspace::from(vec![WorkspaceFolder {
			name: "test-files".into(),
			uri: Url::from_directory_path(root).unwrap(),
		}]))
		.add_systems(PreStartup, open_test_files.map(unwrap))
		.add_systems(PreUpdate, handle_server_requests.map(unwrap));

	app
}

#[test]
fn e2e_harness_works() {
	let mut app = setup_e2e_harness();
	app.add_plugins(ScheduleRunnerPlugin::run_once());
	app.run();
}

fn open_test_files(world: &mut World) -> anyhow::Result<()> {
	open_documents(world, &[
		"mesh.wgsl",
		"modules/clustered_forward.wgsl",
		"modules/fog.wgsl",
		"modules/forward_io.wgsl",
		"modules/mesh_bindings.wgsl",
		"modules/mesh_functions.wgsl",
		"modules/mesh_types.wgsl",
		"modules/mesh_view_bindings.wgsl",
		"modules/mesh_view_types.wgsl",
		"modules/mesh.wgsl",
		"modules/morph.wgsl",
		"modules/parallax_mapping.wgsl",
		"modules/pbr_ambient.wgsl",
		"modules/pbr_bindings.wgsl",
		"modules/pbr_fragment.wgsl",
		"modules/pbr_functions.wgsl",
		"modules/pbr_lighting.wgsl",
		"modules/pbr_prepass_functions.wgsl",
		"modules/pbr_prepass.wgsl",
		"modules/pbr_transmission.wgsl",
		"modules/pbr_types.wgsl",
		"modules/pbr.wgsl",
		"modules/rgb9e5.wgsl",
		"modules/shadow_sampling.wgsl",
		"modules/shadows.wgsl",
		"modules/skinning.wgsl",
		"modules/utils.wgsl",
		"modules/view_transformations.wgsl",
		"modules/wireframe.wgsl",
	])
}

fn handle_server_requests(
	r_client: Res<MockClient>,
	mut ew_responses: EventWriter<ipc::Response>,
) -> anyhow::Result<()> {
	while let Ok(msg) = r_client.try_recv() {
		if let Message::Request(r) = msg {
			match &r.method[..] {
				WorkspaceConfiguration::METHOD => {
					let (id, _) =
						r.extract::<ConfigurationParams>(WorkspaceConfiguration::METHOD)?;

					let response = serde_json::json!([{
						"preprocessor": {
							"globalShaderDefs": {
								"MORPH_TARGETS": "",
								"SKINNED": "",
								"VERTEX_POSITIONS": "",
							},
							"shaderDefs": {},
							"moduleSearchPaths": [],
						}
					}]);

					ew_responses.send(ipc::Response(id, Ok(response)));
				}
				other => {
					log::warn!("Unhandled server request: {other}");
				}
			}
		}
	}

	Ok(())
}

pub fn unwrap<E: core::fmt::Display>(result: Result<(), E>) {
	if let Err(err) = result {
		panic!("{err}");
	}
}

fn open_document(world: &mut World, root: &Path, path: &str) -> anyhow::Result<()> {
	let path = root.join(path);
	let text = std::fs::read_to_string(&path)?;
	let uri = Url::from_file_path(path).map_err(|_| anyhow!("Failed to convert path to URI"))?;

	world.send_event(notify::DocumentOpen(DidOpenTextDocumentParams {
		text_document: TextDocumentItem {
			uri,
			language_id: "wgsl".into(),
			version: 0,
			text,
		},
	}));

	Ok(())
}

fn open_documents(world: &mut World, paths: &[&str]) -> anyhow::Result<()> {
	let root = test_files_root()?;
	for path in paths.iter() {
		open_document(world, &root, path)?;
	}

	Ok(())
}

fn workspace_root() -> anyhow::Result<PathBuf> {
	let mut ws_root: Option<PathBuf> = None;
	let cargo_dir = std::env::var("CARGO_MANIFEST_DIR")?;

	let ancestors = Path::new(&cargo_dir).ancestors();
	for ancestor in ancestors {
		if ancestor.ends_with("packages") {
			ws_root = Some(ancestor.to_owned());
			break;
		}
	}

	ws_root.ok_or_else(|| anyhow::anyhow!("Failed to find workspace root"))
}

fn test_files_root() -> anyhow::Result<PathBuf> {
	Ok(workspace_root()?.join("parser/test-files/"))
}

macro_rules! token {
	($Variant:ident $lexeme:literal $($span:tt)+) => {
		::parser::token::Token::$Variant(
			::gramatika::arcstr::literal_substr!($lexeme),
			$crate::testing::token!($($span)+),
		)
	};
	(($start_line:literal : $start_char:literal .. $end_line:literal : $end_char:literal)) => {
		::gramatika::Span::new(($start_line-1, $start_char-1), ($end_line-1, $end_char-1))
	};
}

pub(crate) use token;
