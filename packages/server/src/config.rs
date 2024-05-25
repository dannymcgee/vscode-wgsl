use anyhow::{anyhow, bail};
use bevy_app::{App, Plugin, PreUpdate, Startup};
use bevy_ecs::{
	event::EventReader,
	schedule::{
		common_conditions::{not, resource_exists},
		IntoSystemConfigs,
	},
	system::{Commands, IntoSystem, Res, ResMut, Resource},
};
use bevy_utils::HashMap;
use lsp_server::{Message, Request, RequestId};
use lsp_types::{
	request::{Request as _, WorkspaceConfiguration},
	ConfigurationItem, ConfigurationParams,
};
use serde::{Deserialize, Serialize};

use crate::{
	ipc::{notify::ConfigChange, HasRequestId, Ipc, Response},
	utils,
};

#[derive(Resource, Clone, Debug, Default, Serialize, Deserialize)]
pub struct Config {
	pub preprocessor: PreprocessorConfig,
}

#[derive(Clone, Debug, Default, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct PreprocessorConfig {
	pub global_shader_defs: HashMap<String, String>,
	pub shader_defs: HashMap<String, HashMap<String, String>>,
	pub module_search_paths: Vec<String>,
}

pub struct ConfigPlugin;

impl Plugin for ConfigPlugin {
	fn build(&self, app: &mut App) {
		app.add_systems(Startup, request_config.map(utils::log_error));
		app.add_systems(
			PreUpdate,
			(
				init_config
					.map(utils::log_error)
					.run_if(not(resource_exists::<Config>)),
				update_config
					.map(utils::log_error)
					.run_if(resource_exists::<Config>),
			),
		);

		// TODO: Figure out how to do proper logging with filters and such
		// app.add_systems(
		// 	Update,
		// 	log_config_changes.run_if(resource_exists_and_changed::<Config>),
		// );
	}
}

const INIT_CONFIG_ID: i32 = 109784;

fn request_config(r_ipc: Res<Ipc>) -> anyhow::Result<()> {
	r_ipc.send(Message::Request(Request {
		id: RequestId::from(INIT_CONFIG_ID),
		method: WorkspaceConfiguration::METHOD.into(),
		params: serde_json::to_value(ConfigurationParams {
			items: vec![ConfigurationItem {
				scope_uri: None,
				section: Some("wgsl".into()),
			}],
		})?,
	}))?;

	Ok(())
}

fn init_config(mut cmd: Commands, mut er_responses: EventReader<Response>) -> anyhow::Result<()> {
	for response in er_responses.read() {
		if response.id() == RequestId::from(INIT_CONFIG_ID) {
			let response = response.as_ref().map_err(|err| anyhow!("{err:?}"))?;
			let config: Config = response.try_into()?;

			cmd.insert_resource(config);
			break;
		}
	}

	Ok(())
}

fn update_config(
	mut r_config: ResMut<Config>,
	mut er_config_change: EventReader<ConfigChange>,
) -> anyhow::Result<()> {
	if er_config_change.len() > 1 {
		log::warn!("Multiple configuration changes are not yet handled correctly!");
	}

	if let Some(event) = er_config_change.read().last() {
		let config: Config = (&event.settings).try_into()?;
		*r_config = config;
	}

	Ok(())
}

// fn log_config_changes(r_config: Res<Config>) {
// 	eprintln!("  Config changed: {:#?}", &*r_config);
// }

impl TryFrom<&serde_json::Value> for Config {
	type Error = anyhow::Error;

	fn try_from(value: &serde_json::Value) -> Result<Self, Self::Error> {
		use serde_json::Value::*;

		let result = match value {
			Array(configs) => {
				if configs.is_empty() {
					bail!("Cannot deserialize configuration from an empty array");
				}
				if configs.len() > 1 {
					log::warn!("WARNING: Multiple configurations not yet handled correctly!");
					log::warn!("         Configurations: {configs:?}");

					serde_json::from_value(configs.iter().last().unwrap().clone())?
				}

				serde_json::from_value(configs.iter().last().unwrap().clone())?
			}
			value @ Object(_) => serde_json::from_value(value.clone())?,
			other => {
				bail!("Cannot deserialize configuration from value: {other:?}");
			}
		};

		Ok(result)
	}
}
