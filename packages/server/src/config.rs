use bevy_utils::HashMap;
use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, Default, Serialize, Deserialize)]
pub struct Config {
	pub preprocessor: PreprocessorConfig,
}

#[derive(Clone, Debug, Default, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct PreprocessorConfig {
	pub global_shader_defs: HashMap<String, String>,
	pub shader_defs: HashMap<String, HashMap<String, String>>,
}
