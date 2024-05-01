use bevy_ecs::system::Resource;
use lsp_types::{InitializeParams, Url, WorkspaceFolder};

#[derive(Resource, Clone, Debug)]
#[allow(unused)] // TODO
pub enum Workspace {
	RootPath(String),
	RootUri(Url),
	Folders(Vec<WorkspaceFolder>),
}

impl From<&mut InitializeParams> for Workspace {
	#[allow(deprecated)]
	fn from(value: &mut InitializeParams) -> Self {
		match (&value.workspace_folders, &value.root_uri, &value.root_path) {
			(Some(_), _, _) => Self::Folders(value.workspace_folders.take().unwrap()),
			(_, Some(_), _) => Self::RootUri(value.root_uri.take().unwrap()),
			(_, _, Some(_)) => Self::RootPath(value.root_path.take().unwrap()),
			_ => panic!("Expected one of workspace_folders, root_uri, or root_path to exist in InitializeParams")
		}
	}
}

impl From<&[WorkspaceFolder]> for Workspace {
	fn from(value: &[WorkspaceFolder]) -> Self {
		Self::Folders(value.into())
	}
}

impl From<Vec<WorkspaceFolder>> for Workspace {
	fn from(value: Vec<WorkspaceFolder>) -> Self {
		Self::Folders(value)
	}
}
