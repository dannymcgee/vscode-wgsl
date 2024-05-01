use anyhow::bail;
use bevy_app::{PostUpdate, ScheduleRunnerPlugin};
use bevy_ecs::system::{IntoSystem, Local, Query, Res};
use gramatika::{Spanned, Token as _};
use parser::decl::Decl;

use super::{RunCount, TestUtils};
use crate::{
	documents::{DocumentsMap, ImportedSymbols, ModulePathsMap, WgslAst, WgslScopes},
	validation::NagaModule,
	workspace::Workspace,
};

#[test]
fn e2e_harness_works() {
	let mut app = super::setup_e2e_harness();
	app.add_plugins(ScheduleRunnerPlugin::run_once());
	app.run();
}

#[test]
fn find_decl() {
	let mut app = super::setup_e2e_harness();
	app.add_plugins(super::TestRunnerPlugin::run(2))
		.add_systems(PostUpdate, find_locals.map(super::unwrap))
		.run();
}

fn find_locals(
	r_workspace: Res<Workspace>,
	r_documents: Res<DocumentsMap>,
	r_module_paths: Res<ModulePathsMap>,
	q_docs: Query<(&WgslAst, &WgslScopes)>,
	q_imports: Query<&ImportedSymbols>,
	q_modules: Query<&NagaModule>,
	mut l_iteration: Local<RunCount>,
) -> anyhow::Result<()> {
	if **l_iteration == 0 {
		**l_iteration += 1;
		return Ok(());
	}

	let uri = r_workspace.uri("mesh.wgsl")?;

	// struct `Vertex` @ line 214
	let needle = super::token!(Ident "Vertex" (282:28..282:34));
	let found = crate::utils::find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		&q_modules,
		false,
	);

	let Some(result) = found else {
		bail!("Failed to find result for needle {needle:?} in document {uri}");
	};
	let Decl::Struct(decl) = result.decl.as_ref() else {
		bail!("Expected result to be Decl::Struct");
	};
	assert!(decl.name.lexeme() == "Vertex");
	assert_eq!(decl.span().start.line, 213);

	// function `inverse_transpose_3x3m` @ line 254
	let needle = super::token!(Function "inverse_transpose_3x3m" (271:9..271:31));
	let found = crate::utils::find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		&q_modules,
		false,
	);

	let Some(result) = found else {
		bail!("Failed to find result for needle {needle:?} in document {uri}");
	};
	let Decl::Function(decl) = result.decl.as_ref() else {
		bail!("Expected result to be Decl::Function");
	};
	assert!(decl.name.lexeme() == "inverse_transpose_3x3m");
	assert_eq!(decl.span().start.line, 253);

	// Uniform `joint_matrices` @ line 242
	let needle = super::token!(Ident "joint_matrices" (248:24..248:38));
	let found = crate::utils::find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		&q_modules,
		false,
	);

	let Some(result) = found else {
		bail!("Failed to find result for needle {needle:?} in document {uri}");
	};
	let Decl::Var(decl) = result.decl.as_ref() else {
		bail!("Expected result to be Decl::Var");
	};
	assert!(decl.name.lexeme() == "joint_matrices");
	assert_eq!(decl.span().start.line, 241);

	// Parameter `in` @ line 254
	let needle = super::token!(Ident "in" (257:19..257:21));
	let found = crate::utils::find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		&q_modules,
		false,
	);

	let Some(result) = found else {
		bail!("Failed to find result for needle {needle:?} in document {uri}");
	};
	let Decl::Param(decl) = result.decl.as_ref() else {
		bail!("Expected result to be Decl::Param");
	};
	assert!(decl.name.lexeme() == "in");
	assert_eq!(decl.span().start.line, 253);

	// Local const `weight_count` @ line 284
	let needle = super::token!(Ident "weight_count" (286:31..286:43));
	let found = crate::utils::find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		&q_modules,
		false,
	);

	let Some(result) = found else {
		bail!("Failed to find result for needle {needle:?} in document {uri}");
	};
	let Decl::Const(decl) = result.decl.as_ref() else {
		bail!("Expected result to be Decl::Const");
	};
	assert!(decl.name.lexeme() == "weight_count");
	assert_eq!(decl.span().start.line, 283);

	// Field `SkinnedMesh::data` @ line 22
	let needle = super::token!(Field "data" (248:39..248:43));
	let found = crate::utils::find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		&q_modules,
		false,
	);

	let Some(result) = found else {
		bail!("Failed to find result for needle {needle:?} in document {uri}");
	};
	let Decl::Field(decl) = result.decl.as_ref() else {
		bail!("Expected result to be Decl::Field");
	};
	assert!(decl.name.lexeme() == "data");
	assert_eq!(decl.span().start.line, 21);

	Ok(())
}
