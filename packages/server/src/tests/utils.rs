use anyhow::bail;
use bevy_app::PostUpdate;
use bevy_ecs::system::{IntoSystem, Local, Query, Res};
use gramatika::{Spanned, Token as _};
use parser::decl::Decl;

use super::{RunCount, TestUtils};
use crate::{
	documents::{DocumentsMap, ImportedSymbols, ModulePathsMap, WgslAst, WgslScopes},
	validation::NagaModule,
	workspace::Workspace,
};

macro_rules! expect_decl {
	(($found:ident, $needle:ident, $uri:ident) ==
		$Variant:ident $lexeme:literal @ $line_num:literal
	) => {{
		let Some(result) = &$found else {
			bail!(
				"Failed to find result for needle {:?} in document {}",
				$needle,
				$uri
			);
		};
		let Decl::$Variant(decl) = result.decl.as_ref() else {
			let found_variant = match result.decl.as_ref() {
				Decl::Var(_) => "Var",
				Decl::Const(_) => "Const",
				Decl::TypeAlias(_) => "TypeAlias",
				Decl::Struct(_) => "Struct",
				Decl::Field(_) => "Field",
				Decl::Function(_) => "Function",
				Decl::Param(_) => "Param",
				Decl::Extension(_) => "Extension",
				Decl::ImportPath(_) => "ImportPath",
				Decl::Import(_) => "Import",
				Decl::Module(_) => "Module",
				Decl::Error(_) => "Error",
			};
			let found_name = result.decl.name().lexeme();
			let found_line = result.decl.span().start.line + 1;

			bail!(
				"Wrong declaration:\n    \
					Expected {} `{}` @ line {}\n    \
					Found {found_variant} `{found_name}` @ line {found_line}\n",
				stringify!($Variant),
				$lexeme,
				$line_num,
			)
			// bail!("Expected result to be Decl::{}", stringify!($Variant));
		};
		let name = match result.decl.as_ref() {
			Decl::ImportPath(decl) => decl.qualified_name(),
			other => other.name().clone(),
		};
		assert!(name.lexeme() == $lexeme);
		assert_eq!(decl.span().start.line, $line_num - 1);
	}};
	(($found:ident, $needle:ident, $uri:ident) ==
		$Variant:ident $lexeme:literal @ $module_uri:literal : $line_num:literal
	) => {{
		expect_decl!(($found, $needle, $uri) == $Variant $lexeme @ $line_num);
		let source_uri = $found.unwrap().source_module.unwrap().0;
		assert!(source_uri.as_str().ends_with($module_uri));
	}}
}

#[test]
fn find_decl() {
	let mut app = super::setup_e2e_harness();
	app.add_plugins(super::TestRunnerPlugin::run(2))
		.add_systems(
			PostUpdate,
			(
				find_locals.map(super::unwrap),
				find_imports.map(super::unwrap),
			),
		)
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
	expect_decl!((found, needle, uri) == Struct "Vertex" @ 214);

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
	expect_decl!((found, needle, uri) == Function "inverse_transpose_3x3m" @ 254);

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
	expect_decl!((found, needle, uri) == Var "joint_matrices" @ 242);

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
	expect_decl!((found, needle, uri) == Param "in" @ 254);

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
	expect_decl!((found, needle, uri) == Const "weight_count" @ 284);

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
	expect_decl!((found, needle, uri) == Field "data" @ 22);

	Ok(())
}

fn find_imports(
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

	let uri = r_workspace.uri("modules/mesh.wgsl")?;

	// Directly imported type `Vertex`
	let needle = super::token!(Ident "Vertex" (10:28..10:34));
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
	expect_decl!((found, needle, uri) == Struct "Vertex" @ "modules/forward_io.wgsl":3 );

	// Directly imported function `morph`
	let needle = super::token!(Function "morph" (18:37..18:42));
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
	expect_decl!((found, needle, uri) == Function "morph" @ "modules/morph.wgsl":39 );

	// Namespaced function `skinning::skin_model`
	let needle = super::token!(Function "skin_model" (41:27..41:37));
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
	expect_decl!((found, needle, uri) == Function "skin_model" @ "modules/skinning.wgsl":9 );

	// Imported namespace `mesh_functions`
	let needle = super::token!(Module "mesh_functions" (52:24..52:38));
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
	expect_decl!((found, needle, uri)
		== ImportPath "bevy_pbr::mesh_functions" @ "modules/mesh_functions.wgsl":1
	);

	// Fully-qualified function `bevy_pbr::morph::layer_count`
	let needle = super::token!(Function "layer_count" (12:41..12:52));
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
	expect_decl!((found, needle, uri) == Function "layer_count" @ "modules/morph.wgsl":19 );

	// Fully-qualified constant `bevy_pbr::morph::position_offset`
	let needle = super::token!(Ident "position_offset" (18:74..18:89));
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
	expect_decl!((found, needle, uri) == Const "position_offset" @ "modules/morph.wgsl":14 );

	let uri = r_workspace.uri("modules/pbr.wgsl")?;
	// directly-imported identifier in a binary expression
	let needle = super::token!(Ident "STANDARD_MATERIAL_FLAGS_UNLIT_BIT" (37:36..37:69));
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
	expect_decl!((found, needle, uri)
		== Const "STANDARD_MATERIAL_FLAGS_UNLIT_BIT" @ "modules/pbr_types.wgsl":35
	);

	Ok(())
}
