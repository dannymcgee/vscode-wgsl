use anyhow::bail;
use bevy_app::PostUpdate;
use bevy_ecs::system::{IntoSystem, Local, Query, Res};
use gramatika::{Spanned, Token as _};
use lsp_types::Url;
use parser::{token::TokenKind, Token};

use crate::{
	documents::{
		DocumentsMap, ImportedSymbols, ModulePathsMap, WgslAst, WgslScopes, WgslSourceMap,
	},
	testing::{self, RunCount, TestUtils},
	workspace::Workspace,
};

use super::find::find_decl;

macro_rules! expect_decl {
	(($found:ident, $needle:ident, $uri:ident) ==
		$Variant:ident $lexeme:literal @ $line_num:literal
	) => {{
		let Some((found_token, _)) = &$found else {
			bail!(
				"Failed to find result for needle {:?} in document {}",
				$needle,
				$uri
			);
		};

		let found_kind = found_token.kind();
		let (found_name, found_span) = found_token.as_inner();
		let found_line = found_span.start.line + 1;

		if found_kind != TokenKind::$Variant
			|| found_line != $line_num
			|| found_name != $lexeme
		{
			bail!(
				"Wrong declaration:\n    \
					Expected {:?} `{}` @ line {}\n    \
					Found {found_kind:?} `{found_name}` @ line {found_line}\n",
				TokenKind::$Variant,
				$lexeme,
				$line_num,
			);
		}
	}};
	(($found:ident, $needle:ident, $uri:ident) ==
		$Variant:ident $lexeme:literal @ $module_uri:literal : $line_num:literal
	) => {{
		expect_decl!(($found, $needle, $uri) == $Variant $lexeme @ $line_num);
		let Some((_, found_uri)) = $found else {
			unreachable!();
		};
		assert!(found_uri.as_str().ends_with($module_uri));
	}}
}

#[test]
fn can_find_declarations() {
	let mut app = testing::setup_e2e_harness();
	app.add_plugins(testing::TestRunnerPlugin::run(2))
		.add_systems(
			PostUpdate,
			(
				find_locals.map(testing::unwrap),
				find_imports.map(testing::unwrap),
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
	mut l_iteration: Local<RunCount>,
) -> anyhow::Result<()> {
	if **l_iteration == 0 {
		**l_iteration += 1;
		return Ok(());
	}

	let uri = r_workspace.uri("mesh.wgsl")?;

	// struct `Vertex` @ line 214
	let needle = testing::token!(Struct "Vertex" (282:28..282:34));
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	expect_decl!((found, needle, uri) == Struct "Vertex" @ 214);

	// function `inverse_transpose_3x3m` @ line 254
	let needle = testing::token!(Function "inverse_transpose_3x3m" (271:9..271:31));
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	expect_decl!((found, needle, uri) == Function "inverse_transpose_3x3m" @ 254);

	// Uniform `joint_matrices` @ line 242
	let needle = testing::token!(Ident "joint_matrices" (248:24..248:38));
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	expect_decl!((found, needle, uri) == Ident "joint_matrices" @ 242);

	// Parameter `in` @ line 254
	let needle = testing::token!(Ident "in" (257:19..257:21));
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	expect_decl!((found, needle, uri) == Ident "in" @ 254);

	// Local const `weight_count` @ line 284
	let needle = testing::token!(Ident "weight_count" (286:31..286:43));
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	expect_decl!((found, needle, uri) == Ident "weight_count" @ 284);

	// FIXME
	// Field `SkinnedMesh::data` @ line 22
	// let needle = super::token!(Field "data" (248:39..248:43));
	// let found = crate::utils::find_decl(
	// 	&needle,
	// 	&uri,
	// 	&r_documents,
	// 	&r_module_paths,
	// 	&q_docs,
	// 	&q_imports,
	// 	&q_modules,
	// 	false,
	// );
	// expect_decl!((found, needle, uri) == Field "data" @ 22);

	Ok(())
}

fn find_imports(
	r_workspace: Res<Workspace>,
	r_documents: Res<DocumentsMap>,
	r_module_paths: Res<ModulePathsMap>,
	q_docs: Query<(&WgslAst, &WgslScopes)>,
	q_imports: Query<&ImportedSymbols>,
	q_source_maps: Query<&WgslSourceMap>,
	mut l_iteration: Local<RunCount>,
) -> anyhow::Result<()> {
	if **l_iteration == 0 {
		**l_iteration += 1;
		return Ok(());
	}

	let uri = r_workspace.uri("modules/mesh.wgsl")?;

	// Directly imported type `Vertex`
	let needle = map_test_token(
		testing::token!(Ident "Vertex" (10:28..10:34)),
		&uri,
		&r_documents,
		&q_source_maps,
	);
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	let found = map_found(found, &r_documents, &q_source_maps);
	expect_decl!((found, needle, uri) == Struct "Vertex" @ "modules/forward_io.wgsl":3 );

	// Directly imported function `morph`
	let needle = map_test_token(
		testing::token!(Function "morph" (18:37..18:42)),
		&uri,
		&r_documents,
		&q_source_maps,
	);
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	let found = map_found(found, &r_documents, &q_source_maps);
	expect_decl!((found, needle, uri) == Function "morph" @ "modules/morph.wgsl":39 );

	// Namespaced function `skinning::skin_model`
	let needle = map_test_token(
		testing::token!(Function "skin_model" (41:27..41:37)),
		&uri,
		&r_documents,
		&q_source_maps,
	);
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	let found = map_found(found, &r_documents, &q_source_maps);
	expect_decl!((found, needle, uri) == Function "skin_model" @ "modules/skinning.wgsl":9 );

	// Imported namespace `mesh_functions`
	let needle = map_test_token(
		testing::token!(Module "mesh_functions" (62:26..62:40)),
		&uri,
		&r_documents,
		&q_source_maps,
	);
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	let found = map_found(found, &r_documents, &q_source_maps);
	expect_decl!((found, needle, uri)
		== Path "bevy_pbr::mesh_functions" @ "modules/mesh_functions.wgsl":1
	);

	// Fully-qualified function `bevy_pbr::morph::layer_count`
	let needle = map_test_token(
		testing::token!(Function "layer_count" (12:41..12:52)),
		&uri,
		&r_documents,
		&q_source_maps,
	);
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	let found = map_found(found, &r_documents, &q_source_maps);
	expect_decl!((found, needle, uri) == Function "layer_count" @ "modules/morph.wgsl":19 );

	// Fully-qualified constant `bevy_pbr::morph::position_offset`
	let needle = map_test_token(
		testing::token!(Ident "position_offset" (18:74..18:89)),
		&uri,
		&r_documents,
		&q_source_maps,
	);
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	let found = map_found(found, &r_documents, &q_source_maps);
	expect_decl!((found, needle, uri) == Ident "position_offset" @ "modules/morph.wgsl":14 );

	// directly-imported identifier in a binary expression
	let uri = r_workspace.uri("modules/pbr.wgsl")?;
	let needle = map_test_token(
		testing::token!(Ident "STANDARD_MATERIAL_FLAGS_UNLIT_BIT" (37:36..37:69)),
		&uri,
		&r_documents,
		&q_source_maps,
	);
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	let found = map_found(found, &r_documents, &q_source_maps);
	expect_decl!((found, needle, uri)
		== Ident "STANDARD_MATERIAL_FLAGS_UNLIT_BIT" @ "modules/pbr_types.wgsl":35
	);

	// namespaced type in parameter declaration
	let uri = r_workspace.uri("modules/pbr_functions.wgsl")?;
	let needle = map_test_token(
		testing::token!(Struct "StandardMaterial" (24:39..24:55)),
		&uri,
		&r_documents,
		&q_source_maps,
	);
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	let found = map_found(found, &r_documents, &q_source_maps);
	expect_decl!((found, needle, uri) == Struct "StandardMaterial" @ "modules/pbr_types.wgsl":3 );

	// directly-imported type in var declaration
	let uri = r_workspace.uri("modules/morph.wgsl")?;
	let needle = map_test_token(
		testing::token!(Struct "MorphWeights" (7:51..7:63)),
		&uri,
		&r_documents,
		&q_source_maps,
	);
	let found = find_decl(
		&needle,
		&uri,
		&r_documents,
		&r_module_paths,
		&q_docs,
		&q_imports,
		false,
	);
	let found = map_found(found, &r_documents, &q_source_maps);
	expect_decl!((found, needle, uri) == Struct "MorphWeights" @ "modules/mesh_types.wgsl":27 );

	Ok(())
}

fn map_test_token(
	token: Token,
	uri: &Url,
	documents: &DocumentsMap,
	q_source_maps: &Query<&WgslSourceMap>,
) -> Token {
	let Some(&entity) = documents.get(uri) else {
		return token;
	};
	let Ok(source_map) = q_source_maps.get(entity) else {
		return token;
	};
	let Some(mapped_span) = source_map.to_dest(token.span()) else {
		return token;
	};

	Token::from_parts(token.kind(), token.lexeme(), mapped_span)
}

fn map_found(
	found: Option<(Token, Url)>,
	documents: &DocumentsMap,
	q_source_maps: &Query<&WgslSourceMap>,
) -> Option<(Token, Url)> {
	found.map(|(token, uri)| {
		let Some(&entity) = documents.get(&uri) else {
			return (token, uri);
		};
		let Ok(source_map) = q_source_maps.get(entity) else {
			return (token, uri);
		};
		let Some(mapped_span) = source_map.to_src(token.span()) else {
			return (token, uri);
		};
		(
			Token::from_parts(token.kind(), token.lexeme(), mapped_span),
			uri,
		)
	})
}
