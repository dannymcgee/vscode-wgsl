use std::collections::HashSet;

use gramatika::{span, ParseStream, ParseStreamer};

use crate::{
	decl::{import::ImportedSymbol, Decl, FunctionDecl, StructDecl, TypeAliasDecl, VarDecl},
	Token,
};

#[test]
fn var_decl() {
	super::parse::<VarDecl>("let foo = 1.0;");
	super::parse::<VarDecl>("var foo: f32 = 1.0;");
	super::parse::<VarDecl>("var foo: f32;");
	super::parse::<VarDecl>("var<uniform> uniforms: Uniforms;");
	super::parse::<VarDecl>("var<uniform> uniforms: common::Uniforms;");
}

#[test]
fn type_alias_decl() {
	super::parse::<TypeAliasDecl>("type ViewProjectionMatrix = mat4x4<f32>;");
}

#[test]
fn struct_decl() {
	// With semicolon
	super::parse::<StructDecl>(
		r#"
struct Data {
	a: i32,
	b: vec2<f32>,
};
	"#,
	);

	// Without semicolon
	super::parse::<StructDecl>(
		r#"
struct VertexOutput {
	@builtin(position) clip_position: vec4<f32>,
	@location(0) tex_coords: vec2<f32>,
	@location(1) world_normal: vec3<f32>,
	@location(2) world_position: vec3<f32>,
}
	"#,
	);

	super::parse::<StructDecl>(
		r#"
struct View {
	view_proj: mat4x4<f32>,
	inverse_view_proj: mat4x4<f32>,
	view: mat4x4<f32>,
	inverse_view: mat4x4<f32>,
	projection: mat4x4<f32>,
	inverse_projection: mat4x4<f32>,
	world_position: vec3<f32>,
	viewport: vec4<f32>,
	frustum: array<vec4<f32>, 6>,
};
		"#,
	);
}

#[test]
fn function_decl() {
	super::parse::<FunctionDecl>(
		r#"
fn main() -> @location(0) vec4<f32> {
	return vec4<f32>(0.4, 0.4, 0.8, 1.0);
}
	"#,
	);
	super::parse::<FunctionDecl>(
		r#"
fn main(
	@builtin(position) coord_in: vec4<f32>,
) -> @location(0) vec4<f32> {
	return vec4<f32>(coord_in.x, coord_in.y, 0.0, 1.0);
}
	"#,
	);
	super::parse::<FunctionDecl>(
		r#"
fn mul(a: f32, b: f32) -> f32 {
	return a * b;
}
	"#,
	);
}

#[test]
fn attribute_insertion() {
	super::parse::<Decl>(
		r#"
@vertex
fn vert(model: VertexInput) -> VertexOutput {
	// ...
}
	"#,
	);
	super::parse::<Decl>(
		r#"
@group(0) @binding(0)
var<uniform> uniforms: common::Uniforms;
	"#,
	);
	super::parse::<Decl>(
		r#"
struct<export> Uniforms {
	view_pos: vec4<f32>,
	view_proj: mat4x4<f32>,
};
	"#,
	);
}

#[test]
fn import_path_decl() {
	super::assert_matches::<Decl>(
		"#define_import_path foo::bar::baz",
		r#"
(Decl::ImportPath (ImportPathDecl
	keyword: `#define_import_path` (Directive (1:1...1:20)),
	path: (ImportPath::Namespaced (NamespacedImportPath
		namespace: `foo` (Module (1:21...1:24)),
		path: (ImportPath::Namespaced (NamespacedImportPath
			namespace: `bar` (Module (1:26...1:29)),
			path: (ImportPath::Leaf (ImportPathLeaf
				name: `baz` (Module (1:31...1:34)),
			)),
		)),
	)),
))
		"#,
	);

	super::expect_error::<Decl>(
		"#define_import_path foo::bar as baz",
		r#"
ERROR: `as` bindings are not valid in `#define_import_path`
  |
1 | #define_import_path foo::bar as baz
  |                                 ^--
		"#,
	);

	super::expect_error::<Decl>(
		"#define_import_path foo::bar::{baz}",
		r#"
ERROR: Path blocks are not valid in `#define_import_path`
  |
1 | #define_import_path foo::bar::{baz}
  |                               ^----
		"#,
	);

	let decl = match ParseStream::from("#define_import_path foo::bar::baz").parse::<Decl>() {
		Ok(Decl::ImportPath(decl)) => decl,
		Ok(other) => panic!("Expected Decl::ImportPath(...), received: {other:#?}"),
		Err(other) => panic!("{other}"),
	};

	assert_eq!(
		decl.name(),
		&Token::Module(literal_substr!("baz"), span![0:30...0:33])
	);
	assert_eq!(
		decl.qualified_path(),
		Token::Path(literal_substr!("foo::bar::baz"), span![0:20...0:33])
	);
}

#[test]
fn import_decl() {
	super::assert_matches::<Decl>(
		"#import foo::bar::baz",
		r#"
(Decl::Import (ImportDecl
	keyword: `#import` (Directive (1:1...1:8)),
	path: (ImportPath::Namespaced (NamespacedImportPath
		namespace: `foo` (Module (1:9...1:12)),
		path: (ImportPath::Namespaced (NamespacedImportPath
			namespace: `bar` (Module (1:14...1:17)),
			path: (ImportPath::Leaf (ImportPathLeaf
				name: `baz` (Module (1:19...1:22)),
			)),
		)),
	)),
))
		"#,
	);

	super::assert_matches::<Decl>(
		"#import foo::bar::baz as foo_bar_baz",
		r#"
(Decl::Import (ImportDecl
	keyword: `#import` (Directive (1:1...1:8)),
	path: (ImportPath::Namespaced (NamespacedImportPath
		namespace: `foo` (Module (1:9...1:12)),
		path: (ImportPath::Namespaced (NamespacedImportPath
			namespace: `bar` (Module (1:14...1:17)),
			path: (ImportPath::Leaf (ImportPathLeaf
				name: `baz` (Module (1:19...1:22)),
				as_binding: `foo_bar_baz` (Module (1:26...1:37)),
			)),
		)),
	)),
))
		"#,
	);

	super::assert_matches::<Decl>(
		"#import lorem::ipsum::{Dolor, SitAmet}",
		r#"
(Decl::Import (ImportDecl
	keyword: `#import` (Directive (1:1...1:8)),
	path: (ImportPath::Namespaced (NamespacedImportPath
		namespace: `lorem` (Module (1:9...1:14)),
		path: (ImportPath::Namespaced (NamespacedImportPath
			namespace: `ipsum` (Module (1:16...1:21)),
			path: (ImportPath::Block (ImportPathBlock
				brace_open: `{` (Brace (1:23...1:24)),
				paths: [
					(ImportPath::Leaf (ImportPathLeaf
						name: `Dolor` (Module (1:24...1:29)),
					)),
					(ImportPath::Leaf (ImportPathLeaf
						name: `SitAmet` (Module (1:31...1:38)),
					)),
				],
				brace_close: `}` (Brace (1:38...1:39)),
			)),
		)),
	)),
))
		"#,
	);

	let complex_import = r#"
#import lorem::{
	ipsum::{Dolor, SitAmet},
	foo::bar::baz as foo_bar_baz,
	foobar,
	foobar::bazbar,
}
	"#;

	super::assert_matches::<Decl>(
		complex_import,
		r#"
(Decl::Import (ImportDecl
	keyword: `#import` (Directive (2:1...2:8)),
	path: (ImportPath::Namespaced (NamespacedImportPath
		namespace: `lorem` (Module (2:9...2:14)),
		path: (ImportPath::Block (ImportPathBlock
			brace_open: `{` (Brace (2:16...2:17)),
			paths: [
				(ImportPath::Namespaced (NamespacedImportPath
					namespace: `ipsum` (Module (3:2...3:7)),
					path: (ImportPath::Block (ImportPathBlock
						brace_open: `{` (Brace (3:9...3:10)),
						paths: [
							(ImportPath::Leaf (ImportPathLeaf
								name: `Dolor` (Module (3:10...3:15)),
							)),
							(ImportPath::Leaf (ImportPathLeaf
								name: `SitAmet` (Module (3:17...3:24)),
							)),
						],
						brace_close: `}` (Brace (3:24...3:25)),
					)),
				)),
				(ImportPath::Namespaced (NamespacedImportPath
					namespace: `foo` (Module (4:2...4:5)),
					path: (ImportPath::Namespaced (NamespacedImportPath
						namespace: `bar` (Module (4:7...4:10)),
						path: (ImportPath::Leaf (ImportPathLeaf
							name: `baz` (Module (4:12...4:15)),
							as_binding: `foo_bar_baz` (Module (4:19...4:30)),
						)),
					)),
				)),
				(ImportPath::Leaf (ImportPathLeaf
					name: `foobar` (Module (5:2...5:8)),
				)),
				(ImportPath::Namespaced (NamespacedImportPath
					namespace: `foobar` (Module (6:2...6:8)),
					path: (ImportPath::Leaf (ImportPathLeaf
						name: `bazbar` (Module (6:10...6:16)),
					)),
				)),
			],
			brace_close: `}` (Brace (7:1...7:2)),
		)),
	)),
))
		"#,
	);

	let decl = match ParseStream::from(complex_import).parse::<Decl>() {
		Ok(Decl::Import(decl)) => decl,
		Ok(other) => panic!("Expected Decl::Import(...), received: {other:#?}"),
		Err(other) => panic!("{other}"),
	};

	let expected = [
		ImportedSymbol {
			qualified_path: "lorem::ipsum::Dolor".into(),
			local_binding: Token::Module(literal_substr!("Dolor"), span![2:9...2:14]),
		},
		ImportedSymbol {
			qualified_path: "lorem::ipsum::SitAmet".into(),
			local_binding: Token::Module(literal_substr!("SitAmet"), span![2:16...2:23]),
		},
		ImportedSymbol {
			qualified_path: "lorem::foo::bar::baz".into(),
			local_binding: Token::Module(literal_substr!("foo_bar_baz"), span![3:18...3:29]),
		},
		ImportedSymbol {
			qualified_path: "lorem::foobar".into(),
			local_binding: Token::Module(literal_substr!("foobar"), span![4:1...4:7]),
		},
		ImportedSymbol {
			qualified_path: "lorem::foobar::bazbar".into(),
			local_binding: Token::Module(literal_substr!("bazbar"), span![5:9...5:15]),
		},
	]
	.into_iter()
	.collect::<HashSet<ImportedSymbol>>();

	let imported_symbols = decl.build_imported_symbols();
	assert_eq!(expected.len(), imported_symbols.len());

	for symbol in imported_symbols.iter() {
		assert!(expected.contains(symbol));
	}
}
