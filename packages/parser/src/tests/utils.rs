use crate::{decl::Decl, expr::Expr, tests, utils, ParseStream, SyntaxTree};
use gramatika::{span, ParseStreamer, Span};

const PROGRAM: &str = include_str!("../../test-files/shader.wgsl");

#[test]
fn field_decl() {
	let tree = parse();
	// `position` on line 16
	// Expecting to match the field declaration `@location(0) position: vec3<f32>;`
	let target = span![15:17...15:25];
	if let Some(node) = utils::find_parent::<Decl>(&tree, target) {
		let found = format!("{:#?}", node);
		let expected = r#"
(Decl::Field (FieldDecl
	attributes: (AttributeList
		attributes: [
			(Attribute
				at_sign: `@` (Punct (16:2...16:3)),
				name: `location` (Attribute (16:3...16:11)),
				params: (Expr::Group (GroupExpr
					brace_open: `(` (Brace (16:11...16:12)),
					expr: (Expr::Primary (PrimaryExpr
						expr: (Expr::Literal `0` (IntLiteral (16:12...16:13))),
					)),
					brace_close: `)` (Brace (16:13...16:14)),
				)),
			),
		],
	),
	name: `position` (Field (16:15...16:23)),
	ty: (TypeDecl
		annotator: `:` (Punct (16:23...16:24)),
		name: (IdentExpr::Leaf `vec3` (Type (16:25...16:29))),
		child_ty: (TypeDecl
			name: (IdentExpr::Leaf `f32` (Type (16:30...16:33))),
		),
	),
	semicolon: `,` (Punct (16:34...16:35)),
))
		"#;
		let expected = expected.trim().replace('\t', "  ");
		assert_eq!(found, expected, "\n{}", tests::diff(&found, &expected));
	} else {
		panic!("Failed to find parent node");
	}
}

#[test]
fn ident_expr() {
	let tree = parse();
	// `matrix` on line 43
	// Expecting to match the IdentExpr `model_matrix_1`
	let target = span![42:17...42:23];
	let line = get_line(target);
	let slice = &line[target.start.character..target.end.character];
	assert_eq!(slice, "matrix");

	if let Some(node) = utils::find_parent::<Expr>(&tree, target) {
		let found = format!("{:#?}", node);
		let expected = r#"
(Expr::Ident (IdentExpr::Leaf `model_matrix_1` (Field (43:12...43:26))))
		"#;
		let expected = expected.trim().replace('\t', "  ");
		assert_eq!(found, expected, "\n{}", tests::diff(&found, &expected));
	} else {
		panic!("Failed to find parent node");
	}
}

#[test]
fn binary_expr() {
	let tree = parse();
	// `*` on line 78
	// Expecting to match the BinaryExpr `light.color * ambient_strength`
	let target = span![77:33...77:34];
	let line = get_line(target);
	let slice = &line[target.start.character..target.end.character];
	assert_eq!(slice, "*");

	if let Some(node) = utils::find_parent::<Expr>(&tree, target) {
		// FIXME: Use some sort of snapshot-testing library -- this is not sustainable
		let found = format!("{:#?}", node);
		let expected = r#"
(Expr::Binary (BinaryExpr
	lhs: (Expr::Primary (PrimaryExpr
		expr: (Expr::Ident (IdentExpr::Leaf `light` (Ident (78:22...78:27)))),
		postfix: (PostfixExpr
			accessor: (Accessor::Dot `.` (Punct (78:27...78:28))),
			expr: (Expr::Primary (PrimaryExpr
				expr: (Expr::Ident (IdentExpr::Leaf `color` (Field (78:28...78:33)))),
			)),
		),
	)),
	op: `*` (Operator (78:34...78:35)),
	rhs: (Expr::Primary (PrimaryExpr
		expr: (Expr::Ident (IdentExpr::Leaf `ambient_strength` (Ident (78:36...78:52)))),
	)),
))
		"#;
		let expected = expected.trim().replace('\t', "  ");
		assert_eq!(found, expected, "\n{}", tests::diff(&found, &expected));
	} else {
		panic!("Failed to find parent node");
	}
}

#[test]
fn expression_tree() {
	let tree = parse();
	// `model_matrix_1` on line 43
	// Expecting to find all expression parents of the identifier
	let target = span![42:11...42:25];
	let line = get_line(target);
	let slice = &line[target.start.character..target.end.character];
	assert_eq!(slice, "model_matrix_1");

	let results = utils::find_parents::<Expr>(&tree, target);
	let result = format!("{results:#?}");
	let expected = r#"
[
		(Expr::Primary (PrimaryExpr
			expr: (Expr::Ident (IdentExpr::Leaf `instance` (Ident (43:3...43:11)))),
			postfix: (PostfixExpr
				accessor: (Accessor::Dot `.` (Punct (43:11...43:12))),
				expr: (Expr::Primary (PrimaryExpr
					expr: (Expr::Ident (IdentExpr::Leaf `model_matrix_1` (Field (43:12...43:26)))),
				)),
			),
		)),
		(Expr::TypeCtor (TypeCtorExpr
			ty: (TypeDecl
				name: (IdentExpr::Leaf `mat4x4` (Type (41:21...41:27))),
				child_ty: (TypeDecl
					name: (IdentExpr::Leaf `f32` (Type (41:28...41:31))),
				),
			),
			arguments: (ArgumentList
				brace_open: `(` (Brace (41:32...41:33)),
				arguments: [
					(Expr::Primary (PrimaryExpr
						expr: (Expr::Ident (IdentExpr::Leaf `instance` (Ident (42:3...42:11)))),
						postfix: (PostfixExpr
							accessor: (Accessor::Dot `.` (Punct (42:11...42:12))),
							expr: (Expr::Primary (PrimaryExpr
								expr: (Expr::Ident (IdentExpr::Leaf `model_matrix_0` (Field (42:12...42:26)))),
							)),
						),
					)),
					(Expr::Primary (PrimaryExpr
						expr: (Expr::Ident (IdentExpr::Leaf `instance` (Ident (43:3...43:11)))),
						postfix: (PostfixExpr
							accessor: (Accessor::Dot `.` (Punct (43:11...43:12))),
							expr: (Expr::Primary (PrimaryExpr
								expr: (Expr::Ident (IdentExpr::Leaf `model_matrix_1` (Field (43:12...43:26)))),
							)),
						),
					)),
					(Expr::Primary (PrimaryExpr
						expr: (Expr::Ident (IdentExpr::Leaf `instance` (Ident (44:3...44:11)))),
						postfix: (PostfixExpr
							accessor: (Accessor::Dot `.` (Punct (44:11...44:12))),
							expr: (Expr::Primary (PrimaryExpr
								expr: (Expr::Ident (IdentExpr::Leaf `model_matrix_2` (Field (44:12...44:26)))),
							)),
						),
					)),
					(Expr::Primary (PrimaryExpr
						expr: (Expr::Ident (IdentExpr::Leaf `instance` (Ident (45:3...45:11)))),
						postfix: (PostfixExpr
							accessor: (Accessor::Dot `.` (Punct (45:11...45:12))),
							expr: (Expr::Primary (PrimaryExpr
								expr: (Expr::Ident (IdentExpr::Leaf `model_matrix_3` (Field (45:12...45:26)))),
							)),
						),
					)),
				],
				brace_close: `)` (Brace (46:2...46:3)),
			),
		)),
		(Expr::Primary (PrimaryExpr
			expr: (Expr::TypeCtor (TypeCtorExpr
				ty: (TypeDecl
					name: (IdentExpr::Leaf `mat4x4` (Type (41:21...41:27))),
					child_ty: (TypeDecl
						name: (IdentExpr::Leaf `f32` (Type (41:28...41:31))),
					),
				),
				arguments: (ArgumentList
					brace_open: `(` (Brace (41:32...41:33)),
					arguments: [
						(Expr::Primary (PrimaryExpr
							expr: (Expr::Ident (IdentExpr::Leaf `instance` (Ident (42:3...42:11)))),
							postfix: (PostfixExpr
								accessor: (Accessor::Dot `.` (Punct (42:11...42:12))),
								expr: (Expr::Primary (PrimaryExpr
									expr: (Expr::Ident (IdentExpr::Leaf `model_matrix_0` (Field (42:12...42:26)))),
								)),
							),
						)),
						(Expr::Primary (PrimaryExpr
							expr: (Expr::Ident (IdentExpr::Leaf `instance` (Ident (43:3...43:11)))),
							postfix: (PostfixExpr
								accessor: (Accessor::Dot `.` (Punct (43:11...43:12))),
								expr: (Expr::Primary (PrimaryExpr
									expr: (Expr::Ident (IdentExpr::Leaf `model_matrix_1` (Field (43:12...43:26)))),
								)),
							),
						)),
						(Expr::Primary (PrimaryExpr
							expr: (Expr::Ident (IdentExpr::Leaf `instance` (Ident (44:3...44:11)))),
							postfix: (PostfixExpr
								accessor: (Accessor::Dot `.` (Punct (44:11...44:12))),
								expr: (Expr::Primary (PrimaryExpr
									expr: (Expr::Ident (IdentExpr::Leaf `model_matrix_2` (Field (44:12...44:26)))),
								)),
							),
						)),
						(Expr::Primary (PrimaryExpr
							expr: (Expr::Ident (IdentExpr::Leaf `instance` (Ident (45:3...45:11)))),
							postfix: (PostfixExpr
								accessor: (Accessor::Dot `.` (Punct (45:11...45:12))),
								expr: (Expr::Primary (PrimaryExpr
									expr: (Expr::Ident (IdentExpr::Leaf `model_matrix_3` (Field (45:12...45:26)))),
								)),
							),
						)),
					],
					brace_close: `)` (Brace (46:2...46:3)),
				),
			)),
		)),
]
	"#;
	let expected = expected.trim().replace('\t', "  ");
	assert_eq!(&result, &expected, "\n{}", tests::diff(&result, &expected));
}

fn parse() -> SyntaxTree {
	match ParseStream::from(PROGRAM).parse::<SyntaxTree>() {
		Ok(tree) => tree,
		Err(err) => {
			eprintln!("{}", err);
			panic!();
		}
	}
}

fn get_line(target: Span) -> &'static str {
	let Some(line) = PROGRAM.lines().enumerate().find_map(|(idx, line)| {
		if idx == target.start.line {
			Some(line)
		} else {
			None
		}
	}) else {
		panic!(
			"Incorrect target span -- line {} does not exist in the source file",
			target.start.line + 1,
		);
	};

	line
}
