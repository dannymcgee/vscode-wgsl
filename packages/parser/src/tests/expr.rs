use gramatika::ParseStreamer;

use crate::{expr::Expr, stmt::Stmt, tests, ParseStream};

#[test]
fn unary_pre_expr() {
	super::parse::<Expr>("-foo");
	super::parse::<Expr>("!foo");
	super::parse::<Expr>("~foo");
	super::parse::<Expr>("*foo");
	super::parse::<Expr>("&foo");
}

#[test]
fn unary_post_expr() {
	super::parse::<Expr>("foo++");
	super::parse::<Expr>("foo--");
}

#[test]
fn binary_expr() {
	super::parse::<Expr>("2 + 2");
	super::parse::<Expr>("2 + 2 * 4");
	super::parse::<Expr>("2 * 2 + 4");
	super::parse::<Expr>("idx % 15 == 0");
}

#[test]
fn type_ctor_expr() {
	super::parse::<Expr>("vec3<f32>(1.0, 1.0, 1.0)");
}

#[test]
fn group_expr() {
	super::parse::<Expr>("(2 + 2) * 4");
}

#[test]
fn bitcast_expr() {
	super::parse::<Expr>("bitcast<f32>(foo)");
}

#[test]
fn literal_expr() {
	super::parse::<Expr>("42.42");
	super::parse::<Expr>("0x42.42");
	super::parse::<Expr>("0");
	super::parse::<Expr>("42u");
	super::parse::<Expr>("true");
}

#[test]
fn ident_expr() {
	super::parse::<Expr>("foo");
	super::parse::<Expr>("foo::bar");
}

#[test]
fn nested_namespaces() {
	super::assert_matches::<Expr>(
		"foo::bar::baz",
		r#"
(Expr::Primary (PrimaryExpr
	expr: (Expr::Ident (IdentExpr::Namespaced (NamespacedIdent
		namespace: `foo` (Module (1:1...1:4)),
		ident: (IdentExpr::Namespaced (NamespacedIdent
			namespace: `bar` (Module (1:6...1:9)),
			ident: (IdentExpr::Leaf `baz` (Ident (1:11...1:14))),
		)),
	))),
))
		"#,
	);
}

#[test]
fn assignment_expr() {
	super::parse::<Expr>("foo = 2");
	super::parse::<Expr>("foo.bar = 2");
	// super::parse::<Expr>("2 = 2"); ERROR: Invalid assignment target
}

#[test]
fn compound_assignment_expr() {
	super::parse::<Expr>("foo += 2");
	super::parse::<Expr>("foo -= 2");
	super::parse::<Expr>("foo *= 2");
	super::parse::<Expr>("foo /= 2");
	super::parse::<Expr>("foo %= 2");
	super::parse::<Expr>("foo &= 2");
	super::parse::<Expr>("foo |= 2");
	super::parse::<Expr>("foo ^= 2");
	super::parse::<Expr>("foo >>= 2");
	super::parse::<Expr>("foo <<= 2");
}

#[test]
fn fn_call_expr() {
	super::assert_matches::<Expr>(
		"max(4, 2)",
		r#"
(Expr::Primary (PrimaryExpr
	expr: (Expr::FnCall (FnCallExpr
		ident: (IdentExpr::Leaf `max` (Function (1:1...1:4))),
		arguments: (ArgumentList
			brace_open: `(` (Brace (1:4...1:5)),
			arguments: [
				(Expr::Primary (PrimaryExpr
					expr: (Expr::Literal `4` (IntLiteral (1:5...1:6))),
				)),
				(Expr::Primary (PrimaryExpr
					expr: (Expr::Literal `2` (IntLiteral (1:8...1:9))),
				)),
			],
			brace_close: `)` (Brace (1:9...1:10)),
		),
	)),
))
		"#,
	);

	super::assert_matches::<Expr>(
		"some::imported_fn(4, 2)",
		r#"
(Expr::Primary (PrimaryExpr
	expr: (Expr::FnCall (FnCallExpr
		ident: (IdentExpr::Namespaced (NamespacedIdent
			namespace: `some` (Module (1:1...1:5)),
			ident: (IdentExpr::Leaf `imported_fn` (Function (1:7...1:18))),
		)),
		arguments: (ArgumentList
			brace_open: `(` (Brace (1:18...1:19)),
			arguments: [
				(Expr::Primary (PrimaryExpr
					expr: (Expr::Literal `4` (IntLiteral (1:19...1:20))),
				)),
				(Expr::Primary (PrimaryExpr
					expr: (Expr::Literal `2` (IntLiteral (1:22...1:23))),
				)),
			],
			brace_close: `)` (Brace (1:23...1:24)),
		),
	)),
))
		"#,
	);
}

#[test]
fn primary_expr_postfixes() {
	super::assert_matches::<Expr>(
		"foo.bar.baz",
		r#"
(Expr::Primary (PrimaryExpr
	expr: (Expr::Ident (IdentExpr::Leaf `foo` (Ident (1:1...1:4)))),
	postfix: (PostfixExpr
		accessor: (Accessor::Dot `.` (Punct (1:4...1:5))),
		expr: (Expr::Primary (PrimaryExpr
			expr: (Expr::Ident (IdentExpr::Leaf `bar` (Field (1:5...1:8)))),
			postfix: (PostfixExpr
				accessor: (Accessor::Dot `.` (Punct (1:8...1:9))),
				expr: (Expr::Primary (PrimaryExpr
					expr: (Expr::Ident (IdentExpr::Leaf `baz` (Field (1:9...1:12)))),
				)),
			),
		)),
	),
))
		"#,
	);

	super::assert_matches::<Expr>(
		"foo.bar[baz]",
		r#"
(Expr::Primary (PrimaryExpr
	expr: (Expr::Ident (IdentExpr::Leaf `foo` (Ident (1:1...1:4)))),
	postfix: (PostfixExpr
		accessor: (Accessor::Dot `.` (Punct (1:4...1:5))),
		expr: (Expr::Primary (PrimaryExpr
			expr: (Expr::Ident (IdentExpr::Leaf `bar` (Field (1:5...1:8)))),
			postfix: (PostfixExpr
				accessor: (Accessor::Index
					`[` (Brace (1:8...1:9)),
					`]` (Brace (1:12...1:13)),
				),
				expr: (Expr::Primary (PrimaryExpr
					expr: (Expr::Ident (IdentExpr::Leaf `baz` (Ident (1:9...1:12)))),
				)),
			),
		)),
	),
))
		"#,
	);

	super::assert_matches::<Expr>(
		"foo.bar(4).baz(2)[0]",
		r#"
(Expr::Primary (PrimaryExpr
	expr: (Expr::Ident (IdentExpr::Leaf `foo` (Ident (1:1...1:4)))),
	postfix: (PostfixExpr
		accessor: (Accessor::Dot `.` (Punct (1:4...1:5))),
		expr: (Expr::Primary (PrimaryExpr
			expr: (Expr::FnCall (FnCallExpr
				ident: (IdentExpr::Leaf `bar` (Function (1:5...1:8))),
				arguments: (ArgumentList
					brace_open: `(` (Brace (1:8...1:9)),
					arguments: [
						(Expr::Primary (PrimaryExpr
							expr: (Expr::Literal `4` (IntLiteral (1:9...1:10))),
						)),
					],
					brace_close: `)` (Brace (1:10...1:11)),
				),
			)),
			postfix: (PostfixExpr
				accessor: (Accessor::Dot `.` (Punct (1:11...1:12))),
				expr: (Expr::Primary (PrimaryExpr
					expr: (Expr::FnCall (FnCallExpr
						ident: (IdentExpr::Leaf `baz` (Function (1:12...1:15))),
						arguments: (ArgumentList
							brace_open: `(` (Brace (1:15...1:16)),
							arguments: [
								(Expr::Primary (PrimaryExpr
									expr: (Expr::Literal `2` (IntLiteral (1:16...1:17))),
								)),
							],
							brace_close: `)` (Brace (1:17...1:18)),
						),
					)),
					postfix: (PostfixExpr
						accessor: (Accessor::Index
							`[` (Brace (1:18...1:19)),
							`]` (Brace (1:20...1:21)),
						),
						expr: (Expr::Primary (PrimaryExpr
							expr: (Expr::Literal `0` (IntLiteral (1:19...1:20))),
						)),
					),
				)),
			),
		)),
	),
))
		"#,
	);

	super::assert_matches::<Expr>(
		"foo.bar[0].xyz",
		r#"
(Expr::Primary (PrimaryExpr
	expr: (Expr::Ident (IdentExpr::Leaf `foo` (Ident (1:1...1:4)))),
	postfix: (PostfixExpr
		accessor: (Accessor::Dot `.` (Punct (1:4...1:5))),
		expr: (Expr::Primary (PrimaryExpr
			expr: (Expr::Ident (IdentExpr::Leaf `bar` (Field (1:5...1:8)))),
			postfix: (PostfixExpr
				accessor: (Accessor::Index
					`[` (Brace (1:8...1:9)),
					`]` (Brace (1:10...1:11)),
				),
				expr: (Expr::Primary (PrimaryExpr
					expr: (Expr::Literal `0` (IntLiteral (1:9...1:10))),
				)),
				postfix: (PostfixExpr
					accessor: (Accessor::Dot `.` (Punct (1:11...1:12))),
					expr: (Expr::Primary (PrimaryExpr
						expr: (Expr::Ident (IdentExpr::Leaf `xyz` (Field (1:12...1:15)))),
					)),
				),
			),
		)),
	),
))
		"#,
	);
}

// --- Regressions -----------------------------------------------------------------------

/// The postfix expression following `light.` should only encompass `color`,
/// instead of consuming `color * ambient_strength` as a binary expression
#[test]
fn limited_postfix_expr() {
	// FIXME: Use some sort of snapshot-testing library -- this is not sustainable
	match ParseStream::from("light.color * ambient_strength").parse::<Expr>() {
		Ok(expr) => {
			let parsed = format!("{:#?}", expr);
			let expected = r#"
(Expr::Binary (BinaryExpr
	lhs: (Expr::Primary (PrimaryExpr
		expr: (Expr::Ident (IdentExpr::Leaf `light` (Ident (1:1...1:6)))),
		postfix: (PostfixExpr
			accessor: (Accessor::Dot `.` (Punct (1:6...1:7))),
			expr: (Expr::Primary (PrimaryExpr
				expr: (Expr::Ident (IdentExpr::Leaf `color` (Field (1:7...1:12)))),
			)),
		),
	)),
	op: `*` (Operator (1:13...1:14)),
	rhs: (Expr::Primary (PrimaryExpr
		expr: (Expr::Ident (IdentExpr::Leaf `ambient_strength` (Ident (1:15...1:31)))),
	)),
))
			"#;
			let expected = expected.trim().replace('\t', "  ");

			assert_eq!(parsed, expected, "\n{}", tests::diff(&parsed, &expected));
		}
		Err(err) => {
			eprintln!("{}", err);
			panic!();
		}
	}
}

#[test]
fn chained_method_calls() {
	let stmt = r#"
let specular_strength = in
	.world_normal
	.dot(half_dir)
	.max(0.0)
	.pow(32.0);
	"#;
	match ParseStream::from(stmt).parse::<Stmt>() {
		Ok(tree) => {
			eprintln!("{:#?}", tree);
		}
		Err(err) => {
			eprintln!("{}", err);
		}
	}
}
