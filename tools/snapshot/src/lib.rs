use proc_macro::TokenStream;
use quote::{format_ident, quote};
use syn::{
	parenthesized,
	parse::{Parse, ParseStream},
	parse_macro_input, token, Expr, Ident, ItemFn, Token,
};

#[proc_macro]
pub fn begin_snapshots(_: TokenStream) -> TokenStream {
	quote! {
		#[allow(non_upper_case_globals)]
		static __SNAPSHOT_COUNTS__:
			::std::sync::OnceLock<
				::parking_lot::ReentrantMutex<
					::std::cell::RefCell<
						::std::collections::HashMap<&'static str, usize>
					>
				>
			> = ::std::sync::OnceLock::new();
	}
	.into()
}

/// ```ignore
/// #[snapshot_test]
/// fn my_snapshot_test() {
///     snapshot!(SyntaxTree r#"
///         // Insert WGSL code here
///     "#)
/// }
/// ```
#[proc_macro]
pub fn snapshot(input: TokenStream) -> TokenStream {
	match parse_macro_input!(input as SnapshotTest) {
		SnapshotTest::Parse(parse_input) => snapshot_parse(parse_input),
		SnapshotTest::FmtArgs(args) => snapshot_fmt(args),
	}
}

fn snapshot_parse(input: SnapshotParse) -> TokenStream {
	let SnapshotParse {
		node_type,
		with_comments,
		with_errors,
		with_tokens,
		code,
	} = input;

	let snapshot_index_ident = format_ident!("index");
	let snapshot_index = make_snapshot_index_expr();

	let module_path_ident = format_ident!("mod_path");
	let module_path_expr = make_module_path_expr();

	let title_ident = format_ident!("title");
	let title_expr = make_title_expr(&module_path_ident, &snapshot_index_ident);

	let snapshot_ident = format_ident!("snapshot");
	let snapshot_header_expr = make_snapshot_header_expr(&title_ident);

	let parser_ident = format_ident!("parser");

	#[rustfmt::skip]
	let write_comments = make_write_comments_stmts(
		&parser_ident,
		with_comments.as_ref(),
		&snapshot_ident,
	);
	#[rustfmt::skip]
	let write_errors = make_write_errors_stmts(
		&parser_ident,
		with_errors.as_ref(),
		&snapshot_ident,
	);
	#[rustfmt::skip]
	let write_tokens = make_write_tokens_stmts(
		&parser_ident,
		with_tokens.as_ref(),
		&snapshot_ident,
	);

	let check_and_update_snapshot = make_snapshot_check_and_update_stmts(
		&title_ident,
		&module_path_ident,
		&snapshot_index_ident,
		&snapshot_ident,
	);

	quote! {{
		use ::std::fmt::Write;
		use ::itertools::Itertools;

		use crate::ParseStreamer;

		let #snapshot_index_ident = #snapshot_index;
		let #module_path_ident = #module_path_expr;

		let input = #code;
		// lol this is fine
		let mut #parser_ident = <<#node_type as gramatika::Parse>::Stream as From<&str>>::from(input);

		let result = match #parser_ident.parse::<#node_type>() {
			Ok(tree) => ::std::format!("{tree:#?}"),
			Err(err) => ::std::format!("{err}"),
		};

		let #title_ident = #title_expr;
		let mut #snapshot_ident = #snapshot_header_expr;

		::std::write!(&mut #snapshot_ident, "\n{result}").unwrap();

		#write_comments

		#write_errors

		#write_tokens

		::std::writeln!(&mut #snapshot_ident, "\n{}", "=".repeat(80)).unwrap();

		#check_and_update_snapshot
	}}
	.into()
}

fn snapshot_fmt(args: pm2::TokenStream) -> TokenStream {
	let snapshot_index_ident = format_ident!("index");
	let snapshot_index = make_snapshot_index_expr();

	let module_path_ident = format_ident!("mod_path");
	let module_path_expr = make_module_path_expr();

	let title_ident = format_ident!("title");
	let title_expr = make_title_expr(&module_path_ident, &snapshot_index_ident);

	let snapshot_ident = format_ident!("snapshot");
	let snapshot_header_expr = make_snapshot_header_expr(&title_ident);

	let check_and_update_snapshot = make_snapshot_check_and_update_stmts(
		&title_ident,
		&module_path_ident,
		&snapshot_index_ident,
		&snapshot_ident,
	);

	quote! {{
		use ::std::fmt::Write;
		use ::itertools::Itertools;

		let #snapshot_index_ident = #snapshot_index;
		let #module_path_ident = #module_path_expr;

		let #title_ident = #title_expr;
		let mut #snapshot_ident = #snapshot_header_expr;

		::std::write!(&mut #snapshot_ident, "\n{}", ::std::format!(#args)).unwrap();
		::std::writeln!(&mut #snapshot_ident, "\n{}", "=".repeat(80)).unwrap();

		#check_and_update_snapshot
	}}
	.into()
}

fn make_snapshot_index_expr() -> pm2::TokenStream {
	quote! {{
		let snap_counts = __SNAPSHOT_COUNTS__.get_or_init(Default::default);
		let guard = snap_counts.lock();
		let mut counts = guard.borrow_mut();
		let index = if let Some(count) = counts.get_mut(__func_name__) {
			*count += 1;
			*count
		} else {
			counts.insert(__func_name__, 1);
			1
		};
		index
	}}
}

fn make_module_path_expr() -> pm2::TokenStream {
	quote! {
		::std::module_path!()
			.split("::")
			.skip(1)
			.collect_vec()
	}
}

fn make_title_expr(module_path: &pm2::Ident, snapshot_index: &pm2::Ident) -> pm2::TokenStream {
	quote! {
		::std::format!(
			"{}::{__func_name__} / #{}",
			#module_path.iter().join("::"),
			#snapshot_index,
		)
	}
}

fn make_snapshot_header_expr(title: &pm2::Ident) -> pm2::TokenStream {
	quote! {
		::std::format!(
			"================================================================================\n\
			{}\n\
			================================================================================",
			#title,
		)
	}
}

fn make_snapshot_check_and_update_stmts(
	title: &pm2::Ident,
	module_path: &pm2::Ident,
	snapshot_index: &pm2::Ident,
	snapshot: &pm2::Ident,
) -> pm2::TokenStream {
	quote! {
		let crate_root = ::core::env!("CARGO_MANIFEST_DIR");
		let mut dirname = ::std::path::PathBuf::from(crate_root);
		dirname.push("snapshots");
		dirname.extend(#module_path);

		let filename = ::std::format!("{__func_name__}-{:03}.wgsl-ast", #snapshot_index);
		let full_path = dirname.join(&filename);

		fn eq_disregard_line_endings(lhs: &str, rhs: &str) -> bool {
			let lhs_norm = lhs.replace("\r\n", "\n");
			let rhs_norm = rhs.replace("\r\n", "\n");
			lhs_norm == rhs_norm
		}

		if full_path.exists() {
			let existing = ::std::fs::read_to_string(&full_path).unwrap();
			if !eq_disregard_line_endings(&existing, &#snapshot) {
				if ::std::matches!(
					::std::env::var("WGSL_UPDATE_SNAPSHOTS")
						.as_ref()
						.map(|var| var.as_str()),
					Ok("true"),
				) {
					::std::fs::write(&full_path, &#snapshot).unwrap();
				} else {
					::core::panic!(
						"Snapshot for {filename:?} does not match!\n\
						Review the diff below and run `nx test parser --update` to update the snapshot:\n\
						{}",
						crate::tests::diff(&existing, &#snapshot),
					);
				}
			}
		} else {
			if ::std::matches!(
				::std::env::var("WGSL_NEVER_CREATE_SNAPSHOTS")
					.as_ref()
					.map(|var| var.as_str()),
				Ok("true"),
			) {
				::core::panic!(
					"No snapshot exists for test case \"{}\"",
					#title
				);
			} else {
				::std::fs::create_dir_all(&dirname).unwrap();
				::std::fs::write(&full_path, &#snapshot).unwrap();
			}
		}
	}
}

fn make_write_comments_stmts(
	parser: &pm2::Ident,
	with_comments: Option<&pm2::Ident>,
	snapshot: &pm2::Ident,
) -> pm2::TokenStream {
	let Some(with_comments) = with_comments else {
		return quote! {};
	};

	let output = quote! {{
		let comments = #with_comments::get(&#parser);
		let last = if comments.is_empty() { 0 } else { comments.len() - 1 };

		let comments = comments
			.iter()
			.enumerate()
			.fold(::std::string::String::new(), |mut accum, (idx, comment)| {
				if idx == last {
					::std::write!(&mut accum, "{comment:#?}").unwrap();
				} else {
					::std::writeln!(&mut accum, "{comment:#?}").unwrap();
				}
				accum
			});

		if !comments.is_empty() {
			::std::write!(
				&mut #snapshot,
				"\n--- Comments -------------------------------------------------------------------\n\
				{comments}"
			).unwrap();
		}
	}};

	::quote::quote_spanned!(with_comments.span()=> #output)
}

fn make_write_errors_stmts(
	parser: &pm2::Ident,
	with_errors: Option<&pm2::Ident>,
	snapshot: &pm2::Ident,
) -> pm2::TokenStream {
	let Some(with_errors) = with_errors else {
		return quote! {};
	};

	let output = quote! {{
		let errors = #with_errors::get(&#parser)
			.iter()
			.fold(::std::string::String::new(), |mut accum, error| {
				::std::write!(&mut accum, "{error}").unwrap();
				accum
			});

		if !errors.is_empty() {
			::std::write!(
				&mut #snapshot,
				"\n--- Errors ---------------------------------------------------------------------\n\
				{errors}"
			).unwrap();
		}
	}};

	::quote::quote_spanned!(with_errors.span()=> #output)
}

fn make_write_tokens_stmts(
	parser: &pm2::Ident,
	with_tokens: Option<&pm2::Ident>,
	snapshot: &pm2::Ident,
) -> pm2::TokenStream {
	let Some(with_tokens) = with_tokens else {
		return quote! {};
	};

	let output = quote! {{
		let tokens = #with_tokens::into(#parser);

		let last = if tokens.is_empty() { 0 } else { tokens.len() - 1 };
		let tokens = tokens
			.into_iter()
			.enumerate()
			.fold(::std::string::String::new(), |mut accum, (idx, token)| {
				if idx == last {
					::std::write!(&mut accum, "{token:?}").unwrap();
				} else {
					::std::writeln!(&mut accum, "{token:?}").unwrap();
				}
				accum
			});

		if !tokens.is_empty() {
			::std::write!(
				&mut #snapshot,
				"\n--- Tokens ---------------------------------------------------------------------\n\
				{tokens}"
			).unwrap();
		}
	}};

	::quote::quote_spanned!(with_tokens.span()=> #output)
}

#[proc_macro_attribute]
pub fn snapshot_test(_attr: TokenStream, item: TokenStream) -> TokenStream {
	let func = parse_macro_input!(item as ItemFn);
	let signature = func.sig;
	let name = signature.ident.clone();
	let stmts = func.block.stmts;

	quote! {
		#[test]
		#signature {
			#[allow(non_snake_case)]
			let __func_name__ = stringify!(#name);

			#(#stmts)*
		}
	}
	.into()
}

enum SnapshotTest {
	Parse(SnapshotParse),
	FmtArgs(pm2::TokenStream),
}

struct SnapshotParse {
	node_type: Ident,
	with_comments: Option<Ident>,
	with_errors: Option<Ident>,
	with_tokens: Option<Ident>,
	code: Expr,
}

impl Parse for SnapshotTest {
	fn parse(input: ParseStream) -> syn::Result<Self> {
		if input.peek(syn::Ident) {
			Ok(Self::Parse(input.parse()?))
		} else {
			Ok(Self::FmtArgs(input.parse()?))
		}
	}
}

impl Parse for SnapshotParse {
	fn parse(input: ParseStream) -> syn::Result<Self> {
		let node_type = input.parse()?;

		let mut with_comments = None;
		let mut with_errors = None;
		let mut with_tokens = None;

		if input.peek(token::Paren) {
			let content;
			parenthesized!(content in input);
			let idents = content.parse_terminated(Ident::parse, Token![,])?;
			for ident in idents {
				if ident == "WithComments" {
					with_comments = Some(ident);
				} else if ident == "WithErrors" {
					with_errors = Some(ident);
				} else if ident == "WithTokens" {
					with_tokens = Some(ident);
				} else {
					return Err(syn::Error::new(
						ident.span(),
						"Expected `WithComments`, `WithErrors`, or `WithTokens`",
					));
				}
			}
		}

		let code = input.parse()?;

		Ok(Self {
			node_type,
			with_comments,
			with_errors,
			with_tokens,
			code,
		})
	}
}
