use pm2::Literal;
use proc_macro::TokenStream;
use quote::quote;
use syn::{
	parse::{Parse, ParseStream},
	parse_macro_input, Ident, ItemFn,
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
	let SnapshotTest { node_type, code } = parse_macro_input!(input as SnapshotTest);

	quote! {{
		use ::std::fmt::Write;

		eprintln!("Crate directory: {}", ::core::env!("CARGO_MANIFEST_DIR"));
		eprintln!("Module path: {}", ::std::module_path!());
		eprintln!("Function name: {__func_name__}\n");

		let snap_counts = __SNAPSHOT_COUNTS__.get_or_init(|| Default::default());
		let index = {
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
		};

		let input = #code;
		let mut parser = crate::ParseStream::from(input);

		let result = match parser.parse::<#node_type>() {
			Ok(tree) => ::std::format!("{tree:#?}"),
			Err(err) => ::std::format!("{err}"),
		};

		let crate::ParseResult { comments, errors, .. } = parser.into_inner();

		let comments = comments
			.into_iter()
			.fold(::std::string::String::new(), |mut accum, comment| {
				use ::std::fmt::Write;
				::std::writeln!(&mut accum, "{comment:#?}").unwrap();
				accum
			});

		let errors = errors
			.into_iter()
			.fold(::std::string::String::new(), |mut accum, error| {
				use ::std::fmt::Write;
				::std::writeln!(&mut accum, "{error}").unwrap();
				accum
			});

		let title = ::std::format!("{__func_name__} / #{index}");

		let mut snapshot = ::std::format!(
			"================================================================================\n\
			{title}\n\
			================================================================================\n\
			{result}\n"
		);

		if !comments.is_empty() {
			::std::writeln!(
				&mut snapshot,
				"--- Comments -------------------------------------------------------------------\n\
				{comments}"
			).unwrap();
		}

		if !errors.is_empty() {
			::std::writeln!(
				&mut snapshot,
				"--- Errors ---------------------------------------------------------------------\n\
				{errors}"
			).unwrap();
		}

		::std::writeln!(&mut snapshot, "{}", "=".repeat(80)).unwrap();

		let crate_root = ::core::env!("CARGO_MANIFEST_DIR");
		let mod_path = ::std::module_path!().split("::").skip(1);
		let mut dirname = ::std::path::PathBuf::from(crate_root);
		dirname.push("snapshots");
		dirname.extend(mod_path);

		let filename = ::std::format!("{__func_name__}-{:03}.wgsl-ast", index);
		let full_path = dirname.join(&filename);

		// eprintln!("{:?}", dirname.join(&filename));
		// eprintln!("{snapshot}");

		if full_path.exists() {
			let existing = ::std::fs::read_to_string(&full_path).unwrap();
			if (existing != snapshot) {
				if ::std::matches!(
					::std::env::var("WGSL_UPDATE_SNAPSHOTS")
						.as_ref()
						.map(|var| var.as_str()),
					Ok("true"),
				) {
					::std::fs::write(&full_path, &snapshot).unwrap();
				} else {
					::core::panic!(
						"Snapshot for {filename:?} does not match!\n\
						Review the diff below and run `nx test parser --update` to update the snapshot:\n\
						{}",
						crate::tests::diff(&existing, &snapshot),
					);
				}
			}
		} else {
			::std::fs::create_dir_all(&dirname).unwrap();
			::std::fs::write(&full_path, &snapshot).unwrap();
		}
	}}
	.into()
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

struct SnapshotTest {
	node_type: Ident,
	code: Literal,
}

impl Parse for SnapshotTest {
	fn parse(input: ParseStream) -> syn::Result<Self> {
		let node_type = input.parse()?;
		let code = input.parse()?;

		Ok(Self { node_type, code })
	}
}
