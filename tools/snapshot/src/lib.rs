use pm2::Literal;
use proc_macro::TokenStream;
use quote::quote;
use syn::{
	parse::{Parse, ParseStream},
	parse_macro_input, Ident, ItemFn,
};

/// ```ignore
/// #[snapshot_test]
/// fn import_path_decl() {
///     snapshot!(SyntaxTree r#"
///         // Insert WGSL code here
///     "#)
/// }
/// ```
#[proc_macro]
pub fn snapshot(input: TokenStream) -> TokenStream {
	let SnapshotTest { node_type, code } = parse_macro_input!(input as SnapshotTest);

	quote! {{
		eprintln!("Crate directory: {}", ::core::env!("CARGO_MANIFEST_DIR"));
		eprintln!("Module path: {}", ::std::module_path!());
		eprintln!("Function name: {__FUNC_NAME__}\n");

		let input = #code;
		let mut parser = crate::ParseStream::from(input);
		match parser.parse::<#node_type>() {
			Ok(tree) => {
				let tree = ::std::format!("{tree:#?}");
				eprintln!("Tree: {tree}");
			}
			Err(err) => {
				panic!("{err}");
			}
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
			let __FUNC_NAME__ = stringify!(#name);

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
