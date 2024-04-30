use core::fmt;

mod decl_lookup;
pub mod naga;

pub use decl_lookup::{find_decl, FindDeclResult};

pub fn log_error<E: fmt::Display>(result: Result<(), E>) {
	if let Err(err) = result {
		eprintln!("{err}");
	}
}
