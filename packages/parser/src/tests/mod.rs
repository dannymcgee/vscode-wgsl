mod comment;
mod common;
mod decl;
mod e2e;
mod expr;
mod lexer;
mod scopes;
mod stmt;
mod traversal;
mod utils;

use gramatika::{Parse, ParseStreamer};
use similar::{ChangeTag, TextDiff};
use std::fmt::{self, Write};

use crate::ParseStream;

fn parse<P>(input: &str)
where P: Parse<Stream = crate::ParseStream> + fmt::Debug {
	match ParseStream::from(input).parse::<P>() {
		Ok(tree) => eprintln!("{:#?}", tree),
		Err(err) => {
			eprintln!("{}", err);
			panic!();
		}
	}
}

fn diff(a: &str, b: &str) -> String {
	let diff = TextDiff::from_lines(a, b);

	diff.iter_all_changes()
		.fold(String::new(), |mut accum, change| {
			let sign = match change.tag() {
				ChangeTag::Insert => "+",
				ChangeTag::Delete => "-",
				ChangeTag::Equal => " ",
			};

			let _ = write!(accum, "{}{}", sign, change);
			accum
		})
}

fn assert_matches<P>(source: &str, expected: &str)
where P: Parse<Stream = crate::ParseStream> + fmt::Debug {
	let result = match ParseStream::from(source).parse::<P>() {
		Ok(node) => format!("{node:#?}"),
		Err(err) => {
			panic!("{err}");
		}
	};
	let expected = expected.trim().replace('\t', "  ");

	assert_eq!(result, expected, "\n{}", diff(&result, &expected));
}

fn expect_error<P>(source: &str, expected: &str)
where P: Parse<Stream = crate::ParseStream> + fmt::Debug {
	let result = match ParseStream::from(source).parse::<P>() {
		Ok(node) => format!("{node:#?}"),
		Err(err) => format!("{err}"),
	};
	let result = result.trim();
	let expected = expected.trim();

	assert_eq!(result, expected, "\n{}", diff(result, expected));
}

macro_rules! token {
	($Variant:ident $lexeme:literal $($span:tt)+) => {
		$crate::token::Token::$Variant(
			::gramatika::arcstr::literal_substr!($lexeme),
			token!($($span)+),
		)
	};
	(($start_line:literal : $start_char:literal .. $end_line:literal : $end_char:literal)) => {
		::gramatika::Span::new(($start_line-1, $start_char-1), ($end_line-1, $end_char-1))
	};
}

use token;
