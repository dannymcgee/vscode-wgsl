use bevy_derive::{Deref, DerefMut};
use gramatika::{
	ArcStr, DebugLisp, Parse, ParseStream, Span, Spanned, SpannedError, Substr, Token,
};
use parser::ParseStreamer;

use self::{
	chunk::{Chunk, ChunkKind},
	dir::Directive,
};

mod chunk {
	use core::fmt;

	use gramatika::{DebugLisp, DebugLispToken, Span, Substr, Token};

	#[derive(Token, gramatika::Lexer, DebugLispToken)]
	pub enum Chunk {
		#[pattern = r" *#if(n?def)? .+"]
		BranchStart(Substr, Span),

		#[pattern = r" *#else .+"]
		#[pattern = r" *#else"]
		BranchFork(Substr, Span),

		#[pattern = r" *#endif .+"]
		#[pattern = r" *#endif"]
		BranchEnd(Substr, Span),

		#[pattern = r".+"]
		Line(Substr, Span),
	}

	impl fmt::Debug for Chunk {
		fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
			DebugLisp::fmt(self, f, 0)
		}
	}

	impl fmt::Display for Chunk {
		fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
			write!(f, "{}", self.lexeme())
		}
	}
}

mod dir {
	use core::fmt;

	use gramatika::{DebugLisp, DebugLispToken, Span, Substr, Token};

	#[derive(Token, gramatika::Lexer, DebugLispToken)]
	pub enum Directive {
		#[pattern = "#ifn?def"]
		IfDef(Substr, Span),

		#[pattern = "#if"]
		If(Substr, Span),

		#[pattern = "#else ifn?def"]
		ElseIfDef(Substr, Span),

		#[pattern = "#else if"]
		ElseIf(Substr, Span),

		#[pattern = "#else"]
		Else(Substr, Span),

		#[pattern = "#endif"]
		Endif(Substr, Span),

		#[discard]
		#[pattern = r"\s*//.*"]
		Comment(Substr, Span),

		#[pattern = r".+"]
		Expr(Substr, Span),
	}

	impl fmt::Debug for Directive {
		fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
			DebugLisp::fmt(self, f, 0)
		}
	}

	impl fmt::Display for Directive {
		fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
			write!(f, "{}", self.lexeme())
		}
	}
}

#[derive(DebugLisp, Default, Deref, DerefMut)]
pub struct PreParsed {
	pub sections: Vec<Section>,
}

#[derive(DebugLisp)]
pub enum Section {
	Text(Text),
	Branch(Box<Branch>),
	Error(SpannedError),
}

pub struct Text {
	pub text: Substr,
	pub span: Span,
}

#[derive(DebugLisp)]
pub struct Branch {
	pub directive: Directive,
	pub condition: Option<parser::expr::Expr>,
	pub body: Vec<Section>,
	pub else_: Option<Box<Branch>>,
}

pub fn parse<S>(input: S) -> gramatika::Result<(ArcStr, PreParsed)>
where S: Into<ArcStr> {
	let input = input.into();
	let mut parser = ParseStream::<Chunk, chunk::Lexer>::from(input.clone());
	let result = parser.parse()?;

	Ok((input, result))
}

impl Parse for PreParsed {
	type Stream = ParseStream<Chunk, chunk::Lexer>;

	fn parse(input: &mut Self::Stream) -> gramatika::Result<Self> {
		let mut result = Self::default();

		while !input.is_empty() {
			result.push(input.parse()?);
		}

		Ok(result)
	}
}

impl Parse for Section {
	type Stream = ParseStream<Chunk, chunk::Lexer>;

	fn parse(input: &mut Self::Stream) -> gramatika::Result<Self> {
		match input.peek().cloned() {
			Some(Chunk::Line(_, _)) => Ok(Section::Text(input.parse()?)),
			Some(Chunk::BranchStart(_, _)) => Ok(Section::Branch(Box::new(input.parse()?))),
			Some(_) => {
				let chunk = input.next().unwrap();
				Ok(Section::Error(SpannedError {
					message: "Unexpected input".into(),
					source: input.source(),
					span: Some(chunk.span()),
				}))
			}
			None => Ok(Section::Error(SpannedError {
				message: "Unexpected end of input".into(),
				source: input.source(),
				span: input.prev().map(|token| token.span()),
			})),
		}
	}
}

impl Parse for Text {
	type Stream = ParseStream<Chunk, chunk::Lexer>;

	fn parse(input: &mut Self::Stream) -> gramatika::Result<Self> {
		let (mut text, mut span) = input.consume_kind(ChunkKind::Line)?.as_inner();

		while let Some(Chunk::Line(next_text, next_span)) = input.peek() {
			text = parser::utils::join_substrs(&text, next_text);
			span = span.through(*next_span);
			input.next();
		}

		Ok(Self { text, span })
	}
}

impl Parse for Branch {
	type Stream = ParseStream<Chunk, chunk::Lexer>;

	fn parse(input: &mut Self::Stream) -> gramatika::Result<Self> {
		// TODO: We could use this span to adjust the spans of the directive and
		//       condition, but is it worth the effort?
		let (line, _line_span) = match input.next() {
			Some(Chunk::BranchStart(line, span) | Chunk::BranchFork(line, span)) => (line, span),
			Some(other) => {
				return Err(SpannedError {
					message: "Expected `#if ...`, `#ifdef ...` or `#else ...`".into(),
					source: input.source(),
					span: Some(other.span()),
				});
			}
			None => {
				return Err(SpannedError {
					message: "Unexpected end of input".into(),
					source: input.source(),
					span: input.prev().map(|token| token.span()),
				});
			}
		};
		// eprintln!("PROCESSING BRANCH:\n   `{line}` ({line_span:?})");

		let mut dir_parser = ParseStream::<Directive, dir::Lexer>::from(line.as_str());
		let directive = dir_parser
			.next()
			.ok_or_else(|| unexpected_eof(dir_parser.source()))?;

		let condition = if dir_parser.check_kind(dir::DirectiveKind::Expr) {
			let expr = dir_parser.consume_kind(dir::DirectiveKind::Expr)?.lexeme();
			let mut wgsl_parser = parser::ParseStream::from(expr.as_str());
			Some(wgsl_parser.parse()?)
		} else {
			None
		};

		let mut body = vec![];
		while !input.check_kind(ChunkKind::BranchEnd) && !input.check_kind(ChunkKind::BranchFork) {
			body.push(input.parse()?);
		}

		let else_ = if input.check_kind(ChunkKind::BranchFork) {
			Some(Box::new(input.parse()?))
		} else {
			None
		};

		if !directive.lexeme().starts_with("#else") {
			input.consume_kind(ChunkKind::BranchEnd)?;
		}

		Ok(Self {
			directive,
			condition,
			body,
			else_,
		})
	}
}

fn unexpected_eof(source: ArcStr) -> SpannedError {
	SpannedError {
		message: "Unexpected end of input".into(),
		source,
		span: None,
	}
}

impl DebugLisp for Text {
	fn fmt(&self, f: &mut std::fmt::Formatter, indent: usize) -> std::fmt::Result {
		writeln!(f, r#"(Text """"#)?;

		for (idx, line) in self.text.lines().enumerate() {
			writeln!(f, "{:>3} | {line}", self.span.start.line + idx + 1)?;
		}

		write!(f, r#"{}""")"#, gramatika::debug::INDENT.repeat(indent))?;

		Ok(())
	}
}
