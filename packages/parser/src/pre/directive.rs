use core::fmt;

use gramatika::{DebugLisp, Position, Span, Substr, Token};

#[derive(Token, DebugLispToken)]
pub enum Directive {
	#[pattern = "#ifdef"]
	IfDef(Substr, Span),

	#[pattern = "#ifndef"]
	IfNDef(Substr, Span),

	#[pattern = "#if"]
	If(Substr, Span),

	#[pattern = "#else ifdef"]
	ElseIfDef(Substr, Span),

	#[pattern = "#else ifndef"]
	ElseIfNDef(Substr, Span),

	#[pattern = "#else if"]
	ElseIf(Substr, Span),

	#[pattern = "#else"]
	Else(Substr, Span),

	#[pattern = "#endif"]
	Endif(Substr, Span),
}

impl fmt::Debug for Directive {
	fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
		DebugLisp::fmt(self, f, 0)
	}
}

impl fmt::Display for Directive {
	fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
		write!(f, "{}", self.lexeme())
	}
}

pub struct DirectiveLexer {
	input: Substr,
	remaining: Substr,
	current: Position,
	lookahead: Position,
}

impl DirectiveLexer {
	pub fn from_substr(input: Substr, span: Span) -> Self {
		Self {
			remaining: input.clone(),
			input,
			current: span.start,
			lookahead: span.start,
		}
	}

	/// Consumes the lexer, returning the remaining (unscanned) portion of the
	/// input, and the cursor position at the start of the returned substring.
	pub fn stop(self) -> (Substr, Position) {
		(self.remaining, self.current)
	}
}

// FIXME: This is a hack/experiment to allow for switching into and out of a
//        different lexer in the middle of parsing an input string. Consider
//        upstreaming the changes here to Gramatika (both the `stop` method and
//        the `Substr` instead of `ArcStr` as input, which avoids needing to
//        copy the underlying string when making the switch)
impl gramatika::Lexer for DirectiveLexer {
	type Output = Directive;

	fn new(_: gramatika::ArcStr) -> Self {
		// FIXME
		panic!("Use `DirectiveLexer::from_substr` instead");
	}

	fn source(&self) -> gramatika::ArcStr {
		self.input.parent().clone()
	}

	fn scan_token(&mut self) -> Option<Self::Output> {
		let result = None
			.or_else(|| Directive::match_if_def(&self.remaining))
			.or_else(|| Directive::match_if_n_def(&self.remaining))
			.or_else(|| Directive::match_if(&self.remaining))
			.or_else(|| Directive::match_else_if_def(&self.remaining))
			.or_else(|| Directive::match_else_if_n_def(&self.remaining))
			.or_else(|| Directive::match_else_if(&self.remaining))
			.or_else(|| Directive::match_else(&self.remaining))
			.or_else(|| Directive::match_endif(&self.remaining));

		match result {
			Some((start, end, kind)) => {
				use DirectiveKind::*;

				let ctor = match kind {
					IfDef => Directive::IfDef,
					IfNDef => Directive::IfNDef,
					If => Directive::If,
					ElseIfDef => Directive::ElseIfDef,
					ElseIfNDef => Directive::ElseIfNDef,
					ElseIf => Directive::ElseIf,
					Else => Directive::Else,
					Endif => Directive::Endif,
				};
				let lexeme = self.remaining.substr(start..end);

				self.lookahead.character += end;
				let span = Span {
					start: self.current,
					end: self.lookahead,
				};

				let token = ctor(lexeme, span);

				self.remaining = self.remaining.substr(end..);
				self.current = self.lookahead;

				if DirectiveKind::discards().contains(&kind) {
					self.scan_token()
				} else {
					Some(token)
				}
			}
			None => self.remaining.clone().chars().next().and_then(|c| match c {
				'\n' => {
					self.lookahead.line += 1;
					self.lookahead.character = 0;
					self.current = self.lookahead;
					self.remaining = self.remaining.substr(1..);

					self.scan_token()
				}
				other if other.is_whitespace() => {
					let len = other.len_utf8();

					self.lookahead.character += len;
					self.current.character += len;
					self.remaining = self.remaining.substr(len..);

					self.scan_token()
				}
				other => panic!("Unsupported input: `{other}` at {:?}", self.current),
			}),
		}
	}
}
