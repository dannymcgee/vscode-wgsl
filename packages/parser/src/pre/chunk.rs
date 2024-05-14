use core::fmt;

use gramatika::{DebugLisp, Span, Substr, Token as _};

#[derive(Token, Lexer, DebugLispToken)]
pub enum Chunk {
	#[pattern = r"[ \t]*#define .+"]
	Definition(Substr, Span),

	#[pattern = r"[ \t]*#if(n?def)? .+"]
	BranchStart(Substr, Span),

	#[pattern = r"[ \t]*#else .+"]
	#[pattern = r"[ \t]*#else"]
	BranchFork(Substr, Span),

	#[pattern = r"[ \t]*#endif .+"]
	#[pattern = r"[ \t]*#endif"]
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
