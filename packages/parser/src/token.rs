//! Defines the lexical [`Token`]s of the WGSL grammar, and an auto-generated
//! [`Lexer`].
//!
//! [`Token`]: enum@Token
//! [`Lexer`]: struct@Lexer

use core::fmt;
use std::hash::Hash;

use gramatika::{Span, Spanned, Substr, Token as _};

#[derive(DebugLispToken, Token, Lexer)]
pub enum Token {
	#[pattern = r"[\[\](){}]"]
	Brace(Substr, Span),

	#[pattern = "//"]
	#[pattern = r"/\*"]
	CommentStart(Substr, Span),

	#[pattern = r"\*/"]
	CommentEnd(Substr, Span),

	#[subset_of(Ident)]
	#[pattern = r"(bool|[fiu](8|16|32|64))"] // Primitives
	#[pattern = r"(mat[2-4]x[2-4][fh]?|vec[2-4][iufh]?)"] // Math
	#[pattern = r"((binding_)?array|atomic|ptr)"]
	#[pattern = r"(sampler(_comparison)?)"]
	#[pattern = r"(texture_(depth_)?multisampled_2d)"]
	#[pattern = r"(texture_external)"]
	#[pattern = r"(texture_depth_(2d|cube)(_array)?)"]
	#[pattern = r"(texture_(1d|2d(_array)?|3d|cube(_array)?))"]
	#[pattern = r"(texture_storage_(1d|2d(_array)?|3d))"]
	Type(Substr, Span),

	#[pattern = r"#(define_import_path|import)"]
	// #[pattern = r"#(if(n?def)?|else|endif)"] // TODO
	Directive(Substr, Span),

	#[pattern = r"#if.*"]
	#[pattern = r"#else.*"]
	#[pattern = r"#endif.*"]
	Pragma(Substr, Span),

	#[pattern = r"#\{.+?\}"]
	#[pattern = r"#[a-zA-Z_][a-zA-Z0-9_]*"]
	PreprocessorInsertion(Substr, Span),

	#[subset_of(Ident)]
	#[pattern = r"(const|fn|let|struct|type|var|export)"]
	#[pattern = r"(function|private|read(_write)?|storage|uniform|workgroup|write)"]
	#[pattern = r"(break|case|continu(e|ing)|default|else|fallthrough|for|if|loop|return|switch|from)"]
	#[pattern = r"(true|false)"]
	#[pattern = r"(bitcast|discard|enable|import)"]
	Keyword(Substr, Span),

	#[pattern = "[a-zA-Z_][0-9a-zA-Z_]*"]
	Ident(Substr, Span),

	// Decimal
	#[pattern = r"0[fh]"]
	#[pattern = r"[1-9][0-9]*[fh]"]
	#[pattern = r"[0-9]*\.[0-9]+([eE][-+]?[0-9]+)?[fh]?"]
	#[pattern = r"[0-9]+\.[0-9]*([eE][-+]?[0-9]+)?[fh]?"]
	#[pattern = r"[0-9]+[eE][+-]?[0-9]+[fh]?"]
	// Hex
	#[pattern = r"0[xX][0-9a-fA-F]*\.[0-9a-fA-F]+([pP][-+]?[0-9]+[fh]?)?"]
	#[pattern = r"0[xX][0-9a-fA-F]+\.[0-9a-fA-F]*([pP][-+]?[0-9]+[fh]?)?"]
	#[pattern = r"0[xX][0-9a-fA-F]+[pP][-+]?[0-9]+[fh]?"]
	FloatLiteral(Substr, Span),

	// Hex
	#[pattern = "0[xX][0-9a-fA-F]+[iu]?"]
	// Decimal
	#[pattern = "0[iu]?"]
	#[pattern = "[1-9][0-9]*[iu]?"]
	IntLiteral(Substr, Span),

	#[pattern = r#""[-_ ./a-zA-Z0-9]+""#]
	Path(Substr, Span),

	#[pattern = "->"]
	#[pattern = r"[-+*/%&|^]="]
	#[pattern = r"<<=|>>="]
	#[pattern = r"&&?|\|\|?|--?|\+\+?|>>|<<"]
	#[pattern = "[=!<>]=?"]
	#[pattern = "[%*/~^]"]
	Operator(Substr, Span),

	#[pattern = r"::?|[,.;@]"]
	Punct(Substr, Span),

	#[pattern = r"\S+"]
	Unrecognized(Substr, Span),

	// Tokens without patterns -- need to be upgraded
	Attribute(Substr, Span),
	Function(Substr, Span),
	Param(Substr, Span),
	Struct(Substr, Span),
	Field(Substr, Span),
	// TODO: Rename this to `Namespace`
	Module(Substr, Span),
	Plain(Substr, Span),
}

impl From<(TokenKind, Substr, Span)> for Token {
	fn from((kind, substr, span): (TokenKind, Substr, Span)) -> Self {
		match kind {
			TokenKind::Brace => Token::Brace(substr, span),
			TokenKind::CommentStart => Token::CommentStart(substr, span),
			TokenKind::CommentEnd => Token::CommentEnd(substr, span),
			TokenKind::Type => Token::Type(substr, span),
			TokenKind::Directive => Token::Directive(substr, span),
			TokenKind::Pragma => Token::Pragma(substr, span),
			TokenKind::PreprocessorInsertion => Token::PreprocessorInsertion(substr, span),
			TokenKind::Keyword => Token::Keyword(substr, span),
			TokenKind::Ident => Token::Ident(substr, span),
			TokenKind::FloatLiteral => Token::FloatLiteral(substr, span),
			TokenKind::IntLiteral => Token::IntLiteral(substr, span),
			TokenKind::Path => Token::Path(substr, span),
			TokenKind::Operator => Token::Operator(substr, span),
			TokenKind::Punct => Token::Punct(substr, span),
			TokenKind::Unrecognized => Token::Unrecognized(substr, span),
			TokenKind::Attribute => Token::Attribute(substr, span),
			TokenKind::Function => Token::Function(substr, span),
			TokenKind::Param => Token::Param(substr, span),
			TokenKind::Struct => Token::Struct(substr, span),
			TokenKind::Field => Token::Field(substr, span),
			TokenKind::Module => Token::Module(substr, span),
			TokenKind::Plain => Token::Plain(substr, span),
		}
	}
}

impl fmt::Debug for Token {
	fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
		<Self as gramatika::DebugLisp>::fmt(self, f, 0)
	}
}

impl fmt::Display for Token {
	fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
		write!(f, "{}", self.lexeme())
	}
}

impl Hash for Token {
	fn hash<H>(&self, state: &mut H)
	where H: std::hash::Hasher {
		self.kind().hash(state);
		self.lexeme().hash(state);
		self.span().hash(state);
	}
}

impl PartialEq for Token {
	fn eq(&self, other: &Self) -> bool {
		self.kind() == other.kind()
			&& self.lexeme() == other.lexeme()
			&& self.span() == other.span()
	}
}

impl Eq for Token {}
