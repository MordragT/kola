//! Stored token spans and borrowed views of their source spellings.

use std::fmt;

use kola_print::prelude::*;
use kola_span::Span;

/// The lexical shape of a token.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TokenKind {
    Word,
    Number,
    String,
    Punct,
    Comment,
    DocComment,
}

/// A token addressed by byte offsets within its source buffer.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Token {
    pub kind: TokenKind,
    pub span: Span,
}

impl Token {
    /// Borrow the exact spelling from the source buffer that produced this token.
    pub fn lexeme(self, source: &str) -> Lexeme<'_> {
        Lexeme {
            kind: self.kind,
            text: &source[self.span.start..self.span.end],
        }
    }
}

/// An actual or expected token's lexical shape and spelling.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Lexeme<'t> {
    pub kind: TokenKind,
    pub text: &'t str,
}

impl fmt::Display for Lexeme<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.text)
    }
}

/// The tokens of one source buffer, in source order.
pub type Tokens = Vec<Token>;

/// Displays one token per row with its byte span, kind, and source spelling.
pub struct TokenPrinter<'t>(pub &'t str);

impl<'a> Notate<'a, Tokens> for TokenPrinter<'_> {
    fn notate(self, tokens: &Tokens, arena: &'a Bump) -> Notation<'a> {
        let span_width = tokens
            .last()
            .map_or(0, |token| token.span.to_string().len());
        let style = owo_colors::Style::new();

        tokens
            .iter()
            .map(|token| {
                let lexeme = token.lexeme(self.0);
                let (kind, style) = match lexeme.kind {
                    TokenKind::Word => ("word", style.blue()),
                    TokenKind::Number => ("number", style.green()),
                    TokenKind::String => ("string", style.green()),
                    TokenKind::Punct => ("punct", style.red()),
                    TokenKind::Comment => ("comment", style.yellow()),
                    TokenKind::DocComment => ("doc", style.yellow()),
                };
                let span = token.span.to_string();
                [
                    format_args!("{span:<span_width$}  ").display_in(arena),
                    format_args!("{kind:<7}").display_with_in(style, arena),
                    arena.notate("  "),
                    lexeme.text.display_in(arena),
                ]
                .concat_in(arena)
            })
            .concat_by(arena.newline(), arena)
    }
}
