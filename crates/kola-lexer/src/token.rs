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

/// A formatting context for displaying lexer tokens with their locations.
pub struct TokenPrinter<'t>(pub PrintOptions, pub &'t str);

impl<'a> Notate<'a, Tokens> for TokenPrinter<'_> {
    fn notate(self, tokens: &Tokens, arena: &'a Bump) -> Notation<'a> {
        let tokens = tokens
            .iter()
            .map(|token| {
                let lexeme = token.lexeme(self.1);
                let head_str = format!("{:?}", lexeme.text);
                let head = head_str.display_in(arena);

                let kind = match lexeme.kind {
                    TokenKind::Word => "word".blue().display_in(arena),
                    TokenKind::Number => "number".green().display_in(arena),
                    TokenKind::String => "string".green().display_in(arena),
                    TokenKind::Punct => "punctuation".red().display_in(arena),
                    TokenKind::Comment => "comment".yellow().display_in(arena),
                    TokenKind::DocComment => "doc comment".yellow().display_in(arena),
                };
                let span = token.span.display_in(arena);

                let rhs = [kind, ", ".display_in(arena), span]
                    .concat_in(arena)
                    .enclose(arena.just('('), arena.just(')'), arena);

                let spacing_width = (self.0.width as usize / 3)
                    .checked_sub(head_str.len())
                    .unwrap_or(1);
                let spacing = arena.just(' ').repeat(spacing_width, arena);

                let single = [spacing, rhs.clone()].concat_in(arena).flatten(arena);
                let multi = [arena.newline(), rhs].concat_in(arena).indent(arena);

                head.then(single.or(multi, arena), arena)
                    .then(arena.newline(), arena)
            })
            .collect_in::<bumpalo::collections::Vec<_>>(arena);

        arena.concat(tokens.into_bump_slice())
    }
}
