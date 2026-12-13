//! Fixed source spellings shared by the lexer and grammar.

use std::{collections::HashMap, ops::Deref, sync::LazyLock};

use strum::VariantArray;

use crate::token::{Lexeme, TokenKind};

/// Recognized punctuation spellings, including adjacent empty parentheses.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, VariantArray)]
pub enum Punct {
    Equals,
    Plus,
    PlusEq,
    Minus,
    MinusEq,
    Star,
    StarEq,
    Slash,
    SlashEq,
    Percent,
    PercentEq,
    Less,
    Greater,
    LessEq,
    GreaterEq,
    Bang,
    DoubleAmpersand,
    DoublePipe,
    DoubleEquals,
    BangEq,
    Ampersand,
    DoublePlus,
    Dot,
    TripleDot,
    Colon,
    DoubleColon,
    Comma,
    Tick,
    At,
    Tilde,
    Pipe,
    PipeGreater,
    LessPipe,
    Backslash,
    Arrow,
    DoubleArrow,
    LeftParen,
    RightParen,
    LeftBracket,
    RightBracket,
    LeftBrace,
    RightBrace,
    EmptyParens,
}

impl Punct {
    /// The exact spelling recognized in source.
    pub const fn spelling(self) -> &'static str {
        match self {
            Self::Equals => "=",
            Self::Plus => "+",
            Self::PlusEq => "+=",
            Self::Minus => "-",
            Self::MinusEq => "-=",
            Self::Star => "*",
            Self::StarEq => "*=",
            Self::Slash => "/",
            Self::SlashEq => "/=",
            Self::Percent => "%",
            Self::PercentEq => "%=",
            Self::Less => "<",
            Self::Greater => ">",
            Self::LessEq => "<=",
            Self::GreaterEq => ">=",
            Self::Bang => "!",
            Self::DoubleAmpersand => "&&",
            Self::DoublePipe => "||",
            Self::DoubleEquals => "==",
            Self::BangEq => "!=",
            Self::Ampersand => "&",
            Self::DoublePlus => "++",
            Self::Dot => ".",
            Self::TripleDot => "...",
            Self::Colon => ":",
            Self::DoubleColon => "::",
            Self::Comma => ",",
            Self::Tick => "'",
            Self::At => "@",
            Self::Tilde => "~",
            Self::Pipe => "|",
            Self::PipeGreater => "|>",
            Self::LessPipe => "<|",
            Self::Backslash => "\\",
            Self::Arrow => "->",
            Self::DoubleArrow => "=>",
            Self::LeftParen => "(",
            Self::RightParen => ")",
            Self::LeftBracket => "[",
            Self::RightBracket => "]",
            Self::LeftBrace => "{",
            Self::RightBrace => "}",
            Self::EmptyParens => "()",
        }
    }

    /// The lexical value used to match this punctuation in the grammar.
    pub const fn lexeme(self) -> Lexeme<'static> {
        Lexeme {
            kind: TokenKind::Punct,
            text: self.spelling(),
        }
    }

    /// Find the longest punctuation spelling at the start of the input.
    pub(super) fn prefix(text: &str) -> Option<&'static str> {
        static SPELLINGS: LazyLock<(HashMap<&'static [u8], Punct>, usize)> = LazyLock::new(|| {
            let spellings = Punct::VARIANTS
                .iter()
                .copied()
                .map(|punct| (punct.spelling().as_bytes(), punct))
                .collect::<HashMap<_, _>>();
            let max_len = spellings
                .keys()
                .map(|spelling| spelling.len())
                .max()
                .unwrap_or(0);
            (spellings, max_len)
        });

        let (spellings, max_len) = SPELLINGS.deref();
        // A candidate length can fall inside a UTF-8 character.
        let bytes = text.as_bytes();
        (1..=bytes.len().min(*max_len))
            .rev()
            .find_map(|len| spellings.get(&bytes[..len]))
            .map(|punct| punct.spelling())
    }
}

/// Reserved words, including boolean spellings and the stand-alone underscore.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, VariantArray)]
pub enum Word {
    None,
    Module,
    Import,
    Effect,
    Type,
    Forall,
    Fn,
    Do,
    Let,
    In,
    If,
    Then,
    Else,
    Case,
    Handle,
    With,
    Over,
    Using,
    Private,
    True,
    False,
    Underscore,
}

impl Word {
    /// The exact spelling recognized in source.
    pub const fn spelling(self) -> &'static str {
        match self {
            Self::None => "None",
            Self::Module => "module",
            Self::Import => "import",
            Self::Effect => "effect",
            Self::Type => "type",
            Self::Forall => "forall",
            Self::Fn => "fn",
            Self::Do => "do",
            Self::Let => "let",
            Self::In => "in",
            Self::If => "if",
            Self::Then => "then",
            Self::Else => "else",
            Self::Case => "case",
            Self::Handle => "handle",
            Self::With => "with",
            Self::Over => "over",
            Self::Using => "using",
            Self::Private => "private",
            Self::True => "true",
            Self::False => "false",
            Self::Underscore => "_",
        }
    }

    /// The lexical value used to match this reserved word in the grammar.
    pub const fn lexeme(self) -> Lexeme<'static> {
        Lexeme {
            kind: TokenKind::Word,
            text: self.spelling(),
        }
    }

    /// Whether a whole word is reserved and therefore unavailable as an identifier.
    pub const fn is_reserved(text: &str) -> bool {
        let mut index = 0;
        while index < Self::VARIANTS.len() {
            if same_bytes(text.as_bytes(), Self::VARIANTS[index].spelling().as_bytes()) {
                return true;
            }
            index += 1;
        }
        false
    }
}

const fn same_bytes(left: &[u8], right: &[u8]) -> bool {
    if left.len() != right.len() {
        return false;
    }
    let mut index = 0;
    while index < left.len() {
        if left[index] != right[index] {
            return false;
        }
        index += 1;
    }
    true
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn recognizes_every_punctuation_spelling() {
        for &punct in Punct::VARIANTS {
            let spelling = punct.spelling();
            assert_eq!(Punct::prefix(spelling), Some(spelling));
            assert_eq!(Punct::prefix(&format!("{spelling}é")), Some(spelling));
        }
    }

    #[test]
    fn recognizes_only_whole_reserved_words() {
        const IMPORT: bool = Word::is_reserved("import");
        const IMPORTS: bool = Word::is_reserved("imports");
        assert!(IMPORT);
        assert!(!IMPORTS);

        for &word in Word::VARIANTS {
            assert!(Word::is_reserved(word.spelling()));
        }
    }
}
