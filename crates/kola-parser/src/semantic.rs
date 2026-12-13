//! Token classifications assigned by the grammar for editor highlighting.

use std::fmt;

use derive_more::Display;
use kola_lexer::{
    token::Lexeme,
    vocabulary::{Punct, Word},
};
use kola_span::Located;
use serde::{Deserialize, Serialize};

/// A grammatical operator.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub enum Op {
    Assign,
    Add,
    AddAssign,
    Sub,
    SubAssign,
    Mul,
    MulAssign,
    Div,
    DivAssign,
    Rem,
    RemAssign,
    Less,
    Greater,
    LessEq,
    GreaterEq,
    Not,
    And,
    Or,
    Eq,
    NotEq,
    Merge,
    Concat,
}

impl Op {
    pub const fn repr(self) -> Punct {
        match self {
            Self::Assign => Punct::Equals,
            Self::Add => Punct::Plus,
            Self::AddAssign => Punct::PlusEq,
            Self::Sub => Punct::Minus,
            Self::SubAssign => Punct::MinusEq,
            Self::Mul => Punct::Star,
            Self::MulAssign => Punct::StarEq,
            Self::Div => Punct::Slash,
            Self::DivAssign => Punct::SlashEq,
            Self::Rem => Punct::Percent,
            Self::RemAssign => Punct::PercentEq,
            Self::Less => Punct::Less,
            Self::Greater => Punct::Greater,
            Self::LessEq => Punct::LessEq,
            Self::GreaterEq => Punct::GreaterEq,
            Self::Not => Punct::Bang,
            Self::And => Punct::DoubleAmpersand,
            Self::Or => Punct::DoublePipe,
            Self::Eq => Punct::DoubleEquals,
            Self::NotEq => Punct::BangEq,
            Self::Merge => Punct::Ampersand,
            Self::Concat => Punct::DoublePlus,
        }
    }

    pub const fn lexeme(self) -> Lexeme<'static> {
        self.repr().lexeme()
    }
}

impl fmt::Display for Op {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.lexeme().fmt(f)
    }
}

/// A grammatical keyword.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub enum Kw {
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
}

impl Kw {
    pub const fn repr(self) -> Word {
        match self {
            Self::None => Word::None,
            Self::Module => Word::Module,
            Self::Import => Word::Import,
            Self::Effect => Word::Effect,
            Self::Type => Word::Type,
            Self::Forall => Word::Forall,
            Self::Fn => Word::Fn,
            Self::Do => Word::Do,
            Self::Let => Word::Let,
            Self::In => Word::In,
            Self::If => Word::If,
            Self::Then => Word::Then,
            Self::Else => Word::Else,
            Self::Case => Word::Case,
            Self::Handle => Word::Handle,
            Self::With => Word::With,
            Self::Over => Word::Over,
            Self::Using => Word::Using,
            Self::Private => Word::Private,
        }
    }

    pub const fn lexeme(self) -> Lexeme<'static> {
        self.repr().lexeme()
    }
}

impl fmt::Display for Kw {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.lexeme().fmt(f)
    }
}

/// A grammatical control token.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub enum Ctrl {
    Dot,
    TripleDot,
    Colon,
    DoubleColon,
    Comma,
    Tick,
    At,
    Tilde,
    Pipe,
    PipeForward,
    PipeBackward,
    Backslash,
    Underscore,
    Arrow,
    DoubleArrow,
}

impl Ctrl {
    pub const fn lexeme(self) -> Lexeme<'static> {
        match self {
            Self::Dot => Punct::Dot.lexeme(),
            Self::TripleDot => Punct::TripleDot.lexeme(),
            Self::Colon => Punct::Colon.lexeme(),
            Self::DoubleColon => Punct::DoubleColon.lexeme(),
            Self::Comma => Punct::Comma.lexeme(),
            Self::Tick => Punct::Tick.lexeme(),
            Self::At => Punct::At.lexeme(),
            Self::Tilde => Punct::Tilde.lexeme(),
            Self::Pipe => Punct::Pipe.lexeme(),
            Self::PipeForward => Punct::PipeGreater.lexeme(),
            Self::PipeBackward => Punct::LessPipe.lexeme(),
            Self::Backslash => Punct::Backslash.lexeme(),
            Self::Underscore => Word::Underscore.lexeme(),
            Self::Arrow => Punct::Arrow.lexeme(),
            Self::DoubleArrow => Punct::DoubleArrow.lexeme(),
        }
    }
}

impl fmt::Display for Ctrl {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.lexeme().fmt(f)
    }
}

/// A grammatical pair of opening and closing delimiters.
#[derive(
    Debug, Display, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
pub enum Delim {
    Paren,
    Bracket,
    Brace,
    Angle,
}

impl Delim {
    pub const fn open(self) -> Punct {
        match self {
            Self::Paren => Punct::LeftParen,
            Self::Bracket => Punct::LeftBracket,
            Self::Brace => Punct::LeftBrace,
            Self::Angle => Punct::Less,
        }
    }

    pub const fn close(self) -> Punct {
        match self {
            Self::Paren => Punct::RightParen,
            Self::Bracket => Punct::RightBracket,
            Self::Brace => Punct::RightBrace,
            Self::Angle => Punct::Greater,
        }
    }
}

/// Token classifications emitted by grammar rules, paired with source locations.
pub type SemanticTokens = Vec<Located<SemanticToken>>;

#[derive(
    Debug, Display, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
pub enum Literal {
    Unit,
    Num,
    Bool,
    Str,
}

#[derive(
    Debug, Display, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
pub enum Symbol {
    Module,
    Kind,
    Effect,
    Type,
    TypeVar,
    Value,
    Tag,
    Unknown,
}

/// The role a token plays in the parsed syntax, used for editor highlighting.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub enum SemanticToken {
    Symbol(Symbol),
    Literal(Literal),
    Kw(Kw),
    Op(Op),
    Ctrl(Ctrl),
    Open(Delim),
    Close(Delim),
}

const impl From<Symbol> for SemanticToken {
    fn from(value: Symbol) -> Self {
        Self::Symbol(value)
    }
}

impl<'t> fmt::Display for SemanticToken {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Symbol(s) => write!(f, "{s}"),
            Self::Literal(l) => write!(f, "{l}"),
            Self::Kw(kw) => write!(f, "{kw}"),
            Self::Op(op) => write!(f, "{op}"),
            Self::Ctrl(c) => write!(f, "{c}"),
            Self::Open(delim) => write!(f, "{}", delim.open().lexeme()),
            Self::Close(delim) => write!(f, "{}", delim.close().lexeme()),
        }
    }
}
