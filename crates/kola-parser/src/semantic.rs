//! Token classifications assigned by the grammar for editor highlighting.

use std::fmt;

use derive_more::Display;
use kola_lexer::token::{CloseT, Ctrl, CtrlT, Delim, Kw, KwT, LiteralT, Op, OpT, OpenT};
use kola_span::Located;
use serde::{Deserialize, Serialize};

macro_rules! semantic_conversion {
    ($kind:ident, $token:ident) => {
        const impl From<$kind> for SemanticToken {
            fn from(value: $kind) -> Self {
                Self::$kind(value)
            }
        }

        const impl<'t> From<$token<'t>> for SemanticToken {
            fn from(value: $token<'t>) -> Self {
                Self::$kind(value.into())
            }
        }
    };
}

semantic_conversion!(Kw, KwT);
semantic_conversion!(Op, OpT);
semantic_conversion!(Ctrl, CtrlT);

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

const impl<'t> From<LiteralT<'t>> for Literal {
    fn from(value: LiteralT<'t>) -> Self {
        match value {
            LiteralT::Unit => Literal::Unit,
            LiteralT::Num(_) => Literal::Num,
            LiteralT::Str(_) => Literal::Str,
            LiteralT::Bool(_) => Literal::Bool,
        }
    }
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

const impl<'t> From<OpenT<'t>> for SemanticToken {
    fn from(value: OpenT<'t>) -> Self {
        if value == OpenT::PAREN {
            SemanticToken::Open(Delim::Paren)
        } else if value == OpenT::BRACKET {
            SemanticToken::Open(Delim::Bracket)
        } else if value == OpenT::BRACE {
            SemanticToken::Open(Delim::Brace)
        } else if value == OpenT::ANGLE {
            SemanticToken::Open(Delim::Angle)
        } else {
            unreachable!()
        }
    }
}

const impl<'t> From<CloseT<'t>> for SemanticToken {
    fn from(value: CloseT<'t>) -> Self {
        if value == CloseT::PAREN {
            SemanticToken::Close(Delim::Paren)
        } else if value == CloseT::BRACKET {
            SemanticToken::Close(Delim::Bracket)
        } else if value == CloseT::BRACE {
            SemanticToken::Close(Delim::Brace)
        } else if value == CloseT::ANGLE {
            SemanticToken::Close(Delim::Angle)
        } else {
            unreachable!()
        }
    }
}

const impl<'t> From<LiteralT<'t>> for SemanticToken {
    fn from(value: LiteralT<'t>) -> Self {
        Self::Literal(Literal::from(value))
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
            Self::Open(Delim::Paren) => write!(f, "("),
            Self::Open(Delim::Bracket) => write!(f, "["),
            Self::Open(Delim::Brace) => write!(f, "{{"),
            Self::Open(Delim::Angle) => write!(f, "<"),
            Self::Close(Delim::Paren) => write!(f, ")"),
            Self::Close(Delim::Bracket) => write!(f, "]"),
            Self::Close(Delim::Brace) => write!(f, "}}"),
            Self::Close(Delim::Angle) => write!(f, ">"),
        }
    }
}
