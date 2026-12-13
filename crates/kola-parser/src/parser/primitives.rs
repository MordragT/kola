use std::fmt::Debug;

use kola_combinators::combinator::Combinator;
use kola_combinators::primitive::just;
use kola_combinators::select;
use kola_interner::StrKey;
use kola_lexer::{
    token::{Lexeme, TokenKind},
    vocabulary::Word,
};

use super::ParseInput;
use crate::semantic::{Ctrl, Delim, Kw, Op, SemanticToken, Symbol};

/// Match the spelling expected by the grammar and record its interpretation.
const fn terminal<'t, T: Copy + Debug>(
    expected: Lexeme<'static>,
    value: T,
    semantic: SemanticToken,
) -> impl const Combinator<ParseInput<'t>, T> + Clone {
    just(expected)
        .to(value)
        .map_with(move |value, loc, input: &mut ParseInput<'t>| {
            input.state().insert_token(semantic, loc);
            value
        })
}

pub const fn op<'t>(op: Op) -> impl const Combinator<ParseInput<'t>, Op> + Clone {
    terminal(op.lexeme(), op, SemanticToken::Op(op))
}

pub const fn ctrl<'t>(ctrl: Ctrl) -> impl const Combinator<ParseInput<'t>, Ctrl> + Clone {
    terminal(ctrl.lexeme(), ctrl, SemanticToken::Ctrl(ctrl))
}

pub const fn kw<'t>(kw: Kw) -> impl const Combinator<ParseInput<'t>, Kw> + Clone {
    terminal(kw.lexeme(), kw, SemanticToken::Kw(kw))
}

pub const fn open_delim<'t>(
    delim: Delim,
) -> impl const Combinator<ParseInput<'t>, SemanticToken> + Clone {
    let semantic = SemanticToken::Open(delim);
    terminal(delim.open().lexeme(), semantic, semantic)
}

pub const fn close_delim<'t>(
    delim: Delim,
) -> impl const Combinator<ParseInput<'t>, SemanticToken> + Clone {
    let semantic = SemanticToken::Close(delim);
    terminal(delim.close().lexeme(), semantic, semantic)
}

pub(super) const fn lower_word<'t>() -> impl const Combinator<ParseInput<'t>, &'t str> + Clone {
    select!(Lexeme { kind: TokenKind::Word, text }
        if !is_upper(text) && !Word::is_reserved(text) => text)
}

pub const fn symbol<'t>(role: Symbol) -> impl const Combinator<ParseInput<'t>, StrKey> + Clone {
    select!(Lexeme { kind: TokenKind::Word, text } if !Word::is_reserved(text) => text).map_with(
        move |text, loc, input: &mut ParseInput<'t>| {
            input.state().insert_token(SemanticToken::Symbol(role), loc);
            input.state().intern(text)
        },
    )
}

pub const fn lower_symbol<'t>(
    role: Symbol,
) -> impl const Combinator<ParseInput<'t>, StrKey> + Clone {
    lower_word().map_with(move |text, loc, input: &mut ParseInput<'t>| {
        input.state().insert_token(SemanticToken::Symbol(role), loc);
        input.state().intern(text)
    })
}

pub const fn upper_symbol<'t>(
    role: Symbol,
) -> impl const Combinator<ParseInput<'t>, StrKey> + Clone {
    select!(Lexeme { kind: TokenKind::Word, text }
        if is_upper(text) && !Word::is_reserved(text) => text)
    .map_with(move |text, loc, input: &mut ParseInput<'t>| {
        input.state().insert_token(SemanticToken::Symbol(role), loc);
        input.state().intern(text)
    })
}

fn is_upper(text: &str) -> bool {
    text.as_bytes().first().is_some_and(u8::is_ascii_uppercase)
}
