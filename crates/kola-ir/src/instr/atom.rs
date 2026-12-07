use derive_more::From;
use std::fmt;

use crate::impl_try_as;
use kola_builtins::{BuiltinId, BuiltinType};
use kola_interner::{StrInterner, StrKey, ext::InternerExt};
use kola_print::prelude::*;
use kola_utils::DisplayWith;

use super::{Expr, Symbol};
use crate::{
    id::Id,
    ir::{IrBuilder, IrView},
    print::IrPrinter,
};

/// The parameter and body of a function atom, which captures its environment when evaluated.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Func {
    pub param: Symbol,
    pub body: Id<Expr>,
}

impl Func {
    pub fn new(param: Symbol, body: impl Into<Expr>, builder: &mut IrBuilder) -> Self {
        let body = builder.add(body.into());
        Self { param, body }
    }
}

// fn <param> =>
//   <label>: return <arg>;
//
// fn <param> =>
//     <label>: return
//       <arg>;
impl<'a> Notate<'a, Func> for IrPrinter<'a> {
    fn notate(self, node: &Func, arena: &'a Bump) -> Notation<'a> {
        let Func { param, body } = node;

        let param = param.display_in(arena);
        let body = self.notate(body, arena);

        let head = [
            "fn ".red().display_in(arena),
            param,
            " =>".blue().display_in(arena),
        ]
        .concat_in(arena)
        .flatten(arena);

        let body = arena.newline().then(body, arena).indent(arena);

        head.then(body, arena)
    }
}

/// An interned variant tag that constructs a variant when applied to a payload.
#[derive(Debug, From, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Tag(pub StrKey);

impl DisplayWith<StrInterner> for Tag {
    fn fmt(&self, f: &mut fmt::Formatter<'_>, interner: &StrInterner) -> fmt::Result {
        write!(f, "#{}", interner[self.0].blue())
    }
}

/// An opaque identity for a non-builtin type, carried as a runtime value.
#[derive(Debug, From, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Witness(pub Symbol);

impl fmt::Display for Witness {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "w{}", self.0.0)
    }
}

/// An interned field label that the program can carry as a value.
#[derive(Debug, From, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Label(pub StrKey);

impl DisplayWith<StrInterner> for Label {
    fn fmt(&self, f: &mut fmt::Formatter<'_>, interner: &StrInterner) -> fmt::Result {
        write!(f, "'{}", interner[self.0].blue())
    }
}

/// An operand that supplies a value within the current machine step.
///
/// An expression is atomic when its evaluation, in well-formed IR, meets
/// all four conditions.
///
/// - It always terminates.
/// - It has no side effects.
/// - It has no control effects.
/// - It produces a value without error.
///
/// Literals supply values directly and symbols read them from the environment.
/// A function atom captures the environment to form a closure. The function
/// body is an [`Expr`] that runs when the closure is called.
#[derive(Debug, From, Clone, Copy, PartialEq)]
pub enum Atom {
    Noop,
    Bool(bool),
    Char(char),
    Num(f64),
    Str(StrKey),
    Func(Func),
    Symbol(Symbol),
    Builtin(BuiltinId),
    Tag(Tag),
    Witness(Witness),
    BuiltinWitness(BuiltinType),
    Label(Label),
}

impl<T> From<&T> for Atom
where
    T: Into<Atom> + Copy,
{
    fn from(value: &T) -> Self {
        (*value).into()
    }
}

impl_try_as!(
    Atom,
    Bool(bool),
    Char(char),
    Num(f64),
    Str(StrKey),
    Func(Func),
    Symbol(Symbol),
    Builtin(BuiltinId),
    Tag(Tag),
    Witness(Witness)
);

impl<'a> Notate<'a, Id<Atom>> for IrPrinter<'a> {
    fn notate(self, node: &Id<Atom>, arena: &'a Bump) -> Notation<'a> {
        let notation = match self.ir.instr(*node) {
            Atom::Noop => "noop".red().display_in(arena),
            Atom::Bool(b) => b.green().display_in(arena),
            Atom::Char(c) => format!("'{}'", c.green()).display_in(arena),
            Atom::Num(n) => n.green().display_in(arena),
            Atom::Str(s) => format_args!("\"{}\"", self.interner[s].green()).display_in(arena),
            Atom::Func(f) => self.notate(&f, arena),
            Atom::Symbol(s) => s.display_in(arena),
            Atom::Builtin(b) => b.display_in(arena),
            Atom::Tag(t) => self.interner.with(&t).display_in(arena),
            Atom::Witness(w) => w.display_in(arena),
            Atom::BuiltinWitness(bw) => bw.display_in(arena),
            Atom::Label(l) => self.interner.with(&l).display_in(arena),
        };

        notation
            .clone()
            .flatten(arena)
            .or(notation.indent(arena), arena)
    }
}
