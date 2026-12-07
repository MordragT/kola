use derive_more::{Display, From};
use std::fmt;

use crate::impl_try_as;
use kola_interner::StrKey;
use kola_print::prelude::*;

use super::{Atom, PatternMatcher, Symbol};
use crate::{
    id::Id,
    ir::{IrBuilder, IrView},
    print::IrPrinter,
};

/// An operation on one atomic operand.
#[derive(Debug, Display, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum UnaryOp {
    Neg,
    Not,
}

/// An operation on two atomic operands.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum BinaryOp {
    Add,
    Sub,
    Mul,
    Div,
    Rem,
    // Comparison
    Less,
    Greater,
    LessEq,
    GreaterEq,
    // Logical
    And,
    Or,
    // Equality
    Eq,
    NotEq,
    // Other
    Merge,
    Concat,
}

impl fmt::Display for BinaryOp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let op = match self {
            Self::Add => "+",
            Self::Sub => "-",
            Self::Mul => "*",
            Self::Div => "/",
            Self::Rem => "%",
            Self::Less => "<",
            Self::Greater => ">",
            Self::LessEq => "<=",
            Self::GreaterEq => ">=",
            Self::And => "&&",
            Self::Or => "||",
            Self::Eq => "==",
            Self::NotEq => "!=",
            Self::Merge => "&",
            Self::Concat => "++",
        };
        write!(f, "{}", op.blue())
    }
}

/// Returns an atomic value to the current continuation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct RetExpr {
    pub arg: Id<Atom>,
}

impl RetExpr {
    pub fn new(arg: impl Into<Atom>, builder: &mut IrBuilder) -> Self {
        let arg = builder.add(arg.into());
        Self { arg }
    }
}

// return <arg>;
// return
//    <arg>;
impl<'a> Notate<'a, RetExpr> for IrPrinter<'a> {
    fn notate(self, node: &RetExpr, arena: &'a Bump) -> Notation<'a> {
        let RetExpr { arg } = node;

        let arg = self.notate(arg, arena);
        let single = arena.just(' ').then(arg.clone().flatten(arena), arena);
        let multi = arena.newline().then(arg, arena).indent(arena);

        "return"
            .red()
            .display_in(arena)
            .then(single.or(multi, arena), arena)
    }
}

/// A branch for a named effect operation that binds the operation argument.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct HandlerClause {
    pub op: StrKey,                      // Operation name
    pub param: Symbol,                   // Parameter symbol
    pub body: Id<Expr>,                  // Handler body
    pub next: Option<Id<HandlerClause>>, // Next clause in the chain
}

impl HandlerClause {
    pub fn new(op: StrKey, param: Symbol, body: impl Into<Expr>, builder: &mut IrBuilder) -> Self {
        let body = builder.add(body.into());
        Self {
            op,
            param,
            body,
            next: None,
        }
    }

    pub fn with_next(mut self, next: Id<HandlerClause>) -> Self {
        self.next = Some(next);
        self
    }
}
//
// | <op> <param> =>
//      <body>
impl<'a> Notate<'a, HandlerClause> for IrPrinter<'a> {
    fn notate(self, node: &HandlerClause, arena: &'a Bump) -> Notation<'a> {
        let HandlerClause {
            op,
            param,
            body,
            next,
        } = node;

        let op = self.interner[*op].display_in(arena);
        let param = param.display_in(arena);
        let body = self.notate(body, arena);

        let head = [
            arena.notate("| "),
            op,
            arena.just(' '),
            param,
            " =>".blue().display_in(arena),
        ]
        .concat_in(arena)
        .flatten(arena);

        let clause = [head, arena.newline(), body.indent(arena)].concat_in(arena);

        let next = next
            .map(|next| {
                let next = self.notate(&self.ir.instr(next), arena);

                let single = [arena.notate("; "), next.clone().flatten(arena)].concat_in(arena);
                let multi = [arena.newline(), next].concat_in(arena);

                single.or(multi, arena)
            })
            .or_not(arena);

        [clause, next].concat_in(arena)
    }
}

/// Evaluates its source with an effect handler on the continuation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct HandleExpr {
    pub bind: Symbol,
    pub source: Id<Expr>,
    pub clause: Id<HandlerClause>, // Head of linked list of clauses
    pub next: Id<Expr>,
}

impl HandleExpr {
    pub fn new(
        bind: Symbol,
        source: impl Into<Expr>,
        clause: Id<HandlerClause>,
        next: impl Into<Expr>,
        builder: &mut IrBuilder,
    ) -> Self {
        let source = builder.add(source.into());
        let next = builder.add(next.into());
        Self {
            bind,
            source,
            clause,
            next,
        }
    }
}

// <bind> = handle <source>
//      [ <clauses> ];
impl<'a> Notate<'a, HandleExpr> for IrPrinter<'a> {
    fn notate(self, node: &HandleExpr, arena: &'a Bump) -> Notation<'a> {
        let HandleExpr {
            bind,
            source,
            clause,
            next,
        } = node;

        let bind = bind.display_in(arena);
        let source = self.notate(source, arena);
        let clauses = self.notate(&self.ir.instr(*clause), arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let head = [
            bind.clone(),
            arena.notate(" = handle "),
            source.clone().flatten(arena),
        ]
        .concat_in(arena);

        let body = [
            arena.newline(),
            arena.notate("["),
            arena.newline(),
            clauses.indent(arena),
            arena.newline(),
            arena.notate("]"),
        ]
        .concat_in(arena);

        [head, body, next].concat_in(arena)
    }
}

/// Performs a named effect operation with an atomic argument.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct DoExpr {
    pub bind: Symbol,
    pub op: StrKey,    // Operation name
    pub arg: Id<Atom>, // Argument to the operation
    pub next: Id<Expr>,
}

impl DoExpr {
    pub fn new(
        bind: Symbol,
        op: StrKey,
        arg: impl Into<Atom>,
        next: impl Into<Expr>,
        builder: &mut IrBuilder,
    ) -> Self {
        let arg = builder.add(arg.into());
        let next = builder.add(next.into());
        Self {
            bind,
            op,
            arg,
            next,
        }
    }
}

// <bind> = do <op> <arg>;
// <bind> =
//     do <op>
//     <arg>;
impl<'a> Notate<'a, DoExpr> for IrPrinter<'a> {
    fn notate(self, node: &DoExpr, arena: &'a Bump) -> Notation<'a> {
        let DoExpr {
            bind,
            op,
            arg,
            next,
        } = node;

        let bind = bind.display_in(arena);
        let op = self.interner[*op].display_in(arena);
        let arg = self.notate(arg, arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let single = [
            bind.clone(),
            arena.notate(" = do "),
            op.clone(),
            arena.just(' '),
            arg.clone().flatten(arena),
        ]
        .concat_in(arena);

        let multi = [
            bind,
            arena.newline(),
            arena.notate("= do "),
            op,
            arena.newline(),
            arg,
        ]
        .concat_in(arena)
        .indent(arena);

        single.or(multi, arena).then(next, arena)
    }
}

/// Applies a callable value to an atomic argument and binds the result.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct CallExpr {
    pub bind: Symbol,
    pub func: Id<Atom>,
    pub arg: Id<Atom>,
    pub next: Id<Expr>,
}

impl CallExpr {
    pub fn new(
        bind: Symbol,
        func: impl Into<Atom>,
        arg: impl Into<Atom>,
        next: impl Into<Expr>,
        builder: &mut IrBuilder,
    ) -> Self {
        let func = builder.add(func.into());
        let arg = builder.add(arg.into());
        let next = builder.add(next.into());

        Self {
            bind,
            func,
            arg,
            next,
        }
    }
}

// <bind> = (<func> <arg>);
// <bind> =
//     ( <func>
//     <arg> );
impl<'a> Notate<'a, CallExpr> for IrPrinter<'a> {
    fn notate(self, node: &CallExpr, arena: &'a Bump) -> Notation<'a> {
        let CallExpr {
            bind,
            func,
            arg,
            next,
        } = node;

        let bind = bind.display_in(arena);
        let func = self.notate(func, arena);
        let arg = self.notate(arg, arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let single = [
            bind.clone(),
            arena.notate(" = ("),
            func.clone().flatten(arena),
            arena.just(' '),
            arg.clone().flatten(arena),
            arena.just(')'),
        ]
        .concat_in(arena);

        let multi = [
            bind,
            arena.newline(),
            arena.notate("= ("),
            func,
            arena.newline(),
            arg,
            arena.just(')'),
        ]
        .concat_in(arena)
        .indent(arena);

        single.or(multi, arena).then(next, arena)
    }
}

/// Selects a branch using an atomic Boolean predicate and binds the branch result.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct IfExpr {
    pub bind: Symbol,
    pub predicate: Id<Atom>,
    pub then: Id<Expr>,
    pub or: Id<Expr>,
    pub next: Id<Expr>,
}

impl IfExpr {
    pub fn new(
        bind: Symbol,
        predicate: impl Into<Atom>,
        then: impl Into<Expr>,
        or: impl Into<Expr>,
        next: impl Into<Expr>,
        builder: &mut IrBuilder,
    ) -> Self {
        let predicate = builder.add(predicate.into());
        let then = builder.add(then.into());
        let or = builder.add(or.into());
        let next = builder.add(next.into());

        Self {
            bind,
            predicate,
            then,
            or,
            next,
        }
    }
}

// <bind> = if <predicate> then <then> else <or>;
// <bind> =
//     if <predicate>
//     then <then>
//     else <or>;
impl<'a> Notate<'a, IfExpr> for IrPrinter<'a> {
    fn notate(self, node: &IfExpr, arena: &'a Bump) -> Notation<'a> {
        let IfExpr {
            bind,
            predicate,
            then,
            or,
            next,
        } = node;

        let bind = bind.display_in(arena);
        let predicate = self.notate(predicate, arena);
        let then = self.notate(then, arena);
        let or = self.notate(or, arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let single = [
            bind.clone(),
            arena.notate(" = if "),
            predicate.clone().flatten(arena),
            arena.notate(" then "),
            then.clone().flatten(arena),
            arena.notate(" else "),
            or.clone().flatten(arena),
        ]
        .concat_in(arena);

        let multi = [
            bind,
            arena.newline(),
            arena.notate("= if "),
            predicate,
            arena.newline(),
            arena.notate("then "),
            then,
            arena.newline(),
            arena.notate("else "),
            or,
        ]
        .concat_in(arena)
        .indent(arena);

        single.or(multi, arena).then(next, arena)
    }
}

/// Binds an atomic value to a symbol before proceeding to the next expression.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct LetExpr {
    pub bind: Symbol,
    pub value: Id<Atom>,
    pub next: Id<Expr>,
}

impl LetExpr {
    pub fn new(
        bind: Symbol,
        value: impl Into<Atom>,
        next: impl Into<Expr>,
        builder: &mut IrBuilder,
    ) -> Self {
        let value = builder.add(value.into());
        let next = builder.add(next.into());

        Self { bind, value, next }
    }
}

// <bind> = <value>;
// <bind> =
//    <value>;
impl<'a> Notate<'a, LetExpr> for IrPrinter<'a> {
    fn notate(self, node: &LetExpr, arena: &'a Bump) -> Notation<'a> {
        let LetExpr { bind, value, next } = node;

        let bind = bind.display_in(arena);
        let value = self.notate(value, arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let single = [
            bind.clone(),
            arena.notate(" = "),
            value.clone().flatten(arena),
        ]
        .concat_in(arena);

        let multi = [bind, arena.newline(), arena.notate("= "), value]
            .concat_in(arena)
            .indent(arena);

        single.or(multi, arena).then(next, arena)
    }
}

/// Applies a unary operator and binds the result.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct UnaryExpr {
    pub bind: Symbol,
    pub op: UnaryOp,
    pub arg: Id<Atom>,
    pub next: Id<Expr>,
}

impl UnaryExpr {
    pub fn new(
        bind: Symbol,
        op: UnaryOp,
        arg: impl Into<Atom>,
        next: impl Into<Expr>,
        builder: &mut IrBuilder,
    ) -> Self {
        let arg = builder.add(arg.into());
        let next = builder.add(next.into());

        Self {
            bind,
            op,
            arg,
            next,
        }
    }
}

// <bind> = <op> <arg>;
// <bind> =
//      <op>
//      <arg>;
impl<'a> Notate<'a, UnaryExpr> for IrPrinter<'a> {
    fn notate(self, node: &UnaryExpr, arena: &'a Bump) -> Notation<'a> {
        let UnaryExpr {
            bind,
            op,
            arg,
            next,
        } = node;

        let bind = bind.display_in(arena);
        let op = op.display_in(arena);
        let arg = self.notate(arg, arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let single = [
            bind.clone(),
            arena.notate(" = "),
            op.clone(),
            arena.just(' '),
            arg.clone().flatten(arena),
        ]
        .concat_in(arena);

        let multi = [
            bind,
            arena.newline(),
            arena.notate("= "),
            op,
            arena.newline(),
            arg,
        ]
        .concat_in(arena)
        .indent(arena);

        single.or(multi, arena).then(next, arena)
    }
}

/// Applies a binary operator and binds the result.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct BinaryExpr {
    pub bind: Symbol,
    pub op: BinaryOp,
    pub lhs: Id<Atom>,
    pub rhs: Id<Atom>,
    pub next: Id<Expr>,
}

impl BinaryExpr {
    pub fn new(
        bind: Symbol,
        op: BinaryOp,
        lhs: impl Into<Atom>,
        rhs: impl Into<Atom>,
        next: impl Into<Expr>,
        builder: &mut IrBuilder,
    ) -> Self {
        let lhs = builder.add(lhs.into());
        let rhs = builder.add(rhs.into());
        let next = builder.add(next.into());

        Self {
            bind,
            op,
            lhs,
            rhs,
            next,
        }
    }
}

// <bind> = <lhs> <op> <rhs>;
// <bind> =
//      <lhs>
//      <op>
//      <rhs>;
impl<'a> Notate<'a, BinaryExpr> for IrPrinter<'a> {
    fn notate(self, node: &BinaryExpr, arena: &'a Bump) -> Notation<'a> {
        let BinaryExpr {
            bind,
            op,
            lhs,
            rhs,
            next,
        } = node;

        let bind = bind.display_in(arena);
        let op = op.display_in(arena);
        let lhs = self.notate(lhs, arena);
        let rhs = self.notate(rhs, arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let single = [
            bind.clone(),
            arena.notate(" = "),
            lhs.clone().flatten(arena),
            arena.just(' '),
            op.clone(),
            arena.just(' '),
            rhs.clone().flatten(arena),
        ]
        .concat_in(arena);

        let multi = [
            bind,
            arena.newline(),
            arena.notate("= "),
            lhs,
            arena.newline(),
            op,
            arena.newline(),
            rhs,
        ]
        .concat_in(arena)
        .indent(arena);

        single.or(multi, arena).then(next, arena)
    }
}

/// An atomic list element and its link to the next element.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ListItem {
    pub value: Id<Atom>,
    pub next: Option<Id<ListItem>>,
}

impl ListItem {
    pub fn new(value: impl Into<Atom>, builder: &mut IrBuilder) -> Self {
        let value = builder.add(value.into());
        Self { value, next: None }
    }

    pub fn with_next(value: impl Into<Atom>, next: Id<ListItem>, builder: &mut IrBuilder) -> Self {
        let value = builder.add(value.into());
        Self {
            value,
            next: Some(next),
        }
    }
}

impl<'a> Notate<'a, ListItem> for IrPrinter<'a> {
    fn notate(self, node: &ListItem, arena: &'a Bump) -> Notation<'a> {
        let ListItem { value, next, .. } = node;

        let value = self.notate(value, arena);
        let next = next
            .map(|next| {
                let next = self.notate(&self.ir.instr(next), arena);

                let single = ", "
                    .display_in(arena)
                    .then(next.clone(), arena)
                    .flatten(arena);
                let multi = [arena.newline(), arena.just(','), next]
                    .concat_in(arena)
                    .indent(arena);

                single.or(multi, arena)
            })
            .or_not(arena);

        [value, next].concat_in(arena)
    }
}

/// Constructs a list in item-chain order and binds the result.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ListExpr {
    pub bind: Symbol,
    pub head: Option<Id<ListItem>>,
    pub tail: Option<Id<ListItem>>,
    pub next: Id<Expr>,
}

impl ListExpr {
    pub fn new(bind: Symbol, next: impl Into<Expr>, builder: &mut IrBuilder) -> Self {
        let next = builder.add(next.into());

        Self {
            bind,
            head: None,
            tail: None,
            next,
        }
    }

    pub fn prepend(&mut self, item: impl Into<Atom>, builder: &mut IrBuilder) {
        let item_id = builder.prepend_item(item, self.head);

        if self.tail.is_none() {
            self.tail = Some(item_id);
        }
        self.head = Some(item_id);
    }

    pub fn append(&mut self, item: impl Into<Atom>, builder: &mut IrBuilder) {
        let item_id = builder.append_item(item, self.tail);

        if self.head.is_none() {
            self.head = Some(item_id);
        }
        self.tail = Some(item_id);
    }

    pub fn prepend_all<I>(&mut self, items: I, builder: &mut IrBuilder)
    where
        I: IntoIterator<Item = Atom>,
    {
        let mut items = items.into_iter();

        if let Some(first) = items.next() {
            self.prepend(first, builder);
        } else {
            return;
        }

        let head_id = builder.prepend_all_items(items, self.head);
        self.head = head_id;
    }
}

// <bind> = [ <item>, ... ];
// <bind> =
//      [ <item>
//      , ...
//      , <item> ];
impl<'a> Notate<'a, ListExpr> for IrPrinter<'a> {
    fn notate(self, node: &ListExpr, arena: &'a Bump) -> Notation<'a> {
        let ListExpr {
            bind, head, next, ..
        } = node;

        let bind = bind.display_in(arena);
        let items = head
            .map(|head| self.notate(&self.ir.instr(head), arena))
            .or_not(arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let single = [
            bind.clone(),
            arena.notate(" = [ "),
            items.clone().flatten(arena),
            arena.notate(" ]"),
        ]
        .concat_in(arena);

        let multi = [
            bind,
            arena.newline(),
            arena.notate("= ["),
            arena.newline(),
            items.indent(arena),
            arena.newline(),
            arena.just(']'),
        ]
        .concat_in(arena);

        single.or(multi, arena).then(next, arena)
    }
}

/// A field label and atomic value, with a link to the next field.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct RecordField {
    pub label: StrKey,
    pub value: Id<Atom>,
    pub next: Option<Id<RecordField>>,
}

impl RecordField {
    pub fn new(label: StrKey, value: impl Into<Atom>, builder: &mut IrBuilder) -> Self {
        let value = builder.add(value.into());
        Self {
            label,
            value,
            next: None,
        }
    }

    pub fn with_next(
        label: StrKey,
        value: impl Into<Atom>,
        next: Id<RecordField>,
        builder: &mut IrBuilder,
    ) -> Self {
        let value = builder.add(value.into());
        Self {
            label,
            value,
            next: Some(next),
        }
    }
}

impl<'a> Notate<'a, RecordField> for IrPrinter<'a> {
    fn notate(self, node: &RecordField, arena: &'a Bump) -> Notation<'a> {
        let RecordField { label, value, next } = node;

        let label = self.interner[*label].display_in(arena);
        let value = self.notate(value, arena);

        let field = [label, arena.notate(" = "), value].concat_in(arena);

        let next = next
            .map(|next| {
                let next = self.notate(&self.ir.instr(next), arena);

                let single = ", "
                    .display_in(arena)
                    .then(next.clone(), arena)
                    .flatten(arena);
                let multi = [arena.newline(), arena.just(','), next]
                    .concat_in(arena)
                    .indent(arena);

                single.or(multi, arena)
            })
            .or_not(arena);

        [field, next].concat_in(arena)
    }
}

/// Constructs a record from a field chain and binds the result.
///
/// The field chain must be in ascending [`StrKey`] order for record lookup.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct RecordExpr {
    pub bind: Symbol,
    pub head: Option<Id<RecordField>>,
    pub next: Id<Expr>,
}

impl RecordExpr {
    pub fn new(bind: Symbol, next: impl Into<Expr>, builder: &mut IrBuilder) -> Self {
        let next = builder.add(next.into());

        Self {
            bind,
            next,
            head: None,
        }
    }

    pub fn add_field(&mut self, field: (StrKey, Atom), builder: &mut IrBuilder) {
        self.head = Some(builder.add_field(field, self.head));
    }

    pub fn extend<I>(&mut self, fields: I, builder: &mut IrBuilder)
    where
        I: IntoIterator<Item = (StrKey, Atom)>,
    {
        self.head = builder.extend_fields(fields, self.head);
    }
}

// <bind> = { <label> = <value>, ... };
// <bind> =
//      { <label> = <value>
//      , ...
//      , <label> = <value> };
impl<'a> Notate<'a, RecordExpr> for IrPrinter<'a> {
    fn notate(self, node: &RecordExpr, arena: &'a Bump) -> Notation<'a> {
        let RecordExpr { bind, head, next } = node;

        let bind = bind.display_in(arena);
        let fields = head
            .map(|head| self.notate(&self.ir.instr(head), arena))
            .or_not(arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let single = [
            bind.clone(),
            arena.notate(" = { "),
            fields.clone().flatten(arena),
            arena.notate(" }"),
        ]
        .concat_in(arena);

        let multi = [
            bind,
            arena.newline(),
            arena.notate("= {"),
            arena.newline(),
            fields.indent(arena),
            arena.newline(),
            arena.just('}'),
        ]
        .concat_in(arena);

        single.or(multi, arena).then(next, arena)
    }
}

/// One label in a linked path through nested records.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct FieldPath {
    pub label: StrKey,
    pub next: Option<Id<FieldPath>>,
}

impl FieldPath {
    pub fn new(label: StrKey, next: Option<Id<FieldPath>>) -> Self {
        Self { label, next }
    }

    pub fn with_next(label: StrKey, next: Id<FieldPath>) -> Self {
        Self {
            label,
            next: Some(next),
        }
    }
}

impl<'a> Notate<'a, FieldPath> for IrPrinter<'a> {
    fn notate(self, node: &FieldPath, arena: &'a Bump) -> Notation<'a> {
        let FieldPath { label, next } = node;

        let label = self.interner[*label].display_in(arena);

        let next = next
            .map(|next| {
                let next = self.notate(&self.ir.instr(next), arena);

                let single = "."
                    .display_in(arena)
                    .then(next.clone(), arena)
                    .flatten(arena);
                let multi = [arena.newline(), arena.just('.'), next]
                    .concat_in(arena)
                    .indent(arena);

                single.or(multi, arena)
            })
            .or_not(arena);

        [label, next].concat_in(arena)
    }
}

/// Adds a field at a path and binds the resulting record.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct RecordExtendExpr {
    pub bind: Symbol,
    pub base: Id<Atom>,
    pub path: Id<FieldPath>,
    pub value: Id<Atom>,
    pub next: Id<Expr>,
}

impl RecordExtendExpr {
    pub fn new(
        bind: Symbol,
        base: impl Into<Atom>,
        label: StrKey,
        value: impl Into<Atom>,
        next: impl Into<Expr>,
        builder: &mut IrBuilder,
    ) -> Self {
        let base = builder.add(base.into());
        let value = builder.add(value.into());
        let next = builder.add(next.into());

        let path = builder.add(FieldPath::new(label, None));

        Self {
            bind,
            base,
            path,
            value,
            next,
        }
    }
}

// <bind> = { <base> | + <label> = <value> };
// <bind> =
//      { <base>
//      | + <label>
//      = <value> };
impl<'a> Notate<'a, RecordExtendExpr> for IrPrinter<'a> {
    fn notate(self, node: &RecordExtendExpr, arena: &'a Bump) -> Notation<'a> {
        let RecordExtendExpr {
            bind,
            base,
            path,
            value,
            next,
        } = node;

        let bind = bind.display_in(arena);
        let base = self.notate(base, arena);
        let path = self.notate(&self.ir.instr(*path), arena);
        let value = self.notate(value, arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let single = [
            bind.clone(),
            arena.notate(" = { "),
            base.clone().flatten(arena),
            arena.notate(" | +"),
            path.clone(),
            arena.notate(" = "),
            value.clone().flatten(arena),
            arena.notate(" }"),
        ]
        .concat_in(arena);

        let multi = [
            bind,
            arena.newline(),
            arena.notate("= { "),
            base,
            arena.newline(),
            arena.notate("  | +"),
            path,
            arena.newline(),
            arena.notate("  = "),
            value,
            arena.newline(),
            arena.notate("}"),
        ]
        .concat_in(arena);

        single.or(multi, arena).then(next, arena)
    }
}

/// Removes a field at a path and binds the resulting record.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct RecordRestrictExpr {
    pub bind: Symbol,
    pub base: Id<Atom>,
    pub path: Id<FieldPath>,
    pub next: Id<Expr>,
}

impl RecordRestrictExpr {
    pub fn new(
        bind: Symbol,
        base: impl Into<Atom>,
        label: StrKey,
        next: impl Into<Expr>,
        builder: &mut IrBuilder,
    ) -> Self {
        let base = builder.add(base.into());
        let next = builder.add(next.into());

        let path = builder.add(FieldPath::new(label, None));

        Self {
            bind,
            base,
            path,
            next,
        }
    }
}

// <bind> = { <base> | - <label> };
// <bind> =
//      { <base>
//      | - <label> };
impl<'a> Notate<'a, RecordRestrictExpr> for IrPrinter<'a> {
    fn notate(self, node: &RecordRestrictExpr, arena: &'a Bump) -> Notation<'a> {
        let RecordRestrictExpr {
            bind,
            base,
            path,
            next,
        } = node;

        let bind = bind.display_in(arena);
        let base = self.notate(base, arena);
        let path = self.notate(&self.ir.instr(*path), arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let single = [
            bind.clone(),
            arena.notate(" = { "),
            base.clone().flatten(arena),
            arena.notate(" | -"),
            path.clone(),
            arena.notate(" }"),
        ]
        .concat_in(arena);

        let multi = [
            bind,
            arena.newline(),
            arena.notate("= { "),
            base,
            arena.newline(),
            arena.notate("  | -"),
            path,
            arena.newline(),
            arena.notate("}"),
        ]
        .concat_in(arena);

        single.or(multi, arena).then(next, arena)
    }
}

/// An assignment or arithmetic update to an existing record field.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum RecordUpdateOp {
    Assign,
    AddAssign,
    SubAssign,
    MulAssign,
    DivAssign,
    RemAssign,
}

impl fmt::Display for RecordUpdateOp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let op = match self {
            Self::Assign => "=",
            Self::AddAssign => "+=",
            Self::SubAssign => "-=",
            Self::MulAssign => "*=",
            Self::DivAssign => "/=",
            Self::RemAssign => "%=",
        };
        write!(f, "{}", op.blue())
    }
}

/// Updates a field at a path and binds the resulting record.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct RecordUpdateExpr {
    pub bind: Symbol,
    pub base: Id<Atom>,
    pub path: Id<FieldPath>,
    pub op: RecordUpdateOp,
    pub value: Id<Atom>,
    pub next: Id<Expr>,
}

impl RecordUpdateExpr {
    pub fn new(
        bind: Symbol,
        base: impl Into<Atom>,
        label: StrKey,
        op: RecordUpdateOp,
        value: impl Into<Atom>,
        next: impl Into<Expr>,
        builder: &mut IrBuilder,
    ) -> Self {
        let base = builder.add(base.into());
        let value = builder.add(value.into());
        let next = builder.add(next.into());

        let path = builder.add(FieldPath::new(label, None));

        Self {
            bind,
            base,
            path,
            op,
            value,
            next,
        }
    }
}

// <bind> = { <base> | <label> <op> value };
// <bind> =
//      { <base>
//      | <label>
//      <op> value };
impl<'a> Notate<'a, RecordUpdateExpr> for IrPrinter<'a> {
    fn notate(self, node: &RecordUpdateExpr, arena: &'a Bump) -> Notation<'a> {
        let RecordUpdateExpr {
            bind,
            base,
            path,
            op,
            value,
            next,
        } = node;

        let bind = bind.display_in(arena);
        let base = self.notate(base, arena);
        let path = self.notate(&self.ir.instr(*path), arena);
        let op = op.display_in(arena);
        let value = self.notate(value, arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let single = [
            bind.clone(),
            arena.notate(" = { "),
            base.clone().flatten(arena),
            arena.notate(" | "),
            path.clone(),
            arena.just(' '),
            op.clone(),
            arena.just(' '),
            value.clone().flatten(arena),
            arena.notate(" }"),
        ]
        .concat_in(arena);

        let multi = [
            bind,
            arena.newline(),
            arena.notate("= { "),
            base,
            arena.newline(),
            arena.notate("  | "),
            path,
            arena.newline(),
            arena.notate("  "),
            op,
            arena.just(' '),
            value,
            arena.newline(),
            arena.notate("}"),
        ]
        .concat_in(arena);

        single.or(multi, arena).then(next, arena)
    }
}

/// Reads a field by label and binds its value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct RecordAccessExpr {
    pub bind: Symbol,
    pub base: Id<Atom>,
    pub label: StrKey,
    pub next: Id<Expr>,
}

impl RecordAccessExpr {
    pub fn new(
        bind: Symbol,
        base: impl Into<Atom>,
        label: StrKey,
        next: impl Into<Expr>,
        builder: &mut IrBuilder,
    ) -> Self {
        let base = builder.add(base.into());
        let next = builder.add(next.into());

        Self {
            bind,
            base,
            label,
            next,
        }
    }
}

// <bind> = <record>.<field>;
// <bind> =
//      <record>
//      .<field>;
impl<'a> Notate<'a, RecordAccessExpr> for IrPrinter<'a> {
    fn notate(self, node: &RecordAccessExpr, arena: &'a Bump) -> Notation<'a> {
        let RecordAccessExpr {
            bind,
            base,
            label,
            next,
        } = node;

        let bind = bind.display_in(arena);
        let base = self.notate(base, arena);
        let label = self.interner[*label].display_in(arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let single = [
            bind.clone(),
            arena.notate(" = "),
            base.clone().flatten(arena),
            arena.just('.'),
            label.clone(),
        ]
        .concat_in(arena);

        let multi = [
            bind,
            arena.newline(),
            arena.notate("= "),
            base,
            arena.newline(),
            arena.just('.'),
            label,
        ]
        .concat_in(arena)
        .indent(arena);

        single.or(multi, arena).then(next, arena)
    }
}

/// Starts a pattern matcher and binds the value returned by the matched branch.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PatternMatchExpr {
    pub bind: Symbol,
    pub matcher: Id<PatternMatcher>,
    pub next: Id<Expr>,
}

impl PatternMatchExpr {
    pub fn new(
        bind: Symbol,
        matcher: impl Into<PatternMatcher>,
        next: impl Into<Expr>,
        builder: &mut IrBuilder,
    ) -> Self {
        let matcher = builder.add(matcher.into());
        let next = builder.add(next.into());

        Self {
            bind,
            matcher,
            next,
        }
    }
}

// <bind> = match <source>
//      [ <matcher> ]
impl<'a> Notate<'a, PatternMatchExpr> for IrPrinter<'a> {
    fn notate(self, node: &PatternMatchExpr, arena: &'a Bump) -> Notation<'a> {
        let PatternMatchExpr {
            bind,
            matcher,
            next,
        } = node;

        let bind = bind.display_in(arena);
        let matcher = self.notate(matcher, arena);
        let next = arena.newline().then(self.notate(next, arena), arena);

        let head = [bind, arena.notate(" = match ")].concat_in(arena);

        let body = [
            arena.newline(),
            arena.notate("[ "),
            matcher,
            arena.notate(" ]"),
        ]
        .concat_in(arena)
        .indent(arena);

        [head, body, next].concat_in(arena)
    }
}

/// An instruction in the control position of the CEK machine.
///
/// Expressions sequence computations, change the environment, and transfer
/// control. They can perform effects or fail. Each value operand is an [`Atom`]
/// that the machine evaluates within the current step. The lowerer gives each
/// nested non-atomic computation its own expression and binds its result to a
/// symbol so subsequent expressions can read it as an atom.
///
/// Most expressions use `bind` for the result symbol and `next` for the
/// expression to execute once that result is available. A call or branch can
/// save both in a continuation frame. [`Self::Ret`] passes its value to the
/// current continuation or finishes evaluation if the stack is empty.
#[derive(Debug, From, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Expr {
    Ret(RetExpr),
    Call(CallExpr),
    Handle(HandleExpr),
    Do(DoExpr),
    If(IfExpr),
    Let(LetExpr),
    Unary(UnaryExpr),
    Binary(BinaryExpr),
    List(ListExpr),
    Record(RecordExpr),
    RecordExtend(RecordExtendExpr),
    RecordRestrict(RecordRestrictExpr),
    RecordUpdate(RecordUpdateExpr),
    RecordAccess(RecordAccessExpr),
    PatternMatch(PatternMatchExpr),
}

impl<T> From<&T> for Expr
where
    T: Into<Expr> + Copy,
{
    fn from(value: &T) -> Self {
        (*value).into()
    }
}

impl_try_as!(
    Expr,
    Ret(RetExpr),
    Call(CallExpr),
    Handle(HandleExpr),
    Do(DoExpr),
    If(IfExpr),
    Let(LetExpr),
    Unary(UnaryExpr),
    Binary(BinaryExpr)
);

impl<'a> Notate<'a, Id<Expr>> for IrPrinter<'a> {
    fn notate(self, node: &Id<Expr>, arena: &'a Bump) -> Notation<'a> {
        let expr = match self.ir.instr(*node) {
            Expr::Ret(expr) => self.notate(&expr, arena),
            Expr::Call(expr) => self.notate(&expr, arena),
            Expr::Handle(expr) => self.notate(&expr, arena),
            Expr::Do(expr) => self.notate(&expr, arena),
            Expr::If(expr) => self.notate(&expr, arena),
            Expr::Let(expr) => self.notate(&expr, arena),
            Expr::Unary(expr) => self.notate(&expr, arena),
            Expr::Binary(expr) => self.notate(&expr, arena),
            Expr::List(expr) => self.notate(&expr, arena),
            Expr::Record(expr) => self.notate(&expr, arena),
            Expr::RecordExtend(expr) => self.notate(&expr, arena),
            Expr::RecordRestrict(expr) => self.notate(&expr, arena),
            Expr::RecordUpdate(expr) => self.notate(&expr, arena),
            Expr::RecordAccess(expr) => self.notate(&expr, arena),
            Expr::PatternMatch(expr) => self.notate(&expr, arena),
        };

        [
            format_args!("{}:\t", self.attrs.label_of(*node)).display_in(arena),
            expr,
            ';'.display_in(arena),
        ]
        .concat_in(arena)
    }
}
