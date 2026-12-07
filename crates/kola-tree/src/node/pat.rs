//! Pattern syntax for matching values and introducing bindings.
//!
//! `Pat` selects the concrete pattern form through a typed ID. List, record,
//! and variant patterns can refer to child patterns in the same tree.

use derive_more::From;
use enum_as_inner::EnumAsInner;
use kola_interner::StrKey;
use kola_print::prelude::*;
use kola_relations::TryCast;
use serde::{Deserialize, Serialize};

use super::{LiteralExpr, ValueName};
use crate::prelude::*;
use crate::print::TreePrinter;

#[derive(
    Debug, Notate, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
#[notate(with = TreePrinter<'a>, color = "magenta")]
pub struct PatError;

#[derive(
    Debug, Notate, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
#[notate(with = TreePrinter<'a>, color = "magenta")]
pub struct AnyPat;

#[derive(Debug, EnumAsInner, From, Clone, Copy, PartialEq, PartialOrd, Serialize, Deserialize)]
pub enum LiteralPat {
    Unit,
    Bool(bool),
    Num(f64),
    Char(char),
    Str(StrKey),
}

impl From<LiteralExpr> for LiteralPat {
    fn from(expr: LiteralExpr) -> Self {
        match expr {
            LiteralExpr::Unit => Self::Unit,
            LiteralExpr::Bool(b) => Self::Bool(b),
            LiteralExpr::Num(n) => Self::Num(n),
            LiteralExpr::Char(c) => Self::Char(c),
            LiteralExpr::Str(s) => Self::Str(s),
        }
    }
}

impl<'a> Notate<'a, LiteralPat> for TreePrinter<'a> {
    fn notate(self, value: &LiteralPat, arena: &'a Bump) -> Notation<'a> {
        let kind = "LiteralPat".magenta().display_in(arena);

        let lit = match *value {
            LiteralPat::Unit => "Unit".yellow().display_in(arena),
            LiteralPat::Bool(b) => b.yellow().display_in(arena),
            LiteralPat::Num(n) => n.yellow().display_in(arena),
            LiteralPat::Char(c) => c.yellow().display_in(arena),
            LiteralPat::Str(s) => self.interner[s].yellow().display_in(arena),
        }
        .enclose_by(arena.just('"'), arena);

        let single = arena.just(' ').then(lit.clone(), arena);
        let multi = arena.newline().then(lit, arena);

        kind.then(single.or(multi, arena), arena)
    }
}

#[derive(
    Debug, Notate, From, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
#[notate(with = TreePrinter<'a>, color = "magenta")]
#[from(forward)]
pub struct BindPat(pub Id<ValueName>);

impl BindPat {
    pub fn new_in<M>(name: impl Into<ValueName>, meta: M, builder: &mut Tree<M>) -> Id<Self>
    where
        M: Clone + 'static,
    {
        let name_id = builder.alloc_located((name.into(), meta.clone()));
        builder.alloc_located((Self(name_id), meta.clone()))
    }
}

#[derive(
    Debug,
    EnumAsInner,
    Clone,
    Copy,
    PartialEq,
    Eq,
    PartialOrd,
    Ord,
    Hash,
    Serialize,
    Deserialize,
    TryCast,
)]
pub enum ListElPat {
    Pat(Id<Pat>),
    Spread(Option<Id<ValueName>>),
}

impl TryCast<ValueName> for ListElPat {
    #[inline]
    fn try_cast(&self) -> Option<Id<ValueName>> {
        match self {
            Self::Spread(name) => *name,
            Self::Pat(_) => None,
        }
    }
}

impl ListElPat {
    pub fn pat<M>(pat: impl Into<Pat>, meta: M, builder: &mut Tree<M>) -> Id<Self>
    where
        M: Clone + 'static,
    {
        let pat_id = builder.alloc_located((pat.into(), meta.clone()));
        builder.alloc_located((Self::Pat(pat_id), meta.clone()))
    }

    pub fn spread<M>(name: Option<ValueName>, meta: M, builder: &mut Tree<M>) -> Id<Self>
    where
        M: Clone + 'static,
    {
        let name = name.map(|n| builder.alloc_located((n, meta.clone())));
        builder.alloc_located((Self::Spread(name), meta.clone()))
    }
}

impl<'a> Notate<'a, ListElPat> for TreePrinter<'a> {
    fn notate(self, value: &ListElPat, arena: &'a Bump) -> Notation<'a> {
        match value {
            ListElPat::Pat(pat) => {
                let head = "ListElPat".magenta().display_in(arena);
                let pat = self.notate(pat, arena);

                let single = arena.just(' ').then(pat.clone(), arena);
                let multi = arena.newline().then(pat, arena).indent(arena);

                head.then(single.or(multi, arena), arena)
            }
            ListElPat::Spread(name) => {
                let head = "ListSpread".green().display_in(arena);

                let name_notation = name.as_ref().map(|n| self.notate(n, arena));

                let single =
                    [arena.notate(" ..."), name_notation.clone().or_not(arena)].concat_in(arena);

                let multi = [
                    arena.newline(),
                    arena.notate("..."),
                    name_notation.or_not(arena),
                ]
                .concat_in(arena)
                .indent(arena);

                head.then(single.or(multi, arena), arena)
            }
        }
    }
}

#[derive(
    Debug, Notate, From, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
#[notate(with = TreePrinter<'a>, color = "magenta")]
pub struct ListPat(pub SliceId<ListElPat>);

impl ListPat {
    pub fn new_in<M>(
        items: impl IntoIterator<Item = ListElPat>,
        meta: M,
        builder: &mut Tree<M>,
    ) -> Id<Self>
    where
        M: Clone + 'static,
    {
        let ids: Vec<_> = items
            .into_iter()
            .map(|item| builder.alloc_located((item, meta.clone())))
            .collect();
        let slice_id = builder.slices.alloc(ids);
        builder.alloc_located((Self(slice_id), meta.clone()))
    }
}

#[derive(
    Debug, Notate, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
#[notate(with = TreePrinter<'a>, color = "magenta")]
pub struct RecordFieldPat {
    pub field: Id<ValueName>,
    pub pat: Option<Id<Pat>>,
}

impl RecordFieldPat {
    pub fn field(self, tree: &Tree) -> ValueName {
        *self.field.get(tree)
    }

    pub fn pat(self, tree: &Tree) -> Option<Pat> {
        self.pat.map(|id| id.get(tree)).copied()
    }
}

#[derive(Debug, From, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub struct RecordPat {
    pub fields: SliceId<RecordFieldPat>,
    pub polymorph: bool,
}

impl RecordPat {
    pub fn new_in<I, M>(fields: I, polymorph: bool, meta: M, builder: &mut Tree<M>) -> Id<Self>
    where
        M: Clone + 'static,
        I: IntoIterator<Item = RecordFieldPat>,
    {
        let ids: Vec<_> = fields
            .into_iter()
            .map(|field| builder.alloc_located((field, meta.clone())))
            .collect();

        let fields = builder.slices.alloc(ids);

        builder.alloc_located((Self { fields, polymorph }, meta.clone()))
    }
}

impl<'a> Notate<'a, RecordPat> for TreePrinter<'a> {
    fn notate(self, value: &RecordPat, arena: &'a Bump) -> Notation<'a> {
        let head = "RecordPat".magenta().display_in(arena);

        let fields = self
            .tree
            .get_slice(value.fields)
            .iter()
            .map(|field| self.notate(field, arena))
            .collect_in::<BumpVec<_>>(arena);
        let polymorph = value.polymorph;

        let single = [
            fields.clone().concat_map(
                |field| arena.notate(" ").then(field.flatten(arena), arena),
                arena,
            ),
            if polymorph {
                arena.notate(" ...").into()
            } else {
                arena.notate("").into()
            },
        ]
        .concat_in(arena);

        let multi = [
            fields.concat_map(|field| arena.newline().then(field, arena), arena),
            if polymorph {
                arena.newline().then(arena.notate("..."), arena)
            } else {
                arena.notate("").into()
            },
        ]
        .concat_in(arena);

        head.then(single.or(multi, arena), arena)
    }
}

#[derive(
    Debug, Notate, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
#[notate(with = TreePrinter<'a>)]
pub struct VariantTagPat {
    pub tag: Id<ValueName>,
    pub pat: Option<Id<Pat>>,
}

impl VariantTagPat {
    pub fn case(self, tree: &Tree) -> ValueName {
        *self.tag.get(tree)
    }

    pub fn pat(self, tree: &Tree) -> Option<Pat> {
        self.pat.map(|id| id.get(tree)).copied()
    }
}

#[derive(
    Debug, Notate, From, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
#[notate(with = TreePrinter<'a>, color = "blue")]
pub struct VariantPat(pub SliceId<VariantTagPat>);

impl VariantPat {
    pub fn new_in<M>(
        items: impl IntoIterator<Item = VariantTagPat>,
        meta: M,
        builder: &mut Tree<M>,
    ) -> Id<Self>
    where
        M: Clone + 'static,
    {
        let ids: Vec<_> = items
            .into_iter()
            .map(|item| builder.alloc_located((item, meta.clone())))
            .collect();

        let slice_id = builder.slices.alloc(ids);
        builder.alloc_located((Self(slice_id), meta.clone()))
    }
}

#[derive(
    Debug, EnumAsInner, From, Clone, Copy, PartialEq, PartialOrd, Serialize, Deserialize, TryCast,
)]
pub enum Pat {
    Error(Id<PatError>),
    Any(Id<AnyPat>),
    Literal(Id<LiteralPat>),
    Bind(Id<BindPat>),
    List(Id<ListPat>),
    Record(Id<RecordPat>),
    Variant(Id<VariantPat>),
}

impl<'a> Notate<'a, Pat> for TreePrinter<'a> {
    fn notate(self, value: &Pat, arena: &'a Bump) -> Notation<'a> {
        match value {
            Pat::Error(e) => self.notate(e, arena),
            Pat::Any(w) => self.notate(w, arena),
            Pat::Literal(l) => self.notate(l, arena),
            Pat::Bind(i) => self.notate(i, arena),
            Pat::List(l) => self.notate(l, arena),
            Pat::Record(r) => self.notate(r, arena),
            Pat::Variant(v) => self.notate(v, arena),
        }
    }
}
