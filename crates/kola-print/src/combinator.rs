//! Helpers for assembling and formatting notation fragments.

use bumpalo::{
    Bump,
    collections::{CollectIn, String, Vec},
};
use owo_colors::{OwoColorize, Style};
use std::fmt::{self, Write};

use crate::notation::{Arena, Notation};

/// Concatenate a fragment with itself a requested number of times.
pub trait Repeat<'a> {
    fn repeat(self, n: usize, arena: &'a Bump) -> Notation<'a>;
}

impl<'a> Repeat<'a> for Notation<'a> {
    fn repeat(self, n: usize, arena: &'a Bump) -> Notation<'a> {
        bumpalo::vec![in &arena; self; n].concat_in(arena)
    }
}

/// Use an optional fragment as-is, substituting empty notation for `None`.
pub trait OrNot<'a> {
    fn or_not(self, arena: &'a Bump) -> Notation<'a>;
}

impl<'a> OrNot<'a> for Option<Notation<'a>> {
    fn or_not(self, arena: &'a Bump) -> Notation<'a> {
        match self {
            Some(n) => n,
            None => arena.empty(),
        }
    }
}

/// Concatenate a slice, array, or arena vector of fragments.
pub trait ConcatIn<'a> {
    /// Combine the fragments in their original order.
    fn concat_in(self, arena: &'a Bump) -> Notation<'a>;
}

impl<'a> ConcatIn<'a> for &'a [Notation<'a>] {
    fn concat_in(self, arena: &'a Bump) -> Notation<'a> {
        arena.concat(self)
    }
}

impl<'a> ConcatIn<'a> for Vec<'a, Notation<'a>> {
    fn concat_in(self, arena: &'a Bump) -> Notation<'a> {
        arena.concat(self.into_bump_slice())
    }
}

impl<'a, const N: usize> ConcatIn<'a> for [Notation<'a>; N] {
    fn concat_in(self, arena: &'a Bump) -> Notation<'a> {
        let slice = arena.alloc_slice_clone(&self);
        arena.concat(slice)
    }
}

/// Transform and concatenate a sequence of notation fragments.
pub trait ConcatMap<'a> {
    /// Apply `f` to each fragment in iteration order and concatenate the results.
    fn concat_map<F>(self, f: F, arena: &'a Bump) -> Notation<'a>
    where
        F: FnMut(Notation<'a>) -> Notation<'a>;
}

impl<'a, I> ConcatMap<'a> for I
where
    I: IntoIterator<Item = Notation<'a>>,
{
    fn concat_map<F>(self, f: F, arena: &'a Bump) -> Notation<'a>
    where
        F: FnMut(Notation<'a>) -> Notation<'a>,
    {
        let buf = self.into_iter().map(f).collect_in::<Vec<_>>(arena);
        arena.concat(buf.into_bump_slice())
    }
}

/// Join a sequence of fragments with a separator.
pub trait ConcatBy<'a> {
    /// Insert `sep` between successive fragments. An empty sequence yields empty notation.
    fn concat_by(self, sep: Notation<'a>, arena: &'a Bump) -> Notation<'a>;
}

impl<'a, I> ConcatBy<'a> for I
where
    I: IntoIterator<Item = Notation<'a>>,
{
    fn concat_by(self, sep: Notation<'a>, arena: &'a Bump) -> Notation<'a> {
        let mut buf = self
            .into_iter()
            .flat_map(|n| [n, sep.clone()])
            .collect_in::<Vec<_>>(arena);

        if !buf.is_empty() {
            buf.pop();
        }

        arena.concat(buf.into_bump_slice())
    }
}

pub trait Gather<'a> {
    fn gather(self, arena: &'a Bump) -> Vec<'a, Notation<'a>>;
}

// impl<'a, I, T> Gather<'a> for I
// where
//     T: Notate<'a> + 'a,
//     I: IntoIterator<Item = &'a T>,
// {
//     fn gather(self, arena: &'a Bump) -> Vec<'a, Notation<'a>> {
//         self.into_iter().map(|p| p.notate(arena)).collect_in(arena)
//     }
// }

/// Format a [`fmt::Display`] value as an arena-backed text fragment.
///
/// The value's display text should be a single line.
pub trait DisplayIn {
    fn display_in<'a>(&self, arena: &'a Bump) -> Notation<'a>
    where
        Self: fmt::Display,
    {
        let mut s = String::new_in(arena);
        s.write_fmt(format_args!("{self}")).unwrap();
        arena.notate(s.into_bump_str())
    }

    /// Apply `style` when formatting the value.
    fn display_with_in<'a>(&self, style: Style, arena: &'a Bump) -> Notation<'a>
    where
        Self: fmt::Display,
    {
        let mut s = String::new_in(arena);
        s.write_fmt(format_args!("{}", self.style(style))).unwrap();
        arena.notate(s.into_bump_str())
    }
}

impl<T> DisplayIn for T where T: fmt::Display {}
