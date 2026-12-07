//! Build and render pretty-printed documents.
//!
//! A formatting context implements `Notate` to build a [`Notation`] in a bump
//! arena. [`Printer`] then renders it at the width given by [`PrintOptions`].
//! The `Notate` derive can generate the implementation for a context named in
//! `#[notate(with = Context)]`.
//!
//! See [A Twist on Wadler's Printer](https://justinpombrio.net/2024/02/23/a-twist-on-Wadlers-printer.html)
//! for background on the layout model.
//!
//! ```rust
//! use kola_print::prelude::*;
//!
//! struct Context;
//!
//! #[derive(Notate)]
//! #[notate(with = Context)]
//! struct Number(#[notate(display)] u32);
//!
//! let arena = Bump::new();
//! let notation = Context.notate(&Number(42), &arena);
//! let mut output = String::new();
//! Printer::new(&notation, PrintOptions::default(), &arena)
//!     .print(&mut output, &arena)
//!     .unwrap();
//!
//! assert!(output.contains("Number"));
//! assert!(output.ends_with("42"));
//! ```

#![feature(allocator_ext)]

pub use bumpalo;
pub use kola_print_macro::Notate;
pub use notate::Notate;
pub use notation::{Arena, Notation};
pub use printer::{PrintOptions, Printer};

pub mod combinator;
mod notate;
mod notation;
mod printer;

pub mod prelude {
    pub use crate::combinator::{ConcatBy, ConcatIn, ConcatMap, DisplayIn, Gather, OrNot, Repeat};
    pub use crate::layout;
    pub use crate::notate::Notate;
    pub use crate::notation::{Arena, Notation};
    pub use crate::printer::{PrintOptions, Printer};
    pub use bumpalo::{
        self, Bump,
        collections::{CollectIn, FromIteratorIn, Vec as BumpVec},
    };
    pub use kola_print_macro::Notate;
    pub use owo_colors::{self, OwoColorize};
}

/// Creates a layout choice between single-line and multi-line formatting
/// for a series of notations.
///
/// ```rust
/// use kola_print::prelude::*;
///
/// let bump = &Bump::new();
/// let notation = layout!(bump, bump.notate("point"), bump.notate("x"), bump.notate("y"));
/// let mut output = String::new();
/// Printer::new(&notation, PrintOptions::new().with_width(5), bump)
///     .print(&mut output, bump)
///     .unwrap();
/// assert_eq!(output, "point\n  x\n  y");
/// ```
#[macro_export]
macro_rules! layout {
    ($arena:ident, $head:expr, $($field:expr),+ $(,)?) => {{
        // Single line version with spaces
        let single_line = [
            $arena.just(' '),
            $($field.clone(), $arena.just(' '),)+
        ].concat_in($arena);

        // Multi-line version with newlines and indentation
        let multi_line = [
            $($arena.newline().then($field, $arena),)+
        ].concat_in($arena).indent($arena);

        // Let the choice be made at rendering time
        $head.then(single_line.or(multi_line, $arena), $arena)
    }};
}
