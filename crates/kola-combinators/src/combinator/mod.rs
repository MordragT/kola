use kola_span::{Loc, Report};
use std::{fmt::Debug, marker::PhantomData};

use crate::{
    input::Input,
    parser::{IterParser, Parser},
    pratt::{Pratt, pratt},
    skip::Skip,
};

mod catch;
mod collect;
mod delimited_by;
mod foldl;
mod foldr;
mod many;
mod map;
mod or;
mod repeated;
mod rewind;
mod separated_by;
mod spanned;
mod split;
mod then;
mod throw;
mod to;

pub use catch::Catch;
pub use collect::Collect;
pub use delimited_by::DelimitedBy;
pub use foldl::{Foldl, FoldlWith};
pub use foldr::{Foldr, FoldrWith};
pub use many::Many;
pub use map::{Map, MapWith};
pub use or::{Or, OrElse, OrNot};
pub use repeated::Repeated;
pub use rewind::Rewind;
pub use separated_by::SeparatedBy;
pub use spanned::Spanned;
pub use split::{SplitHead, SplitTail};
pub use then::{IgnoreThen, Then, ThenIgnore};
pub use throw::Throw;
pub use to::To;

/// Methods for composing parsers that produce a single result.
pub const trait Combinator<I: Input, O: Debug>: Parser<I, O> + Copy {
    fn map<F, O1>(self, f: F) -> Map<Self, F, O>
    where
        F: Fn(O) -> O1,
    {
        Map {
            _marker: PhantomData,
            parser: self,
            f,
        }
    }

    fn map_with<F, O1>(self, f: F) -> MapWith<Self, F, O>
    where
        F: Fn(O, Loc, &mut I) -> O1,
    {
        MapWith {
            _marker: PhantomData,
            parser: self,
            f,
        }
    }

    fn to<T: Clone>(self, value: T) -> To<O, Self, T> {
        To {
            _marker: PhantomData,
            parser: self,
            value,
        }
    }

    fn then<P, O1>(self, other: P) -> Then<Self, P>
    where
        O1: Debug,
        P: Parser<I, O1>,
    {
        Then {
            first: self,
            second: other,
        }
    }

    fn ignore_then<P, O1>(self, other: P) -> IgnoreThen<Self, P, O>
    where
        O1: Debug,
        P: Parser<I, O1>,
    {
        IgnoreThen {
            _marker: PhantomData,
            first: self,
            second: other,
        }
    }

    fn then_ignore<P, O1>(self, other: P) -> ThenIgnore<Self, P, O1>
    where
        O1: Debug,
        P: Parser<I, O1>,
    {
        ThenIgnore {
            _marker: PhantomData,
            first: self,
            second: other,
        }
    }

    fn or<P, O1>(self, other: P) -> Or<Self, P, O1>
    where
        O1: Debug,
        P: Parser<I, O1>,
    {
        Or {
            _marker: PhantomData,
            first: self,
            second: other,
        }
    }

    fn or_not(self) -> OrNot<Self> {
        OrNot { parser: self }
    }

    fn or_else<S, F>(self, skipper: S, fallback: F) -> OrElse<Self, S, F>
    where
        S: Skip<I>,
        F: Fn(Loc, &mut I) -> O,
    {
        OrElse {
            parser: self,
            skipper,
            fallback,
        }
    }

    fn many<const N: usize>(self) -> Many<N, Self> {
        Many { parser: self }
    }

    fn repeated(self) -> Repeated<Self, O> {
        Repeated {
            _marker: PhantomData,
            parser: self,
            min: 0,
            max: None,
        }
    }

    fn separated_by<S, OS>(self, sep: S) -> SeparatedBy<Self, S, OS, O>
    where
        OS: Debug,
        S: Parser<I, OS>,
    {
        SeparatedBy {
            _marker: PhantomData,
            parser: self,
            min: 0,
            max: None,
            sep,
            allow_leading: false,
            allow_trailing: false,
        }
    }

    fn foldl<IP, F, O1>(self, other: IP, f: F) -> Foldl<Self, IP, F, O1>
    where
        IP: IterParser<I, O1>,
        F: Fn(O, O1) -> O,
    {
        Foldl {
            _marker: PhantomData,
            init: self,
            iter: other,
            f,
        }
    }

    fn foldl_with<IP, F, O1>(self, other: IP, f: F) -> FoldlWith<Self, IP, F, O1>
    where
        IP: IterParser<I, O1>,
        F: Fn(O, O1, Loc, &mut I) -> O,
    {
        FoldlWith {
            _marker: PhantomData,
            init: self,
            iter: other,
            f,
        }
    }

    fn delimited_by<P1, P2, O1, O2>(self, open: P1, close: P2) -> DelimitedBy<Self, P1, P2, O1, O2>
    where
        O1: Debug,
        O2: Debug,
        P1: Parser<I, O1>,
        P2: Parser<I, O2>,
    {
        DelimitedBy {
            _marker: PhantomData,
            parser: self,
            open,
            close,
        }
    }

    fn pratt<Ops>(self, ops: Ops) -> Pratt<Self, Ops, O> {
        pratt(self, ops)
    }

    fn spanned(self) -> Spanned<Self> {
        Spanned { parser: self }
    }

    fn rewind(self) -> Rewind<Self> {
        Rewind { parser: self }
    }

    /// Commits the current branch if this parser fails to match.
    ///
    /// On [`Failure::Abort`](crate::parser::Failure::Abort), adds `reason` as help
    /// on the diagnostic, records it in the report, and returns
    /// [`Failure::Throw`](crate::parser::Failure::Throw) with the report checkpoint.
    /// Enclosing alternatives stop trying other branches when they receive it.
    ///
    /// Put this on a required part after a prefix has identified the branch.
    /// For example, after the keyword `module`, a missing name is an error in the
    /// module declaration. The failure mode controls backtracking independently
    /// of how much input the parser consumed.
    fn throw(self, reason: &'static str) -> Throw<Self> {
        Throw {
            parser: self,
            reason,
            note: None,
        }
    }

    /// Recovers from a committed failure by skipping input and returning a fallback value.
    ///
    /// On [`Failure::Throw`](crate::parser::Failure::Throw), takes the diagnostics
    /// from the report starting at the saved checkpoint and runs the skipper from
    /// the current input position. The fallback receives the skipped location,
    /// those diagnostics, and the input after skipping.
    /// [`Failure::Abort`](crate::parser::Failure::Abort) still propagates to the caller.
    ///
    /// Choose a recovery point where the enclosing parser can resume. A declaration
    /// list can [skip up to the next comma](crate::skip::skip_until), leave it for
    /// the list parser, and use the fallback to return an error node.
    fn catch<S, F>(self, skipper: S, fallback: F) -> Catch<Self, S, F>
    where
        S: Skip<I>,
        F: Fn(Loc, Report, &mut I) -> O,
    {
        Catch {
            parser: self,
            skipper,
            fallback,
        }
    }
}

const impl<I, O, P> Combinator<I, O> for P
where
    O: Debug,
    I: Input,
    P: Parser<I, O> + Copy,
{
}

/// Methods for collecting, folding, and recovering from failures in item sequences.
pub const trait IterCombinator<I: Input, O>: IterParser<I, O> + Copy {
    /// Recovers from a committed failure in one iteration step.
    ///
    /// Uses the same diagnostic and skipper behavior as [`Combinator::catch`].
    /// The fallback becomes the current item, and the next step uses the existing
    /// iteration state.
    fn catch<S, F>(self, skipper: S, fallback: F) -> Catch<Self, S, F>
    where
        S: Skip<I>,
        F: Fn(Loc, Report, &mut I) -> O,
    {
        Catch {
            parser: self,
            skipper,
            fallback,
        }
    }

    fn collect<C>(self) -> Collect<Self, O, C> {
        Collect {
            _marker: PhantomData,
            iter: self,
        }
    }

    fn foldr<P1, F, O1>(self, other: P1, f: F) -> Foldr<P1, Self, F, O>
    where
        O1: Debug,
        P1: Parser<I, O1>,
        F: Fn(O, O1) -> O1,
    {
        Foldr {
            _marker: PhantomData,
            iter: self,
            init: other,
            f,
        }
    }

    fn foldr_with<P1, F, O1>(self, other: P1, f: F) -> FoldrWith<P1, Self, F, O>
    where
        O1: Debug,
        P1: Parser<I, O1>,
        F: Fn(O, O1, Loc, &mut I) -> O1,
    {
        FoldrWith {
            _marker: PhantomData,
            iter: self,
            init: other,
            f,
        }
    }
    // count
}

const impl<I, O, IP> IterCombinator<I, O> for IP
where
    I: Input,
    IP: IterParser<I, O> + Copy,
{
}
