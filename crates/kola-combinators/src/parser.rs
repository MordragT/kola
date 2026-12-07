use std::fmt::Debug;

use kola_span::{Diagnostic, Report, ReportCheckpoint};

use crate::input::Input;

/// The outcome of a failed parse attempt.
///
/// [`Abort`](Self::Abort) lets an enclosing alternative restore its input
/// checkpoint and try the next branch. [`Throw`](Self::Throw) commits to the
/// current branch and propagates through alternatives until recovery.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Failure {
    /// A failure committed by [`throw`](crate::combinator::Combinator::throw).
    ///
    /// The checkpoint marks where the diagnostics were added to the [`Report`].
    /// An enclosing [`catch`](crate::combinator::Combinator::catch) takes those
    /// diagnostics, skips input to recover, and passes the report to its fallback.
    Throw(ReportCheckpoint),

    /// The default failure when the parser cannot match the input.
    ///
    /// The diagnostic stays with the failure and can be discarded on backtracking.
    Abort(Diagnostic),
}

impl Failure {
    pub fn extract(self, report: &mut Report, report_cp: ReportCheckpoint) -> Diagnostic {
        match self {
            Self::Abort(diag) => {
                report.reset(report_cp);
                diag
            }
            Self::Throw(cp) => {
                debug_assert!(
                    cp >= report_cp,
                    "Emit checkpoint predates report checkpoint"
                );
                report
                    .split_reset(report_cp)
                    .flatten()
                    .expect("Emit always has diagnostics in the report.")
            }
        }
    }
}

impl From<Diagnostic> for Failure {
    fn from(diag: Diagnostic) -> Self {
        Failure::Abort(diag)
    }
}

impl From<ReportCheckpoint> for Failure {
    fn from(cp: ReportCheckpoint) -> Self {
        Failure::Throw(cp)
    }
}

/// Parses one result from the input cursor, with access to a shared diagnostic report.
pub trait Parser<I: Input, O: Debug>: Sized {
    fn parse(&self, input: &mut I, report: &mut Report) -> Result<O, Failure>;
}

impl<I, O, P> Parser<I, O> for &P
where
    I: Input,
    O: Debug,
    P: Parser<I, O>,
{
    fn parse(&self, input: &mut I, report: &mut Report) -> Result<O, Failure> {
        (**self).parse(input, report)
    }
}

/// Parses a sequence one item at a time, keeping state between calls.
pub trait IterParser<I: Input, O>: Sized {
    type State: Default;

    /// Parse the next item. `Ok(None)` ends the sequence and `Err` propagates a
    /// [`Failure`] to the caller.
    fn drive(
        &self,
        state: &mut Self::State,
        input: &mut I,
        report: &mut Report,
    ) -> Result<Option<O>, Failure>;
}

impl<I, O, P> IterParser<I, O> for &P
where
    I: Input,
    P: IterParser<I, O>,
{
    type State = P::State;

    fn drive(
        &self,
        state: &mut Self::State,
        input: &mut I,
        report: &mut Report,
    ) -> Result<Option<O>, Failure> {
        (**self).drive(state, input, report)
    }
}
