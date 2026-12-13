//! Source locations, source storage, and diagnostic reporting.
//!
//! [`Span`] is a range within a source and [`Loc`] attaches its source ID.
//! [`SourcePaths`] registers paths, and [`SourceCache`] retains loaded text.
//!
//! A [`Report`] holds source-attached [`Diagnostic`]s and standalone [`Issue`]s.
//! Use a [`ReportCheckpoint`] to set aside messages from a speculative operation.
//! A diagnostic can label locations in more than one source.
//! Keep the diagnostic sources available when rendering a report.

pub mod io;

mod diag;
mod loc;
mod paths;
mod source;
mod span;

pub use diag::{Diagnostic, IntoDiagnostic, IntoIssue, Issue, Report, ReportCheckpoint, Severity};
pub use loc::{Loc, Located};
pub use paths::{SourceId, SourcePaths};
pub use source::{DiagnosticSources, Source, SourceCache};
pub use span::{Span, Spanned};
