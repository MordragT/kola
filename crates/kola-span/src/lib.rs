//! Source locations, source storage, and diagnostic reporting.
//!
//! [`Span`] is a range within a source and [`Loc`] attaches its source ID.
//! [`SourceManager`] maps IDs to paths and text through a filesystem. Use
//! [`SourceManager::from_memory`] for fixtures and editor buffers.
//!
//! A [`Report`] holds source-attached [`Diagnostic`]s and standalone [`Issue`]s.
//! Use a [`ReportCheckpoint`] to set aside messages from a speculative operation.
//! A diagnostic can label locations in more than one source.
//! Keep the source manager available when rendering a report.

pub mod io;

mod diag;
mod loc;
mod source;
mod span;

pub use diag::{Diagnostic, IntoDiagnostic, IntoIssue, Issue, Report, ReportCheckpoint, Severity};
pub use loc::{Loc, Located};
pub use source::{Source, SourceId, SourceManager};
pub use span::{Span, Spanned};
