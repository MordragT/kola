use derive_more::Display;
use kola_interner::{PathInterner, StrInterner, ext::WithInterner};
use kola_utils::DisplayWith;
use owo_colors::{OwoColorize, Style};
use std::{
    fmt,
    io::{self, Write},
};

use crate::{DiagnosticSources, Loc, Located, source::AriadneSources};

/// Saved lengths of a report's issue and diagnostic lists.
///
/// Use it with the report that produced it to discard or extract later messages.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ReportCheckpoint {
    pub issues: usize,
    pub diagnostics: usize,
}

/// Collects source diagnostics and standalone issues for later rendering.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Report {
    pub issues: Vec<Issue>,
    pub diagnostics: Vec<Diagnostic>,
}

impl Report {
    /// Creates a new report with empty issues and diagnostics.
    pub fn new() -> Self {
        Self {
            issues: Vec::new(),
            diagnostics: Vec::new(),
        }
    }

    /// Creates a checkpoint of the current state of the report, allowing you to reset to this point later.
    pub fn checkpoint(&self) -> ReportCheckpoint {
        ReportCheckpoint {
            issues: self.issues.len(),
            diagnostics: self.diagnostics.len(),
        }
    }

    /// Return whether any issues or diagnostics were added after a checkpoint.
    pub fn has_messages_since(&self, checkpoint: ReportCheckpoint) -> bool {
        self.issues.len() > checkpoint.issues || self.diagnostics.len() > checkpoint.diagnostics
    }

    /// Removes diagnostics and issues in the range [from, to), keeping everything before `from`
    /// and everything from `to` onwards.
    pub fn drain(&mut self, from: ReportCheckpoint, to: ReportCheckpoint) {
        self.issues.drain(from.issues..to.issues);
        self.diagnostics.drain(from.diagnostics..to.diagnostics);
    }

    /// Resets the report to a previous checkpoint, removing any issues or diagnostics added after the checkpoint.
    pub fn reset(&mut self, checkpoint: ReportCheckpoint) {
        self.issues.truncate(checkpoint.issues);
        self.diagnostics.truncate(checkpoint.diagnostics);
    }

    /// Splits the report at the given checkpoint, returning a new report containing the issues and diagnostics added after the checkpoint.
    pub fn split_reset(&mut self, checkpoint: ReportCheckpoint) -> Self {
        let issues = self.issues.split_off(checkpoint.issues);
        let diagnostics = self.diagnostics.split_off(checkpoint.diagnostics);
        Self {
            issues,
            diagnostics,
        }
    }

    /// Appends another report to this report, consuming the other report in the process.
    pub fn append(&mut self, mut other: Self) {
        self.issues.append(&mut other.issues);
        self.diagnostics.append(&mut other.diagnostics);
    }

    /// Use the last diagnostic as the primary diagnostic, or return `None` if
    /// the report contains only issues or is empty.
    ///
    /// Replace the primary diagnostic's trace with labels from the earlier
    /// diagnostics and append the issues as notes. Each list is read newest first.
    pub fn flatten(mut self) -> Option<Diagnostic> {
        let mut diag = self.diagnostics.pop()?;

        for issue in self.issues.into_iter().rev() {
            diag = diag.with_note(issue.to_string());
        }

        diag = diag.with_trace(
            self.diagnostics
                .into_iter()
                .rev()
                .map(|d| (d.to_string(), d.loc)),
        );

        Some(diag)
    }

    /// Adds an issue to the report.
    pub fn add_issue(&mut self, issue: Issue) {
        self.issues.push(issue);
    }

    /// Adds a diagnostic to the report.
    pub fn add_diagnostic(&mut self, diagnostic: Diagnostic) {
        self.diagnostics.push(diagnostic);
    }

    /// Adds multiple issues to the report.
    pub fn extend_issues(&mut self, issues: impl IntoIterator<Item = Issue>) {
        self.issues.extend(issues);
    }

    /// Adds multiple diagnostics to the report.
    pub fn extend_diagnostics(&mut self, diagnostics: impl IntoIterator<Item = Diagnostic>) {
        self.diagnostics.extend(diagnostics);
    }

    /// Checks if the report contains any issues or diagnostics.
    pub fn is_empty(&self) -> bool {
        self.issues.is_empty() && self.diagnostics.is_empty()
    }

    /// Write the issues first, then render the diagnostics using the supplied sources.
    pub fn write(self, mut w: impl Write, cache: &impl DiagnosticSources) -> io::Result<()> {
        for issue in self.issues {
            issue.write(&mut w)?;
        }
        for diagnostic in self.diagnostics {
            diagnostic.write(&mut w, cache)?;
        }
        Ok(())
    }

    /// Render and clear the messages while retaining the report's storage.
    pub fn drain_to(
        &mut self,
        mut w: impl Write,
        sources: &impl DiagnosticSources,
    ) -> io::Result<()> {
        let issues = self.issues.drain(..);
        let diagnostics = self.diagnostics.drain(..);
        for issue in issues {
            issue.write(&mut w)?;
        }
        for diagnostic in diagnostics {
            diagnostic.write(&mut w, sources)?;
        }
        Ok(())
    }

    /// Prints the report to the standard output.
    pub fn print(self, cache: &impl DiagnosticSources) -> io::Result<()> {
        self.write(io::stdout(), cache)
    }

    /// Prints the report to the standard error output.
    pub fn eprint(self, cache: &impl DiagnosticSources) -> io::Result<()> {
        self.write(io::stderr(), cache)
    }
}

/// The severity of a diagnostic or standalone issue.
#[derive(Debug, Display, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Severity {
    Info,
    Warning,
    Error,
}

impl From<Severity> for ariadne::ReportKind<'_> {
    fn from(value: Severity) -> Self {
        match value {
            Severity::Info => ariadne::ReportKind::Advice,
            Severity::Warning => ariadne::ReportKind::Warning,
            Severity::Error => ariadne::ReportKind::Error,
        }
    }
}

/// Converts a type into an issue.
pub trait IntoIssue: fmt::Display + Sized {
    /// Converts the type into an issue.
    fn into_issue(self, code: usize) -> Issue {
        Issue::error(self.to_string(), code)
    }
}

impl IntoIssue for io::Error {}

/// A report message that can be rendered without a source location.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Issue {
    /// The main issue message.
    pub message: String,
    /// Code associated with the issue.
    pub code: usize,
    /// Optional help text that provides additional guidance.
    pub help: Option<String>,
    /// The severity of the issue (Error, Warning, or Advice).
    pub severity: Severity,
}

impl Issue {
    /// Creates a new issue with the specified message, code, and severity.
    pub fn error(message: impl Into<String>, code: usize) -> Self {
        Self {
            message: message.into(),
            help: None,
            severity: Severity::Error,
            code,
        }
    }

    /// Creates a new issue with the specified message, code, and severity.
    pub fn warn(message: impl Into<String>, code: usize) -> Self {
        Self {
            message: message.into(),
            help: None,
            severity: Severity::Warning,
            code,
        }
    }

    /// Creates a new issue with the specified message, code, and severity.
    pub fn info(message: impl Into<String>, code: usize) -> Self {
        Self {
            message: message.into(),
            help: None,
            severity: Severity::Info,
            code,
        }
    }

    /// Adds help text to the issue and returns self for method chaining.
    pub fn with_help(mut self, help: impl Into<String>) -> Self {
        self.help = Some(help.into());
        self
    }

    /// Sets help text on the issue and returns a mutable reference for further modification.
    pub fn set_help(&mut self, help: impl Into<String>) -> &mut Self {
        self.help = Some(help.into());
        self
    }

    pub fn write(&self, mut w: impl Write) -> io::Result<()> {
        let Issue {
            message,
            code,
            help,
            severity,
        } = self;

        let style = match severity {
            Severity::Info => Style::new().green(),
            Severity::Warning => Style::new().yellow(),
            Severity::Error => Style::new().red(),
        };

        writeln!(
            w,
            "{} {}: {message}",
            code.style(style),
            severity.style(style)
        )?;

        if let Some(help) = help {
            writeln!(w, "{} {help}", "Help:".cyan())?;
        }

        Ok(())
    }

    pub fn print(&self) -> io::Result<()> {
        self.write(io::stdout())
    }

    pub fn eprint(&self) -> io::Result<()> {
        self.write(io::stderr())
    }
}

impl fmt::Display for Issue {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.message.fmt(f)
    }
}

/// Converts a type into a source diagnostic.
pub trait IntoDiagnostic: fmt::Display + Sized {
    /// Converts the type into a source diagnostic.
    fn into_diagnostic(self, loc: Loc) -> Diagnostic {
        Diagnostic::error(loc, self.to_string())
    }
}

impl IntoDiagnostic for io::Error {}

impl<T> IntoDiagnostic for WithInterner<'_, T, StrInterner> where T: DisplayWith<StrInterner> {}
impl<T> IntoDiagnostic for WithInterner<'_, T, PathInterner> where T: DisplayWith<PathInterner> {}

/// Represents a diagnostic message with source location information.
///
/// Source diagnostics provide information about errors, warnings, or informational
/// messages related to source code. They include a message, optional help text,
/// a severity level, a location in the source code (span), and optional trace
/// information for additional context.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Diagnostic {
    /// The main diagnostic message.
    pub message: String,
    /// Optional help text that provides additional guidance.
    pub help: Option<String>,
    /// The severity of the diagnostic (Error, Warning, or Advice).
    pub severity: Severity,
    /// The source code location this diagnostic refers to.
    pub loc: Loc,
    /// Additional context information with their respective locations.
    pub trace: Vec<Located<String>>,
    /// Additional notes related to the diagnostic.
    pub notes: Vec<String>,
}

impl Diagnostic {
    /// Creates a new error diagnostic.
    ///
    /// # Arguments
    /// * `loc` - The source location the error refers to
    /// * `message` - The error message
    pub fn error(loc: Loc, message: impl Into<String>) -> Self {
        Self {
            message: message.into(),
            help: None,
            severity: Severity::Error,
            loc,
            trace: Vec::new(),
            notes: Vec::new(),
        }
    }

    /// Creates a new warning diagnostic.
    ///
    /// # Arguments
    /// * `loc` - The source location the warning refers to
    /// * `message` - The warning message
    pub fn warn(loc: Loc, message: impl Into<String>) -> Self {
        Self {
            message: message.into(),
            help: None,
            severity: Severity::Warning,
            loc,
            trace: Vec::new(),
            notes: Vec::new(),
        }
    }

    /// Creates a new informational diagnostic.
    ///
    /// # Arguments
    /// * `loc` - The source location the info refers to
    /// * `message` - The informational message
    pub fn info(loc: Loc, message: impl Into<String>) -> Self {
        Self {
            message: message.into(),
            help: None,
            severity: Severity::Info,
            loc,
            trace: Vec::new(),
            notes: Vec::new(),
        }
    }

    /// Adds help text to the diagnostic and returns self for method chaining.
    ///
    /// # Arguments
    /// * `help` - The help text to add
    pub fn with_help(mut self, help: impl Into<String>) -> Self {
        self.help = Some(help.into());
        self
    }

    /// Sets help text on the diagnostic and returns a mutable reference for further modification.
    ///
    /// # Arguments
    /// * `help` - The help text to set
    pub fn set_help(&mut self, help: impl Into<String>) -> &mut Self {
        self.help = Some(help.into());
        self
    }

    /// Replaces the diagnostic's trace and returns self for method chaining.
    ///
    /// # Arguments
    /// * `trace` - Collection of trace elements with their source spans
    pub fn with_trace(mut self, trace: impl IntoIterator<Item = Located<String>>) -> Self {
        self.trace = trace.into_iter().collect();
        self
    }

    /// Sets trace information on the diagnostic and returns a mutable reference for further modification.
    ///
    /// # Arguments
    /// * `trace` - Collection of trace elements with their source spans
    pub fn set_trace(&mut self, trace: impl IntoIterator<Item = Located<String>>) -> &mut Self {
        self.trace = trace.into_iter().collect();
        self
    }

    /// Adds a single trace element to the diagnostic and returns self for method chaining.
    ///
    /// # Arguments
    /// * `label` - The trace label
    /// * `loc` - The source location associated with the trace
    pub fn with_trace_element(mut self, loc: Loc, label: impl Into<String>) -> Self {
        self.trace.push((label.into(), loc));
        self
    }

    /// Adds a single trace element to the diagnostic and returns a mutable reference for further modification.
    ///
    /// # Arguments
    /// * `label` - The trace label
    /// * `loc` - The source location associated with the trace
    pub fn add_trace_element(&mut self, loc: Loc, label: impl Into<String>) -> &mut Self {
        self.trace.push((label.into(), loc));
        self
    }

    /// Replaces the diagnostic's notes and returns self for method chaining.
    ///
    /// # Arguments
    /// * `notes` - Collection of notes to set
    pub fn with_notes(mut self, notes: impl IntoIterator<Item = String>) -> Self {
        self.notes = notes.into_iter().collect();
        self
    }

    /// Sets notes on the diagnostic and returns a mutable reference for further modification.
    ///
    /// # Arguments
    /// * `notes` - Collection of notes to set
    pub fn set_notes(&mut self, notes: impl IntoIterator<Item = String>) -> &mut Self {
        self.notes = notes.into_iter().collect();
        self
    }

    /// Adds a single note to the diagnostic and returns self for method chaining.
    ///
    /// # Arguments
    /// * `note` - The note to add
    pub fn with_note(mut self, note: impl Into<String>) -> Self {
        self.notes.push(note.into());
        self
    }

    /// Adds a single note to the diagnostic and returns a mutable reference for further modification.
    ///
    /// # Arguments
    /// * `note` - The note to add
    pub fn add_note(&mut self, note: impl Into<String>) -> &mut Self {
        self.notes.push(note.into());
        self
    }

    /// Checks if this diagnostic is an error.
    ///
    /// # Returns
    /// `true` if the diagnostic is an error, `false` otherwise
    pub fn is_error(&self) -> bool {
        self.severity == Severity::Error
    }

    /// Checks if this diagnostic is a warning.
    ///
    /// # Returns
    /// `true` if the diagnostic is a warning, `false` otherwise
    pub fn is_warning(&self) -> bool {
        self.severity == Severity::Warning
    }

    /// Checks if this diagnostic is an informational message.
    ///
    /// # Returns
    /// `true` if the diagnostic is informational, `false` otherwise
    pub fn is_info(&self) -> bool {
        self.severity == Severity::Info
    }

    /// Writes the diagnostic to the specified writer.
    pub fn write(self, w: impl Write, cache: &impl DiagnosticSources) -> io::Result<()> {
        let report = ariadne::Report::from(self);
        report.write(AriadneSources(cache), w)
    }

    /// Prints the diagnostic to the standard output.
    pub fn print(self, cache: &impl DiagnosticSources) -> io::Result<()> {
        self.write(io::stdout(), cache)
    }

    /// Prints the diagnostic to the standard error output.
    pub fn eprint(self, cache: &impl DiagnosticSources) -> io::Result<()> {
        self.write(io::stderr(), cache)
    }
}

impl From<Diagnostic> for ariadne::Report<'_, Loc> {
    fn from(diag: Diagnostic) -> Self {
        let Diagnostic {
            message,
            help,
            severity,
            loc,
            mut trace,
            notes,
        } = diag;

        // TODO why the hell must I do this ??
        // This is a workaround for weird behavior in ariadne,
        // where it doesnt render if the trace is empty.
        trace.push((message, loc));

        let mut builder = ariadne::Report::build(severity.into(), loc)
            // .with_message(message)
            .with_labels(
                trace
                    .into_iter()
                    .map(|(label, loc)| ariadne::Label::new(loc).with_message(label)),
            );

        builder.with_helps(help);
        builder.with_notes(notes);

        builder.finish()
    }
}

/// Implements display formatting for source diagnostics.
impl fmt::Display for Diagnostic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.message.fmt(f)
    }
}

/// Implements the Error trait for SourceDiagnostic.
impl std::error::Error for Diagnostic {}
