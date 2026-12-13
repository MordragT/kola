//! Shared inputs and results for in-memory compiler fixtures.
//!
//! [`Project`] describes an entry file and its companion sources. Each compiler
//! pass owns its fixture entry point behind its `fixture` feature, from
//! `kola_parser::fixture::parse_project` to `kola_machine::fixture::run_project`.
//!
//! A [`ProjectRun`] keeps one report per pass that ran, along with the source
//! and name tables. [`Outcome::Stopped`] can contain partial output for inspection.
//! Only [`Outcome::Ready`] supplies input to the next pass.

use std::iter::once;

use camino::Utf8Path;
use kola_interner::StrInterner;
use kola_span::{DiagnosticSources, Report, Source, SourceCache, SourceId, SourcePaths};

/// In-memory entry source and optional imports for any compiler fixture.
pub struct Project<'a> {
    path: &'a Utf8Path,
    source: &'a str,
    imports: &'a [(&'a str, &'a str)],
}

impl<'a> Project<'a> {
    /// Set up a fixture with one entry file.
    pub fn new(path: &'a str, source: &'a str) -> Self {
        Self {
            path: Utf8Path::new(path),
            source,
            imports: &[],
        }
    }

    /// Supply companion files as `(path, source)` pairs.
    ///
    /// Use the paths import resolution looks up. For example, `import lib` in
    /// `test.kl` looks up `test/lib.kl`.
    pub fn with_imports(mut self, imports: &'a [(&'a str, &'a str)]) -> Self {
        self.imports = imports;
        self
    }

    /// Return the entry file's path.
    pub fn path(&self) -> &Utf8Path {
        self.path
    }

    /// Iterate over the entry and explicitly supplied companion files.
    pub fn files(&self) -> impl Iterator<Item = (&Utf8Path, &str)> {
        once((self.path, self.source)).chain(
            self.imports
                .iter()
                .map(|&(path, text)| (Utf8Path::new(path), text)),
        )
    }
}

/// The passes that can contribute a report to a project run.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Pass {
    Lex,
    Parse,
    Bind,
    Link,
    TypeCheck,
    Lower,
    Run,
}

/// Diagnostics emitted by one pass, including an empty report when the pass succeeds.
#[derive(Debug)]
pub struct PassReport {
    pub pass: Pass,
    pub report: Report,
}

/// The project state shared by all passes that ran.
#[derive(Default)]
pub struct ProjectContext {
    /// The entry source once tokenization succeeds.
    pub entry: Option<SourceId>,
    pub names: StrInterner,
    pub paths: SourcePaths,
    pub sources: SourceCache,
    pub reports: Vec<PassReport>,
}

impl ProjectContext {
    /// Return the report if this pass ran.
    ///
    /// `Some` with an empty report means the pass ran without diagnostics.
    /// `None` means the pass did not run.
    pub fn report(&self, pass: Pass) -> Option<&Report> {
        self.reports
            .iter()
            .find(|entry| entry.pass == pass)
            .map(|entry| &entry.report)
    }
}

impl DiagnosticSources for ProjectContext {
    fn source(&self, id: SourceId) -> Option<&Source> {
        self.sources.get(id).map(std::sync::Arc::as_ref)
    }

    fn path(&self, id: SourceId) -> &Utf8Path {
        self.paths.get(id)
    }
}

/// A usable artifact or a stopped run with an optional artifact for inspection.
pub enum Outcome<T> {
    Ready(T),
    Stopped { partial: Option<T> },
}

/// Output for the requested pass and the reports from every pass that ran.
pub struct ProjectRun<T> {
    pub outcome: Outcome<T>,
    pub context: ProjectContext,
}

impl<T> ProjectRun<T> {
    /// Run the next pass when the previous artifact is ready, preserving the report history.
    ///
    /// If the run has already stopped, return `Outcome::Stopped { partial: None }`
    /// with the existing context. Inspect partial output on the result of the pass
    /// that produced it.
    pub fn then<U>(
        self,
        pass: Pass,
        run: impl FnOnce(T, &mut ProjectContext, &mut Report) -> Outcome<U>,
    ) -> ProjectRun<U> {
        let Self {
            outcome,
            mut context,
        } = self;
        let outcome = match outcome {
            Outcome::Ready(output) => {
                let mut report = Report::new();
                let outcome = run(output, &mut context, &mut report);
                context.reports.push(PassReport { pass, report });
                outcome
            }
            Outcome::Stopped { .. } => Outcome::Stopped { partial: None },
        };
        ProjectRun { outcome, context }
    }

    /// Require a usable artifact and return it with its project context.
    ///
    /// # Panics
    ///
    /// Panics with `message` and the accumulated reports if the run stopped.
    #[track_caller]
    pub fn expect(self, message: &str) -> (T, ProjectContext) {
        match self.outcome {
            Outcome::Ready(output) => (output, self.context),
            Outcome::Stopped { .. } => panic!("{message}: {:?}", self.context.reports),
        }
    }
}
