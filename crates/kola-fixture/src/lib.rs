//! Shared inputs and results for in-memory compiler fixtures.

use std::iter::once;

use camino::Utf8Path;
use kola_interner::StrInterner;
use kola_span::{Report, SourceId, SourceManager};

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

    /// Supply additional files at the paths used by import resolution.
    pub fn with_imports(mut self, imports: &'a [(&'a str, &'a str)]) -> Self {
        self.imports = imports;
        self
    }

    /// Return the entry file's path.
    pub fn path(&self) -> &Utf8Path {
        self.path
    }

    /// Make the entry and its companion files available for loading.
    pub fn source_manager(&self) -> SourceManager {
        SourceManager::from_memory(
            once((self.path.as_str(), self.source)).chain(self.imports.iter().copied()),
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
pub struct ProjectContext {
    /// The entry source once tokenization succeeds.
    pub entry: Option<SourceId>,
    pub names: StrInterner,
    pub sources: SourceManager,
    pub reports: Vec<PassReport>,
}

impl ProjectContext {
    /// Set up a fresh run with this project's in-memory files.
    pub fn new(project: &Project<'_>) -> Self {
        Self {
            entry: None,
            names: StrInterner::default(),
            sources: project.source_manager(),
            reports: Vec::new(),
        }
    }

    /// Return the report if this pass ran.
    pub fn report(&self, pass: Pass) -> Option<&Report> {
        self.reports
            .iter()
            .find(|entry| entry.pass == pass)
            .map(|entry| &entry.report)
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
    #[track_caller]
    pub fn expect(self, message: &str) -> (T, ProjectContext) {
        match self.outcome {
            Outcome::Ready(output) => (output, self.context),
            Outcome::Stopped { .. } => panic!("{message}: {:?}", self.context.reports),
        }
    }
}
