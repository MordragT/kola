//! Lower an in-memory project through type checking.

use kola_builtins::BuiltinLexicon;
use kola_span::Issue;
use kola_typer::fixture::type_check_project;
pub use kola_typer::fixture::{Outcome, Pass, Project, ProjectRun};

use crate::module::{Program, lower};

/// Executable IR and the builtin environment used to type-check it.
pub struct LoweredProject {
    pub program: Program,
    pub lexicon: BuiltinLexicon,
}

/// Lower a checked fixture, reporting a missing public entry point.
pub fn lower_project(project: &Project<'_>) -> ProjectRun<LoweredProject> {
    type_check_project(project).then(Pass::Lower, |checked, _, report| {
        let Some(program) = lower(&checked.linked) else {
            report.add_issue(Issue::error("Fixture needs a public main definition", 0));
            return Outcome::Stopped { partial: None };
        };
        Outcome::Ready(LoweredProject {
            program,
            lexicon: checked.lexicon,
        })
    })
}
