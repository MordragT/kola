//! Type-check an in-memory project through the linked program.

use kola_builtins::BuiltinLexicon;
use kola_linker::ResolvedProgram;
use kola_linker::fixture::link_project;
pub use kola_linker::fixture::{Outcome, Pass, Project, ProjectRun};

use crate::driver::{TypedProgram, type_check};

/// Contextual typing results and the linked program they describe.
pub struct CheckedProject {
    pub linked: ResolvedProgram,
    pub typed: TypedProgram,
    pub lexicon: BuiltinLexicon,
}

/// Check the fixture, retaining partial inference results alongside any typing errors.
pub fn type_check_project(project: &Project<'_>) -> ProjectRun<CheckedProject> {
    link_project(project).then(Pass::TypeCheck, |linked, context, report| {
        let lexicon = BuiltinLexicon::new(&mut context.names);
        let typed = type_check(&linked, &mut context.names, &lexicon, report);
        let checked = CheckedProject {
            linked,
            typed,
            lexicon,
        };
        if report.is_empty() {
            Outcome::Ready(checked)
        } else {
            Outcome::Stopped {
                partial: Some(checked),
            }
        }
    })
}
