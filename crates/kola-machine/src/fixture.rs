//! Compile and execute in-memory projects.

use camino::Utf8Path;
use kola_lowerer::fixture::lower_project;
pub use kola_lowerer::fixture::{Outcome, Pass, Project, ProjectRun};
use kola_runtime::{heap::Heap, value::Value};
use kola_span::Issue;

use crate::machine::{Ctx, Machine};

/// Execute a compiled fixture, retaining the heap alongside a successful value.
pub fn run_project(project: &Project<'_>) -> ProjectRun<(Value, Heap)> {
    let working_dir = project
        .path()
        .parent()
        .filter(|parent| !parent.as_str().is_empty())
        .unwrap_or_else(|| Utf8Path::new("."));
    lower_project(project).then(Pass::Run, |lowered, context, report| {
        let mut machine = Machine::new(Ctx::new(lowered.program.ir, lowered.lexicon, working_dir));
        let mut heap = Heap::new(context.names.clone());
        match machine.run(&mut heap) {
            Ok(value) => Outcome::Ready((value, heap)),
            Err(error) => {
                report.add_issue(Issue::error(error, 0));
                Outcome::Stopped { partial: None }
            }
        }
    })
}
