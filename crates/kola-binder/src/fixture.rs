//! Parse and bind an in-memory project.

use kola_syntax::fixture::parse_project;
pub use kola_syntax::fixture::{Outcome, Pass, Project, ProjectRun};

use crate::{Binder, BoundProgram};

/// Bind the fixture's parsed trees with their original interner.
pub fn bind_project(project: &Project<'_>) -> ProjectRun<BoundProgram> {
    parse_project(project).then(Pass::Bind, |trees, context, report| {
        match Binder::new(trees, &context.names).bind() {
            Ok(bound) => Outcome::Ready(bound),
            Err(errors) => {
                report.append(errors);
                Outcome::Stopped { partial: None }
            }
        }
    })
}
