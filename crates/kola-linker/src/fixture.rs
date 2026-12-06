//! Parse, bind, and link an in-memory project.

use kola_binder::fixture::bind_project;
pub use kola_binder::fixture::{Outcome, Pass, Project, ProjectRun};

use crate::{Linker, ResolvedProgram};

/// Link the fixture and retain the sources for any diagnostics.
pub fn link_project(project: &Project<'_>) -> ProjectRun<ResolvedProgram> {
    bind_project(project).then(Pass::Link, |bound, context, report| {
        let entry = context.entry.expect("the linked fixture has an entry file");
        match Linker::link(bound, entry, &context.names, report) {
            Some(linked) => Outcome::Ready(linked),
            None => Outcome::Stopped { partial: None },
        }
    })
}
