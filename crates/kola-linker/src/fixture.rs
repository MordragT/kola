//! Parse, bind, and link an in-memory project.

use kola_binder::fixture::bind_project;
pub use kola_binder::fixture::{Outcome, Pass, Project, ProjectRun};

use crate::{LinkMode, LinkedProgram};

/// Link the fixture and retain the sources for any diagnostics.
pub fn link_project(project: &Project<'_>) -> ProjectRun<LinkedProgram> {
    bind_project(project).then(Pass::Link, |mut bound, context, report| {
        let entry = context.entry.expect("the linked fixture has an entry file");
        match crate::link(&mut bound, entry, LinkMode::Project, report) {
            Ok(linked) => Outcome::Ready(linked),
            Err(error) => {
                error.report(&context.names, report);
                Outcome::Stopped { partial: None }
            }
        }
    })
}
