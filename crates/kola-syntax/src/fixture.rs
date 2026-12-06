//! Project parsing fixtures backed by an in-memory filesystem.

pub use kola_fixture::{Outcome, Pass, Project, ProjectRun};
use kola_fixture::{PassReport, ProjectContext};
use kola_span::Report;
use kola_tree::source::TreeMap;

use crate::{
    lexer::try_tokenize,
    parser::{ParseInput, parse},
};

/// Parse the entry and its imports, retaining any trees the parser recovered.
pub fn parse_project(project: &Project<'_>) -> ProjectRun<TreeMap> {
    let mut context = ProjectContext::new(project);
    let tokens = match try_tokenize(&mut context.sources, project.path()) {
        Ok(tokens) => tokens,
        Err(report) => {
            context.reports.push(PassReport {
                pass: Pass::Lex,
                report,
            });
            return ProjectRun {
                outcome: Outcome::Stopped { partial: None },
                context,
            };
        }
    };

    context.entry = Some(tokens.root_id);
    context.reports.push(PassReport {
        pass: Pass::Lex,
        report: Report::new(),
    });

    let mut trees = TreeMap::new();
    let mut report = Report::new();
    for (file, file_tokens) in tokens.token_map {
        let input = ParseInput::new(file, file_tokens, &mut context.names);
        let parsed = parse(input, &mut report);
        report.append(parsed.recovered);
        if let Some(tree) = parsed.tree {
            trees.insert(file, tree);
        }
    }

    let outcome = if report.is_empty() {
        Outcome::Ready(trees)
    } else {
        Outcome::Stopped {
            partial: (!trees.is_empty()).then_some(trees),
        }
    };
    context.reports.push(PassReport {
        pass: Pass::Parse,
        report,
    });
    ProjectRun { outcome, context }
}
