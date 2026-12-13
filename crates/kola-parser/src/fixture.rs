//! Project parsing fixtures backed by an in-memory filesystem.

pub use kola_fixture::{Outcome, Pass, Project, ProjectRun};
use kola_fixture::{PassReport, ProjectContext};
use kola_span::Report;
use kola_tree::source::TreeMap;

use crate::parser::{ParseInput, parse};
use kola_lexer::lex_file;

/// Parse the explicitly supplied files, retaining any trees the parser recovered.
pub fn parse_project(project: &Project<'_>) -> ProjectRun<TreeMap> {
    let mut context = ProjectContext::default();
    let entry = context.paths.intern(project.path());
    let mut lex = Report::new();
    let mut report = Report::new();
    let mut trees = TreeMap::new();
    for (path, text) in project.files() {
        let file = context.paths.intern(path);
        context.sources.insert(file, text.to_owned());
        let checkpoint = lex.checkpoint();
        let tokens = lex_file(file, text, &mut lex);
        if lex.checkpoint() != checkpoint {
            continue;
        }
        let input = ParseInput::new(file, text, tokens, &mut context.names, &mut context.paths);
        let parsed = parse(input, &mut report);
        report.append(parsed.recovered);
        if let Some(tree) = parsed.tree {
            trees.insert(file, tree);
        }
    }

    let lexed = lex.is_empty();
    context.reports.push(PassReport {
        pass: Pass::Lex,
        report: lex,
    });
    if !lexed {
        return ProjectRun {
            outcome: Outcome::Stopped { partial: None },
            context,
        };
    }
    context.entry = Some(entry);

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
