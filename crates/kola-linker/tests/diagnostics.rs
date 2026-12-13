use kola_binder::fixture::bind_project;
use kola_linker::fixture::{Outcome, Pass, Project, link_project};
use kola_linker::{LinkError, LinkMode, LinkQueryError, Receiver};
use kola_span::{Diagnostic, Report};
use kola_tree::node::ValueName;

/// Produce a linker diagnostic after giving up ownership of the bound trees.
fn failure(source: &str) -> Diagnostic {
    let run = link_project(&Project::new("test.kl", source));
    assert!(matches!(run.outcome, Outcome::Stopped { partial: None }));
    let report = run.context.report(Pass::Link).expect("linking ran");
    let [diagnostic] = report.diagnostics.as_slice() else {
        panic!("expected one linker diagnostic: {report:?}");
    };
    assert!(report.issues.is_empty());
    assert_eq!(Some(diagnostic.loc.path), run.context.entry);
    diagnostic.clone()
}

#[test]
fn missing_module_underlines_the_failing_segment() {
    let source = "{ module base = {}, module alias = base::missing }";
    let diagnostic = failure(source);
    assert!(diagnostic.message.contains("missing"));
    assert_eq!(
        &source[diagnostic.loc.span.start..diagnostic.loc.span.end],
        "missing"
    );
}

#[test]
fn open_selection_points_to_the_selection_and_the_outstanding_read() {
    let source = "{ module base = { required : Num, answer = required },
        module alias = base, main = alias::answer }";
    let diagnostic = failure(source);
    assert_eq!(
        &source[diagnostic.loc.span.start..diagnostic.loc.span.end],
        "answer"
    );
    let [(_, read)] = &diagnostic.trace[..] else {
        panic!("expected one dependency trace");
    };
    assert_eq!(read.span.start, source.find("= required").unwrap() + 2);
    assert_eq!(&source[read.span.start..read.span.end], "required");
}

#[test]
fn nested_conflict_points_to_the_merge_and_both_provisions() {
    let source = "{ module combined = { module child = { n = 1 } }
        with { module child = { n = 2 } } }";
    let diagnostic = failure(source);
    assert!(source[diagnostic.loc.span.start..diagnostic.loc.span.end].contains("with"));
    assert!(diagnostic.notes.iter().any(|note| note.contains("child")));
    let sites: Vec<_> = diagnostic
        .trace
        .iter()
        .map(|(_, site)| &source[site.span.start..site.span.end])
        .collect();
    assert_eq!(sites, ["n = 1", "n = 2"]);
}

#[test]
fn formats_source_error_after_construction_drops_the_bound_trees() {
    let source = "{ module base = {}, module alias = base::missing }";
    let (mut bound, context) =
        bind_project(&Project::new("test.kl", source)).expect("fixture binds");
    let Err(LinkError::Source(error)) = kola_linker::link(
        &mut bound,
        context.entry.unwrap(),
        LinkMode::Project,
        &mut Report::new(),
    ) else {
        panic!("expected a source error");
    };
    let diagnostic = error.into_diagnostic(&context.names);
    assert_eq!(
        &source[diagnostic.loc.span.start..diagnostic.loc.span.end],
        "missing",
    );
}

#[test]
fn a_standalone_member_lookup_returns_a_query_error() {
    let project = Project::new("test.kl", "{ main = 1 }");
    let (mut bound, mut context) = bind_project(&project).expect("fixture binds");
    let entry = bound.root(context.entry.unwrap()).unwrap();
    let key = ValueName::new(context.names.intern("missing")).into();
    let receiver = Receiver::Literal(entry);
    let program = kola_linker::link(
        &mut bound,
        entry.file,
        LinkMode::Project,
        &mut Report::new(),
    )
    .unwrap();
    assert_eq!(
        program.lookup(receiver, key),
        Err(LinkQueryError::MissingMember(receiver, key)),
    );
}

#[test]
fn super_at_the_entry_root_reports_the_written_head() {
    let source = "{ main = super::missing }";
    let diagnostic = failure(source);
    assert!(diagnostic.message.contains("no lexical parent"));
    assert_eq!(
        &source[diagnostic.loc.span.start..diagnostic.loc.span.end],
        "super",
    );
}
