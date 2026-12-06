#[path = "common/bind.rs"]
mod fixture;

use kola_linker::{LinkError, LinkQueryError, Linker, Receiver};
use kola_span::{Diagnostic, Report};
use kola_tree::node::ValueName;

/// Produce a linker diagnostic after giving up ownership of the bound trees.
fn failure(source: &str) -> Diagnostic {
    let (bound, entry, names) = fixture::bind(source, &[]);
    let mut report = Report::new();
    assert!(Linker::link(bound, entry.file, &names, &mut report).is_none());
    let [diagnostic] = report
        .diagnostics
        .try_into()
        .expect("one linker diagnostic");
    assert!(report.issues.is_empty());
    assert_eq!(diagnostic.loc.path, entry.file);
    diagnostic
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
    let (bound, _, names) = fixture::bind(source, &[]);
    let Err(LinkError::Source(error)) = Linker::new(bound) else {
        panic!("expected a source error");
    };
    let diagnostic = error.into_diagnostic(&names);
    assert_eq!(
        &source[diagnostic.loc.span.start..diagnostic.loc.span.end],
        "missing",
    );
}

#[test]
fn a_standalone_member_lookup_returns_a_query_error() {
    let (bound, entry, mut names) = fixture::bind("{ main = 1 }", &[]);
    let key = ValueName::new(names.intern("missing")).into();
    let receiver = Receiver::Literal(entry);
    let linker = Linker::new(bound).unwrap();
    assert_eq!(
        linker.lookup(receiver, key),
        Err(LinkQueryError::MissingMember(receiver, key)),
    );
}
