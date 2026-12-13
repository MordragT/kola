//! Exercise execution through the compiler pipeline.

use camino::Utf8Path;
use kola_fixture::{Outcome, Pass, Project};
use kola_linker::fixture::link_project;
use kola_machine::fixture::run_project;
use kola_parser::fixture::parse_project;
use kola_runtime::value::Value;
use kola_typer::fixture::type_check_project;

/// Run a single-file fixture that returns a scalar result.
fn run(source: &str) -> Value {
    let ((value, _), _) = run_project(&Project::new("test.kl", source)).expect("fixture runs");
    value
}

/// Two instances of the same helper read through different merged children.
#[test]
fn runs_contextual_helpers_and_deep_forwarders() {
    let ((result, _), context) = run_project(
        &Project::new(
            "test.kl",
            "{ module client = {
               module store = { item : Num },
               private helper = fn extra => let offset = extra in store::item + offset,
               run = (helper 1)
           },
           module provider = import provider,
           module first = client using provider,
           module second = client using { module store = { item = 5 } },
           main = first::run + second::run }",
        )
        .with_imports(&[(
            "test/provider.kl",
            "{ module store = { seed = 40, item = seed + 1 } }",
        )]),
    )
    .expect("fixture runs");
    assert_eq!(result, Value::Num(48.0));
    let passes: Vec<_> = context.reports.iter().map(|report| report.pass).collect();
    assert_eq!(
        passes,
        [
            Pass::Lex,
            Pass::Parse,
            Pass::Bind,
            Pass::Link,
            Pass::TypeCheck,
            Pass::Lower,
            Pass::Run,
        ]
    );
    assert!(
        context
            .reports
            .iter()
            .all(|report| report.report.is_empty())
    );
}

#[test]
fn recovered_syntax_errors_stop_before_linking() {
    let project = Project::new("test.kl", "{ x, main = 1 }");
    let parsed = parse_project(&project);
    let Outcome::Stopped {
        partial: Some(trees),
    } = parsed.outcome
    else {
        panic!("expected recovered syntax");
    };
    assert!(trees.contains_key(&parsed.context.entry.unwrap()));

    let linked = link_project(&project);
    assert!(matches!(linked.outcome, Outcome::Stopped { partial: None }));
    let report = linked.context.report(Pass::Parse).expect("parsing ran");
    assert!(!report.is_empty());
    assert!(linked.context.report(Pass::Bind).is_none());
    assert!(linked.context.report(Pass::Link).is_none());
}

#[test]
fn typing_failure_keeps_the_imported_source_for_diagnostics() {
    let project = Project::new("test.kl", "{ module lib = import lib, main = lib::value }")
        .with_imports(&[("test/lib.kl", r#"{ value : Num = "wrong" }"#)]);
    let typed = type_check_project(&project);
    assert!(matches!(
        typed.outcome,
        Outcome::Stopped { partial: Some(_) }
    ));
    let report = typed.context.report(Pass::TypeCheck).expect("typing ran");
    let [diagnostic] = report.diagnostics.as_slice() else {
        panic!("expected one type error: {report:?}");
    };
    assert_eq!(
        typed.context.paths.get(diagnostic.loc.path),
        Utf8Path::new("test/lib.kl")
    );

    let mut rendered = Vec::new();
    report.clone().write(&mut rendered, &typed.context).unwrap();
    assert!(String::from_utf8(rendered).unwrap().contains("test/lib.kl"));

    let executed = run_project(&project);
    assert!(matches!(
        executed.outcome,
        Outcome::Stopped { partial: None }
    ));
    assert!(executed.context.report(Pass::TypeCheck).is_some());
    assert!(executed.context.report(Pass::Lower).is_none());
    assert!(executed.context.report(Pass::Run).is_none());
}

/// A machine failure belongs to execution after all compiler passes succeed.
#[test]
fn runtime_failure_has_its_own_report() {
    let run = run_project(&Project::new("test.kl", "{ main = 1 / 0 }"));
    assert!(matches!(run.outcome, Outcome::Stopped { partial: None }));
    assert!(
        run.context
            .report(Pass::Lower)
            .expect("lowering ran")
            .is_empty()
    );
    let report = run.context.report(Pass::Run).expect("the machine ran");
    let [issue] = report.issues.as_slice() else {
        panic!("expected one runtime issue: {report:?}");
    };
    assert_eq!(issue.message, "Division by zero");
}

/// A module-qualified record still goes through every field in its suffix.
#[test]
fn follows_record_suffixes_after_module_selection() {
    let result = run("{ module m = { value = { a = { b = 42 } } }, main = m::value.a.b }");
    assert_eq!(result, Value::Num(42.0));
}

/// Open code outside the entry point's dependency closure is still type-checked.
#[test]
fn lowers_only_the_runtime_dependencies_of_main() {
    let result = run("{ module unused = { required : Num, helper = required }, main = 42 }");
    assert_eq!(result, Value::Num(42.0));
}

/// Parameters, let bindings, and patterns use their own introducing name tokens.
#[test]
fn lowers_lexical_bindings_and_record_patterns() {
    let result = run("{ main = let n = 1 in
            ((fn n => let record = { field = n } in case record | { field } => field) 42) }");
    assert_eq!(result, Value::Num(42.0));
}

/// Qualified type witnesses keep an opaque identity for the linked type.
#[test]
fn lowers_linked_type_witnesses() {
    let result = run("{ module m = { type Item = Num }, main = @m::Item }");
    assert!(matches!(result, Value::Witness(_)));
}
