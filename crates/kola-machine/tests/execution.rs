use kola_machine::fixture::{Outcome, Pass, Project, ProjectRun, run_project};
use kola_runtime::{heap::Heap, value::Value};

fn evaluate(expr: &str) -> (Value, Heap) {
    let source = format!("{{ main = {expr} }}");
    run_project(&Project::new("test.kl", &source))
        .expect(expr)
        .0
}

fn assert_runtime_error(run: ProjectRun<(Value, Heap)>, expected: &str) {
    assert!(matches!(run.outcome, Outcome::Stopped { partial: None }));
    let report = run
        .context
        .report(Pass::Run)
        .unwrap_or_else(|| panic!("the machine did not run: {:?}", run.context.reports));
    let [issue] = report.issues.as_slice() else {
        panic!("expected one runtime issue: {report:?}");
    };
    assert_eq!(issue.message, expected);
}

#[test]
fn handler_runs_before_direct_and_called_operations() {
    assert_eq!(
        evaluate("handle do bump 40 | bump n => n + 2").0,
        Value::Num(42.0),
    );

    let source = "{ f = fn x => do bump x, main = handle (f 40) | bump n => n + 2 }";
    let ((value, _), _) = run_project(&Project::new("test.kl", source)).expect("handler runs");
    assert_eq!(value, Value::Num(42.0));
}

#[test]
fn handler_passes_through_a_normal_return() {
    let source = "{ f = fn run_bump => if run_bump then do bump 0 else 42,
                    main = handle (f false) | bump n => n + 2 }";
    let ((value, _), _) = run_project(&Project::new("test.kl", source)).expect("source returns");
    assert_eq!(value, Value::Num(42.0));
}

#[test]
fn handler_resumes_calls_and_continues_after_the_handle() {
    let source = "{ g = fn x => let y = do bump x in y + 3,
                    f = fn x => let z = (g x) in z * 2,
                    main = let answer = handle (f 40) | bump n => n + 2 in answer + 1 }";
    let ((value, _), _) = run_project(&Project::new("test.kl", source)).expect("source resumes");
    assert_eq!(value, Value::Num(91.0));
}

#[test]
fn a_clause_uses_the_outer_handler_then_resumes_the_source() {
    let source = "{ source = fn x =>
                          let a = do bump x in
                          let next = a + 1 in
                          let b = do bump next in a * 10 + b,
                    inner = fn x => handle (source x)
                        | bump n => let answer = do bump n in answer + 1,
                    main = handle (inner 2) | bump n => n * 2 }";
    let ((value, _), _) = run_project(&Project::new("test.kl", source)).expect("source resumes");
    assert_eq!(value, Value::Num(63.0));
}

#[test]
fn a_clause_skips_handlers_inside_the_matching_handler() {
    let source = "{ source = fn x => let a = do bump x in do tweak a,
                    inner = fn x => handle (source x) | tweak n => n + 100,
                    middle = fn x => handle (inner x) | bump n => do tweak n,
                    main = handle (middle 1) | tweak n => n * 2 }";
    let ((value, _), _) = run_project(&Project::new("test.kl", source)).expect("source resumes");
    assert_eq!(value, Value::Num(102.0));
}

#[test]
fn a_clause_can_forward_an_operation_out_of_main() {
    let source = "{ main = handle do bump 40 | bump n => do plugin n }";
    let run = run_project(&Project::new("test.kl", source));
    let name = run.context.names.lookup("plugin").unwrap();
    assert_runtime_error(run, &format!("Unhandled effect operation: plugin ({name})"));
}

#[test]
fn primitive_folds_visit_elements_in_forward_order() {
    for (expr, expected) in [
        (
            "(num_rec { num = 4, base = 0, step = fn x => x.acc * 10 + x.head })",
            123.0,
        ),
        (
            "(list_rec { list = [4, 2], base = 0, step = fn x => x.acc * 10 + x.head })",
            42.0,
        ),
        (
            "(record_rec { record = { a = 4, b = 2 }, base = 0, step = fn x => x.acc * 10 + x.head.value })",
            42.0,
        ),
    ] {
        assert_eq!(evaluate(expr).0, Value::Num(expected), "{expr}");
    }

    let (value, mut heap) = evaluate(
        r#"(str_rec { str = (str_concat { head = "é👋", tail = "β" }), base = "",
                     step = fn x => (str_append { head = x.acc, tail = x.head }) })"#,
    );
    let Value::Str(text) = value else {
        panic!("expected a string, got {value:?}")
    };
    assert_eq!(heap.strings.get_or_default(&text), "é👋β");
}

#[test]
fn empty_string_literals_have_no_runtime_index() {
    for expr in [
        r#""""#,
        r#"(str_reverse "")"#,
        r#"(str_concat { head = "", tail = "" })"#,
    ] {
        assert_eq!(evaluate(expr).0, Value::Str(None), "{expr}");
    }
    assert_eq!(
        evaluate(r#"let text = "" in case text | "" => 42 | _ => 0"#).0,
        Value::Num(42.0),
    );
}

#[test]
fn empty_primitive_folds_return_the_base() {
    for expr in [
        "(num_rec { num = 0, base = 7, step = fn x => x.acc + 1 })",
        "(num_rec { num = -2, base = 7, step = fn x => x.acc + 1 })",
        "(list_rec { list = [], base = 7, step = fn x => x.acc + 1 })",
        "(record_rec { record = {}, base = 7, step = fn x => x.acc + 1 })",
        r#"(str_rec { str = "", base = 7, step = fn x => x.acc + 1 })"#,
    ] {
        assert_eq!(evaluate(expr).0, Value::Num(7.0), "{expr}");
    }
}

#[test]
fn numeric_fold_rejects_fractional_and_non_finite_counts() {
    for count in ["1.5", "(num_exp 1000)"] {
        let source = format!(
            "{{ main = (num_rec {{ num = {count}, base = 0, step = fn x => x.acc + 1 }}) }}"
        );
        assert_runtime_error(
            run_project(&Project::new("test.kl", &source)),
            "num_rec requires an exactly representable integer count",
        );
    }
}

#[test]
fn record_builtins_return_the_edited_record() {
    let (value, heap) = evaluate(
        "let inserted = (record_insert { label = 'c, value = 42, record = { a = 1 } }) in
         let removed = (record_remove { label = 'a, record = inserted }) in
         (record_rename { from = 'c, to = 'b, record = removed })",
    );
    let Value::Record(record) = value else {
        panic!("expected a record, got {value:?}");
    };
    let key = heap.strings.interner.lookup("b").unwrap();
    assert_eq!(heap.records.get_value(record, key), Some(Value::Num(42.0)));
    assert_eq!(heap.records.len(record), 1);
    assert_eq!(
        evaluate("(record_remove { label = 'a, record = { a = 1 } })").0,
        Value::Record(None),
    );
}

#[test]
fn record_updates_report_zero_divisors() {
    for (operator, divisor, expected) in [
        ("/=", "0", "Division by zero"),
        ("%=", "-0", "Remainder by zero"),
    ] {
        let source = format!(
            "{{ main = let data = {{ nested = {{ value = 5 }} }} in
                               {{ data | nested.value {operator} {divisor} }} }}"
        );
        assert_runtime_error(run_project(&Project::new("test.kl", &source)), expected);
    }
}

#[test]
fn prelude_folds_preserve_their_traversal_order() {
    // Nest the actual prelude bodies so `super` can refer to their lexical parent.
    let source = format!(
        r#"{{ module option = {}, module tuple = {}, module list = {}, module str = {}, module range = {},
              main =
                let first_even = (list::find (fn n => n % 2 == 0) [1, 2, 4]) in
                let first_letter = (str::find (fn s => s != "x") "xéβ") in
                {{
                  left = (list::fold_left (fn acc => fn n => acc - n) 0 [4, 2]),
                  right = (list::fold_right (fn n => fn acc => n - acc) 0 [4, 2]),
                  text = (str::fold_right (fn s => fn acc => (str::append acc s)) "" "aéβ"),
                  indices = (range::to_list (range::range 4 7)),
                  mapped = (list::map (fn n => n * 10) [1, 2, 3]),
                  filtered = (str::filter (fn s => s != "x") "éxβ"),
                  first_even = (option::map_or 0 (fn n => n) first_even),
                  first_letter = (option::map_or "" (fn s => s) first_letter),
                }} }}"#,
        include_str!("../../../prelude/prelude/option.kl"),
        include_str!("../../../prelude/prelude/tuple.kl"),
        include_str!("../../../prelude/prelude/list.kl"),
        include_str!("../../../prelude/prelude/str.kl"),
        include_str!("../../../prelude/prelude/range.kl"),
    );
    let ((value, mut heap), context) =
        run_project(&Project::new("test.kl", &source)).expect("prelude folds run");
    let Value::Record(record) = value else {
        panic!("expected a record, got {value:?}")
    };
    let field = |key| {
        heap.records
            .get_value(record, context.names.lookup(key).unwrap())
            .unwrap()
    };
    assert_eq!(field("left"), Value::Num(-6.0));
    assert_eq!(field("right"), Value::Num(2.0));
    assert_eq!(field("first_even"), Value::Num(2.0));
    for (name, expected) in [("indices", [4.0, 5.0, 6.0]), ("mapped", [10.0, 20.0, 30.0])] {
        let Value::List(list) = field(name) else {
            panic!("expected a list in {name}")
        };
        assert!(heap.lists.iter(list).eq(expected.map(Value::Num)), "{name}");
    }
    let strings = ["text", "filtered", "first_letter"].map(field);
    for (value, expected) in strings.into_iter().zip(["βéa", "éβ", "é"]) {
        let Value::Str(text) = value else {
            panic!("expected a string")
        };
        assert_eq!(heap.strings.get_or_default(&text), expected);
    }
}
