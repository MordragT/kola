# kola-fixture

Build compiler tests from source strings. A fixture describes an entry file and
any companion files in memory, so tests can exercise imports and inspect
diagnostics without creating files on disk.

## How it works

Choose the helper for the last pass your test needs. Each pass exposes its helper
through its `fixture` feature. For example, `type_check_project` runs parsing,
binding, linking, and type checking, while `run_project` continues through
lowering and execution.

The result keeps a report for each pass that ran, along with the source and name
tables needed to interpret the output. A failed pass can return partial results
for inspection. To inspect those results, request that pass directly. A request
for a later pass keeps the earlier reports, but its output belongs to the later
pass.

## Example

A type-checking test can inspect partial inference results and verify that the
error points to the imported file.

```rust
use kola_typer::fixture::{Outcome, Pass, Project, type_check_project};

let project = Project::new("test.kl", "{ module lib = import lib, main = lib::value }")
    .with_imports(&[("test/lib.kl", r#"{ value : Num = "wrong" }"#)]);

let run = type_check_project(&project);
assert!(matches!(run.outcome, Outcome::Stopped { partial: Some(_) }));

let report = run.context.report(Pass::TypeCheck).expect("typing ran");
let path = run.context.sources.get_path(report.diagnostics[0].loc.path);
assert_eq!(path.as_str(), "test/lib.kl");
```
