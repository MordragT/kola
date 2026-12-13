# Workspace cleanup backlog

## Correctness and diagnostics

- [ ] Fix the typed printer panic on quantified annotations. Both `kola
  type-check examples/overview.kl` and `kola type-check prelude/prelude.kl`
  reach the printer and panic with `typed metadata missing`. In the overview
  backtrace, `TypeDecorator` requests `PolyType` metadata for the name of a
  `forall` binder. Check which syntax nodes inference actually annotates and
  make the decorator handle unannotated syntax. Verify both commands.
  [Type decorator](../crates/kola-typer/src/print.rs)
- [ ] Tie the record-edit builtin schemes to their inputs. For example,
  `let r = (record_insert { label = 'a, value = 42, record = {} }) in r.missing`
  passes type checking and fails at runtime. Start with `record_insert`,
  `record_remove` and `record_rename`. Express how the witness label and
  input row determine the result row, and test that the type checker rejects
  a selection of a field the edit could never produce.
  [Builtin schemes](../crates/kola-types/src/builtins.rs)
- [ ] Serialize structural strings through the existing fragment traversal.
  Keep the contiguous fast path and use the read-only display path with
  Serde's `collect_str` for concatenations. Verify JSON serialization of an
  unflattened concatenation through `Heap::to_json`. The string serializer
  currently unwraps a contiguous slice.
  [Runtime strings](../crates/kola-runtime/src/string.rs)
- [ ] Resolve the JSON builtin stubs before using them in examples.
  `serde_to_json` and `serde_from_json` are exposed through the prelude and
  both contain `todo!`. Reuse the heap serializer for encoding. Determine
  the supported decoding witnesses and how failures become `Err` values
  before restoring a JSON round-trip example.
  [Machine builtins](../crates/kola-machine/src/builtins.rs) ·
  [Prelude JSON helpers](../prelude/prelude/serde.kl)
- [ ] Return a failing CLI exit status for compile diagnostics and runtime
  errors. A malformed example and a runtime field error both print an error
  and exit zero today. This blocks using the CLI exit status alone to verify
  the examples.
  [CLI command dispatch](../src/main.rs)
- [ ] Preserve the item parser's diagnostic when a separator is followed by a
  missing item and trailing separators are disallowed. Remove the `todo`
  help text and verify that the original message and help survive.
  [Separated sequence parser](../crates/kola-combinators/src/combinator/separated_by.rs)
- [ ] Keep LSP token spans paired with the source snapshot that produced them.
  A lexing failure currently stores the new text and can leave the previous
  parse output in place. Also publish an empty diagnostic list when an edit
  resolves the previous errors. Check a valid document followed by a shorter
  invalid edit and then a valid edit.
  [Document updates](../crates/kola-ls/src/handlers/text_document.rs)

## Prelude and examples using the current language

- [ ] Move the active table demo to a child file such as
  `prelude/prelude/table_example.kl`. Import it from `prelude.kl` and keep
  `main = table_example::main` so the existing command still runs a demo.
  The child can call `super::table`, which works with the existing lexical
  parent rule. A temporary version of this split ran successfully and
  returned three rows. Remove commented experiments from the root and keep
  any useful scenarios as runnable examples. Review unused public demo
  bindings before dropping or moving them.
  [Prelude entry](../prelude/prelude.kl)
- [ ] Render nested runtime values with their heap. The table demo currently
  displays a list of record handles because list display uses each value's
  debug representation. Pass list items and record fields through heap-aware
  display and verify the table demo shows the actual rows.
  [List display](../crates/kola-runtime/src/list.rs) ·
  [Record display](../crates/kola-runtime/src/record.rs)
- [ ] Flatten `cmp::max` to a direct
  `compare : Num -> Num -> super::Ordering` obligation. Supply it with
  `max using { compare = super::num_ord::compare }` or use an inline
  provider with the same annotation. Both a typed provider reference and
  an explicitly annotated inline provider worked in temporary runs.
  An inferred inline provider leaves the result variant row open, so the
  three-way match fails exhaustiveness checking. Keep the existing
  `num_max` name and decide whether the public `max::ord` surface is
  intentionally being removed. Keep deep `using` examples in module
  examples or tests where they teach that feature.
  [Comparison helpers](../prelude/prelude/cmp.kl)
- [ ] Use `range::fold` as the implementation of the existing traversal
  helpers. It already handles the offset from a zero-based `num_rec` index
  to the range start. Reuse it for `map`, `filter`, and `sum`, and consider
  defining `to_list` via `map`. Preserve list order and the behavior of
  empty ranges. Document that traversal requires an exactly representable
  positive integer count when the range is nonempty. Remove the commented
  `fold_stepped` implementation from the prelude.
  [Range helpers](../prelude/prelude/range.kl)
- [ ] Remove the disabled join implementation from the table module.
  Keep the design question below with the module system work.
  [Table helpers](../prelude/prelude/table.kl)
- [ ] Give each example a purpose and verify its advertised command.
  Keep `overview.kl` for records and row polymorphism, `modules.kl` for
  obligations and composition, and `effect.kl` for handling an operation
  inside a call. Use a single well-typed subject in `case.kl` because its
  current branches mix incompatible subject types. Replace the old character
  literal and incomplete comparison in `expr.kl` or fold the useful parts
  into the overview. `modules.kl` runs through `main`, but whole-project
  checking reaches string operands to the list concatenation operator
  `++`. Use a supported string operation or choose a list example.
  Decide whether `types.kl` demonstrates row polymorphism or a rejection.
  Its current failure is an unkinded row parameter, before the intended
  shared-row error. Document `cycle.kl` as a negative `type-check` example
  so it reports the dependency cycle. Leave both benchmark files as they are.
  [Examples](../examples)

## Small maintenance

- [ ] Remove the unused `Gather` trait, its prelude export, and its commented
  implementation against the old `Notate` API.
  [Print combinators](../crates/kola-print/src/combinator.rs)
- [ ] Replace the stale pattern-success comments with the current control
  flow. Extraction supplies bindings before branch entry.
  `PatternSuccess::next` enters the branch and its return reaches the
  continuation frame installed by the match expression.
  [Machine evaluation](../crates/kola-machine/src/eval.rs)
- [ ] Remove the stale `update_with_scratch` TODO. It copies IDs to release the
  slice borrow before mutating rows. `get_slice_mut` mutates the IDs. The
  helper has test coverage and no production caller in the workspace.
  Retain the public helper unless there is a separate API cleanup.
  [Query updates](../crates/kola-relations/src/query/update.rs)

## Optional refactors

- Rename the lowerer's `module` implementation to `program` and expose
  `lower` and `Program` from the crate root if a public API cleanup is planned.
  [Program lowering](../crates/kola-lowerer/src/module.rs)
- Replace `ExhaustChecker` with `check_case` if changing the public API.
  Its only workspace caller constructs it and checks one case immediately.
  Keep the coverage equality check and its example.
  [Exhaustiveness checking](../crates/kola-typer/src/exhaust.rs)
- Move the relations query's private `terminal` module into query execution
  or rename it to `iter` when revisiting query layout. A batch execution
  abstraction can wait for a caller.
  [Query iteration](../crates/kola-relations/src/query/terminal.rs)
- Factor repeated builtin signature construction into private helpers for
  witnesses and ordered rows with explicit tails. Preserve row order.
  Keep the scheme correctness work separate from this refactor.
  [Builtin schemes](../crates/kola-types/src/builtins.rs)

## Design work

### Prelude and dependencies

On-demand local imports are implemented. The linker requests bound files
through `BoundFileProvider`, and the driver tests verify both demand from
`main` and whole-project discovery. Build on that path for library sources.
[Demand tests](../crates/kola-driver/tests/demand.rs)

- [ ] Design explicit library imports through named source roots. The driver
  could map a dependency name to a local, vendored, or embedded source root.
  Keep `import child` for the owning file's child directory and distinguish
  dependency roots at the import site. Consider a stable identity such as
  `(package, relative path)` so diagnostics, caching, and relative imports work
  the same for disk and embedded files. A library root keeps its own lexical
  ancestry. Its child files can continue to use `super` without depending on
  the importing application's scope. Resolve and load files on linker demand.
  Try the same interface with a local library and the bundled prelude before
  settling package syntax or adding networking.
  [Workspace source loading](../crates/kola-driver/src/workspace.rs)

Dhall exposes its Prelude through a versioned `package.dhall` URL that
consumers import explicitly. It can pin an import by hashing the resolved,
normalized expression and can reuse that result from a local cache. Kola can
borrow the explicit library entry point and the separation between source
location and integrity. Pinning a source tree and its dependencies would be
a simpler first step if reproducible dependency resolution is needed.
[Dhall language tour](https://docs.dhall-lang.org/tutorials/Language-Tour.html#url-imports)

### Explicit member aliases

- [ ] Design `use super::option::Option` as an explicit lexical alias. Let
  it introduce the final name in the type namespace for the current module.
  Resolve references as if they used the qualified path, preserving its
  receiver and demand behavior. Keep the alias out of the public surface
  and out of `using` obligations. Reject duplicates in the same namespace
  and decide whether an explicit `as` spelling is needed for collisions.
  Start with single members. A wildcard would require precedence rules for
  collisions and would make unqualified lookup depend on a changing export
  surface. Review existing public aliases before replacing them since some
  may be intentional re-exports.
  [Module scope rules](module_system_v1_spec.md#32-scope-and-duplicate-declarations) ·
  [Prelude examples of public type aliases](../prelude/prelude/list.kl)

### Comments

- [ ] Preserve comment kind and span as per-file trivia alongside
  `SourceTrees`. The lexer already distinguishes `#` from `#|`, and
  `ParseInput` filters both from the grammar. Have the language server
  classify those lexical spans as comments even when parsing fails, using
  the same source snapshot as its other tokens. A file-level collection
  also lets tree consumers inspect comments without inserting them into
  module or expression node lists. Decide doc-comment attachment separately
  when a documentation consumer needs it.
  [Parser input](../crates/kola-parser/src/parser/input.rs) ·
  [Source trees](../crates/kola-tree/src/source.rs) ·
  [Semantic tokens](../crates/kola-ls/src/handlers/semantic_tokens.rs)

### Deferred prelude features

- A direct `type Row : Row` obligation could replace the extra module in a
  future join design. The parser currently requires `type Name = ...` and
  abstract type obligations are only specified. A join also needs an explicit
  contract for the key shared by both row shapes and for overlapping fields
  in the merged row. Revisit those semantics with abstract types.
  [Abstract declaration design](module_system_v1_spec.md#31-core-forms)
- `fold_stepped` is a possible extension built on `num_rec`. Its contract
  should define descending ranges, zero steps, fractional steps, and the
  limits of representing counts and generated values as `Num`. The active
  range helpers can share their implementation independently.
  [Numeric recursion](../crates/kola-machine/src/builtins.rs)
