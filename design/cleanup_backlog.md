# Workspace cleanup backlog

## Straightforward changes

- [ ] Rename the lowerer's `module` implementation to `program`. It lowers the
  executable definitions reachable from the entry into one IR program. Update
  the driver, fixture, and prelude imports together. Consider exporting `lower`
  and `Program` at the crate root as the public entry points.
  [Program lowering](../crates/kola-lowerer/src/module.rs)
- [ ] Remove `Gather` and its prelude export. The workspace has no implementations
  or callers, and the commented implementation uses an older `Notate` API.
  [Print combinators](../crates/kola-print/src/combinator.rs)
- [ ] Preserve the item parser's diagnostic when a separator is followed by a
  missing item and trailing separators are disallowed. Remove the `todo` help
  text and check that the original failure and any existing help survive.
  [Separated sequence parser](../crates/kola-combinators/src/combinator/separated_by.rs)
- [ ] Replace the stale pattern-success TODOs with a short explanation. The
  match instruction pushes a frame for the result of the entire match.
  `PatternSuccess::next` enters the selected branch, and its return reaches
  that frame. Pattern extraction already supplies bindings before branch entry.
  [Machine evaluation](../crates/kola-machine/src/eval.rs)
- [ ] Replace `ExhaustChecker` with a `check_case` function. Its only current
  caller constructs it and checks one case immediately. Preserve the coverage
  equality check and its example, and construct `ExhaustError` at the failure.
  The checker type is public, so removing it also changes the crate's API.
  [Exhaustiveness checking](../crates/kola-typer/src/exhaust.rs)

## API and implementation refinements

- [ ] Rename the relations query's private `terminal` module to `iter` or move
  its methods into the query execution module. `iter_rows` and its siblings run
  a plan lazily over seed IDs and belong with execution. Keep the existing
  query methods. If a future caller needs to prepare and run batch reads in
  the same way as single reads, assess a batch `Run` adapter at that point.
  [Query iteration](../crates/kola-relations/src/query/terminal.rs)
- [ ] Review `update_with_scratch`. Its only workspace caller is a test. It
  copies IDs to release the slice borrow before mutating rows in the same store.
  `get_slice_mut` edits the IDs themselves, so the existing TODO names a
  different operation. Remove the helper if the public convenience is unused,
  or retain it and remove the TODO.
  [Query updates](../crates/kola-relations/src/query/update.rs)
- [ ] Serialize structural strings through the existing fragment traversal.
  Keep the fast path for contiguous text and use the read-only display path
  with Serde's `collect_str` for concatenations. Add a regression test for JSON
  serialization of an unflattened concatenation.
  [Runtime strings](../crates/kola-runtime/src/string.rs)
- [ ] Make builtin type signatures easier to read with a private builder that
  borrows `BuiltinLexicon`. Start with helpers for record fields, variant tags,
  and witnesses. A helper that accepts an ordered array of entries and an
  explicit row tail could replace nested `ext_l` and `ext_t` calls. Construct
  entries back to front to preserve row order. Existing primitive constants
  and `MonoType` constructors already cover the basic types.
  [Builtin schemes](../crates/kola-types/src/builtins.rs)

## Design decision

- [ ] Explore loading and binding imports on demand. Keep file access and
  source caching in `SourceManager`; give a frontend loader the job of finding
  imports, parsing files, and binding each requested file once. The linker
  could ask that loader for an imported module by source identity. First
  decide whether files only imported by unchecked code should still be checked.
  Today every loaded file is checked as an independent source boundary, so
  moving discovery to linker demand can change which errors a program reports.
  [Source manager](../crates/kola-span/src/source.rs) ·
  [Import discovery](../crates/kola-syntax/src/lexer.rs)
