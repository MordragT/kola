# kola-span

`kola-span` gives compiler passes a shared way to report what happened. It
stores source text, collects diagnostics and standalone issues, and renders
them with the relevant excerpts.

## How it works

A `SourcePaths` registry assigns paths stable IDs within a workspace.
A `SourceCache` stores text and line indexes supplied by the caller.
A diagnostic uses those IDs and ranges to mark a primary location and related
locations, even across files.
A standalone issue can report something like a failure to open the entry file.

Passes add messages to a `Report` as they work. A parser can checkpoint the
report before trying an alternative, then discard or set aside the messages
from that attempt. When the report is ready, a `DiagnosticSources` lookup supplies the paths and loaded text for rendering.

## Example

A checker finds a conflicting declaration. It marks the new declaration and
labels the earlier one so the reader can see both sides of the conflict.

```rust
report.add_diagnostic(
    Diagnostic::error(new_decl, "Conflicting declaration")
        .with_trace_element(previous_decl, "Previously declared here"),
);

report.write(output, &sources)?;
```

The checker supplies the message and locations. The renderer retrieves the
source excerpts, including both files when the declarations are in different
files.
