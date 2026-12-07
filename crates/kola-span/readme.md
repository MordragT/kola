# kola-span

`kola-span` gives compiler passes a shared way to report what happened. It
loads source text, collects diagnostics and standalone issues, and renders
them with the relevant excerpts.

## How it works

A `SourceManager` reads files from disk or from buffers supplied by an editor
or test. It assigns each loaded source an ID. A diagnostic uses those IDs and
ranges to mark a primary location and related locations, even across files.
A standalone issue can report something like a failure to open the entry file.

Passes add messages to a `Report` as they work. A parser can checkpoint the
report before trying an alternative, then discard or set aside the messages
from that attempt. When the report is ready, the source manager supplies the
paths and text for rendering.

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
