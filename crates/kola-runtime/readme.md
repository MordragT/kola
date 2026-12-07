# kola-runtime

`kola-runtime` provides the values and storage the Kola machine uses during
evaluation. Numbers and booleans fit directly in a `Value`. Larger structures
can use compact handles into a heap. Keep that heap with the result so the host
can read or display the structures those handles refer to.

## How storage works

The heap has separate arenas for lists, records, strings, variant payloads,
and environments. A list node holds one element and a handle to its tail.
Prepending creates a new node that points to the existing list, so both versions
can share the same tail. Environments use a similar pattern. Extending an
environment adds one binding linked to the previous environment, and a closure
retains the handle it captured.

## Example

```kola
{
    main = let tail = [2, 3] in
        let longer = (list_prepend { head = 1, tail = tail }) in
        { original = tail, extended = longer },
}
```

The result contains `original = [2, 3]` and `extended = [1, 2, 3]`. The runtime
creates one new list node for `1`. Its tail handle is exactly the handle stored
in `original`.
