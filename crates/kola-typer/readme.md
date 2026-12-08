# kola-typer

`kola-typer` checks a linked Kola program. It uses the linker's resolved
references and dependency order to infer type schemes, record types for syntax
nodes, and check that supplied values meet module contracts.

## How it works

The typer checks type aliases and interprets retained value contracts before
checking value bodies. An open module can use the type promised by a contract
while its value is still outstanding. When a composition supplies that value,
the typer checks the implementation against the retained contract.

Within a definition, the typer walks the syntax and collects constraints. For
example, a call constrains the argument's type to match the function's input
type. Solving determines which types can stand for the unknowns, and the typer
applies those substitutions to the recorded node types. It then uses the solved
types to check whether `case` expressions cover every possible input.

A definition can be checked in several receivers. Each receiver supplies the
module members visible to that definition, so the typer keeps separate results
for each context.

## Example

```kola
{
    module api = { required : Num, answer = required },
    module ready = api with { required = 1 },
    main = ready::answer,
}
```

In `api`, the typer checks `answer` using the promise that `required` has type
`Num`. In `ready`, the read reaches the supplied value `1`, and the typer
verifies it meets the promise. Supplying `"one"` would fail that contract check.

## Potential optimization

If generalization becomes a bottleneck, investigate tracking inference levels
to identify which variables can be quantified. Measure the cost of the current
free-variable traversal first, given that Kola generalizes at top-level value
bindings. [Efficient generalization with levels](https://okmij.org/ftp/ML/generalization.html#levels)
