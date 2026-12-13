# kola-parser

`kola-parser` turns Kola source files into syntax trees. It also produces source
locations for diagnostics and token classifications for editor highlighting.

## How it works

The parser consumes one file's lexical tokens and produces trees for the file
and its inline modules. It also classifies tokens for editor highlighting, such
as distinguishing a type name from a value name.

For `import list`, the parser recognizes the keyword and lowercase name, then
registers the candidate key with `SourcePaths` using the importing file's
directory rule. A project
caller can follow those keys and parse additional files as needed.

When a rule can recover from an error, the parser records the problem and keeps
the surrounding tree available for inspection. Callers check the reports before
using that tree in later compiler passes.

## Example

```kola
{ x, main = 1 }
```

The binding for `x` needs a type annotation or a body. The parser records the
error, puts an error node in that declaration's place, and still parses
`main = 1`.
