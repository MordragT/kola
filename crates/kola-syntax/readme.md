# kola-syntax

`kola-syntax` turns Kola source files into syntax trees. It also produces source
locations for diagnostics and token classifications for editor highlighting.

## How it works

One lexer call starts at the entry file and tokenizes the set of files reachable
through imports. As it encounters imports, it adds those files to a worklist and
continues until the worklist is empty. The result is a map from source IDs to
token streams.

The parser then consumes one file's token stream at a time, producing a tree for
the file and for each inline module. It also records how tokens are used. For
example, the parser can classify a name as a type or a value based on where it
appears.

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
