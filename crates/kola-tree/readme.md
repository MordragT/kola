# kola-tree

`kola-tree` represents parsed Kola as syntax nodes with source locations.
Compiler passes use it to inspect declarations, expressions, patterns, and
type annotations.

## How it works

Each module has its own tree. Within that tree, each node type has its own
vector of nodes paired with source locations. An `Id<ValueBind>` indexes the
vector of value declarations in that tree. A pass can look up one declaration
by ID or iterate over all declarations of that kind.

Variable-length child lists use a separate shared buffer. A module body holds
a `SliceId<Bind>` that identifies a range of declaration IDs in that buffer.
The nodes those IDs point to live in their own vectors.

A source file groups its module trees and records their lexical parent links.
Within a tree, a pass can walk a subtree with a visitor or follow a particular
path with a query. The tree printer can show the same syntax with annotations
from later passes, such as bindings or inferred types.

## Example

```kola
{
    module child = { answer = 42 },
    main = child::answer,
}
```

The file has a root tree and a separate tree for `child`. The declaration in
the root identifies the child tree by its module key. The `answer` binding and
the literal `42` have IDs local to the child tree. The root records
`child::answer` as a written module path and name for later passes to resolve.
