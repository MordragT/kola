# kola-combinators

Build parsers for a token stream by combining smaller parsers. You supply the
tokens and their source spans. The grammar determines what comes out, from a
single value to a syntax tree.

## How it works

When a branch fails to match, an alternative can restore the input checkpoint
and try the next branch. Once the input identifies the construct being parsed,
`throw` can turn a mismatch into a committed diagnostic. An enclosing `catch`
can skip to a recovery point and return a fallback value so parsing can continue.

For expressions, the Pratt parser takes a parser for atoms and a set of prefix,
infix, and postfix operators. Binding powers determine how those operators group.

## Example

```text
value = list | name
list  = "[" (name ("," name)*)? "]"
```

For `alpha`, the list branch fails to match `[` and the name branch gets a turn.
For `[alpha, beta`, the opening bracket has already identified a list. Marking
the closing bracket as required with `throw` gives a missing-`]` diagnostic.
If the list appears inside a larger statement, that statement's parser can catch
the error and resume at the next statement boundary.
