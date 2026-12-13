# kola-lexer

The lexer scans one Kola source buffer into tokens with byte spans. The parser
uses those spans for diagnostics and interprets punctuation according to its
grammatical context.

For example, `import list` produces an `import` keyword and the lowercase
symbol `list`. Deciding how that name maps to a file happens after lexing.

## Future work

If the language server needs to retain token streams between edits, tokens
could store byte ranges into an owned source snapshot. A retained stream
would keep its snapshot alive and recover spellings by slicing it on demand.
That representation would let the stream own its source without storing
references into itself. Today, lexing and parsing share a borrow of the
source buffer, so tokens can carry string slices directly.
