# kola-ls

`kola-ls` gives editors syntax diagnostics and highlighting for Kola files. It
communicates with the editor over standard input and output using the Language
Server Protocol, so it can check a buffer as you type.

## How it works

When a file opens or changes, the editor sends the full buffer. The server
lexes and parses that text, publishes diagnostics, and keeps the parser's token
classifications. When the editor asks for highlighting, the server converts
the token spans from byte offsets to UTF-16 positions.

## Example

```kola
{
    main = let answer = 42 in answer,
}
```

The editor can highlight `let` and `in` as keywords, `42` as a number, and
`answer` as a variable. Deleting the closing `}` produces a diagnostic before
you save.
