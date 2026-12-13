# kola-lexer

The lexer scans one Kola source buffer into tokens with a lexical kind and a
byte span. A token's `lexeme` method borrows the exact spelling from that
buffer. The parser uses the span for diagnostics and assigns each matched
word or punctuation mark its role in the grammar.

For example, `import list` produces two word tokens. The grammar matches
`import` as a keyword and accepts `list` as a lowercase module name. The
punctuation vocabulary is matched longest-first, so `<=` is one token.

Tokens can be retained alongside their source snapshot. Slicing them
requires the same source text that supplied their offsets.
