# kola-print

`kola-print` renders structured values as readable text. Kola uses it to
inspect syntax trees and intermediate representation at different output widths.

## How it works

A formatting context turns a value into a document made of text, line breaks,
indentation, and layout choices. The context can supply information the value
itself only references, such as a name stored in an interner.

The renderer uses a Wadler-style layout algorithm based on Justin Pombrio's
variant. It tries the preferred layout at each width-dependent choice and
looks ahead through the following text on the same line. If the line would
exceed the target width, it uses the fallback.
[A Twist on Wadler's Printer](https://justinpombrio.net/2024/02/23/a-twist-on-Wadlers-printer.html)

## Example

A formatter can describe a compact layout for a list.

```text
[alpha, beta, gamma]
```

When space runs short, the fallback puts each item on its own line and adds a
trailing comma. Explicit layout choices let the formatter vary punctuation as
well as whitespace.

```text
[
  alpha,
  beta,
  gamma,
]
```
