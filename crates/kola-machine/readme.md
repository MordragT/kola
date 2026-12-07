# kola-machine

The machine executes Kola IR and returns a value or a runtime error. It uses
the caller's heap for runtime data. Keep the heap with the result to inspect
heap-backed values such as lists and records.

## How it works

The machine starts at the entry instruction. During ordinary evaluation it
tracks the current instruction (**control**), the values bound to symbols
(**environment**), and a stack of pending work (**continuation**). These are
the three parts of a CEK machine.

An addition reads its operands, binds the result, and moves to its successor.
A call saves the caller's environment, result binding, and successor in a
continuation frame before entering the function body. On return, that frame
tells the machine where the value goes and what to execute next. Pattern
matching and effect dispatch have their own states in the same execution loop.

## Example

```kola
{
    main = (list_rec {
        list = [4, 2],
        base = 0,
        step = fn item => item.acc * 10 + item.head,
    }),
}
```

The first call to `step` uses accumulator `0` and element `4`. When it
returns `4`, a continuation frame schedules the next element with `4` as
the accumulator. The final step returns `42` to the caller. An empty list
returns `base` directly.

The recursion builtins use the same accumulator pattern. `num_rec` visits
indices from zero up to the supplied count, `record_rec` visits fields in
record storage order, and `str_rec` visits Unicode scalar values as strings.
The prelude implements right folds over lists and strings by reversing the
input before calling the corresponding primitive.

## Effect handler scope

A handler is active while its source expression runs, including calls made
by the source. When an operation matches a clause, the machine suspends the
source and runs the clause with the enclosing handlers in scope. This prevents
a clause from recursively invoking itself through the handler that selected it.

The clause's return value becomes the result of the suspended `do`. The source
then resumes with its handler installed again.

## Known issues

- `serde_to_json` and `serde_from_json` panic when called.
  [JSON builtins](src/builtins.rs#L519)
- String field `+=` passes type checking but fails at runtime.
  [Record updates](src/eval.rs)
