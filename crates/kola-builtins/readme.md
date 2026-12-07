# kola-builtins

Kola programs can use functions such as `list_length` and types such as `Num`
without importing a module. This crate gives those names a shared identity so the
compiler and runtime agree on which builtin a program refers to.

## How it works

1. **Recognize the name.** When an unqualified name has no matching local or
   module declaration, the binder checks the builtin names. A match becomes a
   builtin identifier.
2. **Check its type.** The typer uses that identifier to find the builtin’s type
   scheme. Each use gets fresh variables for any quantified types.
3. **Run the implementation.** The lowerer carries the identifier into the IR.
   When the machine calls the builtin, it uses that identifier to select the
   implementation.

## Example

```kola
{
    main = {
        numbers = (list_length [10, 20, 30]),
        words = (list_length ["kola"]),
    },
}
```

Both calls use the same builtin. Its type is `forall a . List a -> Num`, so the
typer can check one call with `a` as `Num` and the other with `a` as `Str`. The
machine runs the same length operation for both and returns `3` for `numbers`
and `1` for `words`.
