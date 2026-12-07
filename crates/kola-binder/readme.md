# kola-binder

The binder sits between parsing and linking. It takes the parsed project and
records what each name refers to in its source scope. The linker uses those
records to resolve references after module composition.

## How it works

1. **Collect declarations.** Index the values, types, and modules declared in each
   written module. This makes later declarations visible during binding and lets
   the binder report duplicates within a namespace.
2. **Bind occurrences.** Walk the bodies and annotations, tracking lexical scopes
   as they open and close. Local and private references get a fixed source
   address. Public member references keep their name so the linker can look them
   up in the module that uses the body.

The binder keeps the original syntax and records the module-dependent reads for
each declaration. The linker can use those records when the same body appears in
several compositions.

## Example

```kola
{
    module base = {
        port = 8080,
        private helper = port,
        run = helper,
    },
    module tuned = { port = 9090 } over base,
    main = { original = base::run, tuned = tuned::run },
}
```

The binder ties `run`’s reference to `helper` to the private declaration in
`base`. It records the read of `port` as a public member lookup. Both
`base::run` and `tuned::run` therefore use the same written helper. Opening it
in `base` gives `8080`, while opening it in `tuned` gives `9090`.
