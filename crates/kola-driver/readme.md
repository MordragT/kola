# kola-driver

The driver connects the Kola CLI to the compiler and evaluator. It takes the path
to a project's entry file and can print the output of a compiler stage, compile
the public `main` to executable IR, or evaluate it.

## How it works

`lex`, `parse`, and `bind` process the explicitly supplied files in argument
order. `link` and `type-check` start from the entry file and check every
declaration in the reachable project. `compile` and `run` start at public
`main` and ask the same linker to follow its dependencies.

The workspace owns source snapshots, name tables, bound files, and the shared
diagnostic report. The driver reuses its print arena. After each command it
renders and clears the workspace report. `run` consumes the workspace and
moves its name table into the runtime heap.

## Example

Save this as `main.kl`.

```kola
{
    answer = 40 + 2,
    main = answer,
}
```

```sh
kola type-check main.kl
kola run main.kl
```

The first command shows the linked declaration for `main`, including the
reference to `answer` and the inferred type `Num` for its body. The second checks
the entry point and its dependencies, lowers them, and prints `Execution result: 42`.
