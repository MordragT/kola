# kola-driver

The driver connects the Kola CLI to the compiler and evaluator. It takes the path
to a project's entry file and can print the output of a compiler stage, compile
the public `main` to executable IR, or evaluate it.

## How it works

Each command runs its prerequisite stages. For example, `type-check` loads the
entry file and its imports, parses them, binds names, and links the project before
printing declarations with their inferred types. Earlier stages run without
printing their intermediate results.

The stages share a source manager and a diagnostic report for the invocation.
If a stage rejects the program, the driver stops the pipeline and prints the
diagnostics with source locations where available.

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
reference to `answer` and the inferred type `Num` for its body. The second runs
the same compiler checks, lowers the program, and prints `Execution result: 42`.
