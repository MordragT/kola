# CLI

Run `kola <command> <path>` with the path to the project's entry file.
Each compiler command runs the passes it needs and reports any errors.

| Command | Output |
| --- | --- |
| `kola parse <path>` | Syntax trees for the entry file and its imports. |
| `kola bind <path>` | Syntax trees annotated with lexical name bindings. |
| `kola link <path>` | Linked declarations annotated with their resolved references. |
| `kola type-check <path>` | Linked declarations annotated with inferred types. |
| `kola compile <path>` | Executable IR for the public entry point and its runtime dependencies. |
| `kola run <path>` | The result of evaluating the public entry point. |

Use `kola help` to list subcommands, `kola <command> --help` for command options,
or `kola --version` to check the installed version.
