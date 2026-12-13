# kola-linker

The linker takes a bound project, builds its module compositions, and resolves
references in the modules where declarations are used. The `LinkedProgram`
gives the typer and lowerer the resolved targets and a dependency-first order.
Both modes ask for bound files as they follow imports. Whole-project checking
visits the written modules in each reached file and checks the full surface of
each `using` provider. Entry-point checking starts at public `main` and opens
the values and contracts it reaches, including the providers of used forwarders.

## How it works

1. **Build the public surfaces.** For each public name, record any winning
   definition and retained value contracts. `with` combines
   compatible members and recurses into shared children. `over` prefers the left
   definition and chooses whole children. `using` fills declared requirements,
   including those in shared children.
2. **Resolve reads in each receiver.** A receiver identifies the module in which
   a declaration is checked. The same written body can be checked in several
   receivers. A public read uses the winner in that receiver. A private helper
   keeps its declaration identity and uses the caller's receiver for its own
   public reads.
3. **Check dependencies.** Order definitions so their dependencies come first,
   and report cycles. Open modules can use declared requirements as assumptions.
   The linker starts with definitions that read an outstanding requirement
   directly and marks everything that depends on them. Once no new definitions
   can be marked, the set has reached a fixed point. The linker uses it to check
   that anchored selections, such as paths through aliases, reach no
   outstanding requirements through their winners or retained contracts. The
   same check applies to forwarded provider values and to the public `main`
   when present.

## Example

```kola
{
    module client = {
        module store = { value : Num },
        run = store::value,
    },
    module provider = {
        module store = { base = 40, value = base + 2 },
    },
    module app = client using provider,
    main = app::run,
}
```

The linker opens `run` in `app`, so `store::value` reads through `app`'s merged
`store`. That child forwards `value` to `provider::store`, where `value` can read
`base`. The `Num` contract stays on the consumer's member for the typer to check.
The program returns `42`.
