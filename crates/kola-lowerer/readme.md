# kola-lowerer

The lowerer turns a linked Kola project into executable IR for its public
`main`. It selects the definitions needed at runtime, assigns symbols to their
bindings, and turns expressions and patterns into instructions with explicit
successors. For how the machine executes them, see the
[IR README](../kola-ir/readme.md).

## How it works

1. **Find what `main` needs.** Follow linked value reads and forwarders from
   `main`. Emit the reachable definitions in the dependency order supplied by
   the linker.
2. **Assign symbols.** Local bindings use their source identities. Module
   reads use the definitions selected by the linker, so the same written
   body used in two compositions can have two runtime bindings.
3. **Build the instructions backwards.** Start with the instruction that
   returns `main`. For a binary operation, build the operator instruction
   first, then prepend the right and left operand computations. Execution can
   then evaluate the left operand, evaluate the right operand, and apply the
   operator. A `case` becomes tests and bindings connected by success and
   failure edges.

## Example

```kola
{
    module settings = { base = 40, unused = 1000 },
    main = case settings::base
        | 0 => 0
        | n => n + 2,
}
```

The lowerer follows the linked read to `settings::base`. The generated matcher
tests for `0`, then binds `n` on the fallback path. The IR contains the binding
for `base`, and `unused` falls outside the dependencies of `main`.
`kola compile main.kl` shows the generated instructions. `kola run main.kl`
returns `42`.
