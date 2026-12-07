# kola-ir

The IR is the executable form of a lowered Kola program. The lowerer builds an
arena of instructions and supplies a root expression for the machine to execute.

## How it works

Consider `(add_one 20) * 2`. To evaluate this directly, the machine would have
to pause the multiplication while it runs `add_one`, then remember where to
put the returned value. Kola's lowerer makes that order explicit.

```text
temp = (add_one 20)
result = temp * 2
```

The call and multiplication are separate `Expr` instructions. Each operand
is an `Atom`, so the machine can get its value within the current step. For
the multiplication, it looks up `temp` and reads the literal `2`.
Giving each nested computation its own instruction lets an operation start
as soon as the machine reaches it, with its operands already available.

The CEK machine keeps track of the current instruction (**control**), the
values bound to names (**environment**), and where to resume pending work
(**continuation**). When the call enters the function body, it saves a
continuation frame with the caller's bindings, the destination `temp`, and the
multiplication to run on return.

## Example

```kola
{
    main = let add_one = fn n => n + 1 in (add_one 20) * 2,
}
```

`kola compile main.kl` shows the instructions that the lowerer generates.
`kola run main.kl` returns `42`.
