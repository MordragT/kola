# kola-types

`kola-types` represents the types that Kola's compiler works with. It provides
type schemes for builtins and operations for substituting variables,
instantiating schemes, and checking kinds and type classes. The typer uses
these building blocks to infer and check programs.

## Inference and polymorphism

In Hindley–Milner-style inference, a type variable stands for a type that
inference has yet to determine. For example, `fn x => x` has type `a -> a`
because it returns its argument unchanged. Kola generalizes free variables in
the inferred types of top-level value bindings. For `id`, this produces the
type scheme `forall a . a -> a`.

```kola
{
    id = fn x => x,
    main = { number = (id 42), flag = (id true) },
}
```

Each use of `id` gets its own fresh type variable, so one call can use `Num`
and the other `Bool`. A local `let` binding shares one inferred type across its
uses. The same calls through a local `id` therefore produce a type error.

```kola
{
    main = let id = fn x => x in
        { number = (id 42), flag = (id true) },
}
```

## Rows

A row describes labeled entries, such as record fields or variant alternatives.
An open row ends in a variable that stands for the remaining entries. This lets
a function require a field while accepting records that have different
additional fields.

```kola
getName : forall (r : Row) . { name : Str | r } -> Str
        = fn person => person.name
```

`getName` can read `name` from both `{ name = "Ada" }` and
`{ name = "Grace", age = 37 }`. Each call can instantiate `r` with a different
row. This is row polymorphism.

## Computation types and effects

A computation type pairs the type of the returned value with a row of
algebraic effects the computation may perform. A function type gives its
argument type and the computation type of its body.

For example, `Num ~ { bump : Num -> Num }` describes a computation that returns
a `Num` and may perform `bump`. The operation takes a `Num` argument and
returns a `Num` to the computation. An empty effect row describes a pure
computation.

## Kinds and type classes

A **kind** tells the compiler what sort of thing a variable can stand for. In
the first example, `a` has kind `Type` and can stand for `Num` or `Bool`. In
`getName`, `r` has kind `Row` and stands for the remaining fields. A variable
of kind `Label` can stand for a field name.

Kola's **type classes** are internal to the type checker. They express
requirements such as supporting addition or equality. If inference sees an
addition before it knows the operand type, it can record that the type must
be addable and check that requirement once the type is known.
