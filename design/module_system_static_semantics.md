# Static semantics and validation of Kola modules

**First draft · 20 November 2026.** This document defines `valid(R, mode)` for a resolved receiver `R`. A module can validate while open. A complete module can fail validation. For example, wiring a string-valued provider to a numeric requirement supplies the missing name and still gives a type error. Section 4 derives that outcome when both modules spell the type `T`.

The input is the public winners, private declarations, obligations, and reference targets from the [operational semantics](module_system_operational_semantics.md). The language commitments come from [v1 §§8–9](module_system_v1_spec.md#9-type-checking-and-validation). Section 2 proposes a conservative interpretation of *compatible obligations*, which v1 leaves partly unspecified. Examples use Kola's spelling `Str` for the string type.

## 1. Typing a definition in a receiver

Write `⟨d,R⟩` for definition `d` used in receiver `R`. Write `⟦c⟧R` for the meaning of a bound type, kind, or signature expression `c` in that receiver. Interpreting an expression preserves its lexical binders. A reference to a virtual type alias follows its winning definition in `R`. An explicitly qualified reference follows its anchored receiver, including inside an annotation.

| Judgment | Meaning |
|---|---|
| `ΔR ⊢ e ⇒ σ` | Kola assigns a value body its type scheme under the member bindings of `R` and the ordinary lexical environment. |
| `⟨d,R⟩ ⇒ A` | A concrete definition has public description `A` in this context. For a private definition the same judgment gives its internal description. |
| `A ⊨ C` | The description supplies everything promised by the interpreted contract `C`, in the same namespace. |
| `ΔR(k) = A` | Within this receiver, the public key has the checked description of its winner or the joint assumption for its outstanding declarations. |

These are declarative judgments. Their premises include well-formed types, kinds, and signatures and the dependency restrictions in §5. A value definition uses Kola's ordinary rules for expressions, attached annotations, instantiation, generalization, and constraints, including row and effect constraints. Generalization ranges over variables free to generalize in the host judgment. Abstract types supplied by the module environment are fixed during this check. The host language already distinguishes kinds and has type schemes on value declarations. [Kola kinds](../crates/kola-types/src/kind.rs) · [Value checking](../crates/kola-typer/src/check.rs) · [Signature field forms](../crates/kola-tree/src/node/module.rs)

| Origin of the reference or contract | Receiver used for typing |
|---|---|
| Inherited winning body and its attached concrete annotation | Current receiver `R` for both |
| `Local(α)` reached from that body | Private declaration `H_R(α)`, checked under the same `R` |
| Persistent declaration `q ∈ Q_R(k)` | Interpret its source-bound contract as `⟦q.contract⟧R` |
| `External(P,k)`, including an automatic forwarder body | The selected member's checked description in `P` |
| Lexical `super::k` | The selected lexical parent's receiver, subject to the external selection premises |

For example, consider `base = { t = 1, private helper = t, answer = helper }`. In `{ t = "yes" } over base`, the type of the inherited `answer` is `Str`. In `base` it is `Num`. The private helper has a single declaration identity across both derivations. If `answer` also carried a surviving concrete annotation of `Num`, the replacement would fail validation.

## 2. Requirements and open assumptions

For each key `k`, collect the entire family of contracts

```text
C_R(k) = { ⟦q.contract⟧R  for each declaration q in Q_R(k) }
```

Keep the identity of each declaration for checking and attribution. Equal interpreted contracts can yield one assumption for use in a body. Both declarations still impose their promises on every subsequent winner. Form the joint assumption for a nonempty family at each validation boundary, including when a winner exists. This makes consistency independent of which declaration happened to arrive first.

**Value requirements.** Write `σ ⊨ τ` when a value with scheme `σ` supports every use promised by `τ`. For closed monotypes this requires host type equality after interpreting aliases. For quantified schemes, the promised variables are arbitrary and rigid during the check. The supplied scheme may be instantiated to meet the promise, and the assumptions of the promise must entail any constraints that instance needs. Thus a polymorphic identity can supply `Num -> Num`, while a numeric-only implementation cannot supply `forall a . a -> a`.

**Draft compatibility policy.** For several value obligations, accept the family if one of the declared schemes supplies all the others. Use that scheme as the open assumption. Equally strong choices admit the same uses. Check the whole family together.

| Contracts at one outstanding value key | Outcome |
|---|---|
| `Num` and a transparent alias of `Num` | Assume `Num` |
| `Num` and `Str` | Reject the open module |
| `forall a . a -> a` and `Num -> Num` | Assume the declared polymorphic scheme |
| `Num -> Num` and `Str -> Str` alone | Reject under this draft policy |

The last row is a deliberate restriction. One polymorphic function could implement both contracts. Choosing a *declared* common scheme avoids inventing an intersection type, inferring polymorphism from a pair of signatures, or resolving a member by its use site. The restriction applies even if a concrete polymorphic winner is available. Whether to admit that last case is a language decision for review.

**Type requirements.** All declarations of an outstanding type key must require the same kind. Introduce a rigid abstract type of that kind for the pair `(R,k)`. Occurrences of that key in the same receiver agree. Independent outstanding keys can have different eventual definitions. In an open module with abstract `T` and `x : T`, a body may return `x` at type `T`. An annotation forcing `x` to have type `Num` needs an actual equality justifying that step. A later winning type provision gives `T` its effective structural meaning and must have the required kind.

**Submodule requirements.** For the first-order fragment with value and nested-module fields, interpret each required signature, then take the union of its promised fields by namespace and name. At an overlapping value field apply the value compatibility rule to all its contracts. At an overlapping submodule recurse on the family of field signatures. A conflict anywhere rejects the enclosing family. This structural rule for overlapping signatures is a draft choice. Extra public fields in a concrete implementation are permitted.

For example, if `backend` owes one signature promising `read : Num` and another promising `name : Str`, its joint assumption supports both internal projections. An open body may use `backend::read` at `Num`. Projecting an unpromised field fails. Once `backend` has a winner, check its actual receiver against each signature and demand closure of each concrete member selected. This preserves the distinction between an internal assumption and an externally usable submodule.

A field type is interpreted where its signature is defined or inherited. For example, in a requirement `module backend : { read : T }`, a `T` bound to a public type of the enclosing library follows that library's effective receiver. Check the actual `read` in the supplied backend's receiver. A qualified signature selected from a provider retains its provider context. These rules let two sides refer to different types even if they spell them alike.

**Module-type members.** A concrete module-type definition denotes a well-formed first-order signature with contextual field types. Qualification and forwarding preserve that meaning. V1 defers the contract language for abstract module-type declarations. The generic requirement rule below applies once that language specifies its satisfaction and compatibility judgments. The value and submodule signature fragment above can be checked independently of this extension.

## 3. Checking a public key

A key with only obligations contributes the joint assumption from §2. For a winner, first check its body and its own attached annotation in context. For a value this yields the scheme Kola exposes for that binding. For a type provision it yields the interpreted type and its kind. For a submodule it yields the actual target and its public descriptions. For a module type it yields the interpreted signature.

```text
D_R(k) absent       C_R(k) nonempty       joint(C_R(k)) = A
───────────────────────────────────────────────────────────  Assume
                         ΔR(k) = A

D_R(k) = d          ⟨d,R⟩ ⇒ A
C_R(k) empty or joint(C_R(k)) exists
A ⊨ C for every C in C_R(k)
───────────────────────────────────────────────────────────  Provide
                         ΔR(k) = A
```

For a type requirement, satisfaction checks the provided kind. For a submodule requirement, look up every required public field on the target, check its description against the promised field, and recurse for nested modules. An open target's assumptions support symbolic checking. The operational premises still govern which concrete projections or module forwardings can be used. A private field can support a public implementation internally. Only public fields witness signature conformance.

The winner's effective description is available to its clients. The obligations persist separately. An overridden concrete definition takes its annotation with it. Thus replacing `v : Num = 1` with `v = "ok"` can succeed, while replacing a winner for a separately declared `v : Num` with the same string fails. Any surviving client whose own typing requires `Num` is also checked again.

## 4. Derivation for an anchored forwarder

```kl
module api = { type T = Num, value : T }
module provider = { type T = Str, value : T = "hello" }
module linked = api using provider
```

1. In `api`, the type winner for `T` denotes `Num`. Assume checks the outstanding `value` under that contract. The source is valid and open.
2. In `provider`, `T` denotes `Str`. The string literal meets the attached annotation `T` there. The source is valid and complete.
3. Resolution forwards only `value`. Thus `out(linked) = ∅`, and `linked` inherits its type winner for `T` from `api`.
4. The forwarding body selects `provider::value`, so `⟨forwarder,linked⟩ ⇒ Str`. The retained requirement gives `⟦T⟧linked = Num`. The last premise of Provide fails because `Str ⊨ Num` fails. No member of `linked` becomes available for external use.

Changing the provider to `{ type T = Num, value : T = 3 }` makes the premise succeed. Another successful variant makes `api.T` abstract of kind `Type`. Then `using` supplies both keys, so the consumer's requirement on `value` refers to a forwarded alias of the provider's `Str`.

Two branches forwarding the same provider key can share one winner under `with`. That winner must discharge every retained consumer obligation in the merged receiver.

## 5. Validation boundaries and guarantees

For `valid(R, mode)`, apply the following checks at the [operational validation boundaries](module_system_operational_semantics.md#6-validation-and-external-observation).

1. In **effective** mode, check every winning public definition and interpret every retained obligation, including unused obligations. Follow dependencies from bodies, annotations, and signatures, checking each reached private definition in its receiver. In **source** mode also check every declaration of the named source, including private bodies with no users. In **member** mode for a selected key, start from its winner, its attached annotation, and every retained obligation at that key. Loaded files and named compositions receive their own checks.
2. Require the contextual dependencies to be well founded under Kola's recursion rules. A public value forcing itself through a private helper fails. A cyclic type-alias expansion fails under the host alias rules. An anchored path back to a module that already depends on the selecting module fails the module dependency check. A symbolic lookup of an outstanding member ends at its assumption. Reading a requirement's type or signature can still introduce dependencies of its own.
3. An anonymous composition embedded in a larger expression contributes the structural premises of its operators. Check the effective winners at the enclosing boundary. Giving the intermediate result its own module name makes its own contextual type errors and cycles observable. A concrete selection requires a valid, closed member. Check the effective surface of a `using` provider under open checking and apply the selection rule to each checked forwarder. The entry file must be complete. Independently validated library files may remain open.

For instance, start with two valid open sources, `a = { x : Num, y = x }` and `b = { y : Num, x = y }`. Within the named result of `{ x = 1 } over (a with b)`, the winning `y` reads the constant and both obligations are satisfied. Giving `a with b` its own name first rejects that intermediate boundary because its winning `x` and `y` depend on one another.

**A closed body with an open contract.** Consider these schematic declarations using the v1 abstract-type syntax.

```kl
module api = { type T : Type, x : List T }
module m = api with { x = [] }
module numbers = m with { type T = Num }
```

In `m`, the contract for `x` promises `List T` for the one abstract type `T` supplied by this receiver. The empty list can be instantiated at that element type, so the winner satisfies the contract during open checking. Selecting `m::x` still fails closure along the path from the selection through the retained contract `x : List T` to the outstanding `m.T`. The dependency originates in the promise made by `api`, even though the expression `[]` contains no reference to `T`. In `numbers`, the same contract means `List Num`. The selection `numbers::x` succeeds.

**Client guarantee.** From `valid(R, member k)`, `closed(R,k)`, and `D_R(k) = d`, a public value selection has the checked scheme of `⟨d,R⟩`. Every promised contract at `k` is satisfied. Public uses in private helpers retain the checked receiver, and anchored uses have separately validated targets. A later composition creates a new checking boundary. These premises justify exposing the selected definition to the host language. A proof that execution preserves its type would additionally require the host language's soundness theorem.

The information needed for that guarantee is the selected definition **and its receiver**, each retained declaration **and the context in which its contract is interpreted**, and each abstract projection justified by its signature. For the failed example in §4, those facts suffice to explain both where the string came from and which declaration required a number.
