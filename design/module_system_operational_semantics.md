# Operational semantics for Kola modules

**First draft · 20 November 2026.** A module expression evaluates at compile time to a symbolic module. A member body acquires a *receiver* when it is used. The receiver supplies the body's public dependencies. These two operations explain why composition can replace a public definition through several layers of private helpers, and why a qualified selection can still reach the original definition.

This draft follows the [v1 language design](module_system_v1_spec.md). Section 3 clarifies how private declarations are shared. Section 4 applies the provider identity rule to forwarding diamonds. Typing, kinding, signature conformance, and term evaluation below use the corresponding judgments of the host language.

## 1. Objects and judgments

A public key `k` consists of a namespace and a spelling. The four namespaces are values, types, modules, and module types. A receiver `R` identifies a resolved module with three finite maps.

| Map | Meaning |
|---|---|
| `Q_R(k)` | Set of abstract declarations for this key, each with its source identity and required type, kind, or signature. A missing entry denotes the empty set. |
| `D_R(k)` | Winning public definition, if any. It carries an origin, a lexically bound body, and any annotation on that definition. |
| `H_R(α)` | Private definition at lexical declaration identity `α`. |

Define `out(R) = { k ∣ Q_R(k) ≠ ∅ and k ∉ dom(D_R) }`. A successful result may be **open**. A **complete** result has an empty outstanding set. A requirement stays in `Q` after a winner appears in `D`. This lets a later check distinguish a supplied member from one that satisfies its contract.

| Judgment | Reading |
|---|---|
| `Γ ⊢ E ⇓ R` | Module expression `E` in lexical scope `Γ` produces receiver `R`. |
| `R ⊢ r ↦ t` | A bound reference `r` in a body used under `R` resolves to target `t`. |
| `valid(R, mode)` | The relevant definitions and obligations pass checking in this receiver. The checking roots for each mode are given in §6. |
| `R ⊢ export k ⇓ ⟨d,R⟩` | A client may use the winning definition of `k` in the environment of `R`. |

A target `⟨d,R⟩` pairs code with the receiver used to interpret references in it. It may denote a term, type, module, or signature according to its key. An abstract assumption is also a target during checking. Only concrete targets support execution.

## 2. Literals, names, and binding

The core module expressions are literals, module names, module paths, and the three binary forms `E with E`, `E over E`, and `E using E`. A file supplies an implicit literal. Lexical scopes identify declaration occurrences across the program, including references to the same loaded file.

**Literal.** Collect the declaration headers in the literal before binding its bodies. Reject duplicate names in the same namespace and scope, including public/private collisions. Each abstract declaration contributes an entry to `Q`, each public definition contributes to `D`, and each private value declaration contributes to `H`. Two separately written definitions have distinct origins even when their bodies are identical.

Bind references in bodies, annotations, and obligations at their source. Ordinary term binders follow Kola's lexical rules. Among module members, an occurrence of a source-private name becomes `Local(α)`. An occurrence of an ordinary public dependency declared in the literal becomes `Self(k)`. An independently named module selection becomes `External(N,k)`, where `N` retains its lexical binding. An undeclared, unqualified name with no lexical binding is a source error, including in a body that a later override discards.

**Name.** If `Γ` binds `N` to expression `E` in defining scope `Γ₀`, and `Γ₀ ⊢ E ⇓ R`, then `Γ ⊢ N ⇓ R`. Following a module alias preserves the target receiver. A cycle of module bindings required to determine a receiver is a module-resolution error. Naming an open module permits its use as a composition operand.

**Path.** Resolve a concrete lexical path one selection at a time. Each concrete member step requires a public winner in the requested namespace and demands closure of that member in its receiver (§6). A selected module supplies the receiver for the next segment. Section 5 gives the related rule for a body projecting through a declared abstract submodule.

## 3. Compatible and preferential composition

The following big-step rule covers both primitive operators. Its premises evaluate module structure. Member bodies stay symbolic.

```text
Γ ⊢ A ⇓ L        Γ ⊢ B ⇓ R        merge(op,L,R) yields C
────────────────────────────────────────────────────────  Compose
                     Γ ⊢ A op B ⇓ C
```

Here `merge` computes the three maps. The conclusion associates them with the receiver of this composition occurrence in `Γ`. The same convention applies to the result of `using` in §4.

For each key, set `Q_C(k) = Q_L(k) ∪ Q_R(k)`. Select the winner using the table. A dash denotes an absent definition, including a key that has only obligations. The result's outstanding keys follow from its new `Q` and `D`.

| Left | Right | Winner under `with` | Winner under `over` |
|---|---|---|---|
| — | — | — | — |
| d | — | d | d |
| — | e | e | e |
| d | e, same origin | d | d |
| d | e, distinct origins | conflict | d |

Combine the private stores by **union on declaration identity**. Two paths to the same private declaration contribute one entry. Two independently declared helpers with the same spelling contribute two entries. This clarifies the “identity-disjoint union” in v1 §5.1. In `a with a`, both occurrences reach the very same private declarations. A losing public body may leave an unreachable helper in this union. Only helpers reachable from the checking roots in §6 contribute to checking an effective composition.

For example, `{ port : Num } over { port = 2 }` has a winner from the right and one obligation from the left. Replacing the winner later with a string succeeds at the merge and fails the retained obligation during validation. An undefined `with` merge fails at the operator itself.

## 4. Selective forwarding and its identity

```text
Γ ⊢ A ⇓ L        Γ ⊢ B ⇓ P
S = out(L) ∩ dom(D_P)             F = Forward(P,S)
merge(with,L,F) yields C
───────────────────────────────────────────────  Using
                Γ ⊢ A using B ⇓ C
```

The provider `P` is a validation boundary (§6). Check its effective surface under ordinary open checking even when `S` is empty. When a forwarder is checked, its selection demands closure of its provider key. A missing provider key leaves the consumer requirement outstanding. Each subsequent `using` computes `S` again from its current left operand.

`Forward(P,S)` has empty obligation and private maps. For each key in `S`, it contributes a public definition whose body selects that key in the already resolved receiver `P`. The namespace determines whether this is a term selection, type alias, module selection, or signature selection. Type compatibility plays no part in matching. The merge retains all consumer obligations and exposes only the matched provider keys alongside the consumer's existing members.

For example, when `app` needs `flags`, the forwarding body means `defaults::flags`. If those flags refer to `optimization`, the lookup uses the winner in `defaults`. Applying `{ flags = [] } over configured` instead replaces the consumer's forwarding definition. Its inherited clients then see the empty list.

### Forwarding origin

An automatic forwarder has origin `Forwarded(P,k)` under v1 §7.2. Two such origins are equal exactly when their resolved provider and public key agree. Source declaration origins and forwarding origins are distinct. Two handwritten declarations `port = defaults::port` still have separate source origins. The shared identity comes entirely from the definition of `Forward`.

**Provider identity is nominal.** A literal or composition occurrence denotes one receiver in its defining lexical scope. Reusing its binding, including via aliases, denotes the same receiver. Independently written producing expressions denote distinct receivers, even when their public maps agree. This convention gives anonymous provider expressions a predictable meaning without comparing module bodies. Its consequence for algebraic laws is recorded in §7.

```kl
module api = { port : Num }
module worker = { port : Num }
module defaults = { port = 8080 }
module alias = defaults
```

| Expression | Result |
|---|---|
| `(api with worker) using defaults` | One forwarder |
| `(api using defaults) with (worker using alias)` | One shared forwarder |
| Two branches inherit the same named `api using defaults` result and merge | Same inherited origin, merge succeeds |

In the second row the two obligations on `port` have different declaration identities. Both survive, and the one winning forwarder must satisfy both. Provider identity matters even when the provider's winning *code* is shared. If `base = { n = 1, port = n }` and `other = { n = 2 } over base`, selecting `port` from each gives different numbers. Merging consumers wired separately to `base` and `other` therefore reports a conflict on `port`.

## 5. Using a definition under a receiver

The lookup rules apply wherever module references occur, including in types and requirements. `assume(R,k)` carries all of `Q_R(k)` interpreted under `R`.

```text
D_R(k) = d                         D_R(k) absent, Q_R(k) nonempty
──────────────────────  Public     ──────────────────────────────  Abstract
R ⊢ Self(k) ↦ ⟨d,R⟩                R ⊢ Self(k) ↦ assume(R,k)

H_R(α) = d                         N denotes P, D_P(k) = d
──────────────────────  Private    ───────────────────────────────────  Anchored
R ⊢ Local(α) ↦ ⟨d,R⟩               R ⊢ External(N,k) ↦ ⟨d,P⟩
```

A forwarder's body uses the Anchored rule with its saved provider. Resolving an anchored selection records a demand for `closed(P,k)` (§6). `super::x` uses the same selection rule with the lexical parent of the original inline literal. A file root has no such parent. An anchored dependency that closes a forbidden cycle fails validation.

For an internal path through a required submodule, first resolve the submodule key with `Self`. If it yields an assumption, check the remaining path against the declared signature and retain a symbolic projection. If it yields a concrete module, project in that module's receiver. Each concrete member selected along the path must be closed in the receiver where that step occurs. A lexical parent step after an assumed head is invalid because the assumed module has no lexical position. This allows an open library to type-check `backend::read` and later run it with the supplied backend.

**Derivation through a private helper.**

```kl
module base = { port = 80, private next = port + 1, result = next }
module prod = { port = 9000, original = base::result } over base
```

| Selection | Target of `next` | Target of `port` inside the helper | Value |
|---|---|---|---|
| `prod::result` | `⟨base.next, prod⟩` | `⟨replacement port, prod⟩` | 9001 |
| `prod::original` via `base::result` | `⟨base.next, base⟩` | `⟨original port, base⟩` | 81 |

Here `base.next` labels one private source declaration for the derivation. Each row reaches exactly that declaration. The Private rule passes on the incoming receiver, and the Public rule then uses it to choose a definition of `port`.

## 6. Validation and external observation

A whole program is accepted when its module expressions resolve, every required boundary validates, and the entry file's receiver is complete. A boundary fixes which definitions the checker must examine.

| Boundary | Checking roots | Closure or completeness required |
|---|---|---|
| Named source literal or loaded file literal | All its declarations, including unused private bodies | May be open |
| Final result of a named composition | Winning public definitions and all abstract obligations | May be open |
| Anonymous operand inside a larger composition | Source binding and the operator's structural premises apply immediately. Check effective bodies at the enclosing boundary. | May be open |
| Concrete member selection, including an operand path step | Selected winner and its retained obligations in the receiver supplying the member | Selected member must be closed |
| Provider of `using` | Effective public winners and obligations | May be open. Each checked forwarder demands closure of its matched provider key. |
| Program entry file | Source and effective checks | Entry surface must be complete |

For `valid(R, mode)`, start from the appropriate roots and follow references by §5. Check bodies and surviving concrete annotations using Kola's term/type rules. For each public key, check that its obligations are mutually consistent even while the key is outstanding. Check each winner against **every** obligation at that key under the effective receiver. Public type aliases can change under `over`, so surviving bodies and annotations must be checked in that receiver too. A discarded concrete annotation continues to apply at its original named source boundary.

Dependency edges connect contextual targets `⟨d,R⟩`. Private lookup preserves the receiver, anchored selection can change it, and an abstract assumption ends that branch during open checking. Reject cycles that violate Kola's recursion or type-alias rules. Independently check that actual anchored module dependencies are acyclic. Lexical containment alone supplies no dependency on a child's computed members.

For example, let `a = { x : Num, y = x }` and `b = { y : Num, x = y }`. Both sources check under their assumptions. The final result of `{ x = 1 } over (a with b)` checks with `y` depending on the winning constant. Giving `a with b` its own module name requires checking the cycle between its two winners and rejects the program. In either spelling, a structural error inside an operand, such as a conflict under `with`, already prevents that operand from producing a receiver.

Write **`closed(R,k)`** when `k` has a winner and none of the contextual dependencies reachable from its body, its own annotation, or any retained contract in `Q_R(k)` ends at an outstanding assumption or a symbolic projection. Interpret each dependency in its effective receiver, including dependencies through private helpers and anchored forwarders. Ordinary type and signature checks still apply. A declared submodule has its own surface. Selecting the module member includes its written signature and obligations in the demand. Each subsequent selection from its surface creates its own demand.

A named signature or a module declaration's signature must also have closed external dependencies wherever it is checked, even if nobody selects it. A reference through an external type alias is subject to the same rule as a direct reference. Abstract fields introduced by a signature, when supported, belong to the signature's own scope. Open module bodies and value annotations can still use symbolic projections.

| Situation | Outcome |
|---|---|
| A named open module defines `answer = required`, where `required : Num` is outstanding | Open checking accepts the definition under its assumption and records the dependency. |
| A caller selects `api::constant`, where `constant = 1` and an unrelated requirement is outstanding | Accept. The selected member is closed. |
| A caller selects `api::answer` | Reject at the selection. The winner of `answer` reads the outstanding `required` in `api`. |
| A caller selects `m::x`, whose winner is `[]` and whose retained contract is `x : List T` | Reject while `T` is outstanding in `m`. The contract introduces the dependency. |
| An operand selects `api::child` | Demand closure of the module member `child`. Unrelated exports inside the child may remain outstanding. |
| A checked forwarder from `using` selects a matched provider key | Demand closure of that key in the provider. Unmatched provider members still undergo ordinary open checking. |
| A caller selects a type alias `U = T` with outstanding `T` | Reject. The closure rule covers all four namespaces. |
| A signature refers to an external alias that projects through an assumed submodule | Reject when checking the signature. The external dependency is open. |
| A body reads `backend::read` through an assumed submodule | Check the projection against the declared signature. It creates no concrete selection demand. The containing definition now depends on the assumption, as does any definition that reaches it. |

```text
valid(R, member k)         closed(R,k)         D_R(k) = d
─────────────────────────────────────────────────────────  Export
                   R ⊢ export k ⇓ ⟨d,R⟩
```

For a value export, Kola evaluates the selected body with its module references interpreted by §5. Type and signature exports use their corresponding type-level interpretations.

## 7. Review criteria

The following are claims to check against the rules. A formal soundness proof would additionally require the host language's typing and evaluation relations.

- **Determinacy.** In a fixed lexical scope, a successful expression determines its receiver, winners, obligations, and lookup targets up to consistent renaming of internal identities.
- **Composition laws.** On symbolic member maps, compatible `with` is commutative, associative where defined, and idempotent. Left-preferential `over` is associative and idempotent. The empty module is a two-sided identity for both. Shared private entries count once. Independent named validation boundaries can still affect whole-program acceptance.
- **Scope of the map equalities.** With nominal provider identity, `p` and `p with {}` can have identical effective maps yet produce distinct forwarding origins. Replacing one by the other in one branch of a forwarding diamond can introduce a conflict.
- **Projection safety.** Every accepted value export should resolve its reachable module references to concrete, well-scoped definitions and evaluate according to the type checked for its receiver. An outstanding assumption suffices only for symbolic checking.

The [v1 regression cases](module_system_v1_spec.md#11-semantic-regression-tests) provide baseline observations. In particular, §3 decides same-origin diamonds and distinct equal-bodied conflicts, §§2 and 5 decide private collisions and receiver changes, §4 decides selective and partial forwarding, and §6 distinguishes structural success from type, cycle, or completeness failure. The forwarding diamond in §4 and the private-helper derivation in §5 exercise the two identity choices directly.
