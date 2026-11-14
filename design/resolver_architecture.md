# Resolver Architecture (v1 module system)

**Status:** Phase C, `resolve_members`, `NameMap`/`DefMap` removal, `refs/`
consolidation, the Step 5 index/workspace/validation work, path aliases, and
`super` are implemented; remaining work is printing and deeper semantic
completeness.
**Depends on:** `design/module_system_v1_spec.md` (normative semantics);
the AST/grammar increment has landed.

This document describes both the current resolver and the agreed target shape.
Where the implementation is still transitional, it says so explicitly.

## Current implementation status

**Done**

- Functors, `kola-subst` in the resolver, `Sym::level`/`LEVEL`, and the old
  `DefMap` substitution machinery are gone.
- One `Tree` per module; `SourceTrees` plus `module_of` translate
  `(SourceId, ModuleKey)` to `ModuleSym` once.
- `Loc`/`Key<T>` no longer implement `Default`; tree-fragment constructors take
  explicit locations and use `alloc_located`. Span-less allocation exists only
  for metadata types with a meaningful `Default` (such as `()`).
- Phase B is in place: public definitions and abstract obligations are recorded
  separately.
- Discovery is split into:
  - `discover/mod.rs` — orchestration, `Inputs`, `ModuleState`;
  - `discover/collect.rs` — top-level declaration scan;
  - `discover/bodies.rs` — type schemes, module types, expressions.
- Discovery owns its per-module output (`ModuleState`) and moves it between
  `Collector` and `BodyVisitor`; only genuinely global accumulators are borrowed.
- `env::Module`/`ModuleBuilder` is gone. `ModuleData` owns `loc`, `syntax`,
  `members`, `nodes`, and `orders`; `ModuleTable` is the symbolic store.
- Graphs and orders are generic:
  - `NamespaceGraph<S, B>` records `S -> Id<B>` alongside the dependency graph;
  - `NamespaceOrders<S, B>`/`ModuleOrders` yield `OrderEntry { sym, id }`;
  - typer/lowerer consume order entries directly instead of `DefMap` node lookup.
- Consumers use the borrowed `Module<'_>` handle; `ModuleView` is gone. `tree()`
  returns `Option<&Tree>`, so composed modules cannot accidentally be treated as
  syntax trees.
- `resolve` is organized around a `Workspace` with a `ModuleIndex`, and the
  structural checks are in place:
  - entry point has no outstanding members;
  - external selection requires a complete target;
  - `using` requires a complete provider.
- `phase.rs` is now `metadata.rs`; `Binding` lives in `surface.rs`.
- Unqualified lookup collapse:
  - unqualified names resolve from local scopes, the module's member scope, or
    builtins;
  - anything else is an immediate discovery diagnostic;
  - `ValueLookup`/`TypeLookup`/`TypeAnnotLookup`/`ModuleTypeLookup`/
    `ModuleTypeAnnotLookup` are deleted;
  - `ReferenceJobs` contains module-path and member-resolution queries;
  - value/type/module-type lookups are now only topological-order builders
    (`order_values`, `order_types`, `order_module_types`).
- `elaborate/` is deleted. Supported module forms are imports, inline bodies,
  path aliases, `super` paths, qualified module paths, and
  `with`/`over`/`using`.
- Path aliases are pure aliases: `module x = a::b` reuses the target
  `ModuleSym`; discovery records an `AliasJob` and composition installs the
  binding lazily. `super` is not a lexer keyword: it is an ordinary interned
  module name that the resolver recognizes as a lexical-parent step. This lets
  paths such as `a::super::x` mean “the parent of the module reached so far”.
  Module bindings named `super` are rejected during collection. Structural
  inline-body containment is not a module dependency edge, so a child may use
  `super` without forming a false cycle.
- Composition is implemented in `compose.rs`:
  - discovery allocates a `ModuleSym` and a `ComposeJob` for every merge
    expression, including nested ones;
  - compose resolves operand paths, evaluates nested merges, and fills the
    composed module's `ModuleMembers`;
  - `with` conflicts on distinct origins, `over` prefers the left, and `using`
    supplies outstanding members from the right;
  - composed modules get their public members from the composed
    `ModuleMembers`; path lookup reads those tables directly.
- Qualified member resolution is implemented:
  - discovery records `MemberLookup` jobs for qualified values/types/module
    types;
  - `refs::resolve_refs` resolves module paths, then member selections, and
    reads the target `ModuleSym` from the path metadata;
  - it writes `ResolvedValue`/`ResolvedType`/`ResolvedModuleType` and reports
    missing/private members;
  - the typer consumes those resolved symbols instead of module member tables
    for qualified references.
- Typed surfaces:
  - `Definition<S, B>`, `Obligation<S, B, D>`;
  - `Definitions<K, S, B>` and `Obligations<K, S, B, D>` (sorted tables);
  - `ModuleMembers { public: ModuleScope, private: ModuleDefinitions }`;
  - obligations carry their own symbol and source site;
  - private definitions live in the private scope; there are no private
    obligations.
- Relational metadata:
  - `MaybeVec` (dense slots with occupied-only iteration) for partially
    populated metadata;
  - `#[derive(RelationStorage)]` supports `MaybeVec`;
  - `PartialRelationSet` for insertion by id;
  - `#[derive(Merge)]` for merging relation tables;
  - `Substitutable` impls for `SideMap`/`SideVec`/`MaybeVec` in
    `kola-relations`, and `#[derive(Substitutable)]` in `kola-subst-macro`.

**Next**

- Print from declaration sites and surface listings (§6).
- Add type/module-type obligations when the parser exposes their abstract forms.
- Replace the remaining `SideMap` metadata with `MaybeVec` where density
  warrants it, and remove the remaining unused imports / test warnings.
- Continue cleanup of dead accessors/variants and the final doc pass.

## 1. Purpose and scope

`kola-resolver` turns parsed source into a symbol graph consumed by the typer,
lowerer, and language server. It is the only phase that knows about lexical
scopes, module identity, and module composition.

It is **not** a type checker. It resolves names, decides which public definition
wins, computes outstanding abstract members, and (in the target design)
elaborates `using` by materializing definitions. Type compatibility belongs to
the typer.

## 2. What the crate must do

1. **Assign identity.** One `ModuleSym` per module tree (`ModuleKey`), one
   `ValueSym`/`TypeSym`/`ModuleTypeSym` per declaration that needs identity.
2. **Resolve lexical references** inside expressions: lets, lambda params,
   pattern binds, handler params.
3. **Resolve module references**: imports, inline bodies, paths, and (target)
   the three composition operators.
4. **Compose module members**: per namespace and public key, pick the winning
   definition (`with` = conflict, `over` = left wins, `using` = supply) and
   compute outstanding abstract keys.
5. **Preserve obligations.** An abstract `x : T` remains an obligation even after
   a definition satisfies it, so the typer can check the supplied definition.
6. **Report** duplicate declarations, unresolved names, non-exported access,
   cycles, and outstanding members at the entry point.
7. **Emit the orders** the typer needs: per-module value/type/module-type
   topological order and a module order.

## 3. Architecture

### 3.1 Stages

```text
SourceTrees (one Tree per ModuleKey, from the parser)
        │
        ▼
   [A] DISCOVER  ── per module tree
        │            collect: top-level linear scan -> symbols, names,
        │                     nodes, ModuleMembers, graph nodes, entry points
        │            bodies:  type schemes, module types, expressions
        │                     (all top-level names already known)
        ▼
   [B] COMPOSE (implemented)
        │            evaluate merge expressions in dependency order:
        │            resolve operand paths / bodies / imports / nested merges
        │            with / over / using -> ModuleMembers
        │            populate composed module names
        │            report conflicts, cycles, non-exported access
        ▼
   [C] PATH LOOKUP (transitional)
        │            resolve qualified module paths (ModuleLookup)
        │            to ModuleSym + ResolvedModule
        ▼
   [D] RESOLVE
        │            resolve qualified members against final ModuleMembers
        │            then per-module orders + module order
        ▼
       Db
```

Two structural facts drive the design:

- **Intra-module forward references do not exist.** One tree is one module, and
  the whole top-level name set is collected before any body is visited. `x`
  referring to a sibling `y` declared later resolves immediately.
- **Composition is its own stage.** `elaborate/` no longer exists. Module
  composition is a topologically ordered surface operation, not a fixed-point
  job worklist.

### 3.2 Supported module forms and why `elaborate` was removed

The removed `elaborate/` did two things:

1. it ran a fixed-point queue of `ElabJob`s to resolve path module aliases;
2. it inserted `super` into each module's names.

Both mechanisms are gone, but both features are now handled without a separate
elaboration pass:

- `module m = { ... }` — inline body, its own tree/`ModuleSym`;
- `module m = import file` — alias of the imported file's root `ModuleSym`;
- `module x = a::b` — pure alias installed by compose, including `super` paths;
- `super::x` — resolved through the lexical parent recorded in `SourceTrees`;
- `m::x` — qualified reference via module-path resolution and consumer member
  lookup;
- `module m : Sig` — an abstract module obligation (no symbol/body yet);
- `module c = a with b`, `a over b`, `a using b` — composed modules with their
  own `ModuleSym` and `ModuleMembers`; operands may be paths, bodies, imports, or
  nested compositions.

The fixed-point job machinery was only required by functors and by aliases whose
targets might not exist yet. With functors gone, composition is a DAG over
module symbols. Discovery records a `ComposeJob` per merge expression and an
`AliasJob` per path alias; compose resolves both recursively and reports cycles.
Alias resolution is lazy so an alias can be used as a merge operand even when
its target is a composed module.

### 3.3 Why `kola-subst` disappears from the resolver

The old resolver had 31 `Substitutable<Substitution>` impls across `def.rs`,
`name.rs`, `env.rs`, `lookup/`, and `elaborate/`. They existed to rewrite symbols
inside cloned functor bodies at application time.

With functors removed, each module tree is discovered and resolved exactly once
under its own `ModuleSym`; there is nothing to substitute. `kola-subst` remains a
dependency of `kola-typer` and `kola-types`. Collection-level substitution now
belongs where the collections live:

- `kola-relations` implements `Substitutable` for `SideMap`/`SideVec`/`MaybeVec`;
- `kola-subst-macro` provides `#[derive(Substitutable)]` for metadata structs.

### 3.4 Discovery: top-level collect, then bodies

**One `Tree` is one module.** Every `Id<T>` in tree *K* belongs to module *K*.
`Id<T>` is a dense per-kind index into that tree's per-kind vec; it carries no
module component. This is why discovery is not a cross-tree traversal.

Top-level declarations are reachable directly from their per-kind vecs:

```rust
for (i, (bind, _)) in tree.value_bind.iter().enumerate() { /* ... */ }
for (i, (bind, _)) in tree.type_bind.iter().enumerate() { /* ... */ }
for (i, (bind, _)) in tree.module_bind.iter().enumerate() { /* ... */ }
for (i, (bind, _)) in tree.module_type_bind.iter().enumerate() { /* ... */ }
```

The two discovery stages live in `discover/`:

```text
discover/mod.rs      orchestration, Inputs, ModuleState
discover/collect.rs  Collector: top-level linear scan
discover/bodies.rs   BodyVisitor: type schemes, module types, expressions
```

`Inputs` is the immutable context: `sym`, `source`, `key`, `loc`, `tree`, `files`,
`module_of`, `interner`. `ModuleState` is the owned per-module output:

```rust
struct ModuleState {
    module: ModuleData,
    value_graph: NamespaceGraph<ValueSym, ValueBind>,
    type_graph: NamespaceGraph<TypeSym, TypeBind>,
    module_type_graph: NamespaceGraph<ModuleTypeSym, ModuleTypeBind>,
    report: Report,
}
```

- `Collector` owns `ModuleState` and borrows only the global declarations it
  needs (entry points, module graph). It returns `ModuleState`.
- `BodyVisitor` owns the `ModuleState`, borrows `ReferenceJobs`, and owns lexical
  `Bindings`/`Scopes`; it returns the state after visiting bodies.
- `discover` inserts the returned graphs/module into the global maps and returns
  the report.

The declaration half of the old visitor is gone. `collect` registers all
top-level names and symbols; `bodies` visits only type schemes, module types,
and expressions, resolving same-module names from the already-complete member
scope.

`ModuleData` owns the per-module result:

```rust
pub struct ModuleData {
    pub loc: Loc,
    pub syntax: ModuleSyntax,
    pub members: ModuleMembers,
    pub nodes: NodeMap,
    pub orders: ModuleOrders,
}
```

`ModuleSyntax` distinguishes `Source { source, key, parent }` from `Composed`;
composed modules have no tree. The lexical parent is the target of `super`
paths. Public names live in `members.public`; private names live in
`members.private`. `NameMap` no longer exists.

### 3.5 Data model

```rust
pub type ModuleSym     = Sym<ModuleNamespace>;
pub type ModuleTypeSym = Sym<ModuleTypeNamespace>;
pub type TypeSym       = Sym<TypeNamespace>;
pub type ValueSym      = Sym<ValueNamespace>;

pub struct Sym<T: ?Sized> { id: NonZeroU32, _t: PhantomData<T> }
```

#### Typed definitions and obligations

```rust
pub struct Definition<S, B> {
    pub sym: S,
    /// Source identity for conflict checks. Equal to `sym` for a source
    /// definition; a `using` forwarder keeps the provider's origin.
    pub origin: S,
    /// Where the defining syntax lives, for printing and diagnostics.
    pub site: (ModuleSym, Id<B>),
}

pub struct Obligation<S, B, D> {
    pub sym: S,
    pub loc: Loc,
    pub site: (ModuleSym, Id<B>),
    pub declared: D,
}
```

There is no `Key` enum, no `AnySym`/`AnyId` in the surface, no `vis` field, and
no `DefinitionBody`/`Forward` variant. Public and private definitions are in
separate scopes. `using` copies a provider `Definition` rather than synthesizing
a forwarder body, and `origin` supplies the conflict identity.

#### Definitions and obligations

The module has a public scope and a private definition scope. Only values and
modules can be abstract, so only those two namespaces have an obligation table:

```rust
pub struct ModuleMembers {
    pub public: ModuleScope,
    pub private: ModuleDefinitions,
}

pub struct ModuleScope {
    pub definitions: ModuleDefinitions,
    pub obligations: ModuleObligations,
}

pub struct ModuleDefinitions {
    pub values: Definitions<ValueName, ValueSym, ValueBind>,
    pub types: Definitions<TypeName, TypeSym, TypeBind>,
    pub modules: Definitions<ModuleName, ModuleSym, ModuleBind>,
    pub module_types: Definitions<ModuleTypeName, ModuleTypeSym, ModuleTypeBind>,
}

pub struct ModuleObligations {
    pub values: Obligations<ValueName, ValueSym, ValueBind, Id<TypeScheme>>,
    pub modules: Obligations<ModuleName, ModuleSym, ModuleBind, Id<ModuleType>>,
}

pub struct Definitions<K, S, B> {
    pub entries: Vec<(K, Definition<S, B>)>,
}

pub struct Obligations<K, S, B, D> {
    pub entries: Vec<(K, Obligation<S, B, D>)>,
}
```

- `Definitions` is a sorted, deduplicated table of definitions.
- `Obligations` is the same shape for abstract declarations and carries the
  abstract symbol and its source site.
- `Outstanding` is per namespace: `obligations \ definitions`;
  `ModuleMembers::outstanding_values()` and `outstanding_modules()` expose it.
- Compose merges `public.definitions` per namespace and unions
  `public.obligations`; composed results have no private scope.
- `using` copies definitions but keeps obligations for the typer’s check.
- Entry-point completeness checks both outstanding value and module keys.
- Private definitions are lexical and are never composed. There are no private
  obligations in v1; private type aliases remain out of scope.
- Type and module-type obligation tables are added when the parser exposes their
  abstract forms; the model is namespace-generic.

#### Sorted vectors

Each namespace’s tables are sorted by the typed name key (interned `StrKey` id
order). Key counts are in the tens, so a sorted `Vec` with binary search is
chosen for contiguous iteration and for the composition zip; `BTreeMap` would
also be acceptable. The surface has no display contract; display sorting is the
printer’s job.

#### Metadata

`NodeMap`/`TypedNodes` are `#[derive(RelationStorage)]` structs. Metadata columns
use `MaybeVec` (dense slots that may still be empty) because discovery and typing
set entries out of order; iteration visits occupied slots only. `SideVec` remains
for fully dense cases; `SideMap` for genuinely sparse ones.

### 3.6 Composition

Composition operates on typed `ModuleMembers`, one namespace at a time:

```rust
fn compose_with(lhs: &ModuleMembers, rhs: &ModuleMembers, loc: Loc)
    -> Result<ModuleMembers, Diagnostic>;
fn compose_over(lhs: &ModuleMembers, rhs: &ModuleMembers) -> ModuleMembers;
fn compose_using(lhs: &ModuleMembers, rhs: &ModuleMembers) -> ModuleMembers;
```

Discovery allocates one `ModuleSym` and one `ComposeJob` per merge expression.
Compose resolves each job recursively (so nested merges and composed operand
paths work), fills the module's `ModuleMembers`, and leaves its public scope
available for later path lookup.

| operation | definitions | obligations |
| --- | --- | --- |
| `with` | union; error on one key with two distinct origins | union |
| `over` | left wins on equal key; left abstract does not mask right definition | union |
| `using` | `Outstanding(a) ∩ definitions(b)`; copy the provider definitions | retained |

- `using` produces ordinary definitions; downstream code never special-cases it.
- `origin` makes `(a using b) with (a using b)` idempotent.
- Composition is cold: once per module expression, on tens of keys.
- The runtime’s `RecordArena` merge is the algorithmic model (sorted two-pointer
  zip), but its shadowed-duplicate spine is not adopted: a surface needs one
  definite answer per key for `Outstanding`, lookups, diagnostics, and printing.
- A lazy structural `Merge(l, r) | Single(m)` representation is not adopted:
  obligations compose fine, but conflicts would be deferred and enumeration
  would materialize anyway.
- Copy-on-write trees and splicing operands into one tree are rejected:
  operands must survive, `Id<T>` is tree-local, and splicing is a full reference
  classification plus AST remap.
- A composed module is a **view over `ModuleMembers`**, not an owner of syntax.

### 3.7 Module paths and member resolution

Qualified references have two steps, both under `refs/`:

**Step 1: module path** (`M::x` → `M`).

- Discovery records `ModuleLookup { path: ModulePath, id: Id<ModulePath>, source, loc }`
  for qualified references in bodies.
- A `ModulePath` is an ordinary sequence of module names. The resolver interns
  `super` once and treats that name as a lexical-parent step wherever it
  appears in the path. Lexical parents come from `SourceTrees.parents` and are
  copied onto each source module's `ModuleSyntax`.
- `refs::resolve_path` walks each name: `super` moves to the lexical parent of
  the module reached so far (rejecting a missing or incomplete parent), and any
  other name is resolved with `refs::resolve_segment`, which handles lookup and
  private visibility.
- Compose resolves module-expression operand paths through the same path logic,
  with an alias-aware name lookup layered on top.
- `refs::resolve_module_paths` walks body paths, adds module dependencies (but
  not a self-edge when a path such as `a::super::x` returns to the source
  module), and writes `ResolvedModule` on the `ModulePath` node.
- `ModuleLookup` is a deferred reference, not an obligation. Path aliases
  (`module x = a::b`) are implemented as pure aliases; discovery records an
  `AliasJob`, composition resolves it on demand, and the target `ModuleSym` is
  installed as the alias binding. This makes aliases usable in merge operands
  and allows paths through composed targets.

**Step 2: member** (`x` in the target module).

- `refs::resolve_members` runs after path resolution and resolves each recorded
  `MemberLookup` against the target's public `ModuleDefinitions`:
  - values → `ResolvedValue::Reference`;
  - types → `ResolvedType::Reference`;
  - module types → `ResolvedModuleType`.
- `refs::resolve_refs` owns the path-then-member ordering.
- Missing or private members are reported by the resolver; the typer no longer
  looks them up in module member tables.
- The lowerer still emits module-record access from the resolved module symbol;
  it does not need a separate member lookup.
- Path and member lookups read `ModuleMembers` directly; `NameMap` no longer
  exists.

Visibility caveat:

- cross-module access uses the public scope;
- a module may legally reference its own private submodule by path, so path
  resolution consults `members.private.modules`;
- member resolution uses the public scope; private members are not accessible
  through qualified paths.

### 3.8 Module abstractions and `Db`

Current:

- `ModuleIndex` — owns `tree_map`, `files`, `module_of`, and the root;
- `Workspace` — owns the module table, graphs, jobs, references, entry points,
  module graph, module order, and source manager during resolution;
- `ModuleData` — per-module record: `loc`, `syntax`, `members`, `nodes`,
  `orders`;
- `ModuleTable` — symbolic module store keyed by `ModuleSym`;
- `Module<'_>` — borrowed handle returned by `Db::module`;
- `Db` — finalized `tree_map`, `files`, `modules`, module graph/order, and entry
  points.

Target:

- `DefMap` is removed; declaration sites and `OrderEntry` provide the node ids
  and locations.
- Consolidate the remaining reference passes under `refs/`; then `ModuleData` is
  the only per-module store.
- `ModuleSyntax` already distinguishes source-tree and composed modules; extend
  it with an abstract module form when §8.2 is implemented.
- `ModuleSym` ids come from a shared generator across namespaces, so they are
  sparse globally. A dense `SideVec<ModuleSym, _>` would be mostly holes; use a
  sparse `SideMap` or give namespaces their own dense id spaces before choosing
  `SideVec`.

### 3.9 Entry point

After composition, the root module must have no outstanding values or modules.
This is a resolver-stage structural error, reported before type checking. It is
not a type-compatibility check.

## 4. Using `kola-relations` for read-only traversal

### 4.1 Containers and derives

- `MaybeVec<T, M>` — dense slots with `Option` internals; supports out-of-order
  `set`/`insert`; `ids()`/`rows()` visit occupied slots only; `TotalRelation::get`
  expects an occupied slot.
- `SideVec<T, M>` — fully dense vector.
- `SideMap<T, M>` — sparse map.
- `#[derive(RelationStorage)]` generates relation impls for `SideVec`, `MaybeVec`,
  `SideMap`, and `Vec`.
- `PartialRelationSet` provides insert-by-id for `MaybeVec`/`SideMap`/maps.
- `#[derive(Merge)]` generates row-wise `merge` for relation columns.
- `kola-relations` implements `Substitutable` for its containers; the
  `Substitutable` derive lives in `kola-subst-macro`.

Metadata joins (`Query::with::<M>()`, `with_required`, `left_join`) remain the
right tool for structural inspection and resolver tests.

### 4.2 Queries read, the visitor writes

Discovery’s expression half must stay a hand-written `Visitor`:

- it mutates lexical scope (`LinearScope::enter`/`exit`);
- it creates symbols, so it is a generator, not a read;
- failures are located diagnostics, while plans are assertion-oriented.

The top-level half is a plain per-kind scan. Queries are for inspection and
tests, not declaration collection or scope mutation.

## 5. Tree ownership

`SourceTrees { root: ModuleKey, trees: IndexMap<ModuleKey, Tree<Loc>> }` is the
parser output and the resolver input.

- **One `ModuleSym` per `ModuleKey`**, not per source file.
- **`Id<T>` never crosses a tree boundary.** Only `ModuleKey`/`ModuleSym` crosses.
  `ModuleRef(ModuleKey)` is the bridge node in the parent tree.
- **`Loc` carries `SourceId`**, and spans live in `Tree<Loc>`; there is no
  parallel `LocMap`/`LocVec`.
- **`Loc` and `Key<T>` do not implement `Default`.** Tree-fragment constructors
  take an explicit `meta: M` and use `alloc_located`; span-less allocation is
  available only for metadata types with a meaningful `Default` (e.g. `()`).
- A symbol’s source location is `Definition.site = (ModuleSym, Id<B>)` →
  `tree.get_span(id)`.

### 5.1 One translation, then one key space

```rust
module_of: HashMap<(SourceId, ModuleKey), ModuleSym>
```

Translate once in `resolve`; after that, composition, orders, `Db`, and consumers
see only `ModuleSym`. `files: SourceId -> ModuleSym` remains the import target
map.

## 6. Printing

### 6.1 Current constraints

- `TreePrinter` holds one `tree: &Tree<M>`; spans and node relations are
  resolved within that tree.
- `Id<T>` is local to one tree, so a printer cannot walk across trees without a
  composite address.
- Nested inline bodies currently print as `moduleN` because `ModuleRef` prints
  its key; this is not a regression.
- Composed modules have no tree; their members live in operand trees.
- Composed modules are not rendered as separate trees. Their declaration site in
  the parent tree is decorated with the resolved `ModuleSym` (`@ m5`), just like
  values and types.

### 6.2 Target

- Render from a declaration site, not always a tree root:
  `TreePrinter::render_subtree(id)` alongside `render(root_id())`.
- A named module — composed or not — is its `ModuleBind` in the enclosing
  module’s tree; composed module declarations already show their resolved
  `ModuleSym` through `ResolutionDecorator`.
- Composed modules can later get a **surface listing**: iterate
  `members.public.definitions` per namespace and print key + origin/site.
- Nested inline body expansion remains a separate composite-address feature.

`Module` should expose a declaration site and the tree its syntax lives in;
there is no invented `ModuleSource`.

## 7. Phases

### Phase A — port to per-module trees (done)

- Replaced `TreeMap`/`LocMap`/`LocVec` with `SourceTrees`/`Tree<Loc>`.
- Replaced `kola_tree::id::Id` with the relations `Id`.
- Replaced `GetOpt`/`Get` with `PartialRelation`/`TotalRelation`, and the
  side-table macro with `#[derive(RelationStorage)]`.
- Deleted functors, functor substitution, `kola-subst` from the resolver, and
  `Sym::level`.
- Fixed printer arity and driver/LS plumbing.
- Removed `Loc`/`Key` `Default` and made tree-fragment locations explicit.

Verification: workspace builds and existing examples resolve.

### Phase B — three states instead of two (done)

- `ModuleMembers` records defined public members and abstract obligations.
- Value/module binds with a body are defined; typed binds without a body are
  obligations.
- The typed surface shape is installed:
  `ModuleMembers { public, private }`, with `Definitions` and `Obligations`
  tables per namespace.
- Private definitions are recorded in `members.private`; private obligations
  are intentionally absent.

### Phase C — composition (done)

Composition is implemented in `compose.rs`:

```text
import(file)        -> files[file]
body(ModuleRef)     -> module_of[(source_id, key)]
path(a::b, super)   -> resolve through module names, visibility-checked
alias(name, path)   -> install the resolved target symbol
merge(lhs, op, rhs) -> compose_{with,over,using}
```

- Discovery allocates a `ModuleSym`/`ModuleMembers` and a `ComposeJob` for each
  merge expression, including nested merges.
- Discovery records an `AliasJob` for each path module binding. There is no
  alias module row: `module x = a::b` is a pure alias to the target
  `ModuleSym`.
- Compose resolves operands recursively, so a composed module can be an operand
  and paths can traverse composed modules.
- Alias resolution is lazy: a merge operand can name a pending alias; compose
  resolves it, installs the definition, and records the dependency.
- `with` reports conflicting definitions at the composition site; `over` keeps
  the left definition; `using` supplies outstanding members from the right and
  leaves the provider's other fields behind.
- `using` copies the provider's `Definition`, preserving `origin` for
  idempotence.
- Composed module members are read directly from the composed public scope.
- `super` uses the lexical parent recorded on source modules; selecting from an
  incomplete parent is rejected. It is recognized by interned name rather than
  by the lexer, so it works anywhere in a path where a lexical parent exists.
  Inline-body containment is not added as a module dependency edge, so parent
  and child can be ordered without a false cycle.

### Phase D — data model, `DefMap`, and reference passes

- Qualified member resolution is implemented (`refs::resolve_members`).
- `NameMap` is removed; public/private `ModuleMembers` are the module scope.
- Orders carry `(sym, id)`; `NamespaceGraph`/`NamespaceOrders` and
  `OrderEntry` replace the duplicated order functions.
- `ModuleData`/`ModuleSyntax`/`ModuleTable` replace `ModuleBuilder`/`ModuleMap`;
  `Module<'_>` replaces `ModuleView`.
- `DefMap` is removed; derive node ids from `Definition.site`/`Obligation.site`
  and order entries.
- Module path and member jobs are consolidated under `refs/`; `refs::resolve_segment`
  is shared by composition and body path resolution.
- `ModuleIndex`/`Workspace` organize resolution and `Workspace::finish` keeps
  partial results coherent.
- Entry-point completeness, external-selection completeness, and `using`
  provider completeness are checked.
- `phase.rs` was renamed to `metadata.rs`; `Binding` moved into `surface.rs`.
- Dense `MaybeVec`/`SideMap` columns as appropriate; module syms are sparse.

### Phase E — cleanup and consumers

- Printing from declaration sites and surface listings.
- LS source ownership (`Source = ariadne::Source<&'static str>` currently forces
  leaking document text), shared interner/source manager.
- Remaining cleanup: dead accessors/variants, unused imports, and test warnings.

## 8. Consumer contract

Current typer/lowerer use:

```text
db.all_modules()      db.entry_points
module.sym()          module.loc()        module.members()
module.nodes()        module.tree()       module.value_order()
module.type_order()   module.module_type_order()
```

`Module::tree()` returns `Option<&Tree>`; composed modules are skipped or
handled through their declaration/surface rather than treated as source trees.
Qualified members arrive as `ResolvedValue`/`ResolvedType`; the typer no longer
reads a module name table or `DefMap` for them.

Mapping to the target:

| today | target |
| --- | --- |
| `module.tree()` | `Option<&Tree>` from `ModuleSyntax` |
| `declaration` | `Definition.site` / `Obligation.site` / `DeclarationSite` |
| `module.value_order()` | `OrderEntry { sym, id }` |
| `module.members()` | typed `ModuleMembers` |
| `module.nodes()` | survives: local binder symbols |
| qualified member lookup | `resolve_members` writes `Resolved*` |
| `ModuleView` | borrowed `Module` handle |

Local value symbols remain: the lowerer uses them as IR identity.

## 9. Complexity

Let `N` = AST nodes, `M` = modules, `k` = keys in one namespace, `V`/`E` =
order-graph nodes/edges, `d` = lexical scope depth.

| phase | cost | note |
| --- | --- | --- |
| top-level collect, per tree | `O(N)` | per-kind vecs |
| surface insert | `O(k log k)` per namespace | sorted vec |
| body visit | `O(N · d)` | linear-scope lookups dominate |
| module path lookup | `O(path length · log k)` | module namespace |
| member lookup | `O(log k)` | typed surface |
| composition | `O(Σ(k_a + k_b))` | sorted zip per namespace |
| orders | `O(V + E)` per module | topological sort |

The hotspot is still `d`: `LinearScope` wraps `StackMap`, whose lookups are
linear. That is pre-existing in the typer and resolver; `ShadowMap` exists in
`kola-collections` as a separate optimization.

Notes:

- `ModuleSym` ids are sparse globally; use `SideMap`/`MaybeVec` rather than a
  dense `SideVec<ModuleSym, _>`.
- `SourceId` is a global interner key; `files` stays a map.
- The old per-lookup module-rank array is gone with unqualified lookups.

## 10. Migration checklist

Done:

- [x] Drop `kola-subst` from `kola-resolver`; delete functor substitution.
- [x] Delete functors and `Sym::level`/`LEVEL`/`enter`/`exit`/`branch`.
- [x] Per-module trees; `SourceTrees`/`module_of`.
- [x] Remove `Loc`/`Key` `Default`; explicit locations in constructors.
- [x] Phase B member states and obligations.
- [x] Split discovery into `collect` and `bodies`; top-level scan before bodies.
- [x] Delete unqualified lookups; immediate unresolved-name diagnostics.
- [x] Delete `elaborate/`; imports, inline bodies, qualified paths, and
      composition.
- [x] Typed `Definition`/`Obligation`/`Definitions`/`Obligations`/`ModuleMembers`.
- [x] Split `ModuleMembers` into `definitions` and `obligations` tables.
- [x] Compose `with`/`over`/`using`; allocate merge module symbols.
- [x] Resolve qualified members against public `ModuleDefinitions`; typer uses
      resolved symbols.
- [x] Remove `NameMap`; public/private `ModuleMembers` are the module scope.
- [x] Give obligations their own symbols and source sites.
- [x] Add `OrderEntry`/`NamespaceGraph`/`NamespaceOrders`; orders carry
      `(sym, id)`.
- [x] Replace `ModuleBuilder`/`ModuleMap` with `ModuleData`/`ModuleTable`;
      consumers use the `Module` handle and `ModuleView` is gone.
- [x] Remove `DefMap`; use declaration sites and order entries.
- [x] Consolidate path/member jobs and shared path resolution under `refs/`.
- [x] Add `ModuleIndex`/`Workspace`, coherent partial results, and the
      entry/selection/provider completeness checks.
- [x] Rename `phase.rs` to `metadata.rs`; move `Binding` into `surface.rs`.

Next:

- [x] Path aliases and `super` are implemented; `super` is resolved by interned
      name and module bindings named `super` are rejected.
- [ ] Printing from declaration sites / surface listings.
- [ ] Add type/module-type obligations when their syntax lands.
- [ ] LS source ownership and shared interner.
- [ ] Remove dead imports and test warnings.

## 11. Decisions and open points

**Decided**

- One `ModuleSym` per `ModuleKey`; one translation then a single key space.
- Composition is a topological surface operation, not a job worklist.
- Public and private definitions live in separate module scopes; private
  obligations do not exist in v1.
- Typed per-namespace tables; no `Key` enum or `AnySym`/`AnyId` in surfaces.
- Top-level `definitions`/`obligations` split; only values/modules have
  obligations.
- `using` copies definitions and relies on `origin`; no forwarder body.
- Composed modules are views over `ModuleMembers`, not trees.
- Cross-module member resolution is implemented in the resolver against final
  surfaces; the typer/lowerer do not consult a module name map for qualified
  members.
- `MaybeVec` for partially populated metadata; `RelationStorage`/`Merge`/
  `PartialRelationSet` derives; `Substitutable` in `kola-relations`.

**Open**

1. Where module-type conformance lives: resolver structural shape vs typer
   value/type equality.
2. Relaxing `super` from "complete parent" to a dependency-closed subset of an
   open parent (the v1 rule is conservative).
3. Inferred vs declared obligations.
4. Incremental resolution and LS invalidation.
5. Partial results after each error class.
6. Composed module lowering/runtime records.
7. Lowerer-minted local symbols (could collapse local `NodeMap` tables).
8. `ModuleSym` density / `Db` column representation.
9. Scope lookup cost (`LinearScope` → `ShadowMap`), separate optimization.
10. Source ownership for the language server (currently leaked `&'static str`).

## 12. Summary

- **Discover** is two-stage: a top-level linear scan builds symbols, names,
  nodes, `ModuleMembers`, graphs, and entry points; a body visitor then resolves
  locals and same-module names with no forward-reference queue.
- **Path lookup** resolves qualified module paths; **member resolution** then
  resolves the selected member against the target's public `ModuleDefinitions`.
- **Compose** is a set of per-namespace sorted-zip operations over typed
  surfaces, run once in topological order.
- **Resolve** resolves qualified members against final `ModuleMembers`; the typer
  consumes resolved symbols from the module scopes.
- **Identity and output** no longer need `DefMap`: `Definition.site` and
  `Obligation.site` carry the source site, and orders carry `(sym, id)`.
- **Relational metadata** is `MaybeVec`-backed and derive-driven; queries read,
  the visitor writes.
- **Printing** renders source modules from their trees; composed module
  declarations show their resolved symbol through the resolution decorator.
