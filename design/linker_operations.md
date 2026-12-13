# Linker operations

The linker resolves module expressions to **receivers**, then interprets each
written declaration in the receiver where it is used. A receiver has a public
surface of winners and retained contracts. A definition pairs an origin with
an effective receiver. For example, an inherited private helper keeps its
written origin, while its public reads use the receiver of the body that called
it. This distinction is the reason to track module construction by expression
site and declaration checking by contextual definition.

## Original implementation

This describes the pre-workspace code at `4ff0218`.

1. **The driver supplied a complete `BoundProgram`.** `Driver::parse_files`
   called `tokenize`, which followed the entry file's transitive imports.
   The driver parsed those files, then `bind_files` called
   `Binder::new(trees, names).bind()`. Even compilation began with that
   project-wide input. A module import in the linker looked up a file already
   present in `BoundProgram`.
2. **`Linker::new` built receivers.** `ReceiversBuilder` borrowed the bound
   program and initialized the surfaces of every literal. `build_all`
   emitted `Seed::Source` for every file root and walked
   `BoundProgram::modules()`, including the trees of anonymous operands.
   For each module declaration it resolved the expression with `resolve_expr`.
   A contained literal produced a source seed. Other results produced a
   surface seed. During construction, `using` added a surface seed for its
   provider, and an operand path's explicit member steps added selection
   demands. A bare operand name was allowed to denote an open module.
   `finish` saved the surfaces, prepared expressions, and seeds in
   `Receivers`.
3. **`Linker::resolve` checked those receivers.** It required a winner for
   each public slot on the entry file's own surface. `Checking::collect`
   expanded the saved seeds and drained a `Worklist<Definition>`. A source
   seed added private declarations and the public surface. A surface seed
   walked its public members and generated children. A member scheduled
   its winner and retained contracts. Opening a declaration could schedule
   more definitions, but it used receivers that construction had already
   prepared.
4. **Opening was implemented directly on `Linker`.** `open_part(&self, ...)`
   walked the binder's reference list for a written implementation or
   annotation. Private reads kept their lexical origin, public reads looked up
   the incoming surface, and qualified reads tracked whether the path remained
   relative through contained children. Operand occurrences looked up the
   receiver already saved for that expression. The public `open` method
   returned only the occurrence targets. Checking also used the list of
   selections that `open_part` returned.
5. **`Checking::finish` validated the dependency graph.** Concrete reads
   and forwarders added edges. Assumption reads supplied starting points
   for a reverse reachability walk. After topological sorting, the checker
   used those paths to reject selected winners or contracts that reached
   an outstanding slot. Public `main`, when present, had an implicit closure
   demand as well.

The original diagram shows the handoff between construction and checking.

```mermaid
flowchart TD
    bound["BoundProgram"] --> literals
    subgraph construct["Linker::new"]
        literals["Build literal surfaces and seed every loaded file"] --> build["Build named module expressions and their operands"]
        build --> surface["Resolve literals, imports and lexical aliases<br/>Compose winners and retained obligations"]
        surface --> memo["Memoize each expression's receiver<br/>Reject an active expression revisit"]
        memo --> frozen["Freeze receivers, surfaces and checking seeds"]
    end
    frozen --> entry
    subgraph check["Linker::resolve"]
        entry["Require a complete entry surface"] --> seeds["Collect seeds<br/>Files and named literals include privates<br/>Named results and using providers seed their public surfaces"]
        seeds --> schedule["Schedule each definition once per receiver"]
        seeds -->|operand member steps| demand["Record each selection site and demanded member"]
        demand -->|winner and retained contracts| schedule
        schedule --> written["Open a written body or annotation in its receiver"]
        written -->|concrete selections| demand
        written --> reads["Store occurrence targets<br/>Record direct assumptions and projections"]
        schedule --> forward["Open a generated forwarder in its consumer"]
        forward -->|provider key| demand
        forward --> edges["Record concrete dependency edges"]
        reads -->|definition targets| edges
        edges -->|new targets| schedule
        schedule -->|worklist exhausted| order["Topologically sort definitions and reject cycles"]
        order --> closure["Trace dependents of symbolic reads<br/>Check each demanded winner and its retained contracts"]
    end
    closure -->|success| result["ResolvedProgram<br/>entry, linker, contextual reads and dependency-first order"]
```

## Transitional implementation

The driver began calling `Workspace::link`, which selects `Linker::link_entry` for
`compile` and `run`, or `Linker::link_project` for `link` and `type-check`.
Both entered `link_reachable`. At this stage the linker tests and fixture
still used the eager path through `Linker::new`, `resolve`, and `link`.
[Driver workspace](../crates/kola-driver/src/workspace.rs) ·
[Linker entry points](../crates/kola-linker/src/lib.rs) ·
[Linker fixture](../crates/kola-linker/src/fixture.rs)

| Operation | Eager path | First demand-driven path |
| --- | --- | --- |
| Register files | `Linker::new` passes every supplied file ID to `build_all`. | `ReceiversBuilder::file` starts with entry and asks the provider when `build` encounters an import. |
| Find checking work | `build_all` visits named module declarations across all bound trees. `Receivers` holds the resulting seeds for `Checking::collect`. | `collect_reachable` seeds public `main`, when present. Project mode also seeds every loaded file root. While opening a scheduled module declaration, project mode resolves its expression and adds its source or surface boundary. |
| Discover new receivers | `Checking` opens against a finished `&Linker`. | `Checking` opens against the mutable builder and drains its discovered seeds with `take_seeds`. |
| Validate entry | The entry's public surface must have a winner for every slot. | Project mode imposes the same surface check. Entry mode checks the `main` slot if present. Compilation reports a missing `main` when lowering finds no entry definition. Both modes demand closure of `main` if it has a winner. |

`ReceiversBuilder::file` checked the link's own bound-file index before
calling `BoundFileProvider::bound_file(file, report)`. The workspace can
return an existing `Arc<BoundFile>` or read, lex, parse, and bind the file at
that point. The builder publishes the file's literal surfaces and registers
the file and its import-parent relationships. Interning the paths of written
imports during parsing, and recording those paths in `BoundProgram::insert`,
does not read their sources. If the provider returns `None`, a report
checkpoint distinguishes an already reported failure from a missing file.
[Receiver builder](../crates/kola-linker/src/receiver.rs) ·
[Bound-file provider and program](../crates/kola-bindings/src/program.rs) ·
[Workspace provider](../crates/kola-driver/src/workspace.rs)

### Where the paths diverge

In demand-driven project mode, a module's *own* expression gets resolved when
`Checking::open_all` reaches its written definition. The root and named
boundaries drive that work. An anonymous literal may contribute to a merged
surface while its private module declarations stay outside those boundaries.
Also, the binder records `ReferenceId::Operand` for module *paths*. Opening
a declaration's reference list does not itself enumerate every import node.
[Checking worklist](../crates/kola-linker/src/checking.rs) ·
[Binder's module-expression visitor](../crates/kola-binder/src/visitor.rs)

```kola
{
    module app = { private module bad = import missing } with {},
    main = 1,
}
```

At this stage both `link` and `compile` accepted this file.
`resolve_expr` builds `app` from the two operand surfaces. Private `bad`
is absent from the literal's public surface, and project mode never schedules
its expression. The old `build_all` scan would have reached it. This is a
project coverage regression. Entry compilation can legitimately leave
`app` untouched.

Entry-mode pruning was also limited. `ReceiversBuilder::build`
enqueued the right-hand surface of every reached `using` composition in
both modes. In the following example, `compile` reported the missing
import. It follows `app::answer` into the composition, then opens
`provider::unused` because the provider is a checking boundary.

```kola
{
    module absent = import missing,
    module provider = { answer = 42, unused = absent::n },
    module app = { answer : Num } using provider,
    main = app::answer,
}
```

The same `whole_project` decision appeared in the builder and in
checking. The coverage hole and the provider example come from where those
components emit work. Sharing the provider alone leaves those policies in
place. [Construction seeds](../crates/kola-linker/src/receiver.rs) ·
[Checking seeds](../crates/kola-linker/src/checking.rs)

### Why the transitional path used `Opening`

The internal trait let both states reuse the binder-reference traversal,
path-access rules, and diagnostics in `open.rs`. Its implementation for
`&Linker` can only look up prepared receivers. Its implementation for
`ReceiversBuilder` can resolve an expression, load a file, and discover
checking work. This was a useful bridge while keeping the eager API and
adding demand-driven opening. Generic calls through `impl Opening` use
static dispatch. Dispatch cost is a small part of this design decision.
[Opening trait and prepared implementation](../crates/kola-linker/src/open.rs) ·
[Builder implementation](../crates/kola-linker/src/receiver.rs)

The contract covered two different guarantees. An expression missing from
the prepared table yielded `ReceiverNotPrepared` through one implementation.
The other treated the missing entry as a request to compute it. The default
`take_seeds` returned an empty list for the prepared implementation, while
the builder needed the caller to drain it for correctness. This made the
trait a description of two linker lifecycles as well as a shared opening
algorithm. It also keeps testing through `Linker::open` coupled to the eager
constructor, even though a test may only need one receiver.

Keeping a capability trait would make sense if Kola needed two active
opening algorithms with interchangeable receiver backends, or if an actual
caller needed to re-interpret arbitrary declaration parts against a frozen
receiver table. Today the typer, lowerer, and link printer consume saved reads.
Tests that need to open a specific part can ask an active link directly. That
leaves one implementation of opening on a concrete active link, and plain
read-only lookups on the finished output. Both can still share ordinary
helpers such as `Surfaces::winner` and `written_expr`. `BoundFileProvider`
remains a useful trait because it has real substitutes, including the
workspace and an in-memory `BoundProgram`.

## Demand-driven implementation

### Borrowed context and a single result

The crate-level functions `link_entry` and `link_project` call the same
link function. That function owns the receiver builder, pending checks, and
checker as local variables. Receiver construction and declaration opening
borrow the file provider, report, and pending work through `LinkContext`.
They request checks as they discover them. `link.rs` owns the worklist
and chooses the seeds for each mode. `receiver.rs` owns receiver
construction and the finished tables. `open.rs` interprets written
occurrences, and `checking.rs` records reads and validates dependencies.

```rust
enum LinkMode {
    Entry,
    Project,
}

struct LinkContext<'a> {
    files: &'a mut dyn BoundFileProvider,
    report: &'a mut Report,
    mode: LinkMode,
    pending: &'a mut PendingChecks,
}

struct ReceiverBuilder {
    bound: BoundProgram,
    surfaces: Surfaces,
    expressions: Memo<ExprSite, ModuleMember>,
    merges: Memo<MergeKey, Receiver>,
    next_child: usize,
}

struct PendingChecks {
    work: Worklist<Work>,
    demands: Vec<Demand>,
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Work {
    Source(TreeId),
    NamedModule(SourceSite<ModuleBind>),
    Surface(Receiver),
    Member(Root),
    Definition(Definition),
}

// Checking holds the dependency graph, assumption witnesses,
// checked members, and prepared reads.
```

The builder owns the bindings and the receiver tables. `load_file` first
checks the index, obtains a shared bound file on a miss, registers its
literal surfaces and parent relationships, and then enqueues project seeds.
Declaration opening clones the `Arc<BoundFile>` to borrow its reference
lists across calls that may load new files. The clone shares the syntax
and releases the borrow of the builder before recursion.

`LinkedProgram` is the public result. Its private fields keep the bound files,
finished receiver tables, prepared reads, checked members, and dependency
order from the same link together. Receiver queries such as `receiver_of`
and `forward_target` live on `LinkedProgram`. In entry mode a query for
an expression outside the reached set can return `ReceiverNotPrepared`.
The link discards the construction stacks, worklist, and graph after validation.
[Public API](../crates/kola-linker/src/lib.rs) ·
[Program queries](../crates/kola-linker/src/program.rs) ·
[Check loop](../crates/kola-linker/src/link.rs)

### Seed and drain

One worklist is enough for the tasks that can wait. Construction dependencies
stay synchronous. A merge needs the completed surfaces of both operands
before it can publish its own surface. A path step needs the module receiver
before it can select the next member. `resolve_expr` and `merged` retain their
separate memos and active-path errors. Keep the written merge site in
`MergeKey`, the existing containment rules in `merge_child`, and the child
path on merge errors. `Surface::composition` still computes local choices
before the receiver builder recurses into `Decision::Descend`.
[Receiver construction](../crates/kola-linker/src/receiver.rs) ·
[Surface decisions](../crates/kola-linker/src/surface.rs)

`check` registers the entry file, checks its surface in project
mode, and seeds the winner and retained contracts of public `main` when
present. It then dispatches the pending jobs. After the worklist drains,
`PendingChecks::finish` appends `main`'s implicit closure demand so a written
selection can supply the diagnostic when it explains the same failure.

Only `check` drains the worklist. This keeps pending definition work from
re-entering an expression halfway through constructing its surface. When
`check` returns, the link function finishes the receiver tables, validates
the dependency graph, and builds the output.

- **Register a file.** In project mode, enqueue its file root and every
  written module declaration from `BoundFile::modules()` and each module's
  declaration headers. The builder calls `LinkContext::file_registered`
  once per file after publishing its surfaces and bindings. Follow imports by
  resolving those written expressions through the same provider used in
  entry mode. Entry mode only prepares the bindings and surfaces for the
  lookup that requested the file. The file is the unit of frontend work.
  Any requested file is read, parsed, and bound as a whole. Project mode
  follows written imports from its roots, so it needs no directory scan or
  second parser traversal.
- **Check a named module.** Resolve its expression. Enqueue `Source(tree)`
  for a contained literal and `Surface(receiver)` for a composition,
  alias, or import. The project job also enqueues the written module
  definition in its literal receiver so its operand reads are available to
  the printer. Other contexts that already schedule that definition through
  their surfaces still keep their own read entries.
- **Expand a source, surface, or member.** A source queues its surface and
  its private definitions. The dispatcher expands the members it already
  has from a surface and queues the surfaces of generated children. A member
  job looks up one member by its `Root`. Both paths use the checked-member
  set to enqueue the winner and retained obligations once. A generated module
  has no written body to open. Its child surface is enqueued when checking
  a full boundary. A single member request in entry mode expands just that member.
  Distinct job kinds let a receiver's surface be checked before someone
  asks for the private definitions of its source.
- **Open a definition.** Register the definition in the dependency graph,
  even if it has no reads. The free `open_part` function returns the reads
  of a written part in binder order. It sends relative and anchored selections
  directly through `LinkContext`. An anchored selection also adds
  an occurrence-specific closure demand. A direct anchored read of
  an outstanding slot still fails at that read. A concrete dependency
  adds a graph edge even if its definition was already scheduled. A
  forwarder adds an edge and a demand for its provider's winning member.
  A selected operand segment discovered during construction adds a
  demand through the same `require_closed` method. Keep the prepared
  reads indexed by declaration, receiver, and part, including empty
  lists for written parts.

Keep the distinction between an operand path and a path in a body.
An operand starts from the binder's lexical head. A public head in a body
starts in its effective receiver. When traversing the latter, record each
selected suffix member with the current access before using its containment
to update access for the rest of the path. This preserves the selection
locations and the point at which a path becomes anchored.

For example, the structural job and the closure request are separate
operations.

```rust
fn check_named_module(
    decl: SourceSite<ModuleBind>,
    builder: &mut ReceiverBuilder,
    context: &mut LinkContext<'_>,
) -> Result<(), LinkError> {
    let expr = builder.bound().module_value(decl);
    let module = builder.resolve_expr(expr, context)?;
    let boundary = match module {
        ModuleMember::Contained(Receiver::Literal(tree)) => Work::Source(tree),
        _ => Work::Surface(module.receiver()),
    };
    context.pending.push(boundary);
    context.schedule_definition(Definition {
        origin: Origin::Written(decl.declaration()),
        receiver: Receiver::Literal(decl.tree),
    });
    Ok(())
}

// On PendingChecks
fn require_closed(&mut self, root: Root, at: At) {
    self.push(Work::Member(root));
    self.demands.push(Demand { root, at });
}
```

A repeat selection still records its exact location, even when its member
has already been queued or expanded. `require_closed` adds a member job and
records the demand while the current receiver lookup continues. The
checker expands the member when its job comes up. When the worklist is empty,
topologically sort the definitions and trace reverse reachability from
assumption readers. Each demand checks the winner and retained contracts
for a path to an outstanding slot. This preserves the difference between
a complete surface and a closed dependency chain. Open definitions elsewhere
can continue to use their assumptions.

### Policy for anonymous operands and providers

Enumerating **written module declarations** restores project coverage for
the hidden-import example. Giving each **anonymous operand** a source or
surface boundary would also check its values in isolation. That can reject
an intermediate composition that an enclosing `over` repairs, a distinction
already covered by `anonymous_intermediate_is_only_checked_at_its_enclosing_boundary`.
Keep the source/surface rules for named results and generated children, and
open helpers from anonymous operands in the effective receivers that use
them. [Boundary tests](../crates/kola-linker/tests/resolution.rs)

For `using`, the provider's full surface is a **project** checking boundary.
**Entry** mode opens the forwarded members it reaches and checks their
dependencies and contracts. In both modes the linker constructs the provider
surface to decide which slots the composition supplies. In the
`provider::unused` example, project checking fails and entry-point
evaluation succeeds. Both fail if `answer` depends on `unused`.

The in-memory provider and workspace use the same link function. A supplied
in-memory file enters the link when requested. Tests that need to open a
specific declaration without validating the whole project use a receiver
builder with a borrowed context. Tests of the published result use
`LinkedProgram::reads`.
The driver tests check the files read for private imports in anonymous
operands and for used and unused provider dependencies. [Opening tests](../crates/kola-linker/src/open.rs) ·
[Demand tests](../crates/kola-driver/tests/demand.rs)
