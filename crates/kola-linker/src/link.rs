//! Register the entry, dispatch checks, and publish the completed link.
//!
//! Project mode seeds file roots and written modules as files are registered.
//! It also checks the provider surface of each reached `using` composition.
//! Entry mode starts with public `main` and follows its dependencies.

use std::sync::Arc;

use kola_bindings::{BoundFile, BoundFileProvider, SourceSite, TreeId};
use kola_collections::Worklist;
use kola_span::{Loc, Report, SourceId};
use kola_tree::node::{ModuleBind, Vis};

use crate::{
    At, Definition, LinkError, LinkedProgram, ModuleMember, Origin, Receiver, Root,
    SourceLinkError, checking::Checking, diagnostic, receiver::ReceiverBuilder,
};

/// Link the public entry point and the definitions and contracts it needs.
pub fn link_entry(
    files: &mut dyn BoundFileProvider,
    entry_file: SourceId,
    report: &mut Report,
) -> Result<LinkedProgram, LinkError> {
    link(files, entry_file, report, LinkMode::Entry)
}

/// Check the entry file and its imports, including the surfaces of `using` providers.
pub fn link_project(
    files: &mut dyn BoundFileProvider,
    entry_file: SourceId,
    report: &mut Report,
) -> Result<LinkedProgram, LinkError> {
    link(files, entry_file, report, LinkMode::Project)
}

/// Checking work that can wait until the current receiver lookup completes.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Work {
    Source(TreeId),
    NamedModule(SourceSite<ModuleBind>),
    Surface(Receiver),
    Member(Root),
    Definition(Definition),
}

#[derive(Clone, Copy)]
enum LinkMode {
    Entry,
    Project,
}

/// Inputs and pending work borrowed during receiver construction and opening.
pub(super) struct LinkContext<'a> {
    files: &'a mut dyn BoundFileProvider,
    report: &'a mut Report,
    mode: LinkMode,
    pending: &'a mut PendingChecks,
}

/// Deduplicates jobs and keeps the separate occurrence of each closure demand.
#[derive(Default)]
struct PendingChecks {
    work: Worklist<Work>,
    demands: Vec<Demand>,
}

impl PendingChecks {
    fn push(&mut self, work: Work) {
        self.work.push(work);
    }

    fn pop(&mut self) -> Option<Work> {
        self.work.pop()
    }

    fn require_closed(&mut self, root: Root, at: At) {
        self.push(Work::Member(root));
        self.demands.push(Demand { root, at });
    }

    fn finish(mut self, main: Option<Root>) -> Vec<Demand> {
        // Prefer a written selection when it explains the same failure.
        if let Some(root) = main {
            self.demands.push(Demand {
                root,
                at: At::Entry,
            });
        }
        self.demands
    }
}

/// A selection whose target must be closed, together with the use that requires it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct Demand {
    pub(super) root: Root,
    pub(super) at: At,
}

impl<'a> LinkContext<'a> {
    fn new(
        files: &'a mut dyn BoundFileProvider,
        report: &'a mut Report,
        mode: LinkMode,
        pending: &'a mut PendingChecks,
    ) -> Self {
        Self {
            files,
            report,
            mode,
            pending,
        }
    }

    /// Request a file, keeping frontend failures distinct from missing sources.
    pub(super) fn bound_file(
        &mut self,
        file: SourceId,
        imported_at: Option<Loc>,
    ) -> Result<Arc<BoundFile>, LinkError> {
        let checkpoint = self.report.checkpoint();
        if let Some(bound) = self.files.bound_file(file, self.report) {
            return Ok(bound);
        }
        Err(if self.report.has_messages_since(checkpoint) {
            LinkError::Frontend
        } else if let Some(loc) = imported_at {
            SourceLinkError::MissingImport { loc, file }.into()
        } else {
            LinkError::MissingEntryFile(file)
        })
    }

    /// Seed written modules even when their anonymous enclosing surface hides them.
    pub(super) fn file_registered(&mut self, root: TreeId, file: &BoundFile) {
        if matches!(self.mode, LinkMode::Project) {
            self.pending.push(Work::Source(root));
            for (tree, bindings) in file.modules() {
                for header in bindings.declarations.modules.values() {
                    self.pending
                        .push(Work::NamedModule(tree.site(header.declaration)));
                }
            }
        }
    }

    pub(super) fn using_provider(&mut self, receiver: Receiver) {
        if matches!(self.mode, LinkMode::Project) {
            self.pending.push(Work::Surface(receiver));
        }
    }

    pub(super) fn schedule_member(&mut self, root: Root) {
        self.pending.push(Work::Member(root));
    }

    /// Queue the member and retain the selection's location even for repeated reads.
    pub(super) fn require_closed(&mut self, root: Root, at: At) {
        self.pending.require_closed(root, at);
    }

    pub(super) fn schedule_definition(&mut self, definition: Definition) {
        self.pending.push(Work::Definition(definition));
    }
}

fn link(
    files: &mut dyn BoundFileProvider,
    file: SourceId,
    report: &mut Report,
    mode: LinkMode,
) -> Result<LinkedProgram, LinkError> {
    let mut builder = ReceiverBuilder::default();
    let mut pending = PendingChecks::default();
    let mut checking = Checking::default();
    let mut context = LinkContext::new(files, report, mode, &mut pending);
    let (entry, main) = check(file, &mut builder, &mut checking, &mut context)?;
    let (bound, receivers) = builder.finish();
    let demands = pending.finish(main);
    let checked = checking.finish(&bound, &receivers, &demands)?;
    Ok(LinkedProgram::new(entry, bound, receivers, checked))
}

/// Seed the entry and drain all checking work discovered during this link.
fn check(
    file: SourceId,
    builder: &mut ReceiverBuilder,
    checking: &mut Checking,
    context: &mut LinkContext<'_>,
) -> Result<(Receiver, Option<Root>), LinkError> {
    let entry = Receiver::Literal(builder.load_file(file, None, context)?);
    let main = entry_member(entry, builder, context.mode)?;
    if let Some(root) = main {
        context.schedule_member(root);
    }
    while let Some(work) = context.pending.pop() {
        match work {
            Work::Source(tree) => check_source(tree, builder, context),
            Work::NamedModule(decl) => check_named_module(decl, builder, context)?,
            Work::Surface(receiver) => {
                let surface = builder
                    .surface(receiver)
                    .expect("checking root has a surface");
                for (&key, member) in surface.members() {
                    checking.expand_member(Root::new(receiver, key), member, context);
                    if let Some(Origin::MergedModule(child)) = member.winner {
                        context.pending.push(Work::Surface(child));
                    }
                }
            }
            Work::Member(root) => {
                let surface = builder
                    .surface(root.receiver)
                    .expect("member has a surface");
                let member = surface
                    .member(root.key)
                    .expect("a root names an existing member");
                checking.expand_member(root, member, context);
            }
            Work::Definition(definition) => {
                checking.open_definition(definition, builder, context)?
            }
        }
    }
    Ok((entry, main))
}

/// Check the entry surface and find its public main slot, if present.
fn entry_member(
    entry: Receiver,
    builder: &ReceiverBuilder,
    mode: LinkMode,
) -> Result<Option<Root>, LinkError> {
    let surface = builder.surface(entry).expect("entry file has a surface");
    let bound = builder.bound();
    let member = bound
        .main_name()
        .map(|name| Root::new(entry, name))
        .and_then(|root| surface.member(root.key).map(|member| (root, member)));
    if (matches!(mode, LinkMode::Project) && !surface.is_complete())
        || member.is_some_and(|(_, member)| member.winner.is_none())
    {
        return Err(SourceLinkError::Incomplete {
            loc: diagnostic::receiver_span(bound, entry),
            receiver: entry,
        }
        .into());
    }
    Ok(member.map(|(root, _)| root))
}

/// Check a source's effective surface and its private declarations.
fn check_source(tree: TreeId, builder: &ReceiverBuilder, context: &mut LinkContext<'_>) {
    let receiver = Receiver::Literal(tree);
    context.pending.push(Work::Surface(receiver));
    let bindings = builder.bound().module(tree).expect("bound source literal");
    for (_, header) in bindings.declarations.iter() {
        if header.visibility == Vis::Private {
            context.schedule_definition(Definition {
                origin: Origin::Written(tree.site(header.declaration)),
                receiver,
            });
        }
    }
}

/// Check a written module's expression and the boundary it establishes.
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

#[cfg(test)]
pub(super) fn with_entry_context<T>(
    files: &mut dyn BoundFileProvider,
    report: &mut Report,
    f: impl FnOnce(&mut LinkContext<'_>) -> T,
) -> T {
    f(&mut LinkContext::new(
        files,
        report,
        LinkMode::Entry,
        &mut PendingChecks::default(),
    ))
}

#[cfg(test)]
mod tests {
    //! Exercise demand collection through construction, opening, and whole-program checking.

    use super::*;
    use kola_binder::fixture::{Project, bind_project};
    use kola_bindings::{BoundModuleExpr, ReferenceId};
    use kola_tree::{
        node::{BinaryExpr, ModuleName, QualifiedExpr, ValueName},
        prelude::Run,
    };

    /// Repeated reads retain separate syntax addresses. Plain operands, unmatched provider
    /// members and an internal child read add no selection demands.
    #[test]
    fn collects_each_selection_with_its_origin() {
        let project = Project::new(
            "test.kl",
            "{ module api = { module child = { x = 1, extra = 2 } },
               module alias = api::child,
               module linked = { x : Num } using alias,
               module openlib = { module backend = { read : Num }, run = backend::read },
               module caller = { run = api::child::x + api::child::x },
               main = caller::run }",
        );
        let (mut bound, context) = bind_project(&project).expect("fixture binds");
        let entry = bound.root(context.entry.unwrap()).unwrap();
        let mut names = context.names;
        let mut report = Report::new();
        let mut builder = ReceiverBuilder::default();
        let mut pending = PendingChecks::default();
        let mut context = LinkContext {
            files: &mut bound,
            report: &mut report,
            mode: LinkMode::Project,
            pending: &mut pending,
        };
        let (_, main) = check(
            entry.file,
            &mut builder,
            &mut Checking::default(),
            &mut context,
        )
        .unwrap();
        let (bound, receivers) = builder.finish();
        let receiver_of = |expr| receivers.prepared_module(expr).unwrap().receiver();
        let declarations = &bound.module(entry).unwrap().declarations;
        let [api, alias, linked] = ["api", "alias", "linked"].map(|name| {
            let header = &declarations.modules[&ModuleName::new(names.intern(name))];
            bound.module_value(entry.site(header.declaration))
        });
        let child = ModuleName::new(names.intern("child"));
        let x = ValueName::new(names.intern("x"));
        let child_root = Root::new(receiver_of(api), child);
        let x_root = Root::new(receiver_of(alias), x);
        let BoundModuleExpr::Path(operand) = bound.module_expr(alias) else {
            panic!("expected an operand path");
        };
        let mut expected = vec![
            Demand {
                root: Root::new(
                    Receiver::Literal(entry),
                    ValueName::new(names.intern("main")),
                ),
                at: At::Entry,
            },
            Demand {
                root: child_root,
                at: At::Segment {
                    path: operand,
                    index: 1,
                },
            },
            Demand {
                root: x_root,
                at: At::Forwarder(Root::new(receiver_of(linked), x)),
            },
        ];

        let caller = declarations.modules[&ModuleName::new(names.intern("caller"))].declaration;
        let expr = bound.module_value(entry.site(caller));
        let BoundModuleExpr::Literal(caller) = bound.module_expr(expr) else {
            panic!("expected caller literal");
        };
        let run = bound.module(caller).unwrap().declarations.values
            [&ValueName::new(names.intern("run"))]
            .declaration;
        let body = run
            .query()
            .project_opt_as::<BinaryExpr, _>(|decl| decl.value)
            .assert_some();
        let (lhs, rhs) = (
            body.project_as::<QualifiedExpr, _>(|expr| expr.lhs)
                .get_row(),
            body.project_as::<QualifiedExpr, _>(|expr| expr.rhs)
                .get_row(),
        )
            .run(bound.tree(caller));
        assert_ne!(lhs.0, rhs.0);
        for (id, expr) in [lhs, rhs] {
            let path = caller.site(expr.module_path.expect("expected a module-qualified read"));
            expected.push(Demand {
                root: child_root,
                at: At::Segment { path, index: 1 },
            });
            expected.push(Demand {
                root: x_root,
                at: At::Terminal(caller.site(ReferenceId::Value(id))),
            });
        }

        let actual = pending.finish(main);
        assert_eq!(actual.len(), expected.len(), "{actual:?}");
        for demand in expected {
            assert!(actual.contains(&demand), "missing {demand:?}");
        }
    }
}
