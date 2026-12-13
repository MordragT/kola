//! Interpret the binder's recorded occurrences under a particular receiver.
//!
//! Opening reads the bound program and finds or constructs the receiver. It returns the
//! target of each occurrence and queues the checks discovered along qualified paths.
//! A relative path through contained children can end at an assumed value.
//! An anchored path requires a winner and records a demand so checking can
//! verify that the winner and retained contracts reach no outstanding values.

use crate::{
    At, LinkError, LinkQueryError, ModuleMember, Origin, Receiver, Root, SourceLinkError,
    diagnostic, link::LinkContext, receiver::ReceiverBuilder,
};
use kola_bindings::{
    BoundProgram, BoundType, BoundValue, DeclarationReferences, DeclarationSite, ModuleBindings,
    ModuleHead, PathSegment, ReferenceId, SourceSite, TreeId, TreeSite,
};
use kola_tree::{node::*, prelude::*};

/// A written part of a declaration with its own reference list.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Part {
    /// The body of a value, type, or module definition.
    Implementation,
    /// A value contract or a concrete value's written type annotation.
    Annotation,
}

impl Part {
    /// Enumerate written parts, including parts with zero bound reads.
    pub(super) fn written_at(bound: &BoundProgram, site: DeclarationSite) -> [Option<Self>; 2] {
        let (body, annotation) = match site.node {
            Bind::Value(id) => {
                let decl = bound.node(site.tree.site(id));
                (decl.value.is_some(), decl.ty_scheme.is_some())
            }
            Bind::Type(_) | Bind::Module(_) => (true, false),
            Bind::Error(_) => unreachable!("a bound declaration header identifies valid syntax"),
        };
        [
            body.then_some(Self::Implementation),
            annotation.then_some(Self::Annotation),
        ]
    }

    fn references(self, lists: &DeclarationReferences) -> &[ReferenceId] {
        match self {
            Self::Implementation => &lists.implementation,
            Self::Annotation => &lists.annotation,
        }
    }
}

/// A provision or retained contract paired with the receiver for its public reads.
///
/// The same written origin can be checked in several receivers, producing a
/// separate definition for each.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Definition {
    pub origin: Origin,
    pub receiver: Receiver,
}

/// What one module-relevant occurrence denotes in its incoming receiver.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Target {
    /// A resolved public winner or private declaration.
    Definition(Definition),
    /// A module operand's receiver, fixed during construction.
    Module(Receiver),
    /// An outstanding value whose contract supplies the type of an internal read.
    Assumption { receiver: Receiver, key: AnyName },
}

impl Target {
    /// Pair the fixed lexical declaration with the receiver of the calling body.
    fn private<T>(site: SourceSite<T>, receiver: Receiver) -> Self
    where
        Bind: From<Id<T>>,
    {
        Self::Definition(Definition {
            origin: Origin::Written(site.declaration()),
            receiver,
        })
    }
}

/// Whether selection can still use the incoming receiver's contained children.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Access {
    Relative,
    Anchored,
}

impl Access {
    /// A contained child preserves the current access. An alias or import anchors it.
    fn then(self, member: ModuleMember) -> Self {
        match member {
            ModuleMember::Contained(_) => self,
            ModuleMember::Anchored(_) => Self::Anchored,
        }
    }
}

/// Return the occurrence targets in binder order and queue any checks they require.
pub(super) fn open_part(
    builder: &mut ReceiverBuilder,
    context: &mut LinkContext<'_>,
    site: DeclarationSite,
    receiver: Receiver,
    part: Part,
) -> Result<Vec<(ReferenceId, Target)>, LinkError> {
    if builder.surface(receiver).is_none() {
        return Err(LinkQueryError::UnknownReceiver(receiver).into());
    }

    let file = builder
        .bound()
        .file(site.tree.file)
        .cloned()
        .ok_or(LinkQueryError::UnknownDeclaration(site))?;
    let bindings = file
        .module(site.tree.module)
        .ok_or(LinkQueryError::UnknownDeclaration(site))?;
    let lists = bindings
        .declaration_references(site.node)
        .ok_or(LinkQueryError::UnknownDeclaration(site))?;
    part.references(lists)
        .iter()
        .map(|&id| {
            let target = read(builder, context, bindings, site.tree, receiver, id)?;
            Ok((id, target))
        })
        .collect()
}

/// Dispatch through the binder's typed tables. Locals and builtins already
/// have their final lexical answers and never appear in these lists.
fn read(
    builder: &mut ReceiverBuilder,
    context: &mut LinkContext<'_>,
    bindings: &ModuleBindings,
    tree: TreeId,
    receiver: Receiver,
    id: ReferenceId,
) -> Result<Target, LinkError> {
    let occurrence = tree.site(id);
    match id {
        ReferenceId::Value(id) => match *bindings.value_reference(id).expect("recorded value") {
            BoundValue::Public(name) => {
                relative(builder, context, receiver, name.into(), occurrence)
            }
            BoundValue::Private(decl) => Ok(Target::private(decl, receiver)),
            BoundValue::Qualified(s) => select(
                builder,
                context,
                receiver,
                tree.site(s.path),
                AnyName::Value(s.name),
                occurrence,
            ),
            BoundValue::Local(_) | BoundValue::Builtin(_) => {
                unreachable!("lexical value in module reference list")
            }
        },
        ReferenceId::Type(id) => match *bindings.type_reference(id).expect("recorded type") {
            BoundType::Public(name) => {
                relative(builder, context, receiver, name.into(), occurrence)
            }
            BoundType::Private(decl) => Ok(Target::private(decl, receiver)),
            BoundType::Qualified(s) => select(
                builder,
                context,
                receiver,
                tree.site(s.path),
                AnyName::Type(s.name),
                occurrence,
            ),
            BoundType::Local(_) | BoundType::Builtin(_) => {
                unreachable!("lexical type in module reference list")
            }
        },
        ReferenceId::Operand(id) => builder
            .resolve_expr(tree.site(id), context)
            .map(|module| Target::Module(module.receiver())),
    }
}

fn relative(
    builder: &ReceiverBuilder,
    context: &mut LinkContext<'_>,
    receiver: Receiver,
    key: AnyName,
    occurrence: TreeSite<ReferenceId>,
) -> Result<Target, LinkError> {
    let at = At::Terminal(occurrence);
    let target = lookup(builder, Root::new(receiver, key), at)?;
    context.schedule_member(Root::new(receiver, key));
    Ok(target)
}

/// Resolve a qualified path and record the checking work for its selected members.
/// A lexical head, alias, import, or parent step anchors the remaining path.
fn select(
    builder: &mut ReceiverBuilder,
    context: &mut LinkContext<'_>,
    incoming: Receiver,
    path: SourceSite<ModulePath>,
    key: AnyName,
    occurrence: TreeSite<ReferenceId>,
) -> Result<Target, LinkError> {
    let head_at = At::Segment { path, index: 0 };
    let head = match builder.bound().path_head(path) {
        ModuleHead::Public(name) => builder.select_module(incoming, name, head_at, context)?,
        ModuleHead::Private(decl) => {
            let expr = builder.bound().module_value(decl);
            builder.resolve_expr(expr, context)?
        }
        ModuleHead::Lexical(decl) => {
            let expr = builder.bound().module_value(decl);
            ModuleMember::Anchored(builder.resolve_expr(expr, context)?.receiver())
        }
        ModuleHead::Super(parent) => ModuleMember::Anchored(Receiver::Literal(parent)),
        ModuleHead::FileParent => ModuleMember::Anchored(
            Receiver::Literal(path.tree)
                .parent(builder.bound())
                .map_err(|error| error.at_selection(builder.bound(), head_at))?,
        ),
    };
    let mut receiver = head.receiver();
    let mut access = Access::Relative.then(head);

    for index in 1..builder.bound().path_len(path) {
        receiver = match builder.bound().path_segment(path, index) {
            PathSegment::Parent => {
                access = Access::Anchored;
                receiver.parent(builder.bound()).map_err(|error| {
                    error.at_selection(builder.bound(), At::Segment { path, index })
                })?
            }
            PathSegment::Member(name) => {
                let at = At::Segment { path, index };
                let module = builder.select_module(receiver, name, at, context)?;
                record_selection(context, Root::new(receiver, name), access, at);
                access = access.then(module);
                module.receiver()
            }
        };
    }

    let at = At::Terminal(occurrence);
    let target = lookup(builder, Root::new(receiver, key), at)?;
    if let Target::Assumption { receiver, key } = target
        && access == Access::Anchored
    {
        return Err(SourceLinkError::SelectsOutstanding {
            loc: diagnostic::occurrence(builder.bound(), occurrence),
            at,
            receiver,
            key,
        }
        .into());
    }
    record_selection(context, Root::new(receiver, key), access, at);
    Ok(target)
}

fn record_selection(context: &mut LinkContext<'_>, root: Root, access: Access, at: At) {
    match access {
        Access::Relative => context.schedule_member(root),
        Access::Anchored => context.require_closed(root, at),
    }
}

fn lookup(builder: &ReceiverBuilder, root: Root, at: At) -> Result<Target, LinkError> {
    builder
        .surface(root.receiver)
        .ok_or(LinkQueryError::UnknownReceiver(root.receiver))
        .and_then(|surface| surface.lookup_target(root.receiver, root.key))
        .map_err(|error| error.at_selection(builder.bound(), at))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{ExprSite, link::with_entry_context};
    use kola_binder::fixture::{Project, bind_project};
    use kola_interner::StrInterner;
    use kola_span::Report;

    /// Load the source so a test can open a part without checking the whole project.
    fn with_file(
        source: &str,
        test: impl FnOnce(&mut ReceiverBuilder, &mut LinkContext<'_>, TreeId, &mut StrInterner),
    ) {
        let (mut bound, mut fixture) =
            bind_project(&Project::new("test.kl", source)).expect("fixture binds");
        let mut report = Report::new();
        with_entry_context(&mut bound, &mut report, |context| {
            let mut builder = ReceiverBuilder::default();
            let entry = builder
                .load_file(fixture.entry.unwrap(), None, context)
                .expect("fixture loads");
            test(&mut builder, context, entry, &mut fixture.names);
        });
    }

    fn module_expr_site(bound: &BoundProgram, tree: TreeId, name: ModuleName) -> ExprSite {
        let declaration = bound.module(tree).unwrap().declarations.modules[&name].declaration;
        bound.module_value(tree.site(declaration))
    }

    /// The inherited private helper keeps its origin. Opening its public read
    /// selects a different declaration under the override, using the same occurrence ID.
    #[test]
    fn inherited_private_helper_carries_the_receiver() {
        with_file(
            "{
            module dev = { x = 2 } over { run = helper, private helper = x, x = 1 }
        }",
            |builder, context, entry, names| {
                let expr =
                    module_expr_site(builder.bound(), entry, ModuleName::new(names.intern("dev")));
                let dev = builder.resolve_expr(expr, context).unwrap().receiver();
                let run = AnyName::Value(ValueName::new(names.intern("run")));
                let Origin::Written(run) = builder
                    .surface(dev)
                    .unwrap()
                    .member(run)
                    .unwrap()
                    .winner
                    .unwrap()
                else {
                    panic!("expected inherited declaration");
                };
                let base = Receiver::Literal(run.tree);
                let mut open_helper = |receiver| {
                    let run_reads =
                        open_part(builder, context, run, receiver, Part::Implementation).unwrap();
                    let [
                        (
                            _,
                            Target::Definition(Definition {
                                origin: Origin::Written(helper),
                                receiver: incoming,
                            }),
                        ),
                    ] = run_reads[..]
                    else {
                        panic!("expected private helper");
                    };
                    assert_eq!(incoming, receiver);
                    let helper_reads =
                        open_part(builder, context, helper, incoming, Part::Implementation)
                            .unwrap();
                    let [(id, Target::Definition(target))] = helper_reads[..] else {
                        panic!("expected public read")
                    };
                    (helper, id, target)
                };

                let (helper, id, original) = open_helper(base);
                let (inherited, same_id, replacement) = open_helper(dev);
                assert_eq!((helper, id), (inherited, same_id));
                assert_eq!((original.receiver, replacement.receiver), (base, dev));
                assert_ne!(original.origin, replacement.origin);
            },
        );
    }

    /// A qualified read can select a provided field from an open module. Private fields stay hidden.
    #[test]
    fn concrete_reads_select_public_winners_in_open_modules() {
        with_file(
            "{
            module api = { module child = { n = 1, missing : Num }, private hidden = 1 },
            a = api::child::n, b = api::hidden,
        }",
            |builder, context, entry, names| {
                let root = Receiver::Literal(entry);
                let mut read = |name| {
                    let header = builder.bound().module(entry).unwrap().declarations.values[&name];
                    open_part(
                        builder,
                        context,
                        entry.site(Bind::Value(header.declaration)),
                        root,
                        Part::Implementation,
                    )
                };
                assert!(matches!(
                    read(ValueName::new(names.intern("a"))),
                    Ok(ref reads) if matches!(reads.as_slice(), [(_, Target::Definition(_))])
                ));
                assert!(matches!(
                    read(ValueName::new(names.intern("b"))),
                    Err(LinkError::Source(SourceLinkError::SelectsMissing {
                        at: At::Terminal(_),
                        key: AnyName::Value(_),
                        ..
                    }))
                ));
            },
        );
    }

    /// Both missing intermediate and outstanding final segments identify the written use.
    #[test]
    fn qualified_reads_report_failed_segments() {
        with_file(
            "{ module api = { ready = 1, required : Num },
               module caller = { via = api::child::n, direct = api::ready + api::required } }",
            |builder, context, entry, names| {
                let api =
                    module_expr_site(builder.bound(), entry, ModuleName::new(names.intern("api")));
                let receiver = builder.resolve_expr(api, context).unwrap().receiver();
                let caller = module_expr_site(
                    builder.bound(),
                    entry,
                    ModuleName::new(names.intern("caller")),
                );
                let Receiver::Literal(caller) =
                    builder.resolve_expr(caller, context).unwrap().receiver()
                else {
                    panic!("expected literal caller");
                };
                let site_for = |name| {
                    let header = builder.bound().module(caller).unwrap().declarations.values[&name];
                    caller.site(Bind::Value(header.declaration))
                };
                let direct = site_for(ValueName::new(names.intern("direct")));
                let via = site_for(ValueName::new(names.intern("via")));
                let reads = &builder
                    .bound()
                    .declaration_references(direct)
                    .unwrap()
                    .implementation;
                let [_, second] = reads.as_slice() else {
                    panic!("expected two qualified reads")
                };
                let second = caller.site(*second);
                assert!(matches!(
                    open_part(builder, context, direct, Receiver::Literal(caller), Part::Implementation),
                    Err(LinkError::Source(SourceLinkError::SelectsOutstanding {
                        at: At::Terminal(site), receiver: actual, key, ..
                    })) if site == second && actual == receiver
                        && key == ValueName::new(names.intern("required")).into()
                ));

                let reads = &builder
                    .bound()
                    .declaration_references(via)
                    .unwrap()
                    .implementation;
                let [ReferenceId::Value(id)] = reads.as_slice() else {
                    panic!("expected a qualified value");
                };
                let path = caller.site(builder.bound().node(caller.site(*id)).module_path.unwrap());
                assert!(matches!(
                    open_part(builder, context, via, Receiver::Literal(caller), Part::Implementation),
                    Err(LinkError::Source(SourceLinkError::SelectsMissing {
                        at: At::Segment { path: actual_path, index: 1 }, receiver: actual, key, ..
                    })) if actual_path == path && actual == receiver
                        && key == ModuleName::new(names.intern("child")).into()
                ));
            },
        );
    }
}
