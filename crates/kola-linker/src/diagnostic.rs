//! Format linker failures and locate source addresses when constructing them.

use kola_bindings::{BoundProgram, DeclarationSite, ReferenceId, SourceSite, TreeSite};
use kola_interner::StrInterner;
use kola_span::{Diagnostic, Issue, Loc, Report, SourceId};
use kola_tree::{
    node::{AnyName, Bind, ModuleMergeExpr, ModuleName},
    prelude::*,
};

use crate::{At, Definition, ExprSite, OpenDependency, Origin, Receiver, Root};

/// A failure during file preparation, linking, or a query.
#[derive(Debug, PartialEq, Eq)]
pub enum LinkError {
    Source(SourceLinkError),
    Query(LinkQueryError),
    MissingEntryFile(SourceId),
    /// The file provider already added the failure to the shared report.
    Frontend,
}

/// A module query that could not be answered for the supplied address.
#[derive(Debug, PartialEq, Eq)]
pub enum LinkQueryError {
    MissingMember(Receiver, AnyName),
    Outstanding(Receiver, AnyName),
    NoLexicalParent(Receiver),
    UnknownDeclaration(DeclarationSite),
    UnknownReceiver(Receiver),
    ReceiverNotPrepared(ExprSite),
}

/// A linking failure with a source location and structured diagnostic context.
#[derive(Debug, PartialEq, Eq)]
pub enum SourceLinkError {
    MissingImport {
        loc: Loc,
        file: SourceId,
    },
    InvalidModuleExpression {
        loc: Loc,
    },
    Conflict {
        loc: Loc,
        key: AnyName,
        provisions: [(Origin, Loc); 2],
    },
    ModuleCycle {
        loc: Loc,
        path: Vec<ExprSite>,
        related: Vec<Loc>,
    },
    DeepMergeCycle {
        loc: Loc,
        merge: SourceSite<ModuleMergeExpr>,
        path: Vec<ModuleName>,
        /// Ordered operand pairs on the cycle, with the first repeated at the end.
        pairs: Vec<(Receiver, Receiver)>,
    },
    NestedConflict {
        merge: SourceSite<ModuleMergeExpr>,
        path: Vec<ModuleName>,
        conflict: Box<SourceLinkError>,
    },
    SelectsNoLexicalParent {
        loc: Loc,
        at: At,
        receiver: Receiver,
    },
    SelectsMissing {
        loc: Loc,
        at: At,
        receiver: Receiver,
        key: AnyName,
    },
    /// The selected slot has no winner.
    SelectsOutstanding {
        loc: Loc,
        at: At,
        receiver: Receiver,
        key: AnyName,
    },
    /// The selected winner or a retained contract depends on an outstanding value.
    SelectsOpenMember {
        loc: Loc,
        at: At,
        selected: Root,
        cause: Box<OpenDependency>,
        read_loc: Loc,
    },
    DependencyCycle {
        loc: Loc,
        path: Vec<Definition>,
        related: Vec<Loc>,
    },
    Incomplete {
        loc: Loc,
        receiver: Receiver,
    },
}

impl From<SourceLinkError> for LinkError {
    fn from(error: SourceLinkError) -> Self {
        Self::Source(error)
    }
}

impl From<LinkQueryError> for LinkError {
    fn from(error: LinkQueryError) -> Self {
        Self::Query(error)
    }
}

impl LinkQueryError {
    /// Turn a failed lookup along a path into a source error at the selecting occurrence.
    pub(super) fn at_selection(self, bound: &BoundProgram, at: At) -> LinkError {
        let loc = || selection(bound, at);
        match self {
            Self::MissingMember(receiver, key) => SourceLinkError::SelectsMissing {
                loc: loc(),
                at,
                receiver,
                key,
            }
            .into(),
            Self::Outstanding(receiver, key) => SourceLinkError::SelectsOutstanding {
                loc: loc(),
                at,
                receiver,
                key,
            }
            .into(),
            Self::NoLexicalParent(receiver) => SourceLinkError::SelectsNoLexicalParent {
                loc: loc(),
                at,
                receiver,
            }
            .into(),
            other => other.into(),
        }
    }
}

impl LinkError {
    /// Add the child step through which this written merge reached a failure.
    pub(super) fn within_merge(self, site: SourceSite<ModuleMergeExpr>, name: ModuleName) -> Self {
        let Self::Source(mut error) = self else {
            return self;
        };
        match &mut error {
            SourceLinkError::DeepMergeCycle { merge, path, .. }
            | SourceLinkError::NestedConflict { merge, path, .. }
                if *merge == site =>
            {
                path.insert(0, name);
            }
            SourceLinkError::Conflict { .. } => {
                error = SourceLinkError::NestedConflict {
                    merge: site,
                    path: vec![name],
                    conflict: Box::new(error),
                };
            }
            _ => {}
        }
        error.into()
    }

    /// Append this failure to the report unless the file provider already reported it.
    pub fn report(self, names: &StrInterner, report: &mut Report) {
        let message = match self {
            Self::Source(error) => {
                report.add_diagnostic(error.into_diagnostic(names));
                return;
            }
            Self::Frontend => return,
            Self::MissingEntryFile(_) => "The linker could not find the entry file",
            Self::Query(error) => match error {
                LinkQueryError::UnknownDeclaration(_) => {
                    "The linker could not find a bound declaration"
                }
                LinkQueryError::UnknownReceiver(_) => "The linker could not find a module receiver",
                LinkQueryError::ReceiverNotPrepared(_) => {
                    "The module expression has no prepared receiver"
                }
                LinkQueryError::MissingMember(..) => "Module has no such public member",
                LinkQueryError::Outstanding(..) => "Module member has no winner",
                LinkQueryError::NoLexicalParent(_) => "Module has no lexical parent",
            },
        };
        report.add_issue(Issue::error(message, 0));
    }
}

impl SourceLinkError {
    /// Format an error using only its saved locations and the name interner.
    pub fn into_diagnostic(self, names: &StrInterner) -> Diagnostic {
        let name = |key: AnyName| names.get(*key.as_str_key()).unwrap_or("<unknown name>");
        match self {
            Self::MissingImport { loc, .. } => {
                Diagnostic::error(loc, "Imported file was not loaded")
            }
            Self::InvalidModuleExpression { loc } => {
                Diagnostic::error(loc, "Cannot link an invalid module expression")
            }
            Self::SelectsMissing { loc, key, .. } => Diagnostic::error(
                loc,
                format!("Module has no public member named `{}`", name(key)),
            ),
            Self::SelectsOutstanding { loc, key, .. } => Diagnostic::error(
                loc,
                format!("Cannot select outstanding member `{}`", name(key)),
            ),
            Self::SelectsOpenMember {
                loc,
                selected,
                cause,
                read_loc,
                ..
            } => Diagnostic::error(
                loc,
                format!(
                    "Cannot select `{}` because it depends on outstanding member `{}`",
                    name(selected.key),
                    name(cause.outstanding.key)
                ),
            )
            .with_trace_element(read_loc, "Outstanding member read here"),
            Self::SelectsNoLexicalParent { loc, .. } => {
                Diagnostic::error(loc, "Module has no lexical parent")
            }
            Self::Conflict {
                loc,
                key,
                provisions,
            } => Diagnostic::error(loc, format!("Conflicting definitions for `{}`", name(key)))
                .with_trace(provisions.map(|(_, loc)| ("Conflicting provision".to_owned(), loc))),
            Self::NestedConflict { path, conflict, .. } => {
                let child = path
                    .into_iter()
                    .map(|step| name(step.into()))
                    .collect::<Vec<_>>()
                    .join("::");
                conflict
                    .into_diagnostic(names)
                    .with_note(format!("While merging child `{child}`"))
            }
            Self::DeepMergeCycle { loc, path, .. } => {
                let child = path
                    .into_iter()
                    .map(|step| name(step.into()))
                    .collect::<Vec<_>>()
                    .join("::");
                Diagnostic::error(loc, format!("Recursive merge cycle through `{child}`"))
            }
            Self::ModuleCycle { loc, related, .. } => {
                Diagnostic::error(loc, "Module construction cycle").with_trace(
                    related
                        .into_iter()
                        .map(|loc| ("Also in this cycle".to_owned(), loc)),
                )
            }
            Self::DependencyCycle { loc, related, .. } => {
                Diagnostic::error(loc, "Definition dependency cycle").with_trace(
                    related
                        .into_iter()
                        .map(|loc| ("Also in this cycle".to_owned(), loc)),
                )
            }
            Self::Incomplete { loc, .. } => {
                Diagnostic::error(loc, "Entry module has outstanding members")
            }
        }
    }
}

/// Resolve the location saved for a qualified or implicit selection.
pub(super) fn selection(bound: &BoundProgram, at: At) -> Loc {
    match at {
        At::Segment { path, index } => {
            let tree = bound.tree(path.tree);
            let name = tree.get_slice(tree.get(path.node).0)[index];
            *tree.get_span(name)
        }
        At::Terminal(site) => occurrence(bound, site),
        At::Forwarder(root) => receiver_span(bound, root.receiver),
        At::Entry => unreachable!("entry demands use the entry declaration as their fallback"),
    }
}

/// Point to the terminal name of a qualified read.
pub(super) fn occurrence(bound: &BoundProgram, site: TreeSite<ReferenceId>) -> Loc {
    let tree = bound.tree(site.tree);
    match site.node {
        ReferenceId::Value(id) => *tree.get_span(tree.get(id).source),
        ReferenceId::Type(id) => *tree.get_span(tree.get(id).ty),
        ReferenceId::Operand(id) => *tree.get_span(id),
    }
}

/// Locate the source or composition that supplied a winner.
pub(super) fn origin(bound: &BoundProgram, origin: Origin) -> Loc {
    match origin {
        Origin::Written(DeclarationSite { tree, node }) => {
            let tree = bound.tree(tree);
            match node {
                Bind::Value(id) => *tree.get_span(id),
                Bind::Type(id) => *tree.get_span(id),
                Bind::Module(id) => *tree.get_span(id),
                Bind::Error(id) => *tree.get_span(id),
            }
        }
        Origin::Forwarded { provider, .. } => receiver_span(bound, provider),
        Origin::MergedModule(receiver) => receiver_span(bound, receiver),
    }
}

/// Use the literal body or written merge for a receiver without an occurrence.
pub(super) fn receiver_span(bound: &BoundProgram, receiver: Receiver) -> Loc {
    match receiver {
        Receiver::Literal(id) => {
            let tree = bound.tree(id);
            *tree.get_span(tree.root_id())
        }
        Receiver::Composition(site) | Receiver::Nested { merge: site, .. } => {
            *bound.tree(site.tree).get_span(site.node)
        }
    }
}
