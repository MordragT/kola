//! Annotate a written declaration with the targets prepared for its effective receiver.

use std::{collections::BTreeMap, path::Path};

use kola_bindings::{ReferenceId, TreeId};
use kola_interner::StrInterner;
use kola_print::prelude::*;
use kola_span::SourcePaths;
use kola_tree::{
    node::{AnyId, AnyName, Bind},
    print::Decorator,
};

use crate::{Definition, LinkedProgram, Origin, Part, Receiver, Target};

/// Adds contextual target annotations when printing a single written declaration.
/// Use the declaration's source tree and pair this with the binder's decorator
/// to display lexical bindings for locals and builtins.
pub struct LinkDecorator<'a> {
    tree: Option<TreeId>,
    receiver: Receiver,
    reads: BTreeMap<ReferenceId, &'a Target>,
    names: &'a StrInterner,
    paths: &'a SourcePaths,
    base: Option<&'a Path>,
}

impl<'a> LinkDecorator<'a> {
    /// Index the prepared reads of the implementation and annotation in this receiver.
    pub fn new(
        program: &'a LinkedProgram,
        definition: Definition,
        names: &'a StrInterner,
        paths: &'a SourcePaths,
        base: Option<&'a Path>,
    ) -> Self {
        let tree = match definition.origin {
            Origin::Written(site) => Some(site.tree),
            _ => None,
        };
        let reads = [Part::Implementation, Part::Annotation]
            .into_iter()
            .filter_map(|part| program.reads(definition, part))
            .flatten()
            .map(|(id, target)| (*id, target))
            .collect();
        Self {
            tree,
            receiver: definition.receiver,
            reads,
            names,
            paths,
            base,
        }
    }

    /// Describe the contextual target, including symbolic endpoints in open code.
    fn describe(&self, target: &Target) -> (&'static str, String) {
        match target {
            Target::Definition(definition) => {
                let (tag, mut label, implied_receiver) = match definition.origin {
                    Origin::Written(site) => {
                        let (kind, id) = match site.node {
                            Bind::Value(id) => ("$value", id.id()),
                            Bind::Type(id) => ("$type", id.id()),
                            Bind::Module(id) => ("$module", id.id()),
                            Bind::Error(id) => ("$error", id.id()),
                        };
                        let label = if self.tree == Some(site.tree) {
                            format!("#{id}")
                        } else {
                            format!("{}#{id}", tree_label(self.paths, self.base, site.tree))
                        };
                        (kind, label, Receiver::Literal(site.tree))
                    }
                    Origin::Forwarded { provider, key } => (
                        "$forward",
                        format!(
                            "{} from {}",
                            name(self.names, key),
                            receiver_label(self.paths, self.base, provider)
                        ),
                        self.receiver,
                    ),
                    Origin::MergedModule(child) => (
                        "$merged",
                        receiver_label(self.paths, self.base, child),
                        self.receiver,
                    ),
                };
                if definition.receiver != implied_receiver {
                    label.push_str(&format!(
                        " in {}",
                        receiver_label(self.paths, self.base, definition.receiver)
                    ));
                }
                (tag, label)
            }
            Target::Module(receiver) => {
                ("$module", receiver_label(self.paths, self.base, *receiver))
            }
            Target::Assumption { receiver, key } => {
                let mut label = name(self.names, *key).to_owned();
                if *receiver != self.receiver {
                    label.push_str(&format!(
                        " in {}",
                        receiver_label(self.paths, self.base, *receiver)
                    ));
                }
                ("$requires", label)
            }
        }
    }
}

impl<'a> Decorator<'a> for LinkDecorator<'_> {
    fn decorate(&self, notation: Notation<'a>, id: AnyId, arena: &'a Bump) -> Notation<'a> {
        let reference = match id {
            AnyId::QualifiedExpr(id) => ReferenceId::Value(id),
            AnyId::QualifiedType(id) => ReferenceId::Type(id),
            AnyId::ModuleExpr(id) => ReferenceId::Operand(id),
            _ => return notation,
        };
        let Some(target) = self.reads.get(&reference) else {
            return notation;
        };
        let (tag, target) = self.describe(target);
        let label = [
            tag.cyan().display_in(arena),
            arena.just(' '),
            target.display_in(arena),
        ]
        .concat_in(arena);
        let inline = [notation.clone(), arena.just(' '), label.clone()]
            .concat_in(arena)
            .flatten(arena);
        let wrapped = [notation, arena.newline(), label]
            .concat_in(arena)
            .indent(arena);
        inline.or(wrapped, arena)
    }
}

/// Show the written name and location, including a distinct effective receiver.
pub fn declaration_label(
    program: &LinkedProgram,
    definition: Definition,
    names: &StrInterner,
    paths: &SourcePaths,
    base: Option<&Path>,
) -> Option<String> {
    let Origin::Written(site) = definition.origin else {
        return None;
    };
    let tree = program.bound().tree(site.tree);
    let name = match site.node {
        Bind::Value(id) => name(names, (*tree.get(tree.get(id).name)).into()),
        Bind::Type(id) => name(names, (*tree.get(tree.get(id).name)).into()),
        Bind::Module(id) => name(names, (*tree.get(tree.get(id).name)).into()),
        Bind::Error(_) => "<error>",
    };
    let mut label = format!("{name}  {}", tree_label(paths, base, site.tree));
    if definition.receiver != Receiver::Literal(site.tree) {
        label.push_str(&format!(
            " in {}",
            receiver_label(paths, base, definition.receiver)
        ));
    }
    Some(label)
}

/// Render a namespace-qualified key with its source spelling.
fn name(names: &StrInterner, key: AnyName) -> &str {
    names.get(*key.as_str_key()).unwrap_or("<unknown name>")
}

fn tree_label(paths: &SourcePaths, base: Option<&Path>, tree: TreeId) -> String {
    format!(
        "{}[{}]",
        paths.display_path(tree.file, base).display(),
        tree.module
    )
}

/// Label a receiver by its construction site and, for a generated child, its ID.
fn receiver_label(paths: &SourcePaths, base: Option<&Path>, receiver: Receiver) -> String {
    match receiver {
        Receiver::Literal(tree) => tree_label(paths, base, tree),
        Receiver::Composition(site) => {
            format!(
                "{} merge #{}",
                tree_label(paths, base, site.tree),
                site.node.id()
            )
        }
        Receiver::Nested { merge, id } => format!(
            "{} merge #{} child #{id}",
            tree_label(paths, base, merge.tree),
            merge.node.id(),
        ),
    }
}
