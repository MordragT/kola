//! Annotate a written declaration with the targets prepared for its effective receiver.

use std::collections::BTreeMap;

use kola_binder::ReferenceId;
use kola_interner::StrInterner;
use kola_print::prelude::*;
use kola_tree::{
    node::{AnyId, AnyName, Bind},
    print::Decorator,
};

use crate::{Definition, Origin, Part, Receiver, ResolvedProgram, Target};

/// Adds contextual target annotations when printing a single written declaration.
/// Use the declaration's source tree and pair this with the binder's decorator
/// to display lexical bindings for locals and builtins.
pub struct LinkDecorator<'a> {
    reads: BTreeMap<ReferenceId, &'a Target>,
    names: &'a StrInterner,
}

impl<'a> LinkDecorator<'a> {
    /// Index the prepared reads of the implementation and annotation in this receiver.
    pub fn new(
        program: &'a ResolvedProgram,
        definition: Definition,
        names: &'a StrInterner,
    ) -> Self {
        let reads = [Part::Implementation, Part::Annotation]
            .into_iter()
            .filter_map(|part| program.reads(definition, part))
            .flatten()
            .map(|(id, target)| (*id, target))
            .collect();
        Self { reads, names }
    }

    /// Render a namespace-qualified key with its source spelling.
    fn name(&self, key: AnyName) -> &str {
        self.names
            .get(*key.as_str_key())
            .unwrap_or("<unknown name>")
    }

    /// Describe the contextual target, including symbolic endpoints in open code.
    fn describe(&self, target: &Target) -> String {
        match target {
            Target::Definition(definition) => {
                let origin = match definition.origin {
                    Origin::Written(site) => {
                        let (kind, id) = match site.node {
                            Bind::Value(id) => ("value", id.id()),
                            Bind::Type(id) => ("type", id.id()),
                            Bind::Module(id) => ("module", id.id()),
                            Bind::ModuleType(id) => ("module type", id.id()),
                            Bind::Error(id) => ("error", id.id()),
                        };
                        format!("{kind} {id} at {} {}", site.tree.file, site.tree.module)
                    }
                    Origin::Forwarded { provider, key } => format!(
                        "forwarded {} from {}",
                        self.name(key),
                        receiver_label(provider)
                    ),
                };
                format!("{origin} in {}", receiver_label(definition.receiver))
            }
            Target::Module(receiver) => format!("module operand to {}", receiver_label(*receiver)),
            Target::Assumption { receiver, key } => format!(
                "assumption {} in {}",
                self.name(*key),
                receiver_label(*receiver)
            ),
            Target::Projection {
                receiver,
                head,
                remaining,
            } => {
                let path = std::iter::once(self.name((*head).into()))
                    .chain(remaining.iter().map(|&name| self.name(name)))
                    .collect::<Vec<_>>()
                    .join("::");
                format!("projection {path} in {}", receiver_label(*receiver))
            }
        }
    }
}

impl<'a> Decorator<'a> for LinkDecorator<'_> {
    fn decorate(&self, notation: Notation<'a>, id: AnyId, arena: &'a Bump) -> Notation<'a> {
        let reference = match id {
            AnyId::QualifiedExpr(id) => ReferenceId::Value(id),
            AnyId::QualifiedType(id) => ReferenceId::Type(id),
            AnyId::QualifiedModuleType(id) => ReferenceId::ModuleType(id),
            AnyId::ModuleExpr(id) => ReferenceId::Operand(id),
            _ => return notation,
        };
        let Some(target) = self.reads.get(&reference) else {
            return notation;
        };
        let label = self.describe(target).display_in(arena);
        let inline = [notation.clone(), arena.notate(" @ "), label.clone()]
            .concat_in(arena)
            .flatten(arena);
        let wrapped = [notation, arena.newline(), arena.notate("@ "), label]
            .concat_in(arena)
            .indent(arena);
        inline.or(wrapped, arena)
    }
}

/// Identify a literal or composition without relying on aliases for its name.
fn receiver_label(receiver: Receiver) -> String {
    match receiver {
        Receiver::Literal(tree) => format!("{} {}", tree.file, tree.module),
        Receiver::Composition(site) => format!(
            "{} {} composition {}",
            site.tree.file,
            site.tree.module,
            site.node.id()
        ),
    }
}
