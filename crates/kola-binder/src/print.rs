//! Annotate a source tree with the binder's lexical decisions.

use kola_print::prelude::*;
use kola_tree::{node::AnyId, print::Decorator};

use crate::{BoundType, BoundValue, ModuleBindings, ModuleHead, SourceSite};

/// Adds binding annotations to one source tree. Compose it with other tree
/// decorators to display later phases alongside the lexical bindings.
pub struct BindingDecorator<'a>(pub &'a ModuleBindings);

impl<'a> Decorator<'a> for BindingDecorator<'a> {
    fn decorate(&self, notation: Notation<'a>, id: AnyId, arena: &'a Bump) -> Notation<'a> {
        let binding = match id {
            AnyId::QualifiedExpr(id) => self.0.value_reference(id).map(|binding| match binding {
                BoundValue::Local(site) => ("@local", Some(format!("#{}", site.node.id()))),
                BoundValue::Builtin(builtin) => ("@builtin", Some(builtin.to_string())),
                BoundValue::Private(site) => ("@private", Some(format!("#{}", site.node.id()))),
                BoundValue::Public(_) => ("@public", None),
                BoundValue::Qualified(_) => ("@qualified", None),
            }),
            AnyId::QualifiedType(id) => self.0.type_reference(id).map(|binding| match binding {
                BoundType::Local(site) => ("@type-param", Some(format!("#{}", site.node.id()))),
                BoundType::Builtin(builtin) => ("@builtin", Some(builtin.to_string())),
                BoundType::Private(site) => ("@private", Some(format!("#{}", site.node.id()))),
                BoundType::Public(_) => ("@public", None),
                BoundType::Qualified(_) => ("@qualified", None),
            }),
            AnyId::ModulePath(id) => self.0.module_path(id).map(|head| match head {
                ModuleHead::Public(_) => ("@public", None),
                ModuleHead::Private(site) => ("@private", Some(format!("#{}", site.node.id()))),
                ModuleHead::Lexical(site) => ("@module", Some(site_label(*site))),
                ModuleHead::FileParent => ("@parent", None),
                ModuleHead::Super(tree) => {
                    ("@parent", Some(format!("{}/{}", tree.file, tree.module)))
                }
            }),
            AnyId::TypeName(id) => self
                .0
                .row_variable(id)
                .map(|site| ("@row-param", Some(format!("#{}", site.node.id())))),
            AnyId::TypeVar(id) => self
                .0
                .label_variable(id)
                .map(|site| ("@label", Some(format!("#{}", site.node.id())))),
            _ => None,
        };
        let Some((tag, target)) = binding else {
            return notation;
        };
        let target = target
            .map(|target| format_args!(" {target}").display_in(arena))
            .or_not(arena);
        let binding = tag.red().display_in(arena).then(target, arena);
        let inline = [notation.clone(), arena.just(' '), binding.clone()]
            .concat_in(arena)
            .flatten(arena);
        let wrapped = [notation, arena.newline(), binding]
            .concat_in(arena)
            .indent(arena);
        inline.or(wrapped, arena)
    }
}

/// Identify a lexical declaration by its file, tree, and typed node number.
fn site_label<T>(site: SourceSite<T>) -> String {
    format!("{}/{}#{}", site.tree.file, site.tree.module, site.node.id())
}
