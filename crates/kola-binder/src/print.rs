//! Annotate a source tree with the binder's lexical decisions.

use kola_print::prelude::*;
use kola_tree::{node::AnyId, print::Decorator};

use crate::{BoundModuleType, BoundType, BoundValue, ModuleBindings, ModuleHead, SourceSite};

/// Adds binding annotations to one source tree. Compose it with other tree
/// decorators to display later phases alongside the lexical bindings.
pub struct BindingDecorator<'a>(pub &'a ModuleBindings);

impl<'a> Decorator<'a> for BindingDecorator<'a> {
    fn decorate(&self, notation: Notation<'a>, id: AnyId, arena: &'a Bump) -> Notation<'a> {
        let binding = match id {
            AnyId::QualifiedExpr(id) => self.0.value_reference(id).map(|binding| match binding {
                BoundValue::Local(site) => site_label("local value", *site),
                BoundValue::Builtin(builtin) => format!("builtin {builtin}"),
                BoundValue::Private(site) => site_label("private value", *site),
                BoundValue::Public(_) => "public value".into(),
                BoundValue::Qualified(_) => "qualified value".into(),
            }),
            AnyId::QualifiedType(id) => self.0.type_reference(id).map(|binding| match binding {
                BoundType::Local(site) => site_label("type parameter", *site),
                BoundType::Builtin(builtin) => format!("builtin {builtin}"),
                BoundType::Private(site) => site_label("private type", *site),
                BoundType::Public(_) => "public type".into(),
                BoundType::Qualified(_) => "qualified type".into(),
            }),
            AnyId::QualifiedModuleType(id) => {
                self.0
                    .module_type_reference(id)
                    .map(|binding| match binding {
                        BoundModuleType::Private(site) => site_label("private module type", *site),
                        BoundModuleType::Public(_) => "public module type".into(),
                        BoundModuleType::Qualified(_) => "qualified module type".into(),
                    })
            }
            AnyId::ModulePath(id) => self.0.module_path(id).map(|head| match head {
                ModuleHead::Public(_) => "public module head".into(),
                ModuleHead::Private(site) => site_label("private module head", *site),
                ModuleHead::Lexical(site) => site_label("lexical module head", *site),
                ModuleHead::Super(tree) => format!("super in {} {}", tree.file, tree.module),
            }),
            AnyId::TypeName(id) => self
                .0
                .row_variable(id)
                .map(|site| site_label("row parameter", *site)),
            AnyId::TypeVar(id) => self
                .0
                .label_variable(id)
                .map(|site| site_label("label parameter", *site)),
            _ => None,
        };
        let Some(binding) = binding else {
            return notation;
        };
        let binding = binding.display_in(arena);
        let inline = [notation.clone(), arena.notate(" @ "), binding.clone()]
            .concat_in(arena)
            .flatten(arena);
        let wrapped = [notation, arena.newline(), arena.notate("@ "), binding]
            .concat_in(arena)
            .indent(arena);
        inline.or(wrapped, arena)
    }
}

/// Identify a lexical declaration by its file, tree, and typed node number.
fn site_label<T>(description: &str, site: SourceSite<T>) -> String {
    format!(
        "{description} {} {} node {}",
        site.tree.file,
        site.tree.module,
        site.node.id()
    )
}
