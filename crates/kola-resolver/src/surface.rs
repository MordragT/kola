use kola_span::Loc;
use kola_tree::{
    node::{
        AnyName, ModuleBind, ModuleName, ModuleType, ModuleTypeBind, ModuleTypeName, TypeBind,
        TypeName, TypeScheme, ValueBind, ValueName, Vis,
    },
    prelude::Id,
};

use crate::symbol::{AnySym, ModuleSym, ModuleTypeSym, TypeSym, ValueSym};

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct Binding<S> {
    pub sym: S,
    pub vis: Vis,
}

impl<S> Binding<S> {
    pub fn new(vis: Vis, sym: S) -> Self {
        Self { sym, vis }
    }

    pub fn map_sym<T>(self, f: impl FnOnce(S) -> T) -> Binding<T> {
        Binding {
            sym: f(self.sym),
            vis: self.vis,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Definition<S, B> {
    pub sym: S,
    pub origin: S,
    pub site: (ModuleSym, Id<B>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Obligation<S, B, D> {
    pub sym: S,
    pub loc: Loc,
    pub site: (ModuleSym, Id<B>),
    pub declared: D,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Definitions<K, S, B> {
    pub entries: Vec<(K, Definition<S, B>)>,
}

impl<K, S, B> Default for Definitions<K, S, B> {
    fn default() -> Self {
        Self {
            entries: Vec::new(),
        }
    }
}

impl<K: Ord + Copy, S, B> Definitions<K, S, B> {
    #[inline]
    pub fn new() -> Self {
        Self::default()
    }

    pub fn define(&mut self, key: K, definition: Definition<S, B>) {
        match self.entries.binary_search_by(|(k, _)| k.cmp(&key)) {
            Ok(index) => self.entries[index].1 = definition,
            Err(index) => self.entries.insert(index, (key, definition)),
        }
    }

    #[inline]
    pub fn definition(&self, key: K) -> Option<&Definition<S, B>> {
        self.entries
            .binary_search_by(|(k, _)| k.cmp(&key))
            .ok()
            .map(|index| &self.entries[index].1)
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Obligations<K, S, B, D> {
    pub entries: Vec<(K, Obligation<S, B, D>)>,
}

impl<K, S, B, D> Default for Obligations<K, S, B, D> {
    fn default() -> Self {
        Self {
            entries: Vec::new(),
        }
    }
}

impl<K: Ord + Copy, S, B, D> Obligations<K, S, B, D> {
    #[inline]
    pub fn new() -> Self {
        Self::default()
    }

    pub fn obligate(&mut self, key: K, obligation: Obligation<S, B, D>) {
        match self.entries.binary_search_by(|(k, _)| k.cmp(&key)) {
            Ok(index) => self.entries[index].1 = obligation,
            Err(index) => self.entries.insert(index, (key, obligation)),
        }
    }

    #[inline]
    pub fn obligation(&self, key: K) -> Option<&Obligation<S, B, D>> {
        self.entries
            .binary_search_by(|(k, _)| k.cmp(&key))
            .ok()
            .map(|index| &self.entries[index].1)
    }

    pub fn outstanding<'a>(
        &'a self,
        definitions: &'a Definitions<K, S, B>,
    ) -> impl Iterator<Item = &'a (K, Obligation<S, B, D>)> + 'a {
        self.entries
            .iter()
            .filter(move |(key, _)| definitions.definition(*key).is_none())
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ModuleMembers {
    pub public: ModuleScope,
    pub private: ModuleDefinitions,
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ModuleScope {
    pub definitions: ModuleDefinitions,
    pub obligations: ModuleObligations,
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ModuleDefinitions {
    pub values: Definitions<ValueName, ValueSym, ValueBind>,
    pub types: Definitions<TypeName, TypeSym, TypeBind>,
    pub modules: Definitions<ModuleName, ModuleSym, ModuleBind>,
    pub module_types: Definitions<ModuleTypeName, ModuleTypeSym, ModuleTypeBind>,
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ModuleObligations {
    pub values: Obligations<ValueName, ValueSym, ValueBind, Id<TypeScheme>>,
    pub modules: Obligations<ModuleName, ModuleSym, ModuleBind, Id<ModuleType>>,
}

impl ModuleScope {
    #[inline]
    pub fn new() -> Self {
        Self::default()
    }
}

impl ModuleMembers {
    #[inline]
    pub fn new() -> Self {
        Self::default()
    }

    pub fn get_value(&self, name: ValueName) -> Option<Binding<ValueSym>> {
        self.public
            .definitions
            .values
            .definition(name)
            .map(|definition| Binding::new(Vis::Public, definition.sym))
            .or_else(|| {
                self.public
                    .obligations
                    .values
                    .obligation(name)
                    .map(|obligation| Binding::new(Vis::Public, obligation.sym))
            })
            .or_else(|| {
                self.private
                    .values
                    .definition(name)
                    .map(|definition| Binding::new(Vis::Private, definition.sym))
            })
    }

    pub fn get_type(&self, name: TypeName) -> Option<Binding<TypeSym>> {
        self.public
            .definitions
            .types
            .definition(name)
            .map(|definition| Binding::new(Vis::Public, definition.sym))
            .or_else(|| {
                self.private
                    .types
                    .definition(name)
                    .map(|definition| Binding::new(Vis::Private, definition.sym))
            })
    }

    pub fn get_module(&self, name: ModuleName) -> Option<Binding<ModuleSym>> {
        self.public
            .definitions
            .modules
            .definition(name)
            .map(|definition| Binding::new(Vis::Public, definition.sym))
            .or_else(|| {
                self.private
                    .modules
                    .definition(name)
                    .map(|definition| Binding::new(Vis::Private, definition.sym))
            })
    }

    pub fn get_module_type(&self, name: ModuleTypeName) -> Option<Binding<ModuleTypeSym>> {
        self.public
            .definitions
            .module_types
            .definition(name)
            .map(|definition| Binding::new(Vis::Public, definition.sym))
            .or_else(|| {
                self.private
                    .module_types
                    .definition(name)
                    .map(|definition| Binding::new(Vis::Private, definition.sym))
            })
    }

    pub fn get(&self, name: impl Into<AnyName>) -> Option<Binding<AnySym>> {
        match name.into() {
            AnyName::ModuleType(name) => self
                .get_module_type(name)
                .map(|binding| binding.map_sym(AnySym::ModuleType)),
            AnyName::Module(name) => self
                .get_module(name)
                .map(|binding| binding.map_sym(AnySym::Module)),
            AnyName::Type(name) => self
                .get_type(name)
                .map(|binding| binding.map_sym(AnySym::Type)),
            AnyName::Value(name) => self
                .get_value(name)
                .map(|binding| binding.map_sym(AnySym::Value)),
            _ => None,
        }
    }

    pub fn outstanding_values<'a>(
        &'a self,
    ) -> impl Iterator<Item = &'a (ValueName, Obligation<ValueSym, ValueBind, Id<TypeScheme>>)> + 'a
    {
        self.public
            .obligations
            .values
            .outstanding(&self.public.definitions.values)
    }

    pub fn outstanding_modules<'a>(
        &'a self,
    ) -> impl Iterator<
        Item = &'a (
            ModuleName,
            Obligation<ModuleSym, ModuleBind, Id<ModuleType>>,
        ),
    > + 'a {
        self.public
            .obligations
            .modules
            .outstanding(&self.public.definitions.modules)
    }
}

#[cfg(test)]
mod tests {
    use std::sync::OnceLock;

    use camino::Utf8PathBuf;
    use kola_interner::{PathInterner, StrInterner};
    use kola_span::{Loc, SourceId, Span};
    use kola_tree::node::ValueName;

    use super::*;

    fn loc() -> Loc {
        static SOURCE: OnceLock<SourceId> = OnceLock::new();
        let source =
            *SOURCE.get_or_init(|| PathInterner::default().intern(Utf8PathBuf::from("test")));
        Loc::new(source, Span::new(0, 0))
    }

    fn definition() -> Definition<ValueSym, ValueBind> {
        let sym = ValueSym::new();
        Definition {
            sym,
            origin: sym,
            site: (ModuleSym::new(), Id::new(0)),
        }
    }

    #[test]
    fn definition_satisfies_obligation() {
        let mut interner = StrInterner::default();
        let key = ValueName::new(interner.intern("x"));
        let mut definitions: Definitions<ValueName, ValueSym, ValueBind> = Definitions::new();
        let mut obligations: Obligations<ValueName, ValueSym, ValueBind, Id<TypeScheme>> =
            Obligations::new();

        obligations.obligate(
            key,
            Obligation {
                sym: ValueSym::new(),
                loc: loc(),
                site: (ModuleSym::new(), Id::new(0)),
                declared: Id::new(0),
            },
        );

        assert_eq!(obligations.outstanding(&definitions).count(), 1);

        definitions.define(key, definition());

        assert_eq!(obligations.outstanding(&definitions).count(), 0);
        assert!(definitions.definition(key).is_some());
        assert!(obligations.obligation(key).is_some());
    }

    #[test]
    fn keys_are_sorted() {
        let mut interner = StrInterner::default();
        let a = ValueName::new(interner.intern("a"));
        let b = ValueName::new(interner.intern("b"));
        let c = ValueName::new(interner.intern("c"));

        let mut definitions: Definitions<ValueName, ValueSym, ValueBind> = Definitions::new();
        definitions.define(c, definition());
        definitions.define(a, definition());
        definitions.define(b, definition());

        let keys = definitions
            .entries
            .iter()
            .map(|(key, _)| *key)
            .collect::<Vec<_>>();

        assert!(keys.windows(2).all(|window| window[0] < window[1]));
    }
}
