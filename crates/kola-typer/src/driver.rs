//! Type-check linked declarations in dependency order and retain their contextual types.

use std::collections::BTreeMap;

use kola_binder::DeclarationSite;
use kola_builtins::BuiltinLexicon;
use kola_interner::{StrInterner, ext::InternerExt};
use kola_linker::{Definition, Origin, Part, Receiver, ResolvedProgram, Root};
use kola_span::{Diagnostic, IntoDiagnostic, Loc, Report};
use kola_subst::Substitutable;
use kola_tree::prelude::*;
use kola_types::{
    class::TypeClassEnv,
    kind::{CheckKind, Kind},
    subst::Substitution,
    types::{MonoType, PolyType},
};

use crate::{
    constraints::Constraints,
    exhaust::exhaust_check_all,
    nodes::TypedNodes,
    typer::{Typer, TypingInputs},
};

/// Checked schemes and syntax annotations, keyed by definition and effective receiver.
#[derive(Debug, Default)]
pub struct TypedProgram {
    schemes: BTreeMap<Definition, PolyType>,
    nodes: BTreeMap<Definition, TypedNodes>,
    assumptions: BTreeMap<Root, MonoType>,
}

impl TypedProgram {
    /// Return the scheme for a checked value or type, including generated forwarders.
    pub fn scheme(&self, definition: Definition) -> Option<&PolyType> {
        self.schemes.get(&definition)
    }

    /// Return the type assumed for an outstanding public value.
    pub fn assumption(&self, root: Root) -> Option<&MonoType> {
        self.assumptions.get(&root)
    }

    /// Return the syntax annotations for a checked written definition.
    pub fn nodes(&self, definition: Definition) -> Option<&TypedNodes> {
        self.nodes.get(&definition)
    }

    /// Iterate over the written definitions with syntax annotations.
    pub fn iter(&self) -> impl Iterator<Item = (Definition, &TypedNodes)> {
        self.nodes
            .iter()
            .map(|(&definition, nodes)| (definition, nodes))
    }
}

/// Type-check linked definitions and their monomorphic value contracts.
///
/// Only the entry receiver's public `main` gets entry-point effect handling.
/// Use the report to determine whether the returned results are complete and valid.
pub fn type_check(
    program: &ResolvedProgram,
    str_interner: &mut StrInterner,
    lexicon: &BuiltinLexicon,
    report: &mut Report,
) -> TypedProgram {
    let entry = str_interner
        .lookup("main")
        .and_then(|name| program.winner(program.entry, node::ValueName::new(name).into()));
    let mut checker = ProgramTyper {
        program,
        entry,
        results: TypedProgram::default(),
        class_env: TypeClassEnv::new(),
        str_interner,
        lexicon,
        report,
    };
    checker.check();
    checker.results
}

/// Owns the inference results and shared class constraints for a single program.
struct ProgramTyper<'a> {
    program: &'a ResolvedProgram,
    entry: Option<Definition>,
    results: TypedProgram,
    class_env: TypeClassEnv,
    str_interner: &'a mut StrInterner,
    lexicon: &'a BuiltinLexicon,
    report: &'a mut Report,
}

impl ProgramTyper<'_> {
    /// Prepare aliases and assumptions before checking bodies, then validate provisions.
    fn check(&mut self) -> Option<()> {
        for definition in self.program.definitions().filter(|&def| Self::is_type(def)) {
            self.check_definition(definition)?;
        }
        self.prepare_assumptions()?;
        for definition in self
            .program
            .definitions()
            .filter(|&def| !Self::is_type(def))
        {
            self.check_definition(definition)?;
        }
        self.check_value_provisions()
    }

    /// Keep type aliases and type forwarders in the first pass, still in dependency order.
    fn is_type(definition: Definition) -> bool {
        matches!(
            definition.origin,
            Origin::Written(DeclarationSite {
                node: node::Bind::Type(_),
                ..
            }) | Origin::Forwarded {
                key: node::AnyName::Type(_),
                ..
            }
        )
    }

    /// Check a written declaration or copy the already checked scheme of an anchored provider.
    fn check_definition(&mut self, definition: Definition) -> Option<()> {
        let site = match definition.origin {
            Origin::Written(site) => site,
            Origin::Forwarded { provider, key } => {
                let target = self.program.linker.forward_target(provider, key);
                if let Some(scheme) = self.results.scheme(target).cloned() {
                    self.results.schemes.insert(definition, scheme);
                }
                return Some(());
            }
        };
        let tree = self.program.bound().tree(site.tree);
        let (nodes, scheme) = match site.node {
            node::Bind::Value(id) if tree.get(id).value.is_some() => {
                let mut nodes = self.infer(definition, id)?;
                let inferred = nodes.get_unchecked_mut::<_, PolyType>(id);
                *inferred = inferred
                    .as_mono()
                    .expect("value inference returns a monotype")
                    .generalize(&[]);
                let scheme = inferred.clone();
                (nodes, scheme)
            }
            node::Bind::Value(_) if self.results.scheme(definition).is_some() => return Some(()),
            node::Bind::Type(id) => {
                let nodes = self.infer(definition, id)?;
                let scheme = nodes.get_unchecked(id).clone();
                (nodes, scheme)
            }
            node::Bind::Module(id) if tree.get(id).ty.is_none() => return Some(()),
            binding => {
                let loc = match binding {
                    node::Bind::Value(id) => *tree.get_span(id),
                    node::Bind::Module(id) => *tree.get_span(id),
                    node::Bind::ModuleType(id) => *tree.get_span(id),
                    _ => unreachable!("a linked definition has valid syntax"),
                };
                self.report.add_diagnostic(Diagnostic::error(
                    loc,
                    "Typing this module contract or signature is not yet supported",
                ));
                return None;
            }
        };
        self.results.schemes.insert(definition, scheme);
        self.results.nodes.insert(definition, nodes);
        Some(())
    }

    /// Infer one syntax subtree using the prepared reads of its declaration.
    fn infer<T: 'static>(&mut self, definition: Definition, root: Id<T>) -> Option<TypedNodes>
    where
        Id<T>: Visitable<Loc>,
    {
        let Origin::Written(site) = definition.origin else {
            unreachable!("only written definitions have syntax to infer");
        };
        let bound = self.program.bound();
        let tree = bound.tree(site.tree);

        // A value annotation introduces variables in scope for the implementation.
        // Prepare both read lists for one visit so they share that scope.
        let reads = [Part::Implementation, Part::Annotation]
            .into_iter()
            .filter_map(|part| self.program.reads(definition, part))
            .flatten()
            .map(|(id, target)| (*id, target))
            .collect();
        let inputs = TypingInputs {
            checked: &self.results,
            bindings: bound
                .module(site.tree)
                .expect("written definition has lexical bindings"),
            reads,
            is_entry: Some(definition) == self.entry,
        };
        let mut constraints = Constraints::new();
        let (mut nodes, cases) = Typer::new(
            root,
            tree,
            inputs,
            &mut constraints,
            self.str_interner,
            self.lexicon,
        )
        .run(tree, self.report)?;
        let mut subs = Substitution::empty();
        if let Err((errors, loc)) = constraints.solve(&mut subs, &mut self.class_env) {
            self.report
                .add_diagnostic(self.str_interner.with(&errors).into_diagnostic(loc));
            return None;
        }
        nodes.apply_mut(&mut subs);
        if let Err(errors) = exhaust_check_all(&cases, tree, &nodes, tree) {
            self.report
                .extend_diagnostics(errors.into_iter().map(Into::into));
            return None;
        }
        Some(nodes)
    }

    /// Interpret every value contract in its effective receiver and combine agreeing promises.
    fn prepare_assumptions(&mut self) -> Option<()> {
        for root in self.program.checked_members() {
            if !matches!(root.key, node::AnyName::Value(_)) {
                continue;
            }
            let member = self.program.member(root).expect("checked member exists");
            let mut first: Option<(MonoType, Loc)> = None;
            for &site in &member.obligations {
                let (scheme, nodes, loc) = self.infer_contract(site, root.receiver)?;
                if let Some((expected, earlier)) = &first {
                    self.require_instance(&scheme, expected, loc)
                        .map_err(|error| {
                            self.report.add_diagnostic(
                                error
                                    .with_note("Retained value contracts disagree")
                                    .with_trace_element(*earlier, "Other retained contract"),
                            );
                        })
                        .ok()?;
                } else {
                    first = Some((scheme.ty.clone(), loc));
                }
                let definition = Definition {
                    origin: Origin::Written(site),
                    receiver: root.receiver,
                };
                self.results.schemes.insert(definition, scheme);
                self.results.nodes.insert(definition, nodes);
            }
            if member.winner.is_none()
                && let Some((assumption, _)) = first
            {
                self.results.assumptions.insert(root, assumption);
            }
        }
        Some(())
    }

    /// Check the annotation of a public value requirement and require a closed monotype.
    fn infer_contract(
        &mut self,
        site: DeclarationSite,
        receiver: Receiver,
    ) -> Option<(PolyType, TypedNodes, Loc)> {
        let node::Bind::Value(id) = site.node else {
            unreachable!("a value obligation comes from a value binding");
        };
        let tree = self.program.bound().tree(site.tree);
        let annotation = tree
            .get(id)
            .ty_scheme
            .expect("a value requirement has an annotation");
        let loc = *tree.get_span(annotation);
        let definition = Definition {
            origin: Origin::Written(site),
            receiver,
        };
        let mut nodes = self.infer(definition, annotation)?;
        let scheme: PolyType = nodes.get_unchecked(annotation).clone();
        if !scheme.forall.is_empty() || !scheme.free_vars().is_empty() {
            self.report.add_diagnostic(Diagnostic::error(
                loc,
                "Value contracts must be closed monotypes in this typing pass",
            ));
            return None;
        }
        if let Err(error) = scheme.ty.check_kind(Kind::Type) {
            self.report
                .add_diagnostic(Diagnostic::error(loc, error.to_string()));
            return None;
        }
        nodes.set(id, scheme.clone());
        Some((scheme, nodes, loc))
    }

    /// Validate every retained contract, including those on unused or forwarded winners.
    fn check_value_provisions(&mut self) -> Option<()> {
        for root in self.program.checked_members() {
            if !matches!(root.key, node::AnyName::Value(_)) {
                continue;
            }
            let member = self.program.member(root).expect("checked member exists");
            let Some(winner) = self.program.winner(root.receiver, root.key) else {
                continue;
            };
            let scheme = self
                .results
                .scheme(winner)
                .expect("checked value winner has a scheme");
            for &site in &member.obligations {
                let contract = Definition {
                    origin: Origin::Written(site),
                    receiver: root.receiver,
                };
                let expected = &self
                    .results
                    .scheme(contract)
                    .expect("retained contract was checked")
                    .ty;
                let node::Bind::Value(id) = site.node else {
                    unreachable!("a value obligation comes from a value binding");
                };
                let tree = self.program.bound().tree(site.tree);
                let loc = *tree.get_span(
                    tree.get(id)
                        .ty_scheme
                        .expect("an obligation has an annotation"),
                );
                if let Err(error) = self.require_instance(scheme, expected, loc) {
                    let mut error = error
                        .with_note("The winning value does not satisfy this retained contract");
                    if error.loc != loc {
                        error = error.with_trace_element(loc, "Retained contract being checked");
                    }
                    self.report.add_diagnostic(error);
                    return None;
                }
            }
        }
        Some(())
    }

    /// Specialize a provision to a closed promise without changing its published scheme.
    /// Check inherited type classes after unification has determined the instance.
    fn require_instance(
        &self,
        scheme: &PolyType,
        expected: &MonoType,
        loc: Loc,
    ) -> Result<(), Diagnostic> {
        let mut classes = Vec::new();
        let actual = scheme.instantiate(|from, to| {
            if let Some(required) = self.class_env.get(&from) {
                classes.extend(required.iter().map(|&class| (to, class)));
            }
        });
        let mut constraints = Constraints::new();
        constraints.constrain_equal(expected.clone(), actual, loc);
        for (variable, (class, origin)) in classes {
            constraints.check_class(class, MonoType::Var(variable), origin);
        }
        constraints
            .solve(&mut Substitution::empty(), &mut TypeClassEnv::new())
            .map_err(|(errors, loc)| self.str_interner.with(&errors).into_diagnostic(loc))
    }
}
