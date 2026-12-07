//! Lower the executable definitions reachable from the linked entry point.

use std::collections::BTreeSet;

use kola_binder::ReferenceId;
use kola_ir::{
    instr as ir,
    ir::{Ir, IrBuilder},
};
use kola_linker::{Definition, Origin, Part, ResolvedProgram, Target};
use kola_tree::node::Bind;

use crate::normalizer::{Inputs, Normalizer, Symbols};

/// The IR for the closed value dependencies of the entry point.
#[derive(Debug, Clone)]
pub struct Program {
    pub ir: Ir,
}

/// Lower the linked entry point and its runtime dependencies in dependency order.
///
/// The caller must type-check the program before lowering. Returns `None` if
/// the entry file has no public `main`.
pub fn lower(program: &ResolvedProgram) -> Option<Program> {
    let entry = program.entry_definition()?;
    let reachable = runtime_dependencies(program, entry);
    let order: Vec<_> = program
        .definitions()
        .filter(|definition| reachable.contains(definition))
        .collect();

    let mut builder = IrBuilder::new();
    let mut symbols = Symbols::default();
    let arg = builder.add(ir::Atom::Symbol(symbols.definition(entry)));
    let mut next = builder.add(ir::Expr::Ret(ir::RetExpr { arg }));

    // Each binding wraps the continuation, so dependencies appear first at runtime.
    for definition in order.into_iter().rev() {
        let bind = symbols.definition(definition);
        match definition.origin {
            Origin::Written(site) => {
                let Bind::Value(id) = site.node else {
                    unreachable!("only value definitions produce runtime bindings")
                };
                let bound = program.bound();
                let tree = bound.tree(site.tree);
                let body = tree.get(id).value.expect("a reachable value has a body");
                let bindings = bound.module(site.tree).expect("a written body was bound");
                let reads = program
                    .reads(definition, Part::Implementation)
                    .expect("a reachable body was opened");
                let mut inputs = Inputs::new(bindings, reads, &mut symbols);
                next = Normalizer::new(body, next, bind, &mut inputs, &mut builder).run(tree);
            }
            Origin::Forwarded { provider, key } => {
                let target = program.linker.forward_target(provider, key);
                let value = builder.add(ir::Atom::Symbol(symbols.definition(target)));
                next = builder.add(ir::Expr::Let(ir::LetExpr { bind, value, next }));
            }
            Origin::MergedModule(_) => unreachable!("a generated module has no runtime binding"),
        }
    }

    Some(Program {
        ir: builder.finish(next),
    })
}

/// Follow the runtime reads of each reachable body and the provider of each forwarder.
fn runtime_dependencies(program: &ResolvedProgram, entry: Definition) -> BTreeSet<Definition> {
    let mut reached = BTreeSet::new();
    let mut pending = vec![entry];
    while let Some(definition) = pending.pop() {
        if !reached.insert(definition) {
            continue;
        }
        match definition.origin {
            Origin::Forwarded { provider, key } => {
                pending.push(program.linker.forward_target(provider, key));
            }
            Origin::Written(_) => {
                let reads = program
                    .reads(definition, Part::Implementation)
                    .expect("a reachable body was opened");
                for (id, target) in reads {
                    if let ReferenceId::Value(_) = id {
                        let Target::Definition(dependency) = target else {
                            unreachable!("the linker checks entry point closure")
                        };
                        pending.push(*dependency);
                    }
                }
            }
            Origin::MergedModule(_) => unreachable!("a generated module has no runtime binding"),
        }
    }
    reached
}
