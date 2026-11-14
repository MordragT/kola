pub mod primitives;
pub mod rules;

use std::fmt::Debug;

pub use ext::KolaCombinator;
pub use input::ParseInput;
pub use state::State;

pub mod ext;
mod input;
pub mod state;

use kola_combinators::parser::Parser;
use kola_combinators::primitive::Lazy;
use kola_span::{Diagnostic, Report};
use kola_tree::prelude::*;

use crate::token::SemanticTokens;

pub struct ParseOutput {
    pub tokens: SemanticTokens,
    pub tree: Option<SourceTrees>,
    pub recovered: Report,
}

pub fn parse<'t>(input: ParseInput<'t>, report: &mut Report) -> ParseOutput {
    let parser = rules::ModuleCombinator::COMBINATOR;

    let mut input = input;
    let report_cp = report.checkpoint();

    let result = parser.parse(&mut input, report);

    let State {
        tokens,
        builder,
        modules,
        parents,
        root_module,
        recovered,
        ..
    } = input.state;

    match result {
        Ok(root) => {
            let mut source = SourceTrees::from_root(root_module, builder.finish(root));
            for (key, tree) in modules {
                source.insert(key, tree);
            }
            for (child, parent) in parents {
                source.set_parent(child, parent);
            }
            ParseOutput {
                tokens,
                tree: Some(source),
                recovered,
            }
        }
        Err(e) => {
            let diag = e.extract(report, report_cp);
            report.add_diagnostic(diag);
            ParseOutput {
                tokens,
                tree: None,
                recovered,
            }
        }
    }
}

pub struct ParseResult<T> {
    pub node: T,
    pub tokens: SemanticTokens,
    pub builder: Tree,
    pub modules: Vec<(ModuleKey, Tree)>,
    pub root_module: ModuleKey,
    pub recovered: Report,
}

pub fn try_parse_with<'t, T, P>(
    input: ParseInput<'t>,
    parser: P,
) -> Result<ParseResult<T>, Diagnostic>
where
    T: Debug,
    P: Parser<ParseInput<'t>, T>,
{
    let mut input = input;
    let mut report = Report::new();
    let report_cp = report.checkpoint();

    let node = parser
        .parse(&mut input, &mut report)
        .map_err(|e| e.extract(&mut report, report_cp))?;

    let State {
        tokens,
        builder,
        modules,
        root_module,
        recovered,
        ..
    } = input.state;

    Ok(ParseResult {
        node,
        tokens,
        builder,
        modules,
        root_module,
        recovered,
    })
}
