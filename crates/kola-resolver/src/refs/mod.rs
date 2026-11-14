use kola_span::Report;
use kola_tree::{node::ModuleName, source::TreeMap};

use crate::{module::ModuleTable, symbol::ModuleGraph};

mod member;
mod path;

pub use member::{MemberLookup, resolve_members};
pub use path::{ModuleLookup, PathError, resolve_module_paths, resolve_segment};

#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct ReferenceJobs {
    pub modules: Vec<ModuleLookup>,
    pub members: Vec<MemberLookup>,
}

impl ReferenceJobs {
    #[inline]
    pub fn new() -> Self {
        Self::default()
    }

    #[inline]
    pub fn insert_module(&mut self, module: ModuleLookup) {
        self.modules.push(module);
    }

    #[inline]
    pub fn insert_member(&mut self, member: MemberLookup) {
        self.members.push(member);
    }
}

pub fn resolve_refs(
    modules: &mut ModuleTable,
    tree_map: &TreeMap,
    jobs: &ReferenceJobs,
    module_graph: &mut ModuleGraph,
    report: &mut Report,
    super_name: ModuleName,
) {
    resolve_module_paths(
        modules,
        &jobs.modules,
        tree_map,
        module_graph,
        report,
        super_name,
    );

    if report.is_empty() {
        resolve_members(modules, &jobs.members, report);
    }
}
