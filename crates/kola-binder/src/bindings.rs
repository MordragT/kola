//! Source declarations and occurrence bindings published for each module tree.

use kola_builtins::{BuiltinId, BuiltinType};
use kola_interner::StrInterner;
use kola_span::{Diagnostic, Loc, Report, SourceId};
use kola_tree::{node::*, prelude::*};
use std::collections::{BTreeMap, btree_map::Entry};

/// Identity of one syntax tree within the loaded files.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TreeId {
    pub file: SourceId,
    pub module: ModuleKey,
}

impl TreeId {
    /// Qualify a file-local module key with the file that owns it.
    pub fn new(file: SourceId, module: ModuleKey) -> Self {
        Self { file, module }
    }

    /// Address a node belonging to this tree.
    pub fn site<T>(self, node: T) -> TreeSite<T> {
        TreeSite { tree: self, node }
    }
}

/// A tree-local identifier together with the file and module tree that own it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TreeSite<T> {
    pub tree: TreeId,
    pub node: T,
}

/// The address of a typed syntax node.
pub type SourceSite<T> = TreeSite<Id<T>>;

/// The address of a declaration in any binding namespace.
pub type DeclarationSite = TreeSite<Bind>;

impl<T> SourceSite<T>
where
    Id<T>: Into<Bind>,
{
    /// Preserve the source address when referring to a typed declaration across namespaces.
    pub fn declaration(self) -> DeclarationSite {
        self.tree.site(self.node.into())
    }
}

/// Where the resolver should start traversing a module path. For `backend::io::read`,
/// this describes only `backend`; the remaining segments live in the source tree.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ModuleHead {
    /// A public submodule of this literal. Select its winner in the incoming receiver.
    Public(ModuleName),
    /// A private submodule used from a body in its declaring literal.
    Private(SourceSite<ModuleBind>),
    /// A module operand or a declaration found in an enclosing literal. Follow its source binding.
    Lexical(SourceSite<ModuleBind>),
    /// The lexical parent tree of the literal containing this occurrence.
    Super(TreeId),
}

/// A module expression classified by what it produces, with every node already
/// addressed in its owning tree. This is the only place that knows how module
/// expression nodes are laid out.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BoundModuleExpr {
    /// An inline module literal. It is its own tree.
    Literal(TreeId),
    /// The root of another loaded file. The file may be absent from the program;
    /// use [`BoundProgram::root`] to find out.
    Import(SourceId),
    /// A module name or path. Its head is available via [`BoundProgram::path_head`].
    Path(SourceSite<ModulePath>),
    /// `lhs op rhs`. The merge site identifies the composition.
    Merge {
        site: SourceSite<ModuleMergeExpr>,
        op: ModuleOp,
        lhs: SourceSite<ModuleExpr>,
        rhs: SourceSite<ModuleExpr>,
    },
    /// A syntax error that survived into the program.
    Error,
}

/// A suffix step in a module path, classified in the tree where it was written.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PathSegment {
    Parent,
    Member(ModuleName),
}

/// The path ID preserves every original segment and its location. Its bound
/// head is available via [`ModuleBindings::module_path`].
///
/// The path is stored as a bare ID because it always lives in the same tree as the
/// occurrence holding this selection, so the tree is recoverable from context. This
/// differs from private and lexical bindings, which may point into an enclosing
/// literal and therefore carry a full site.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Selection<N> {
    pub path: Id<ModulePath>,
    pub name: N,
}

/// What a value occurrence denotes before the enclosing body has a receiver.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BoundValue {
    /// The introducing name token (parameter, let binding, or pattern).
    Local(SourceSite<ValueName>),
    Builtin(BuiltinId),
    Private(SourceSite<ValueBind>),
    Public(ValueName),
    Qualified(Selection<ValueName>),
}

/// Source binding of a type name in a body, annotation, or signature.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BoundType {
    Local(SourceSite<TypeVarBind>),
    Builtin(BuiltinType),
    Private(SourceSite<TypeBind>),
    Public(TypeName),
    Qualified(Selection<TypeName>),
}

/// Source binding of a named module signature.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BoundModuleType {
    Private(SourceSite<ModuleTypeBind>),
    Public(ModuleTypeName),
    Qualified(Selection<ModuleTypeName>),
}

/// Whether the source declaration supplies a definition or introduces a requirement.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DeclarationForm {
    Definition,
    Requirement,
}

impl DeclarationForm {
    /// Value and module declarations may omit their body to introduce a requirement.
    fn from_body<T>(body: Option<Id<T>>) -> Self {
        match body {
            Some(_) => Self::Definition,
            None => Self::Requirement,
        }
    }
}

/// A declaration's identifier, written form, visibility and name location.
#[derive(Debug, Clone, Copy)]
pub struct Header<D> {
    pub declaration: D,
    pub form: DeclarationForm,
    pub visibility: Vis,
    pub location: Loc,
}

impl<D: Into<Bind>> Header<D> {
    /// Keep the source facts while tagging the declaration with its namespace.
    fn into_binding(self) -> Header<Bind> {
        Header {
            declaration: self.declaration.into(),
            form: self.form,
            visibility: self.visibility,
            location: self.location,
        }
    }
}

/// All declaration headers of one literal, indexed separately in each namespace.
#[derive(Debug, Default)]
pub struct Declarations {
    pub values: BTreeMap<ValueName, Header<Id<ValueBind>>>,
    pub types: BTreeMap<TypeName, Header<Id<TypeBind>>>,
    pub modules: BTreeMap<ModuleName, Header<Id<ModuleBind>>>,
    pub module_types: BTreeMap<ModuleTypeName, Header<Id<ModuleTypeBind>>>,
}

impl Declarations {
    /// Borrow the typed maps and yield their headers across all four namespaces.
    pub fn iter(&self) -> impl Iterator<Item = (AnyName, Header<Bind>)> + '_ {
        Self::entries(&self.values)
            .chain(Self::entries(&self.types))
            .chain(Self::entries(&self.modules))
            .chain(Self::entries(&self.module_types))
    }

    /// Convert one namespace at a time as the caller requests headers.
    fn entries<N: Copy + Into<AnyName>, D: Copy + Into<Bind>>(
        map: &BTreeMap<N, Header<D>>,
    ) -> impl Iterator<Item = (AnyName, Header<Bind>)> + '_ {
        map.iter()
            .map(|(&name, &header)| (name.into(), header.into_binding()))
    }

    /// Index headers before binding bodies so source order permits forward references.
    pub(crate) fn collect(tree: &Tree, names: &StrInterner, report: &mut Report) -> Self {
        let mut headers = Self::default();

        for &bind in tree.get_slice(tree.get(tree.root_id()).0) {
            match *tree.get(bind) {
                Bind::Value(id) => {
                    let decl = tree.get(id);
                    Self::insert(
                        &mut headers.values,
                        id,
                        decl.name,
                        decl.vis,
                        DeclarationForm::from_body(decl.value),
                        tree,
                        report,
                    );
                }
                Bind::Type(id) => {
                    let decl = tree.get(id);
                    Self::insert(
                        &mut headers.types,
                        id,
                        decl.name,
                        decl.vis,
                        DeclarationForm::Definition,
                        tree,
                        report,
                    );
                }
                Bind::Module(id) => {
                    let decl = tree.get(id);
                    if names.get(tree.get(decl.name).0) == Some("super") {
                        report.add_diagnostic(Diagnostic::error(
                            *tree.get_span(decl.name),
                            "`super` is reserved",
                        ));
                    }
                    Self::insert(
                        &mut headers.modules,
                        id,
                        decl.name,
                        decl.vis,
                        DeclarationForm::from_body(decl.value),
                        tree,
                        report,
                    );
                }
                Bind::ModuleType(id) => {
                    let decl = tree.get(id);
                    Self::insert(
                        &mut headers.module_types,
                        id,
                        decl.name,
                        decl.vis,
                        DeclarationForm::Definition,
                        tree,
                        report,
                    );
                }
                Bind::Error(_) => {}
            }
        }

        headers
    }

    /// Keep the first declaration and report both sites on a same-namespace collision.
    fn insert<N: Copy + Ord + 'static, T>(
        map: &mut BTreeMap<N, Header<Id<T>>>,
        declaration: Id<T>,
        name: Id<N>,
        vis: Id<Vis>,
        form: DeclarationForm,
        tree: &Tree,
        report: &mut Report,
    ) where
        Tree: TotalRelation<N, N> + TotalSpan<N, Loc>,
    {
        let location = *tree.get_span(name);

        match map.entry(*tree.get(name)) {
            Entry::Vacant(slot) => {
                slot.insert(Header {
                    declaration,
                    form,
                    visibility: *tree.get::<Vis>(vis),
                    location,
                });
            }
            Entry::Occupied(first) => report.add_diagnostic(
                Diagnostic::error(location, "Duplicate declaration")
                    .with_trace_element(first.get().location, "First declared here"),
            ),
        }
    }
}

/// A module-relevant read within the tree of its enclosing declaration.
/// Qualified terminals lead to their own path. Only standalone operands get a path entry.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum ReferenceId {
    Value(Id<QualifiedExpr>),
    Type(Id<QualifiedType>),
    ModuleType(Id<QualifiedModuleType>),
    Operand(Id<ModuleExpr>),
}

/// Bookmarks into the module-wide binding tables, in visitor order. Each ID
/// identifies one occurrence, so repeated reads of a name have distinct IDs.
/// Dependency order is determined after opening these reads in a receiver.
/// For an abstract declaration, `annotation` lists the reads in its retained contract.
#[derive(Debug, Default)]
pub struct DeclarationReferences {
    pub implementation: Vec<ReferenceId>,
    pub annotation: Vec<ReferenceId>,
}

/// Typed relations from occurrence IDs to the bindings recorded in their owning tree.
#[derive(Debug, Default, RelationStorage)]
pub struct References {
    pub(crate) by_declaration: BTreeMap<Bind, DeclarationReferences>,
    #[relation]
    values: MaybeVec<QualifiedExpr, BoundValue>,
    #[relation]
    types: MaybeVec<QualifiedType, BoundType>,
    #[relation]
    module_types: MaybeVec<QualifiedModuleType, BoundModuleType>,
    #[relation]
    paths: MaybeVec<ModulePath, ModuleHead>,
    #[relation]
    row_variables: MaybeVec<TypeName, SourceSite<TypeVarBind>>,
    #[relation]
    label_variables: MaybeVec<TypeVar, SourceSite<TypeVarBind>>,
}

/// The declarations and occurrence bindings for one parsed module.
#[derive(Debug)]
pub struct ModuleBindings {
    pub declarations: Declarations,
    pub(crate) references: References,
}

impl ModuleBindings {
    /// An empty set of bindings with no declarations or references.
    /// Used in tests and contexts where no module-relevant reads are expected.
    pub fn empty() -> Self {
        Self {
            declarations: Declarations::default(),
            references: References::default(),
        }
    }

    /// Borrow the typed relations, including their occupied IDs and rows, for traversal.
    pub fn references(&self) -> &References {
        &self.references
    }

    /// Read the bookmarks for a declaration, including empty lists for constant bodies.
    pub fn declaration_references(&self, declaration: Bind) -> Option<&DeclarationReferences> {
        self.references.by_declaration.get(&declaration)
    }

    /// Read the binding for a value occurrence in this tree.
    pub fn value_reference(&self, id: Id<QualifiedExpr>) -> Option<&BoundValue> {
        self.references.get_opt(id)
    }

    /// Read the binding for a type occurrence in this tree.
    pub fn type_reference(&self, id: Id<QualifiedType>) -> Option<&BoundType> {
        self.references.get_opt(id)
    }

    /// Read the binding of a named signature.
    pub fn module_type_reference(&self, id: Id<QualifiedModuleType>) -> Option<&BoundModuleType> {
        self.references.get_opt(id)
    }

    /// Find the starting point for a path before following its remaining segments.
    pub fn module_path(&self, id: Id<ModulePath>) -> Option<&ModuleHead> {
        self.references.get_opt(id)
    }

    /// Find the quantifier that introduced a record or variant row extension.
    pub fn row_variable(&self, id: Id<TypeName>) -> Option<&SourceSite<TypeVarBind>> {
        self.references.get_opt(id)
    }

    /// Find the quantifier that introduced a type-level label variable.
    pub fn label_variable(&self, id: Id<TypeVar>) -> Option<&SourceSite<TypeVarBind>> {
        self.references.get_opt(id)
    }
}
