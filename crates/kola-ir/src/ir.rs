use crate::convert::{TryAsMut, TryAsRef};
use kola_interner::StrKey;

use crate::{
    id::Id,
    instr::{Atom, Expr, FieldPath, HandlerClause, Instr, ListItem, RecordField},
};

/// Read nodes by typed ID in a finished IR or in an arena under construction.
pub trait IrView {
    /// Read the node at this ID. Use an ID allocated by the same arena.
    ///
    /// The arena implementations panic for an out-of-bounds slot or a node of
    /// a different type.
    fn instr<T>(&self, id: Id<T>) -> T
    where
        T: Copy,
        Instr: TryAsRef<T>;

    /// Walk a record's fields in linked order from its head.
    fn iter_fields(&self, head: Option<Id<RecordField>>) -> FieldIter<'_, Self> {
        FieldIter::new(self, head)
    }

    /// Walk a list's elements in linked order from its head.
    fn iter_items(&self, head: Option<Id<ListItem>>) -> ItemIter<'_, Self> {
        ItemIter::new(self, head)
    }

    /// Walk the components of a field path from its head.
    fn iter_path(&self, head: Option<Id<FieldPath>>) -> PathIter<'_, Self> {
        PathIter::new(self, head)
    }

    /// Walk a handler's clauses in linked order from its head.
    fn iter_clauses(&self, head: Option<Id<HandlerClause>>) -> ClauseIter<'_, Self> {
        ClauseIter::new(self, head)
    }
}

/// Iterator over a chain of record fields.
pub struct FieldIter<'a, T: IrView + ?Sized> {
    ir: &'a T,
    current: Option<Id<RecordField>>,
}

impl<'a, T: IrView + ?Sized> FieldIter<'a, T> {
    /// Start at `head`, or create an empty iterator when it is `None`.
    pub fn new(ir: &'a T, head: Option<Id<RecordField>>) -> Self {
        Self { ir, current: head }
    }
}

impl<'a, T: IrView + ?Sized> Iterator for FieldIter<'a, T> {
    type Item = RecordField;

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(field_id) = self.current {
            let field = self.ir.instr(field_id);
            self.current = field.next;
            Some(field)
        } else {
            None
        }
    }
}

/// Iterator over a chain of list items.
pub struct ItemIter<'a, T: IrView + ?Sized> {
    ir: &'a T,
    current: Option<Id<ListItem>>,
}

impl<'a, T: IrView + ?Sized> ItemIter<'a, T> {
    /// Start at `head`, or create an empty iterator when it is `None`.
    pub fn new(ir: &'a T, head: Option<Id<ListItem>>) -> Self {
        Self { ir, current: head }
    }
}

impl<'a, T: IrView + ?Sized> Iterator for ItemIter<'a, T> {
    type Item = ListItem;

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(item_id) = self.current {
            let item = self.ir.instr(item_id);
            self.current = item.next;
            Some(item)
        } else {
            None
        }
    }
}

/// Iterator over the components of a linked field path.
pub struct PathIter<'a, T: IrView + ?Sized> {
    ir: &'a T,
    current: Option<Id<FieldPath>>,
}

impl<'a, T: IrView + ?Sized> PathIter<'a, T> {
    /// Start at `head`, or create an empty iterator when it is `None`.
    pub fn new(ir: &'a T, head: Option<Id<FieldPath>>) -> Self {
        Self { ir, current: head }
    }
}

impl<'a, T: IrView + ?Sized> Iterator for PathIter<'a, T> {
    type Item = FieldPath;

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(path_id) = self.current {
            let path = self.ir.instr(path_id);
            self.current = path.next;
            Some(path)
        } else {
            None
        }
    }
}

/// Iterator over a chain of handler clauses.
pub struct ClauseIter<'a, T: IrView + ?Sized> {
    ir: &'a T,
    current: Option<Id<HandlerClause>>,
}

impl<'a, T: IrView + ?Sized> ClauseIter<'a, T> {
    /// Start at `head`, or create an empty iterator when it is `None`.
    pub fn new(ir: &'a T, head: Option<Id<HandlerClause>>) -> Self {
        Self { ir, current: head }
    }
}

impl<'a, T: IrView + ?Sized> Iterator for ClauseIter<'a, T> {
    type Item = HandlerClause;

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(clause_id) = self.current {
            let clause = self.ir.instr(clause_id);
            self.current = clause.next;
            Some(clause)
        } else {
            None
        }
    }
}

/// Builds an IR arena by allocating nodes and linking them with typed IDs.
///
/// [`Self::finish`] attaches a root expression and preserves the allocated IDs.
#[derive(Debug, Clone)]
pub struct IrBuilder {
    instructions: Vec<Instr>,
}

impl IrBuilder {
    /// Create an arena with slot zero reserved.
    #[inline]
    pub fn new() -> Self {
        // Reserve slot 0 with a dummy instruction.
        let instructions = vec![Instr::Atom(Atom::Noop)];

        Self { instructions }
    }

    /// Allocate a node and return its typed address.
    #[inline]
    pub fn add<T>(&mut self, instr: T) -> Id<T>
    where
        T: Into<Instr>,
    {
        let id = self.instructions.len() as u32;

        let instr = instr.into();
        self.instructions.push(instr);

        Id::new(id)
    }

    /// Borrow a node mutably to update it during construction.
    ///
    /// Panics if the slot is out of bounds or its node has a different type.
    #[inline]
    pub fn instr_mut<T>(&mut self, id: Id<T>) -> &mut T
    where
        Instr: TryAsMut<T>,
    {
        let instr = &mut self.instructions[id.as_usize()];
        instr.try_as_mut().unwrap()
    }

    /// Prepend a field and return the new head.
    #[inline]
    pub fn add_field(
        &mut self,
        field: (StrKey, Atom),
        head: Option<Id<RecordField>>,
    ) -> Id<RecordField> {
        let (label, atom) = field;
        let value = self.add(atom);
        let field = self.add(RecordField {
            label,
            value,
            next: head,
        });
        field
    }

    /// Prepend the fields one by one, reversing their order in the resulting chain.
    #[inline]
    pub fn extend_fields(
        &mut self,
        fields: impl IntoIterator<Item = (StrKey, Atom)>,
        mut head: Option<Id<RecordField>>,
    ) -> Option<Id<RecordField>> {
        for field in fields {
            head = Some(self.add_field(field, head));
        }

        head
    }

    /// Prepends a field path component to the head of the field path.
    #[inline]
    pub fn add_path(&mut self, label: StrKey, head: Option<Id<FieldPath>>) -> Id<FieldPath> {
        let path = self.add(FieldPath { label, next: head });
        path
    }

    /// Prepend the labels one by one, reversing their order in the resulting path.
    #[inline]
    pub fn extend_path(
        &mut self,
        labels: impl IntoIterator<Item = StrKey>,
        mut head: Option<Id<FieldPath>>,
    ) -> Option<Id<FieldPath>> {
        for label in labels {
            head = Some(self.add_path(label, head));
        }

        head
    }

    /// Prepend a list item and return the new head.
    #[inline]
    pub fn prepend_item(
        &mut self,
        atom: impl Into<Atom>,
        head: Option<Id<ListItem>>,
    ) -> Id<ListItem> {
        let value = self.add(atom.into());
        let item = self.add(ListItem { value, next: head });
        item
    }

    /// Append an item after the given tail and return the new tail.
    ///
    /// Use `None` to allocate the first item of a list.
    #[inline]
    pub fn append_item(
        &mut self,
        atom: impl Into<Atom>,
        tail: Option<Id<ListItem>>,
    ) -> Id<ListItem> {
        let value = self.add(atom.into());
        let item = self.add(ListItem { value, next: None });
        if let Some(tail) = tail {
            let tail_item = self.instr_mut(tail);
            // For true appending, the next item of the tail must be None.
            debug_assert!(tail_item.next.is_none());
            tail_item.next = Some(item);
        }
        item
    }

    /// Prepend the items one by one, reversing their order in the resulting list.
    #[inline]
    pub fn prepend_all_items(
        &mut self,
        items: impl IntoIterator<Item = Atom>,
        mut head: Option<Id<ListItem>>,
    ) -> Option<Id<ListItem>> {
        for item in items {
            head = Some(self.prepend_item(item, head));
        }

        head
    }

    /// Finish the arena with the expression at which execution starts.
    #[inline]
    pub fn finish(self, root: Id<Expr>) -> Ir {
        let Self { instructions } = self;
        Ir { instructions, root }
    }
}

impl IrView for IrBuilder {
    fn instr<T>(&self, id: Id<T>) -> T
    where
        T: Copy,
        Instr: TryAsRef<T>,
    {
        let instr = &self.instructions[id.as_usize()];
        *instr.try_as_ref().unwrap()
    }
}

/// A finished IR arena together with its entry expression.
#[derive(Debug, Clone)]
pub struct Ir {
    pub(crate) instructions: Vec<Instr>,
    root: Id<Expr>,
}

impl Ir {
    /// Return the ID of the entry expression.
    pub fn root(&self) -> Id<Expr> {
        self.root
    }

    /// Return the number of arena slots, including the reserved slot at index zero.
    pub fn count(&self) -> usize {
        self.instructions.len()
    }
}

impl IrView for Ir {
    fn instr<T>(&self, id: Id<T>) -> T
    where
        T: Copy,
        Instr: TryAsRef<T>,
    {
        let instr = &self.instructions[id.as_usize()];
        *instr.try_as_ref().unwrap()
    }
}
