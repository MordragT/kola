use crate::convert::TryAsRef;
use std::{fmt, hash::Hash, marker::PhantomData, mem, num::NonZeroU32};

use crate::{
    instr::Instr,
    ir::{Ir, IrView},
};

/// A copyable address of a node of type `T` in an IR arena.
///
/// The address is a slot index with zero reserved. Use it with the arena that
/// allocated the node. A [`Symbol`](crate::instr::Symbol) identifies a value
/// binding in the machine's environment.
#[derive(Debug)]
pub struct Id<T> {
    id: NonZeroU32,
    t: PhantomData<T>,
}

impl<T> Id<T> {
    pub const BYTES: usize = mem::size_of::<Self>();
}

const _: () = {
    // Ensure that Id<T> is always 4 bytes in size
    // and using nieche optimization for Option<Id<T>>.
    assert!(mem::size_of::<Id<()>>() == 4);
    assert!(mem::size_of::<Option<Id<()>>>() == 4);
};

impl<T> Id<T> {
    pub(crate) fn new(id: u32) -> Self {
        let id = NonZeroU32::new(id).expect("Id cannot be zero");

        Self { id, t: PhantomData }
    }

    /// Return the arena slot index as a `u32`.
    pub fn as_u32(&self) -> u32 {
        self.id.get()
    }

    /// Return the arena slot index as a `usize`.
    pub fn as_usize(&self) -> usize {
        self.id.get() as usize
    }

    /// Read the node from its finished IR arena.
    ///
    /// # Panics
    ///
    /// Panics if the slot is out of bounds or its node has a different type.
    pub fn get(self, ir: &Ir) -> T
    where
        T: Copy,
        Instr: TryAsRef<T>,
    {
        ir.instr(self)
    }
}

impl<T> Clone for Id<T> {
    fn clone(&self) -> Self {
        Self {
            id: self.id,
            t: PhantomData,
        }
    }
}

impl<T> Copy for Id<T> {}

impl<T> PartialEq for Id<T> {
    fn eq(&self, other: &Self) -> bool {
        self.id.eq(&other.id)
    }
}

impl<T> Eq for Id<T> {}

impl<T> PartialOrd for Id<T> {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        self.id.partial_cmp(&other.id)
    }
}

impl<T> Ord for Id<T> {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.id.cmp(&other.id)
    }
}

impl<T> Hash for Id<T> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.id.hash(state);
    }
}

impl<T> fmt::Display for Id<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.id)
    }
}
