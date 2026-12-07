use std::marker::PhantomData;

/// A typed row index in its owning store.
///
/// IDs carry the row type and index. Use them with the store that assigned them
/// or with a side table keyed by that store's IDs.
#[derive(serde::Serialize, serde::Deserialize)]
#[repr(transparent)]
pub struct Id<T: ?Sized> {
    id: u32,
    t: std::marker::PhantomData<T>,
}

impl<T: ?Sized> Clone for Id<T> {
    fn clone(&self) -> Self {
        Self {
            id: self.id,
            t: std::marker::PhantomData,
        }
    }
}

impl<T: ?Sized> Copy for Id<T> {}

impl<T: ?Sized> PartialEq for Id<T> {
    fn eq(&self, other: &Self) -> bool {
        self.id == other.id
    }
}

impl<T: ?Sized> Eq for Id<T> {}

impl<T: ?Sized> PartialOrd for Id<T> {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl<T: ?Sized> Ord for Id<T> {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.id.cmp(&other.id)
    }
}

impl<T: ?Sized> std::hash::Hash for Id<T> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.id.hash(state);
    }
}

impl<T: ?Sized> std::fmt::Debug for Id<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}({})", std::any::type_name::<T>(), self.id)
    }
}

impl<T: ?Sized> Id<T> {
    #[inline]
    pub fn as_usize(self) -> usize {
        self.id as usize
    }

    #[inline]
    pub fn id(self) -> u32 {
        self.id
    }
}

impl<T> Id<T> {
    /// Construct an ID without checking that it fits in the 32-bit ID space.
    /// Values larger than `u32::MAX` are truncated.
    #[inline]
    pub fn unchecked_from_usize(id: usize) -> Self {
        Self {
            id: id as u32,
            t: PhantomData,
        }
    }

    /// Wrap an index. The caller supplies an index valid for the intended store.
    #[inline]
    pub fn new(id: u32) -> Self {
        Self { id, t: PhantomData }
    }
}

/// An iterator over a contiguous range of typed row IDs.
pub struct IdIter<T> {
    current: u32,
    end: u32,
    t: PhantomData<T>,
}

impl<T> IdIter<T> {
    /// Iterate over `start..end`. Requires `start <= end`.
    #[inline]
    pub fn new(start: u32, end: u32) -> Self {
        Self {
            current: start,
            end,
            t: PhantomData,
        }
    }
}

impl<T> Iterator for IdIter<T> {
    type Item = Id<T>;

    #[inline]
    fn next(&mut self) -> Option<Self::Item> {
        if self.current < self.end {
            let id = Id::new(self.current);
            self.current += 1;
            Some(id)
        } else {
            None
        }
    }

    #[inline]
    fn size_hint(&self) -> (usize, Option<usize>) {
        let len = (self.end - self.current) as usize;
        (len, Some(len))
    }
}

impl<T> ExactSizeIterator for IdIter<T> {}
