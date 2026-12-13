use bumpalo::Bump;
use std::rc::Rc;

/// Build notation fragments in a bump arena.
pub trait Arena<'a> {
    /// Create a fragment that renders as empty text.
    fn empty(&'a self) -> Notation<'a>;
    /// Start a new line at the current indentation level.
    fn newline(&'a self) -> Notation<'a>;
    /// Display a literal character. Use [`Self::newline`] for line breaks.
    fn just(&'a self, c: char) -> Notation<'a>;
    /// Display text exactly as-is. The text should not contain a newline!
    fn notate(&'a self, s: &'a str) -> Notation<'a>;
    /// Display the specified notations immediately following each other.
    fn concat(&'a self, items: &'a [Notation<'a>]) -> Notation<'a>;
}

impl<'a> Arena<'a> for Bump {
    fn empty(&'a self) -> Notation<'a> {
        let repr = NotationRepr::Empty;
        Notation::new(repr, self)
    }

    fn newline(&'a self) -> Notation<'a> {
        let repr = NotationRepr::Newline;
        Notation::new(repr, self)
    }

    fn just(&'a self, c: char) -> Notation<'a> {
        let repr = NotationRepr::Char(c);
        Notation::new(repr, self)
    }

    fn notate(&'a self, s: &'a str) -> Notation<'a> {
        let width = s.len() as u32; // TODO proper width calculation

        let text = TextNotation::new(s, width);
        let repr = NotationRepr::Text(text);
        Notation::new(repr, self)
    }

    fn concat(&'a self, items: &'a [Notation<'a>]) -> Notation<'a> {
        let repr = NotationRepr::Concat(items);
        Notation::new(repr, self)
    }
}

/// A text fragment and the width charged for it during layout.
#[derive(Debug, Clone)]
pub struct TextNotation<'a> {
    pub(super) inner: &'a str,
    pub(super) width: u32,
}

impl<'a> TextNotation<'a> {
    pub fn new(inner: &'a str, width: u32) -> Self {
        Self { inner, width }
    }
}

/// The primitives the printer walks when rendering a document.
#[derive(Debug, Clone)]
pub enum NotationRepr<'a> {
    Empty,
    Newline,
    Char(char),
    Text(TextNotation<'a>),
    Flat(Notation<'a>),
    Indent(Notation<'a>),
    Dedent(Notation<'a>),
    Concat(&'a [Notation<'a>]),
    Group(Notation<'a>, Notation<'a>), // TODO better name to not confuse with wadler style group ?
    Choice(Notation<'a>, Notation<'a>),
}

/// A document fragment with layout choices that the printer resolves at render time.
///
/// Clones share the arena-backed fragment, so alternative layouts can reuse it.
#[derive(Debug, Clone)]
pub struct Notation<'a> {
    pub(super) inner: Rc<NotationRepr<'a>, &'a Bump>,
}

impl<'a> Notation<'a> {
    fn new(repr: NotationRepr<'a>, arena: &'a Bump) -> Self {
        let inner = Rc::new_in(repr, arena);

        Self { inner }
    }

    /// Whether this is the empty fragment returned by [`Arena::empty`].
    pub fn is_empty(&self) -> bool {
        matches!(self.inner.as_ref(), NotationRepr::Empty)
    }

    /// Use the preferred option of every choice in this notation, regardless of width.
    /// Explicit newlines still produce line breaks. To keep the result on one line,
    /// use preferred layouts that contain no explicit newlines.
    pub fn flatten(self, arena: &'a Bump) -> Self {
        let repr = NotationRepr::Flat(self);
        Self::new(repr, arena)
    }

    /// Increase the indentation level by one for line breaks in this fragment.
    /// The first line continues at the current column.
    pub fn indent(self, arena: &'a Bump) -> Self {
        let repr = NotationRepr::Indent(self);
        Self::new(repr, arena)
    }

    /// Decrease the indentation level by one for line breaks in this fragment.
    /// The first line continues at the current column.
    ///
    /// The resulting fragment must render at an indentation level of at least one.
    pub fn dedent(self, arena: &'a Bump) -> Self {
        let repr = NotationRepr::Dedent(self);
        Self::new(repr, arena)
    }

    /// Prefer `self` if it fits on the current line, including any document text
    /// that follows it before the next line break. Use `other` as the fallback.
    ///
    /// Lookahead through nested choices assumes the fallback offers a first line
    /// at least as short as any first line of the preferred layout.
    pub fn or(self, other: Self, arena: &'a Bump) -> Self {
        let repr = NotationRepr::Choice(self, other);
        Self::new(repr, arena)
    }

    /// Place `other` immediately after this fragment.
    pub fn then(self, other: Self, arena: &'a Bump) -> Self {
        let repr = NotationRepr::Group(self, other);
        Self::new(repr, arena)
    }

    /// Place this fragment between `left` and `right`.
    pub fn enclose(self, left: Self, right: Self, arena: &'a Bump) -> Self {
        let buf = bumpalo::vec![in arena; left, self, right];
        arena.concat(buf.into_bump_slice())
    }

    /// Use `delim` on both sides of this fragment.
    pub fn enclose_by(self, delim: Self, arena: &'a Bump) -> Self {
        let buf = bumpalo::vec![in arena; delim.clone(), self, delim];
        arena.concat(buf.into_bump_slice())
    }
}
