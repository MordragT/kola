use std::fmt;

use bumpalo::{Bump, collections::Vec};

use super::notation::{Notation, NotationRepr};

/// Control indentation and the target width used to resolve layout choices.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PrintOptions {
    /// Text written once for each indentation level after a line break.
    pub indentation: &'static str,
    /// Target line width for the fit check.
    pub width: u32,
}

impl Default for PrintOptions {
    fn default() -> Self {
        Self {
            indentation: "  ",
            width: 100,
        }
    }
}

impl PrintOptions {
    /// Use two spaces per indentation level and a target width of 100.
    pub fn new() -> Self {
        Self::default()
    }

    /// Set the text written for each indentation level.
    pub fn with_indentation(mut self, indentation: &'static str) -> Self {
        self.indentation = indentation;
        self
    }

    /// Set the target line width used for layout choices.
    pub fn with_width(mut self, width: u32) -> Self {
        self.width = width;
        self
    }
}

/// A document fragment paired with the rendering settings it inherits.
#[derive(Clone, Copy)]
struct Chunk<'a> {
    notation: &'a Notation<'a>,
    indent: u32,
    flat: bool,
}

impl<'a> Chunk<'a> {
    fn new(notation: &'a Notation<'a>) -> Self {
        Self {
            notation,
            indent: 0,
            flat: false,
        }
    }

    fn with_notation(mut self, n: &'a Notation<'a>) -> Self {
        self.notation = n;
        self
    }

    fn flatten(mut self) -> Self {
        self.flat = true;
        self
    }

    fn indent(mut self) -> Self {
        self.indent += 1;
        self
    }
    fn dedent(mut self) -> Self {
        self.indent -= 1;
        self
    }
}

/// Render a notation into a [`fmt::Write`] sink, resolving choices as it goes.
pub struct Printer<'a> {
    options: PrintOptions,
    /// Current column position
    pos: u32,
    /// A stack of chunks to print. The _top_ of the stack is the
    /// _end_ of the vector, which represents the _earliest_ part
    /// of the document to print.
    chunks: Vec<'a, Chunk<'a>>,
}

impl<'a> Printer<'a> {
    /// Start a rendering pass at column zero.
    pub fn new(notation: &'a Notation<'a>, options: PrintOptions, arena: &'a Bump) -> Self {
        let chunk = Chunk::new(notation);
        let mut chunks = Vec::new_in(arena);
        chunks.push(chunk);

        Self {
            options,
            pos: 0,
            chunks,
        }
    }

    /// Drain the pending document into `output`.
    ///
    /// A write error stops rendering immediately and can leave both the output
    /// and the printer partway through the document.
    pub fn print(&mut self, output: &mut impl fmt::Write, arena: &'a Bump) -> fmt::Result {
        use NotationRepr::*;

        while let Some(chunk) = self.chunks.pop() {
            match chunk.notation.inner.as_ref() {
                Empty => (),
                Char(c) => {
                    output.write_char(*c)?;
                    self.pos += 1;
                }
                Newline => {
                    output.write_char('\n')?;
                    for _ in 0..chunk.indent {
                        output.write_str(&self.options.indentation)?;
                    }
                    self.pos = chunk.indent;
                }
                Text(t) => {
                    output.write_str(t.inner)?;
                    self.pos += t.width;
                }
                Flat(n) => self.chunks.push(chunk.with_notation(n).flatten()),
                Indent(n) => self.chunks.push(chunk.with_notation(n).indent()),
                Dedent(n) => self.chunks.push(chunk.with_notation(n).dedent()),
                // reverse so that items are in correct order
                Concat(ns) => self
                    .chunks
                    .extend(ns.into_iter().rev().map(|n| chunk.with_notation(n))),
                Group(a, b) => {
                    // Push b first so it is on top of the stack
                    self.chunks.push(chunk.with_notation(b));
                    self.chunks.push(chunk.with_notation(a));
                }
                Choice(a, b) => {
                    if chunk.flat || self.fits(chunk.with_notation(a), arena) {
                        self.chunks.push(chunk.with_notation(a));
                    } else {
                        self.chunks.push(chunk.with_notation(b))
                    }
                }
            }
        }

        Ok(())
    }

    /// Check the candidate and any pending text up to the next line break.
    fn fits(&self, chunk: Chunk<'a>, arena: &'a Bump) -> bool {
        use NotationRepr::*;

        let mut stack = bumpalo::vec![in arena; chunk];
        let mut spilled = &self.chunks as &[_];

        let mut rem = match self.options.width.checked_sub(self.pos) {
            Some(r) => r,
            None => return false,
        };

        while let Some(chunk) = stack.pop().or_else(|| {
            spilled.split_last().map(|(chunk, chunks)| {
                spilled = chunks;
                *chunk
            })
        }) {
            match chunk.notation.inner.as_ref() {
                Empty => (),
                Char(_) => match rem.checked_sub(1) {
                    Some(r) => rem = r,
                    None => return false,
                },
                Newline => return true,
                Text(t) => match rem.checked_sub(t.width) {
                    Some(r) => rem = r,
                    None => return false,
                },
                Flat(n) => stack.push(chunk.with_notation(n).flatten()),
                Indent(n) => stack.push(chunk.with_notation(n).indent()),
                Dedent(n) => stack.push(chunk.with_notation(n).dedent()),
                Concat(ns) => stack.extend(ns.into_iter().rev().map(|n| chunk.with_notation(n))),
                Group(a, b) => {
                    stack.push(chunk.with_notation(b));
                    stack.push(chunk.with_notation(a));
                }
                Choice(a, b) => {
                    if chunk.flat {
                        stack.push(chunk.with_notation(a))
                    } else {
                        // The fallback gives later choices their shortest first line.
                        stack.push(chunk.with_notation(b))
                    }
                }
            }
        }

        true
    }
}
