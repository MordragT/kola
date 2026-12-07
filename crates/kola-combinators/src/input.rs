use kola_span::{Loc, SourceId, Span};
use std::fmt;

/// A token cursor with source locations and checkpoints for backtracking.
pub trait Input {
    type Token: Copy + fmt::Display + PartialEq;
    type Checkpoint: Copy;

    /// Get the source ID of the input.
    fn source_id(&self) -> SourceId;

    /// The token at the current position, without advancing.
    fn peek(&self) -> Option<Self::Token>;

    /// Consume and return the current token.
    fn advance(&mut self) -> Option<Self::Token>;

    /// Check if the input has been fully consumed.
    fn is_empty(&self) -> bool;

    /// Get the span of the current token.
    fn span(&self) -> Span;

    /// Get the span of the previous token.
    fn prev_span(&self) -> Span;

    /// Save position.
    fn checkpoint(&self) -> Self::Checkpoint;

    /// Reset to a previously saved position.
    fn reset(&mut self, checkpoint: Self::Checkpoint);

    /// Get the location of the current token.
    #[inline]
    fn loc(&self) -> Loc {
        Loc::new(self.source_id(), self.span())
    }

    /// Get the location of the previous token.
    #[inline]
    fn prev_loc(&self) -> Loc {
        Loc::new(self.source_id(), self.prev_span())
    }
}

/// A cursor over a vector of tokens and their source spans.
#[derive(Debug, Clone)]
pub struct SimpleInput<T> {
    pub source_id: SourceId,
    pub tokens: Vec<(T, Span)>,
    pub cursor: usize,
}

impl<T> Input for SimpleInput<T>
where
    T: Copy + fmt::Display + PartialEq,
{
    type Token = T;
    type Checkpoint = usize;

    #[inline]
    fn source_id(&self) -> SourceId {
        self.source_id
    }

    #[inline]
    fn peek(&self) -> Option<Self::Token> {
        self.tokens.get(self.cursor).map(|(t, _)| t.clone())
    }

    #[inline]
    fn advance(&mut self) -> Option<Self::Token> {
        let token = self.peek()?;
        self.cursor += 1;
        Some(token)
    }

    #[inline]
    fn is_empty(&self) -> bool {
        self.cursor >= self.tokens.len()
    }

    #[inline]
    fn span(&self) -> Span {
        self.tokens
            .get(self.cursor)
            .map(|(_, span)| *span)
            .unwrap_or_else(|| Span::new(0, 0))
    }

    #[inline]
    fn prev_span(&self) -> Span {
        if self.cursor == 0 {
            return Span::new(0, 0);
        }
        self.tokens
            .get(self.cursor - 1)
            .map(|(_, span)| *span)
            .unwrap_or_else(|| Span::new(0, 0))
    }

    #[inline]
    fn checkpoint(&self) -> usize {
        self.cursor
    }

    #[inline]
    fn reset(&mut self, checkpoint: usize) {
        self.cursor = checkpoint;
    }
}
