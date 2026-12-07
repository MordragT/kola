use kola_span::Report;
use std::{fmt::Debug, marker::PhantomData};

use crate::{
    collection::Collection,
    input::Input,
    parser::{Failure, IterParser, Parser},
};

use super::{SplitHead, SplitTail};

/// Collects the items of an [`IterParser`] into a [`Collection`].
pub struct Collect<IP, O, C> {
    pub(super) _marker: PhantomData<(O, C)>,
    pub(super) iter: IP,
}

impl<IP, O, C> Collect<IP, O, C> {
    pub fn split_head(self) -> SplitHead<IP, O, C> {
        SplitHead {
            _marker: PhantomData,
            iter: self.iter,
        }
    }

    pub fn split_tail(self) -> SplitTail<IP, O, C> {
        SplitTail {
            _marker: PhantomData,
            iter: self.iter,
        }
    }
}

impl<IP, O, C> Clone for Collect<IP, O, C>
where
    IP: Clone,
{
    fn clone(&self) -> Self {
        Self {
            _marker: PhantomData,
            iter: self.iter.clone(),
        }
    }
}

impl<IP, O, C> Copy for Collect<IP, O, C> where IP: Copy {}

impl<I, O, C, IP> Parser<I, C::Output> for Collect<IP, O, C>
where
    I: Input,
    O: Debug,
    IP: IterParser<I, O>,
    C: Collection<I, O>,
{
    fn parse(&self, input: &mut I, report: &mut Report) -> Result<C::Output, Failure> {
        let mut state = IP::State::default();
        let mut items = C::new_with(input);

        loop {
            match self.iter.drive(&mut state, input, report)? {
                Some(o) => items.push_with(o, input),
                None => break,
            }
        }

        let output = items.finish_with(input);
        Ok(output)
    }
}
