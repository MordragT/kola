use kola_ir::instr::Func;

use crate::env::EnvIdx;

/// A function paired with the environment captured when it was created.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Closure {
    /// Handle into the heap's environment arena.
    pub env: EnvIdx,
    /// The function's parameter and IR body.
    pub func: Func,
}

const _: () = assert!(Closure::BYTES <= 12);

impl Closure {
    pub const BYTES: usize = std::mem::size_of::<Self>();

    /// Pair a function with its captured environment.
    #[inline]
    pub fn new(env: EnvIdx, func: Func) -> Self {
        Self { env, func }
    }
}
