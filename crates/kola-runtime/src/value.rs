use derive_more::From;
use enum_as_inner::EnumAsInner;
use kola_builtins::{BuiltinId, BuiltinType};
use kola_ir::instr::{Label, Tag, Witness};
use kola_utils::{DisplayWith, SerializeWith};
use serde::ser::{SerializeMap, SerializeSeq};
use std::fmt::{self, Pointer};

use crate::{
    closure::Closure, heap::Heap, list::ListIdx, record::RecordIdx, string::StringIdx,
    variant::VariantIdx,
};

/// A value produced by evaluation, stored directly or through a compact handle.
///
/// Use the originating [`Heap`] to inspect arena-backed values. Derived
/// equality compares their handles directly.
#[derive(Debug, Default, EnumAsInner, From, Clone, Copy, PartialEq)]
pub enum Value {
    /// A unit value (no value)
    #[default]
    None,
    /// A boolean value
    Bool(bool),
    /// A character value
    Char(char),
    /// A numeric value (floating point)
    Num(f64),
    /// A string value
    Str(Option<StringIdx>),
    /// A function closure (environment, function definition)
    Closure(Closure),
    /// A built-in function (e.g., `__builtin_first`)
    Builtin(BuiltinId),
    /// A tag
    Tag(Tag),
    /// A variant (tag, value)
    Variant(VariantIdx),
    /// A record (map of labels to values)
    Record(Option<RecordIdx>),
    /// A list of values
    List(Option<ListIdx>),
    /// A Type representation
    Witness(Witness),
    /// A built-in type representation
    BuiltinWitness(BuiltinType),
    /// A label
    Label(Label),
}

const _: () = assert!(Value::BYTES <= 16);

impl Value {
    pub const BYTES: usize = std::mem::size_of::<Self>();
}

impl DisplayWith<Heap> for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>, heap: &Heap) -> fmt::Result {
        match self {
            Value::None => write!(f, "()"),
            Value::Bool(b) => write!(f, "{}", b),
            Value::Char(c) => write!(f, "{}", c),
            Value::Num(n) => write!(f, "{}", n),
            Value::Str(s) => {
                if let Some(s) = s {
                    s.fmt(f, &heap.strings)
                } else {
                    write!(f, "\"\"")
                }
            }
            Value::Closure(_) => write!(f, "<closure>"),
            // Value::Cont(_) => write!(f, "<continuation>"),
            Value::Builtin(b) => write!(f, "{}", b),
            Value::Tag(t) => t.fmt(f, &heap.strings.interner),
            Value::Variant(v) => v.fmt(f, heap),
            Value::Record(r) => {
                if let Some(r) = r {
                    r.fmt(f, heap)
                } else {
                    write!(f, "{{}}")
                }
            }
            Value::List(l) => {
                if let Some(l) = l {
                    l.fmt(f, heap)
                } else {
                    write!(f, "[]")
                }
            }
            Value::Witness(w) => w.fmt(f),
            Value::BuiltinWitness(w) => w.fmt(f),
            Value::Label(l) => l.fmt(f, &heap.strings.interner),
        }
    }
}

impl SerializeWith<Heap> for Value {
    fn serialize<S>(&self, serializer: S, heap: &Heap) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        match self {
            Value::None => serializer.serialize_unit(),
            Value::Bool(b) => serializer.serialize_bool(*b),
            Value::Char(c) => serializer.serialize_char(*c),
            Value::Num(n) => serializer.serialize_f64(*n),
            Value::Str(s) => {
                if let Some(s) = s {
                    s.serialize(serializer, &heap.strings)
                } else {
                    serializer.serialize_str("")
                }
            }
            Value::Variant(v) => v.serialize(serializer, heap),
            Value::Record(r) => {
                if let Some(r) = r {
                    r.serialize(serializer, heap)
                } else {
                    let map = serializer.serialize_map(Some(0))?;
                    map.end()
                }
            }
            Value::List(l) => {
                if let Some(l) = l {
                    l.serialize(serializer, heap)
                } else {
                    let seq = serializer.serialize_seq(Some(0))?;
                    seq.end()
                }
            }
            _ => Err(serde::ser::Error::custom(
                "Cannot serialize this Value variant",
            )),
        }
    }
}

pub fn to_usize_exact(value: f64) -> Option<usize> {
    // 1. Check for special floating-point values (NaN, Inf)
    if !value.is_finite() {
        // is_finite() checks for NaN, +/- infinity
        return None;
    }

    // 2. Check if the number is an exact integer
    // `floor()` is used here. If value is 10.0, floor is 10.0. If value is 10.7, floor is 10.0.
    // So `value == value.floor()` is true ONLY if value is an exact integer.
    if value != value.floor() {
        return None; // Not an exact integer
    }

    // 3. Check if the number is positive (since usize is unsigned)
    if value < 0.0 {
        return None; // Negative number
    }

    // 4. Check for overflow against usize::MAX
    // Note: f64 can represent all integers up to 2^53 exactly.
    // usize::MAX depends on the architecture (32-bit, 64-bit).
    // So check for explicit overflow.
    if value > usize::MAX as f64 {
        return None; // Value is too large for usize
    }

    // 5. If all checks pass, it's safe to cast.
    // The cast `as usize` is then safe because we've covered all edge cases.
    Some(value as usize)
}
