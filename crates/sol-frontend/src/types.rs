//! Solidity types and constants as the ABI sees them.

use alloy_dyn_abi::{DynSolType, DynSolValue};
use alloy_primitives::B256;
use solar::sema::eval::{BytesKind, ConstValue};
use solar::{
    ast::ElementaryType,
    interface::Span,
    sema::{
        hir::StructId,
        ty::{Ty, TyKind},
    },
};

use crate::{R, ctx::Ctx};

impl<'g> Ctx<'g> {
    pub(crate) fn sol_type(&self, ty: Ty<'g>, span: Span) -> R<DynSolType> {
        Ok(match ty.peel_refs().kind {
            TyKind::Elementary(el) => match el {
                ElementaryType::Address(_) => DynSolType::Address,
                ElementaryType::Bool => DynSolType::Bool,
                ElementaryType::String => DynSolType::String,
                ElementaryType::Bytes => DynSolType::Bytes,
                ElementaryType::Int(s) => DynSolType::Int(s.bits().into()),
                ElementaryType::UInt(s) => DynSolType::Uint(s.bits().into()),
                ElementaryType::FixedBytes(s) => DynSolType::FixedBytes(s.bytes().into()),
            },
            TyKind::Contract(_) => DynSolType::Address,
            TyKind::Udvt(inner, _) => self.sol_type(inner, span)?,
            TyKind::Struct(sid) => DynSolType::Tuple(
                self.gcx
                    .struct_field_types(sid)
                    .iter()
                    .map(|&t| self.sol_type(t, span))
                    .collect::<R<_>>()?,
            ),
            TyKind::DynArray(t) => DynSolType::Array(Box::new(self.sol_type(t, span)?)),
            TyKind::Array(t, n) => {
                DynSolType::FixedArray(Box::new(self.sol_type(t, span)?), n.to())
            }
            _ => {
                let what = format!("the type {}", ty.display(self.gcx));
                return Err(self.reject(span, &what, "use ABI types"));
            }
        })
    }

    /// How many words a static type takes in return data; `None` if it is dynamic.
    pub(crate) fn static_words(&self, ty: Ty<'g>) -> Option<usize> {
        let ty = self.sol_type(ty, Span::DUMMY).ok()?;
        (!ty.is_dynamic()).then(|| ty.minimum_words())
    }

    /// Each field of a static struct with the word it starts at, relative to the struct.
    pub(crate) fn field_words(&self, sid: StructId) -> Vec<(usize, Ty<'g>)> {
        let mut offset = 0;
        (self.gcx.struct_field_types(sid).iter())
            .map(|&ty| {
                let start = offset;
                offset += self.static_words(ty).unwrap();
                (start, ty)
            })
            .collect()
    }

    /// `ty` is the Solidity type of the expression or constant as written: an integer keeps
    /// it, such as `uint160(0)`, `int24(-1)` or `type(uint128).max`, and an untyped number
    /// such as `0` lowers as `uint256` (`int256` below zero), the word YAML blueprints mostly
    /// declare.
    pub(crate) fn const_value(
        &self,
        c: &ConstValue,
        ty: Option<Ty<'g>>,
        span: Span,
    ) -> R<DynSolValue> {
        Ok(match c {
            ConstValue::Int(i) => {
                let ty = ty
                    .and_then(|t| self.sol_type(t, span).ok())
                    .filter(|t| matches!(t, DynSolType::Uint(_) | DynSolType::Int(_)))
                    .unwrap_or(match i.is_negative() {
                        true => DynSolType::Int(256),
                        false => DynSolType::Uint(256),
                    });
                ty.coerce_str(&i.as_bigint().to_string()).map_err(|_| {
                    self.reject(span, &format!("the value {i:?}"), "it must fit its type")
                })?
            }
            ConstValue::Bool(b) => DynSolValue::Bool(*b),
            ConstValue::FixedBytes(b) => {
                DynSolValue::FixedBytes(B256::right_padding_from(b.as_slice()), b.size().into())
            }
            ConstValue::Address(a) | ConstValue::Contract(_, a) => DynSolValue::Address(*a),
            ConstValue::Udvt(_, inner) => self.const_value(inner, ty, span)?,
            ConstValue::Bytes(s, BytesKind::String) => {
                DynSolValue::String(String::from_utf8_lossy(s.as_byte_str()).into_owned())
            }
            ConstValue::Bytes(s, _) => DynSolValue::Bytes(s.as_byte_str().to_vec()),
            other => {
                return Err(self.reject(
                    span,
                    &format!("the constant value {other:?}"),
                    "constants must be integers, booleans, addresses, fixed bytes or bytes",
                ));
            }
        })
    }
}

/// Whether converting `from` to `to` leaves every value's ABI word unchanged: widening keeps
/// unsigned (zero-padded), signed (sign-extended) and fixed-bytes (right-padded) words, an
/// address is a `uint160`, and the 32-byte types share one word.
pub(crate) fn same_word(from: &DynSolType, to: &DynSolType) -> bool {
    use DynSolType::*;
    let full = |t: &DynSolType| matches!(t, Uint(256) | Int(256) | FixedBytes(32));
    match (from, to) {
        (Address, Address) | (Address, Uint(160)) | (Uint(160), Address) => true,
        (Uint(a), Uint(b)) | (Int(a), Int(b)) | (FixedBytes(a), FixedBytes(b)) => a <= b,
        _ => full(from) && full(to),
    }
}
