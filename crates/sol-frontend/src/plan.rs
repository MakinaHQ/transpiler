//! The calls a function makes, before they are numbered. Reading a field of a struct that a
//! call returned inserts a helper call right after that call, in word order, so final call
//! indices exist only once the whole body is lowered. Until then operands are `Op`s that
//! point at pending calls, and `Plan::emit` resolves them.

use std::collections::{BTreeMap, BTreeSet, HashMap};

use alloy_dyn_abi::{DynSolType, DynSolValue};
use alloy_primitives::{Address, Selector, U256, keccak256};
use solar::{
    interface::Span,
    sema::{hir::FunctionId, ty::TyKind},
};
use transpiler::core::ir;

use crate::{R, ctx::Ctx, expr::Val};

/// The caliber helper's struct-field getter, which the frontend calls for every struct field
/// a position reads (Weiroll cannot pass a struct from one call to the next).
const EXTRACT: &str = "extractElementFromStaticTuple(bytes,uint256)";

/// An input slot: a parameter, or one field of a meta-type struct parameter.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct SlotKey {
    pub(crate) param: usize,
    pub(crate) field: Option<usize>,
}

/// An operand that still refers to pending calls.
pub(crate) enum Op {
    Lit(DynSolValue),
    Slot(SlotKey),
    Ret(usize),
    /// Word `offset` of a call's return, extracted through the caliber helper.
    Word {
        call: usize,
        offset: usize,
    },
    Tuple(Vec<Op>),
    FixedArray(Vec<Op>),
    DynArray(Vec<Op>),
}

pub(crate) struct PendingCall {
    pub(crate) target: Address,
    pub(crate) selector: Selector,
    pub(crate) args: Vec<Op>,
    pub(crate) function: FunctionId,
    pub(crate) returns: Option<DynSolType>,
    /// Whether anything reads the return, so the IR call keeps its return type.
    pub(crate) used: bool,
    /// Words read, with the type the helper returns for each, so extracted right after
    /// this call in word order.
    pub(crate) extracts: BTreeMap<usize, DynSolType>,
    pub(crate) span: Span,
}

#[derive(Default)]
pub(crate) struct Plan {
    pub(crate) calls: Vec<PendingCall>,
    /// The slots that calls and outputs read; their order is the slot order.
    pub(crate) slots: BTreeSet<SlotKey>,
}

impl Plan {
    /// Turns a value that a call or output uses into an operand, recording what it reads.
    pub(crate) fn operand<'g>(&mut self, ctx: &Ctx<'g>, v: Val<'g>, span: Span) -> R<Op> {
        let mut all = |vals: Vec<Val<'g>>| -> R<Vec<Op>> {
            vals.into_iter()
                .map(|v| self.operand(ctx, v, span))
                .collect()
        };
        Ok(match v {
            Val::Tuple(vals) => Op::Tuple(all(vals)?),
            Val::FixedArray(vals) => Op::FixedArray(all(vals)?),
            Val::DynArray(vals) => Op::DynArray(all(vals)?),
            Val::Lit(l) => Op::Lit(l),
            Val::Slot(k) => {
                self.slots.insert(k);
                Op::Slot(k)
            }
            Val::Ret(i) => {
                self.calls[i].used = true;
                Op::Ret(i)
            }
            Val::ReturnValue { .. } => {
                return Err(ctx.reject(
                    span,
                    "one value of a call that returns several",
                    "pass all of them to `abi.encode` for a helper that reads its words",
                ));
            }
            Val::Meta(_) => {
                return Err(ctx.reject(
                    span,
                    "passing a meta-type parameter whole",
                    "read its fields; each field is its own input slot",
                ));
            }
            Val::ReturnWords { call, offset, ty } => match ty.peel_refs().kind {
                // A struct is passed as a tuple of its fields, each extracted.
                TyKind::Struct(sid) => Op::Tuple(
                    (ctx.field_words(sid).into_iter())
                        .map(|(start, ty)| {
                            let offset = offset + start;
                            self.operand(ctx, Val::ReturnWords { call, offset, ty }, span)
                        })
                        .collect::<R<_>>()?,
                ),
                TyKind::Array(..) => {
                    return Err(ctx.reject(
                        span,
                        "passing on a fixed array from a returned struct",
                        "read it through a helper",
                    ));
                }
                _ => {
                    let word = ctx.sol_type(ty, span)?;
                    self.calls[call].extracts.insert(offset, word);
                    Op::Word { call, offset }
                }
            },
        })
    }

    /// Numbers the pending calls, inserting each struct's field extractions right after the
    /// call that returned it, and resolves `outputs` against the numbered calls and slots.
    pub(crate) fn emit(
        &self,
        ctx: &Ctx<'_>,
        outputs: &[Op],
    ) -> R<(Vec<ir::Call>, Vec<ir::Operand>)> {
        /// IR index of each pending call (`None`) and each word extracted from it.
        type Index = HashMap<(usize, Option<usize>), usize>;
        fn resolve(index: &Index, slots: &HashMap<SlotKey, usize>, op: &Op) -> ir::Operand {
            let all = |ops: &[Op]| ops.iter().map(|o| resolve(index, slots, o)).collect();
            match op {
                Op::Lit(l) => ir::Operand::Literal(l.clone()),
                Op::Slot(k) => ir::Operand::Slot(slots[k]),
                Op::Ret(i) => ir::Operand::Return(index[&(*i, None)]),
                Op::Word { call, offset } => ir::Operand::Return(index[&(*call, Some(*offset))]),
                Op::Tuple(ops) => ir::Operand::Tuple(all(ops)),
                Op::FixedArray(ops) => ir::Operand::FixedArray(all(ops)),
                Op::DynArray(ops) => ir::Operand::Array(all(ops)),
            }
        }
        let slots = (self.slots.iter().enumerate())
            .map(|(i, &k)| (k, i))
            .collect();
        let extract = Selector::from_slice(&keccak256(EXTRACT)[..4]);
        let mut index = HashMap::new();
        let mut calls = vec![];
        for (i, c) in self.calls.iter().enumerate() {
            index.insert((i, None), calls.len());
            calls.push(ir::Call {
                target: c.target,
                selector: c.selector,
                args: c.args.iter().map(|o| resolve(&index, &slots, o)).collect(),
                value: None,
                returns: (c.used || !c.extracts.is_empty())
                    .then(|| c.returns.clone())
                    .flatten(),
            });
            if c.extracts.is_empty() {
                continue;
            }
            let helper = (ctx.immutable_address("CALIBER_HELPER"))
                .filter(|a| !a.is_zero())
                .ok_or_else(|| {
                    let msg = "reading struct fields needs the machine's `CALIBER_HELPER`";
                    ctx.error(c.span, msg, "returns a struct", None)
                })?;
            for (&word, ty) in &c.extracts {
                index.insert((i, Some(word)), calls.len());
                let word_index = DynSolValue::Uint(U256::from(word), 256);
                calls.push(ir::Call {
                    target: helper,
                    selector: extract,
                    args: vec![
                        ir::Operand::Return(index[&(i, None)]),
                        ir::Operand::Literal(word_index),
                    ],
                    value: None,
                    returns: Some(ty.clone()),
                });
            }
        }
        let outputs = (outputs.iter())
            .map(|o| resolve(&index, &slots, o))
            .collect();
        Ok((calls, outputs))
    }
}
