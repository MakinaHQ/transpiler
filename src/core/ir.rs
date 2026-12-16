//! Bound program IR: the input to weiroll codegen.
//!
//! Every name is resolved: operands are literals, slot indices or call indices.

use std::collections::BTreeMap;

use alloy::{
    dyn_abi::{DynSolType, DynSolValue},
    primitives::{Address, Selector, U256},
};

use crate::{
    core::parser::common::SourceLocation,
    token_list::TokenInfo,
    types::{InputType, InstructionType, MetaTypeData},
};

#[derive(Debug, Clone, PartialEq)]
pub struct Program {
    pub tokens: BTreeMap<String, TokenInfo>,
    /// One entry per source position, in declaration order (IDs need not be unique).
    pub positions: Vec<Position>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Position {
    pub id: U256,
    pub group_id: U256,
    pub is_debt: bool,
    pub description: Option<String>,
    /// Written only to the leaves of accounting instructions.
    pub position_tokens: Vec<Address>,
    pub instructions: Vec<Instruction>,
    pub location: Option<SourceLocation>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Instruction {
    /// Rootfile keys.
    pub protocol: String,
    pub name: String,
    pub label: String,
    pub instruction_type: InstructionType,
    pub affected_tokens: Vec<Address>,
    pub action: Action,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Action {
    pub calls: Vec<Call>,
    /// Reserved slots, in rootfile order.
    pub outputs: Vec<Output>,
    /// Input slots. The rootfile index of `slots[i]` is `outputs.len() + i`.
    pub slots: Vec<Slot>,
}

impl Action {
    /// Whether an operand or output reads the return of `calls[index]`.
    pub fn consumes_return(&self, index: usize) -> bool {
        fn reads(operand: &Operand, index: usize) -> bool {
            match operand {
                Operand::Return(i) => *i == index,
                Operand::Tuple(operands)
                | Operand::Array(operands)
                | Operand::FixedArray(operands) => {
                    operands.iter().any(|operand| reads(operand, index))
                }
                Operand::Literal(_) | Operand::Slot(_) => false,
            }
        }
        self.calls
            .iter()
            .flat_map(|call| call.args.iter().chain(&call.value))
            .any(|operand| reads(operand, index))
            || self.outputs.contains(&Output::Return(index))
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct Call {
    pub target: Address,
    pub selector: Selector,
    pub args: Vec<Operand>,
    /// Native value (`msg.value`): a literal or a slot, never a return.
    pub value: Option<Operand>,
    /// Set only when a later operand or output consumes this call's return.
    pub returns: Option<DynSolType>,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Operand {
    /// A constant, encoded as described in `codegen::transpile_literal`.
    Literal(DynSolValue),
    /// Index into [Action::slots].
    Slot(usize),
    /// Index into [Action::calls] of an earlier call.
    Return(usize),
    Tuple(Vec<Operand>),
    Array(Vec<Operand>),
    FixedArray(Vec<Operand>),
}

#[derive(Debug, Clone, PartialEq)]
pub enum Output {
    /// Index into [Action::calls].
    Return(usize),
    Literal(DynSolValue),
}

#[derive(Debug, Clone, PartialEq)]
pub struct Slot {
    /// The placeholder in the state is `keccak256(name)`.
    pub name: String,
    pub ty: DynSolType,
    pub description: Option<String>,
    pub input_type: Option<InputType>,
    pub meta_type: Option<MetaTypeData>,
}
