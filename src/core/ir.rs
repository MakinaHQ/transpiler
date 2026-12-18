//! Bound program IR: the input to weiroll codegen.
//!
//! Every name is resolved: operands are literals, slot indices or call indices.

use std::{collections::BTreeMap, sync::Arc};

use alloy::{
    dyn_abi::{DynSolType, DynSolValue},
    primitives::{Address, Selector, U256},
};
use miette::{Diagnostic, NamedSource, SourceSpan};
use thiserror::Error;

use crate::{
    token_list::TokenInfo,
    types::{InputType, InstructionType, MetaTypeData},
};

/// Where a position is declared, so checks after binding can still point at its source.
#[derive(Clone, PartialEq)]
pub struct SourceLocation {
    pub name: String,
    pub source: Arc<String>,
    pub span: SourceSpan,
}

/// Prints only the source name: a frontend may preprocess `source` (the YAML frontend
/// expands `!include`), so neither it nor `span` need match the file on disk.
impl std::fmt::Debug for SourceLocation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.name)
    }
}

impl SourceLocation {
    pub fn error(&self, msg: impl Into<String>) -> SourceError {
        SourceError {
            src: NamedSource::new(&self.name, self.source.to_string()),
            location: self.span,
            msg: msg.into(),
        }
    }
}

/// An error labeled at a [SourceLocation]. Renders like the YAML parser's errors.
#[derive(Debug, Error, Diagnostic)]
#[error("Parser Error")]
pub struct SourceError {
    #[source_code]
    src: NamedSource<String>,
    #[label("{msg}")]
    location: SourceSpan,
    msg: String,
}

impl SourceError {
    pub fn msg(&self) -> &str {
        &self.msg
    }
}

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
