use std::{
    collections::{BTreeMap, HashMap},
    path::PathBuf,
};

use alloy::{
    dyn_abi::{DynSolType, DynSolValue},
    primitives::{Address, U256},
};

use crate::{
    core::parser::{common::SourceLocation, sol_types::YamlSolValue},
    token_list::TokenInfo,
    types::InstructionType,
};

#[derive(Debug)]
pub struct Root {
    pub tokens: BTreeMap<String, TokenInfo>,
    pub config: BTreeMap<String, InstructionTemplate>,
    pub positions: Vec<Position>,
}

#[derive(Debug)]
pub struct SolValue {
    pub r#type: DynSolType,
    pub value: DynSolValue,
    pub description: Option<String>,
}

#[derive(Debug)]
pub struct Position {
    pub id: U256,
    pub group_id: U256,
    /// Shared by every instruction; the YAML states it on each and they must agree.
    pub is_debt: bool,
    pub position_tokens: Vec<Address>,
    pub description: Option<String>,
    pub instructions: Vec<Instruction>,
    pub location: Option<SourceLocation>,
}

#[derive(Debug)]
pub struct Instruction {
    pub description: Option<String>,
    pub instruction_type: InstructionType,
    pub affected_tokens: Vec<Address>,
    pub definition: InstructionDefinition,
}

#[derive(Debug)]
pub struct InstructionDefinition {
    /// The path of instructions blueprint.
    pub blueprint_path: PathBuf,
    pub name: String,
    pub label: String,
    pub override_name: Option<String>,
    pub inputs: HashMap<String, SolValue>,
}

#[derive(Debug, Clone, PartialEq)]
pub enum InstructionTemplateEnum {
    Config(YamlSolValue),
    Raw(YamlSolValue),
    TokenInfo(TokenInfo),
    PositionVar(String),
}

#[derive(Debug, Clone, PartialEq)]
pub struct InstructionTemplate {
    pub template: InstructionTemplateEnum,
    pub is_used: bool,
}

impl InstructionTemplate {
    pub fn new(template: InstructionTemplateEnum) -> Self {
        Self {
            template,
            is_used: false,
        }
    }

    pub fn as_token(&self) -> Option<&TokenInfo> {
        match &self.template {
            InstructionTemplateEnum::TokenInfo(token) => Some(token),
            _ => None,
        }
    }

    pub fn as_type(&self) -> Option<&DynSolType> {
        match &self.template {
            InstructionTemplateEnum::Raw(raw) => Some(&raw.r#type),
            InstructionTemplateEnum::Config(config) => Some(&config.r#type),
            InstructionTemplateEnum::TokenInfo(_) => Some(&DynSolType::Address),
            InstructionTemplateEnum::PositionVar(_) => None,
        }
    }
}
