//! Contract-level lowering: NatSpec metadata, immutables bound through constructor chains,
//! and one position per contract with its instructions, slots and affected tokens.

use std::{collections::BTreeMap, path::Path};

use alloy_dyn_abi::{DynSolType, DynSolValue};
use alloy_primitives::{Address, U256};
use miette::miette;
use solar::{
    interface::{Ident, Span, Symbol},
    sema::{
        hir::{ExprKind, FunctionId, ItemId, NatSpecKind, Res, StmtKind, VariableId},
        ty::TyKind,
    },
};
use transpiler::{
    core::ir,
    meta_sol_types::MetaDynSolType,
    types::{InputType, InstructionType, MetaTypeData},
};

use crate::lower::{Lowerer, Op, R, Val, integer, literal_value};

/// NatSpec tags this frontend reads, per place. Any other `@custom:` tag is an error.
const CONTRACT_TAGS: &[&str] = &["group", "label", "protocol", "debt", "position-tokens"];
const FUNCTION_TAGS: &[&str] = &[
    "management",
    "accounting",
    "harvest",
    "flashloan",
    "affected",
    "slot",
    "protocol",
    "label",
    "action",
];

pub(crate) fn read_lock(path: &Path) -> R<BTreeMap<String, String>> {
    let text = std::fs::read_to_string(path).map_err(|e| miette!("{}: {e}", path.display()))?;
    toml::from_str(&text).map_err(|e| miette!("{}: {e}", path.display()))
}

pub(crate) struct Tag {
    pub(crate) name: String,
    pub(crate) content: String,
    pub(crate) span: Span,
}

impl<'g> Lowerer<'g> {
    // ---- NatSpec ----

    /// `@custom:<name>` tags and `@notice`, in source order.
    pub(crate) fn tags(&self, item: impl Into<ItemId>) -> Vec<Tag> {
        self.gcx
            .natspec_view(item.into())
            .items()
            .iter()
            .filter_map(|t| {
                let name = match t.kind {
                    NatSpecKind::Custom { name } => name.to_string(),
                    NatSpecKind::Notice => "notice".into(),
                    _ => return None,
                };
                Some(Tag {
                    name,
                    content: t.content().trim().to_owned(),
                    span: t.span,
                })
            })
            .collect()
    }

    fn tag(&self, item: impl Into<ItemId>, name: &str) -> Option<Tag> {
        self.tags(item).into_iter().find(|t| t.name == name)
    }

    /// The first `@custom:<name>` on the contract or its bases, most derived first.
    fn inherited_tag(&self, name: &str) -> Option<Tag> {
        let c = self.gcx.hir.contract(self.contract);
        c.linearized_bases.iter().find_map(|&b| self.tag(b, name))
    }

    fn check_tags(&self, item: impl Into<ItemId>, allowed: &[&str]) -> R<()> {
        match self
            .tags(item)
            .into_iter()
            .find(|t| t.name != "notice" && !allowed.contains(&t.name.as_str()))
        {
            Some(t) => Err(self.error(
                t.span,
                format!("unsupported tag `@custom:{}`", t.name),
                "here",
                Some(&format!("this frontend reads only {}", allowed.join(", "))),
            )),
            None => Ok(()),
        }
    }

    /// Resolves a name written in NatSpec, such as `TOKEN`, in `scope`, to an address
    /// constant or immutable.
    fn natspec_address(&mut self, path: &str, scope: ItemId, span: Span) -> R<Address> {
        let segments: Vec<_> = path
            .split('.')
            .map(|s| Ident::with_dummy_span(Symbol::intern(s.trim())))
            .collect();
        let item = self.gcx.hir.item(scope);
        let res = self
            .gcx
            .source_path_resolutions(
                &segments,
                item.source(),
                match scope {
                    ItemId::Contract(c) => Some(c),
                    _ => item.contract(),
                },
            )
            .and_then(|r| r.last().and_then(|r| r.first().copied()));
        let Some(Res::Item(ItemId::Variable(vid))) = res else {
            return Err(self.error(
                span,
                format!("`{path}` does not name a constant or immutable"),
                "here",
                None,
            ));
        };
        match self.variable(vid, span)? {
            Val::Lit(l) => literal_value(&l).as_address().ok_or_else(|| {
                self.error(span, format!("`{path}` is not an address"), "here", None)
            }),
            _ => Err(self.error(span, format!("`{path}` is not a constant"), "here", None)),
        }
    }

    // ---- contract-level binding ----

    /// Binds every immutable of the contract by walking constructor arguments from the most
    /// derived contract to its bases, then constructor bodies from the bases down.
    pub(crate) fn bind_immutables(&mut self) -> R<()> {
        let gcx = self.gcx;
        let contract = gcx.hir.contract(self.contract);
        let bases = contract.linearized_bases;
        for &base in bases {
            self.check_tags(base, CONTRACT_TAGS)?;
            let b = gcx.hir.contract(base);
            for vid in b.variables() {
                let var = gcx.hir.variable(vid);
                if !var.is_constant() && !var.is_immutable() {
                    return Err(self.reject(
                        var.span,
                        "a state variable",
                        "positions have no storage; use constants or immutables",
                    ));
                }
                if var.is_immutable() && var.initializer.is_some() {
                    return Err(self.reject(
                        var.span,
                        "an immutable with an initializer",
                        "set immutables from constructor parameters",
                    ));
                }
            }
        }
        for (i, &base) in bases.iter().enumerate().skip(1) {
            let Some(ctor) = gcx.hir.contract(base).ctor else {
                continue;
            };
            let modifier = bases[..i].iter().find_map(|&d| {
                let d = gcx.hir.contract(d);
                let j = d.linearized_bases.iter().position(|&x| x == base)?;
                // A bare `is Base` is recorded too, as a modifier without arguments.
                d.linearized_bases_args
                    .get(j.checked_sub(1)?)
                    .copied()
                    .flatten()
                    .filter(|m| !m.args.is_empty())
            });
            let Some(modifier) = modifier else { continue };
            let args = self.unnamed(&modifier.args, modifier.span)?;
            for (&p, a) in gcx.hir.function(ctor).parameters.iter().zip(args) {
                let v = self.expr(a)?;
                self.env.insert(p, v);
            }
        }
        for &base in bases.iter().rev() {
            let Some(ctor) = gcx.hir.contract(base).ctor else {
                continue;
            };
            for s in gcx
                .hir
                .function(ctor)
                .body
                .map(|b| b.stmts)
                .unwrap_or_default()
            {
                let assign = match &s.kind {
                    StmtKind::Expr(e) => match &e.kind {
                        ExprKind::Assign(lhs, None, rhs) => Some((lhs, rhs)),
                        _ => None,
                    },
                    _ => None,
                };
                let target = assign.and_then(|(l, _)| gcx.resolved_variable(l));
                let (Some((_, rhs)), Some(vid)) = (assign, target) else {
                    return Err(self.reject(
                        s.span,
                        "this constructor statement",
                        "constructors may only assign their parameters to immutables",
                    ));
                };
                let v = self.expr(rhs)?;
                self.env.insert(vid, v);
            }
        }
        // Immutables are filled by the position itself, like an instruction's inputs.
        for &base in bases {
            for vid in gcx.hir.contract(base).variables() {
                if gcx.hir.variable(vid).is_immutable()
                    && let Some(Val::Lit(l)) = self.env.get(&vid)
                {
                    // Like a YAML instruction input, the value keeps its declared integer type.
                    let ty =
                        self.sol_type(gcx.type_of_item(vid.into()), gcx.hir.variable(vid).span)?;
                    let digits = match literal_value(l) {
                        DynSolValue::Uint(v, _) => Some(v.to_string()),
                        DynSolValue::Int(v, _) => Some(v.to_string()),
                        _ => None,
                    };
                    let v = digits
                        .and_then(|d| integer(&ty, &d))
                        .unwrap_or_else(|| literal_value(l).clone());
                    self.env.insert(vid, Val::Lit(ir::Literal::Input(v)));
                }
            }
            if let Some(ctor) = gcx.hir.contract(base).ctor {
                for p in gcx.hir.function(ctor).parameters {
                    self.env.remove(p);
                }
            }
        }
        Ok(())
    }

    pub(crate) fn immutable_address(&self, name: &str) -> Option<Address> {
        let contract = self.gcx.hir.contract(self.contract);
        contract.linearized_bases.iter().find_map(|&b| {
            self.gcx.hir.contract(b).variables().find_map(|vid| {
                let var = self.gcx.hir.variable(vid);
                if var.name?.as_str() != name {
                    return None;
                }
                match self.env.get(&vid)? {
                    Val::Lit(l) => literal_value(l).as_address(),
                    _ => None,
                }
            })
        })
    }

    pub(crate) fn position(&mut self, lock: &BTreeMap<String, String>) -> R<ir::Position> {
        let gcx = self.gcx;
        let contract = gcx.hir.contract(self.contract);
        let name = contract.name.to_string();
        let id = lock
            .get(&name)
            .and_then(|id| id.parse::<U256>().ok())
            .ok_or_else(|| {
                self.error(
                    contract.name.span,
                    format!("`{name}` has no ID in positions.lock"),
                    "position",
                    None,
                )
            })?;
        let group_id = self
            .tag(self.contract, "group")
            .and_then(|t| t.content.parse::<U256>().ok())
            .ok_or_else(|| {
                self.error(
                    contract.name.span,
                    "missing `@custom:group <id>`",
                    "position",
                    None,
                )
            })?;

        // Base functions first, each contract's in source order.
        let mut functions: Vec<_> = gcx
            .interface_functions(self.contract)
            .all()
            .iter()
            .map(|f| f.id)
            .collect();
        let depth = |fid: FunctionId| {
            let owner = gcx.hir.function(fid).contract;
            contract
                .linearized_bases
                .iter()
                .position(|&b| Some(b) == owner)
                .unwrap_or(0)
        };
        functions.sort_by_key(|&f| (std::cmp::Reverse(depth(f)), gcx.hir.function(f).span.lo()));

        let instructions = functions
            .into_iter()
            .map(|fid| self.instruction(fid, id, group_id))
            .collect::<R<_>>()?;
        Ok(ir::Position {
            id,
            group_id,
            instructions,
            location: None,
        })
    }

    fn instruction(
        &mut self,
        fid: FunctionId,
        position_id: U256,
        group_id: U256,
    ) -> R<ir::Instruction> {
        let gcx = self.gcx;
        let f = gcx.hir.function(fid);
        let fname = f.name.unwrap().to_string();
        self.check_tags(fid, FUNCTION_TAGS)?;
        let tags = self.tags(fid);
        let has = |n: &str| tags.iter().any(|t| t.name == n);
        let types = [
            ("management", InstructionType::Management),
            ("accounting", InstructionType::Accounting),
            ("harvest", InstructionType::Harvest),
            ("flashloan", InstructionType::FlashloanManagement),
        ];
        let instruction_type = match types.iter().filter(|(n, _)| has(n)).collect::<Vec<_>>()[..] {
            [(_, t)] => *t,
            _ => {
                return Err(self.error(
                    f.name.unwrap().span,
                    format!(
                        "`{fname}` needs exactly one of `@custom:management`, `@custom:accounting`, `@custom:harvest` or `@custom:flashloan`"
                    ),
                    "position function",
                    None,
                ));
            }
        };
        if !f.modifiers.is_empty() {
            return Err(self.reject(
                f.span,
                "a function with modifiers",
                "positions are straight-line code",
            ));
        }

        let saved = self.env.clone();
        self.calls.clear();
        self.used_slots.clear();
        let mut metas = vec![];
        for (i, &p) in f.parameters.iter().enumerate() {
            let meta = self.meta_struct(p)?;
            let v = if meta {
                Val::Meta(i)
            } else {
                Val::Slot((i, None))
            };
            self.env.insert(p, v);
            metas.push(meta);
        }
        let body = f.body.map(|b| b.stmts).unwrap_or_default();
        let returned = self.block(body)?.unwrap_or_default();
        let outputs = returned
            .into_iter()
            .map(|v| self.operand(v, f.span))
            .collect::<R<Vec<_>>>()?;
        if (instruction_type == InstructionType::Accounting) == outputs.is_empty() {
            return Err(self.error(
                f.span,
                "accounting functions return values and management functions return none",
                "here",
                None,
            ));
        }
        // Like the YAML parser, slots are the parameters (and meta-type fields) calls read, in
        // declaration order.
        for (i, &p) in f.parameters.iter().enumerate() {
            if !metas[i] && !self.used_slots.contains(&(i, None)) {
                return Err(self.error(
                    gcx.hir.variable(p).span,
                    "this parameter is never used",
                    "unused",
                    Some("the YAML frontend drops unused slots; remove the parameter"),
                ));
            }
        }
        let order: Vec<_> = self.used_slots.iter().copied().collect();
        self.slot_index = order.iter().enumerate().map(|(i, k)| (*k, i)).collect();
        let (calls, resolve) = self.finalize()?;
        let outputs = outputs
            .into_iter()
            .map(|o| match o {
                Op::Lit(l) => Ok(ir::Output::Literal(literal_value(&l).clone())),
                Op::Ret(_) | Op::Field(..) => match resolve(&o) {
                    ir::Operand::Return(i) => Ok(ir::Output::Return(i)),
                    _ => unreachable!(),
                },
                _ => Err(self.reject(
                    f.span,
                    "returning an input or a whole struct",
                    "return call results or constants",
                )),
            })
            .collect::<R<_>>()?;
        let slots = order
            .iter()
            .map(|&(i, field)| self.slot(fid, i, f.parameters[i], field))
            .collect::<R<_>>()?;
        if !has("affected") {
            return Err(self.error(
                f.name.unwrap().span,
                "missing `@custom:affected <tokens>` (or `none`)",
                "position function",
                None,
            ));
        }
        let affected_tokens = self.token_list(fid.into(), "affected")?;
        self.env = saved;

        let contract_name = gcx.hir.contract(self.contract).name;
        // A function's own `@custom:label` overrides its position's, as an instruction's does.
        let label = self
            .tag(fid, "label")
            .or_else(|| self.tag(self.contract, "label"))
            .map(|t| t.content)
            .ok_or_else(|| {
                self.error(
                    contract_name.span,
                    "missing `@custom:label`",
                    "position",
                    None,
                )
            })?;
        // A function's own `@custom:protocol` overrides its contract's, as a blueprint's does.
        let protocol = self
            .tag(fid, "protocol")
            .or_else(|| self.inherited_tag("protocol"))
            .map(|t| t.content)
            .ok_or_else(|| {
                self.error(
                    contract_name.span,
                    "no base declares `@custom:protocol`",
                    "position",
                    None,
                )
            })?;
        Ok(ir::Instruction {
            protocol,
            // `@custom:action` names the blueprint action when one position uses it several
            // times, which Solidity cannot name alike.
            name: self
                .tag(fid, "action")
                .map_or_else(|| snake_case(&fname), |t| t.content),
            label,
            position_id,
            group_id,
            is_debt: self.inherited_tag("debt").is_some(),
            instruction_type,
            affected_tokens,
            // Like the YAML frontend, position tokens apply to the accounting instruction.
            position_tokens: if instruction_type == InstructionType::Accounting {
                let bases = self.gcx.hir.contract(self.contract).linearized_bases;
                match bases
                    .iter()
                    .find(|&&b| self.tag(b, "position-tokens").is_some())
                {
                    Some(&b) => self.token_list(b.into(), "position-tokens")?,
                    None => vec![],
                }
            } else {
                vec![]
            },
            description: self.tag(self.contract, "notice").map(|t| t.content),
            action: ir::Action {
                calls,
                outputs,
                slots,
            },
        })
    }

    /// The addresses `@custom:<tag> A, B` (or `none`) on `item` names, resolved in its scope.
    fn token_list(&mut self, item: ItemId, tag: &str) -> R<Vec<Address>> {
        let Some(t) = self.tag(item, tag) else {
            return Ok(vec![]);
        };
        if t.content == "none" {
            return Ok(vec![]);
        }
        t.content
            .split([',', ' '])
            .filter(|s| !s.is_empty())
            .map(|s| self.natspec_address(s, item, t.span))
            .collect()
    }

    /// Whether a parameter is a struct named after a transpiler meta type (`MerklClaimData`,
    /// ...), checked field by field against the meta type's definition.
    fn meta_struct(&self, p: VariableId) -> R<bool> {
        let TyKind::Struct(sid) = self.gcx.type_of_item(p.into()).peel_refs().kind else {
            return Ok(false);
        };
        let strukt = self.gcx.hir.strukt(sid);
        let span = self.gcx.hir.variable(p).span;
        let Some(meta) = MetaDynSolType::from_name(strukt.name.as_str()) else {
            return Err(self.reject(
                span,
                "a struct parameter that is not a meta type",
                "struct parameters must be one of the transpiler's meta types, such as SwapData",
            ));
        };
        let DynSolType::CustomStruct {
            prop_names, tuple, ..
        } = meta.to_dyn_sol_type()
        else {
            unreachable!()
        };
        let ours = strukt
            .fields
            .iter()
            .zip(self.gcx.struct_field_types(sid))
            .map(|(&f, &t)| {
                Ok((
                    self.gcx.hir.variable(f).name.unwrap().to_string(),
                    self.sol_type(t, span)?,
                ))
            })
            .collect::<R<Vec<_>>>()?;
        let theirs: Vec<_> = prop_names.into_iter().zip(tuple).collect();
        if ours != theirs {
            return Err(self.error(
                span,
                format!(
                    "struct `{}` does not match the meta type's fields {theirs:?}",
                    strukt.name
                ),
                "meta-type parameter",
                None,
            ));
        }
        Ok(true)
    }

    fn slot(
        &mut self,
        fid: FunctionId,
        index: usize,
        p: VariableId,
        field: Option<usize>,
    ) -> R<ir::Slot> {
        let var = self.gcx.hir.variable(p);
        let name = var.name.unwrap().to_string();
        let description = self
            .gcx
            .natspec_view(fid.into())
            .parameter(index)
            .first()
            .map(|t| t.content().trim().to_owned());
        let spec = self.tags(fid).into_iter().find(|t| {
            t.name == "slot" && t.content.split_whitespace().next() == Some(name.as_str())
        });
        let input_type = match spec {
            None => None,
            Some(t) => {
                let rest = t.content[name.len()..].trim();
                if rest == "relative" {
                    Some(InputType::Relative {})
                } else if let Some(path) = rest
                    .strip_prefix("amount(")
                    .and_then(|r| r.strip_suffix(')'))
                {
                    Some(InputType::Amount {
                        token: self.natspec_address(path, fid.into(), t.span)?,
                    })
                } else {
                    return Err(self.error(
                        t.span,
                        format!("unknown slot input type `{rest}`"),
                        "here",
                        Some("write `amount(<token>)` or `relative`"),
                    ));
                }
            }
        };
        let ty = self.gcx.type_of_item(p.into());
        // A meta-type field is the slot `<parameter>.<field>`, as the YAML frontend names it.
        if let (Some(i), TyKind::Struct(sid)) = (field, ty.peel_refs().kind) {
            let strukt = self.gcx.hir.strukt(sid);
            let fname = self
                .gcx
                .hir
                .variable(strukt.fields[i])
                .name
                .unwrap()
                .to_string();
            return Ok(ir::Slot {
                name: format!("{name}.{fname}"),
                ty: self.sol_type(self.gcx.struct_field_types(sid)[i], var.span)?,
                description,
                input_type,
                meta_type: Some(MetaTypeData {
                    r#type: strukt.name.to_string(),
                    name,
                    field: fname,
                }),
            });
        }
        if matches!(
            ty.peel_refs().kind,
            TyKind::Struct(_) | TyKind::DynArray(_) | TyKind::Array(..)
        ) {
            return Err(self.reject(
                var.span,
                "an array parameter",
                "parameters must be elementary types or meta types for now",
            ));
        }
        Ok(ir::Slot {
            name,
            ty: self.sol_type(ty, var.span)?,
            description,
            input_type,
            meta_type: None,
        })
    }
}

fn snake_case(name: &str) -> String {
    let mut out = String::new();
    for (i, ch) in name.chars().enumerate() {
        if ch.is_ascii_uppercase() {
            if i > 0 {
                out.push('_');
            }
            out.push(ch.to_ascii_lowercase());
        } else {
            out.push(ch);
        }
    }
    out
}
