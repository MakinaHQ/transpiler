//! One external function to one instruction: parameters become input slots, the body's
//! straight-line statements become calls, and returned values become outputs.

use std::collections::HashMap;

use alloy_dyn_abi::DynSolType;
use alloy_primitives::U256;
use solar::sema::{
    hir::{self, ExprKind, FunctionId, StmtKind, VariableId},
    ty::TyKind,
};
use transpiler::types::{InstructionType, MetaTypeData};
use transpiler::{core::ir, meta_sol_types::MetaDynSolType};

use crate::natspec::{ContractSpec, FunctionSpec, SlotSpec};
use crate::plan::{Op, Plan, SlotKey};
use crate::{R, ctx::Ctx, expr::Val, types::literal_value};

/// Lowers one body: it owns the body's locals and the calls it plans, and reads the
/// contract-wide context.
pub(crate) struct FnLowerer<'c, 'g> {
    pub(crate) ctx: &'c Ctx<'g>,
    pub(crate) locals: HashMap<VariableId, Val<'g>>,
    pub(crate) plan: Plan,
}

pub(crate) fn lower(
    ctx: &Ctx<'_>,
    contract: &ContractSpec,
    fid: FunctionId,
    position_id: U256,
) -> R<ir::Instruction> {
    let f = ctx.gcx.hir.function(fid);
    let spec = FunctionSpec::parse(ctx, fid, contract)?;
    if !f.modifiers.is_empty() {
        let help = "positions are straight-line code";
        return Err(ctx.reject(f.span, "a function with modifiers", help));
    }
    let mut lw = FnLowerer::new(ctx);
    for (param, &p) in f.parameters.iter().enumerate() {
        let v = match meta_struct(ctx, p)? {
            true => Val::Meta(param),
            false => Val::Slot(SlotKey { param, field: None }),
        };
        lw.locals.insert(p, v);
    }
    let returned = lw.block(f.body.map(|b| b.stmts).unwrap_or_default())?;
    let outputs = (returned.unwrap_or_default().into_iter())
        .map(|v| lw.plan.operand(ctx, v, f.span))
        .collect::<R<Vec<_>>>()?;
    let accounting = spec.kind == InstructionType::Accounting;
    if accounting == outputs.is_empty() {
        let msg = "accounting functions return values and management functions return none";
        return Err(ctx.error(f.span, msg, "here", None));
    }
    // Like the YAML parser, slots are the parameters (and meta-type fields) calls read, in
    // declaration order.
    for (param, &p) in f.parameters.iter().enumerate() {
        let used = lw.plan.slots.contains(&SlotKey { param, field: None });
        if !used && !matches!(lw.locals[&p], Val::Meta(_)) {
            return Err(ctx.error(
                ctx.gcx.hir.variable(p).span,
                "this parameter is never used",
                "unused",
                Some("the YAML frontend drops unused slots; remove the parameter"),
            ));
        }
    }
    let order: Vec<_> = lw.plan.slots.iter().copied().collect();
    let index = order.iter().enumerate().map(|(i, &k)| (k, i)).collect();
    let (calls, resolve) = lw.plan.emit(ctx, index)?;
    let outputs = (outputs.into_iter())
        .map(|o| match (&o, resolve(&o)) {
            (Op::Lit(l), _) => Ok(ir::Output::Literal(literal_value(l).clone())),
            (Op::Ret(_) | Op::Word { .. }, ir::Operand::Return(i)) => Ok(ir::Output::Return(i)),
            _ => {
                let help = "return call results or constants";
                Err(ctx.reject(f.span, "returning an input or a whole struct", help))
            }
        })
        .collect::<R<_>>()?;
    let slots = (order.iter())
        .map(|&k| slot(ctx, f.parameters[k.param], k, &spec.params[k.param]))
        .collect::<R<_>>()?;
    Ok(ir::Instruction {
        protocol: spec.protocol,
        name: spec.name,
        label: spec.label,
        position_id,
        group_id: contract.group_id,
        is_debt: contract.is_debt,
        instruction_type: spec.kind,
        affected_tokens: spec.affected,
        position_tokens: match accounting {
            true => contract.position_tokens.clone(),
            false => vec![],
        },
        description: contract.description.clone(),
        action: ir::Action {
            calls,
            outputs,
            slots,
        },
    })
}

impl<'c, 'g> FnLowerer<'c, 'g> {
    pub(crate) fn new(ctx: &'c Ctx<'g>) -> Self {
        let (locals, plan) = (HashMap::new(), Plan::default());
        Self { ctx, locals, plan }
    }

    /// Walks straight-line statements; returns the values of a `return`, if any.
    fn block(&mut self, stmts: &'g [hir::Stmt<'g>]) -> R<Option<Vec<Val<'g>>>> {
        let ctx = self.ctx;
        for s in stmts {
            match &s.kind {
                StmtKind::DeclSingle(id) => {
                    let Some(init) = ctx.gcx.hir.variable(*id).initializer else {
                        let help = "initialise locals where they are declared";
                        return Err(ctx.reject(s.span, "a local without a value", help));
                    };
                    let v = self.expr(init)?;
                    // A named result keeps its return type even if unused, like a YAML `return:`.
                    if let Val::Ret(i) = v {
                        self.plan.calls[i].used = true;
                    }
                    self.locals.insert(*id, v);
                }
                StmtKind::DeclMulti(ids, init) => {
                    let Val::Ret(call) = self.expr(init)? else {
                        let help =
                            "declare several locals only from a call that returns several values";
                        return Err(ctx.reject(s.span, "this declaration", help));
                    };
                    self.plan.calls[call].used = true;
                    for (index, id) in ids.iter().enumerate() {
                        if let Some(id) = id {
                            self.locals.insert(*id, Val::ReturnValue { call, index });
                        }
                    }
                }
                StmtKind::Expr(e) if matches!(e.kind, ExprKind::Call(..)) => {
                    self.expr(e)?;
                }
                StmtKind::Return(Some(e)) => {
                    let items: Vec<_> = match &e.kind {
                        ExprKind::Tuple(items) => items.iter().map(|i| i.unwrap()).collect(),
                        _ => vec![*e],
                    };
                    // `return c.f()` of a call that returns several values would lower to one
                    // tuple output instead of one output per value.
                    let several = |i: &hir::Expr<'_>| {
                        (ctx.gcx.type_of_expr(i.id))
                            .is_some_and(|t| matches!(t.kind, TyKind::Tuple(_)))
                    };
                    if let Some(i) = items.iter().find(|i| several(i)) {
                        let help = "return values from calls that each return one value";
                        return Err(ctx.reject(i.span, "returning several values at once", help));
                    }
                    let vals = items.into_iter().map(|i| self.expr(i));
                    return vals.collect::<R<_>>().map(Some);
                }
                kind => {
                    let (what, help) = match kind {
                        StmtKind::If(..) => (
                            "branching (`if`)",
                            "positions are straight-line code; write one function per branch",
                        ),
                        StmtKind::Loop(..) => {
                            ("a loop", "positions are straight-line code; unroll it")
                        }
                        StmtKind::AssemblyBlock(..) => ("inline assembly", "use calls"),
                        StmtKind::Emit(..) => ("`emit`", "Weiroll programs cannot emit events"),
                        StmtKind::Revert(..) => (
                            "`revert`",
                            "a call that reverts already aborts the instruction",
                        ),
                        _ => (
                            "this statement",
                            "use calls, single local declarations and a final `return`",
                        ),
                    };
                    return Err(ctx.reject(s.span, what, help));
                }
            }
        }
        Ok(None)
    }
}

/// Whether a parameter is a struct named after a transpiler meta type (`MerklClaimData`,
/// ...), checked field by field against the meta type's definition.
fn meta_struct(ctx: &Ctx<'_>, p: VariableId) -> R<bool> {
    let gcx = ctx.gcx;
    let TyKind::Struct(sid) = gcx.type_of_item(p.into()).peel_refs().kind else {
        return Ok(false);
    };
    let strukt = gcx.hir.strukt(sid);
    let span = gcx.hir.variable(p).span;
    let Some(meta) = MetaDynSolType::from_name(strukt.name.as_str()) else {
        return Err(ctx.reject(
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
    let ours = (strukt.fields.iter().zip(gcx.struct_field_types(sid)))
        .map(|(&f, &t)| {
            Ok((
                gcx.hir.variable(f).name.unwrap().to_string(),
                ctx.sol_type(t, span)?,
            ))
        })
        .collect::<R<Vec<_>>>()?;
    let theirs: Vec<_> = prop_names.into_iter().zip(tuple).collect();
    if ours != theirs {
        let msg = format!(
            "struct `{}` does not match the meta type's fields {theirs:?}",
            strukt.name
        );
        return Err(ctx.error(span, msg, "meta-type parameter", None));
    }
    Ok(true)
}

fn slot(ctx: &Ctx<'_>, p: VariableId, key: SlotKey, spec: &SlotSpec) -> R<ir::Slot> {
    let gcx = ctx.gcx;
    let var = gcx.hir.variable(p);
    let name = var.name.unwrap().to_string();
    let ty = gcx.type_of_item(p.into());
    let (name, ty, meta_type) = match (key.field, ty.peel_refs().kind) {
        // A meta-type field is the slot `<parameter>.<field>`, as the YAML frontend names it.
        (Some(i), TyKind::Struct(sid)) => {
            let strukt = gcx.hir.strukt(sid);
            let field = gcx.hir.variable(strukt.fields[i]).name.unwrap().to_string();
            let slot_name = format!("{name}.{field}");
            let r#type = strukt.name.to_string();
            let meta = MetaTypeData {
                r#type,
                name,
                field,
            };
            (slot_name, gcx.struct_field_types(sid)[i], Some(meta))
        }
        (_, TyKind::Struct(_) | TyKind::DynArray(_) | TyKind::Array(..)) => {
            let help = "parameters must be elementary types or meta types for now";
            return Err(ctx.reject(var.span, "an array parameter", help));
        }
        _ => (name, ty, None),
    };
    Ok(ir::Slot {
        name,
        ty: ctx.sol_type(ty, var.span)?,
        description: spec.description.clone(),
        input_type: spec.input_type.clone(),
        meta_type,
    })
}
