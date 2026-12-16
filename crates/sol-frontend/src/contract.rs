//! One contract to one position: its immutables, bound through the constructor chain, then
//! one instruction per external function.

use std::collections::{BTreeMap, HashMap};

use alloy_dyn_abi::DynSolValue;
use alloy_primitives::U256;
use solar::sema::hir::{ExprKind, FunctionId, StmtKind, VariableId};
use transpiler::core::ir;

use crate::function::{self, FnLowerer};
use crate::natspec::{CONTRACT_TAGS, ContractSpec};
use crate::{R, ctx::Ctx, expr::Val, types::literal_value};

pub(crate) fn lower(mut ctx: Ctx<'_>, lock: &BTreeMap<String, String>) -> R<ir::Position> {
    ctx.immutables = bind_immutables(&ctx)?;
    let gcx = ctx.gcx;
    let contract = gcx.hir.contract(ctx.contract);
    let name = contract.name.to_string();
    let id = (lock.get(&name).and_then(|id| id.parse::<U256>().ok())).ok_or_else(|| {
        let msg = format!("`{name}` has no ID in positions.lock");
        ctx.error(contract.name.span, msg, "position", None)
    })?;
    let spec = ContractSpec::parse(&ctx)?;

    // Base functions first, each contract's in source order.
    let functions = gcx.interface_functions(ctx.contract);
    let mut functions: Vec<_> = functions.all().iter().map(|f| f.id).collect();
    let depth = |fid: FunctionId| {
        let owner = gcx.hir.function(fid).contract;
        let bases = contract.linearized_bases.iter();
        bases.clone().position(|&b| Some(b) == owner).unwrap_or(0)
    };
    functions.sort_by_key(|&f| (std::cmp::Reverse(depth(f)), gcx.hir.function(f).span.lo()));
    let instructions = (functions.into_iter())
        .map(|fid| function::lower(&ctx, &spec, fid, id))
        .collect::<R<_>>()?;
    Ok(ir::Position {
        id,
        group_id: spec.group_id,
        instructions,
        location: None,
    })
}

/// Binds every immutable of the contract by walking constructor arguments from the most
/// derived contract to its bases, then constructor bodies from the bases down. Like a YAML
/// instruction's inputs, immutables are filled by the position itself and keep their
/// declared integer type.
fn bind_immutables(ctx: &Ctx<'_>) -> R<HashMap<VariableId, ir::Literal>> {
    let gcx = ctx.gcx;
    let bases = gcx.hir.contract(ctx.contract).linearized_bases;
    for &base in bases {
        ctx.check_tags(base, CONTRACT_TAGS)?;
        for vid in gcx.hir.contract(base).variables() {
            let var = gcx.hir.variable(vid);
            if !var.is_constant() && !var.is_immutable() {
                let help = "positions have no storage; use constants or immutables";
                return Err(ctx.reject(var.span, "a state variable", help));
            }
            if var.is_immutable() && var.initializer.is_some() {
                let help = "set immutables from constructor parameters";
                return Err(ctx.reject(var.span, "an immutable with an initializer", help));
            }
        }
    }
    // Constructor parameters are this lowerer's locals.
    let mut lw = FnLowerer::new(ctx);
    for (i, &base) in bases.iter().enumerate().skip(1) {
        let Some(ctor) = gcx.hir.contract(base).ctor else {
            continue;
        };
        let modifier = bases[..i].iter().find_map(|&d| {
            let d = gcx.hir.contract(d);
            let j = d.linearized_bases.iter().position(|&x| x == base)?;
            // A bare `is Base` is recorded too, as a modifier without arguments.
            let args = d
                .linearized_bases_args
                .get(j.checked_sub(1)?)
                .copied()
                .flatten();
            args.filter(|m| !m.args.is_empty())
        });
        let Some(modifier) = modifier else { continue };
        let args = ctx.unnamed(&modifier.args, modifier.span)?;
        for (&p, a) in gcx.hir.function(ctor).parameters.iter().zip(args) {
            let v = lw.expr(a)?;
            lw.locals.insert(p, v);
        }
    }
    let mut immutables = HashMap::new();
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
            let target = (assign.and_then(|(l, _)| gcx.resolved_variable(l)))
                .filter(|&v| gcx.hir.variable(v).is_immutable());
            let (Some((_, rhs)), Some(vid)) = (assign, target) else {
                let help = "constructors may only assign their parameters to immutables";
                return Err(ctx.reject(s.span, "this constructor statement", help));
            };
            let Val::Lit(l) = lw.expr(rhs)? else {
                let help = "set immutables from constants or constructor parameters";
                return Err(ctx.reject(rhs.span, "an immutable computed at run time", help));
            };
            let ty = ctx.sol_type(gcx.type_of_item(vid.into()), gcx.hir.variable(vid).span)?;
            let value = literal_value(&l);
            let digits = match value {
                DynSolValue::Uint(v, _) => Some(v.to_string()),
                DynSolValue::Int(v, _) => Some(v.to_string()),
                _ => None,
            };
            let value =
                (digits.and_then(|d| ty.coerce_str(&d).ok())).unwrap_or_else(|| value.clone());
            lw.locals
                .insert(vid, Val::Lit(ir::Literal::Input(value.clone())));
            immutables.insert(vid, ir::Literal::Input(value));
        }
    }
    Ok(immutables)
}
