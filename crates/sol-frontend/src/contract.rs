//! One contract to one position: its immutables, bound through the constructor chain, then
//! one instruction per external function.

use std::collections::HashMap;

use alloy_dyn_abi::{DynSolType, DynSolValue};
use alloy_primitives::I256;
use solar::sema::hir::{ExprKind, FunctionId, StmtKind, VariableId};
use transpiler::core::ir;

use crate::function::{self, FnLowerer};
use crate::natspec::{CONTRACT_TAGS, ContractSpec, OWN_TAGS};
use crate::{R, ctx::Ctx, expr::Val};

pub(crate) fn lower(mut ctx: Ctx<'_>) -> R<ir::Position> {
    // Every tag reader below takes a tag's first occurrence, so repeats are rejected first.
    let bases = ctx.gcx.hir.contract(ctx.contract).linearized_bases;
    for &base in bases {
        ctx.check_tags(base, CONTRACT_TAGS)?;
    }
    for &base in &bases[1..] {
        let tags = ctx.tags(base);
        if let Some(t) = tags.iter().find(|t| OWN_TAGS.contains(&t.name.as_str())) {
            let msg = format!("`@custom:{}` on a base contract", t.name);
            let help = "positions do not inherit it; put it on each position contract";
            return Err(ctx.error(t.span, msg, "not inherited", Some(help)));
        }
    }
    ctx.immutables = bind_immutables(&ctx)?;
    let gcx = ctx.gcx;
    let contract = gcx.hir.contract(ctx.contract);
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
        .map(|fid| function::lower(&ctx, &spec, fid))
        .collect::<R<_>>()?;
    Ok(ir::Position {
        id: spec.id,
        group_id: spec.group_id,
        is_debt: spec.is_debt,
        description: spec.description,
        position_tokens: spec.position_tokens,
        instructions,
        location: None,
    })
}

/// Binds every immutable of the contract by walking constructor arguments from the most
/// derived contract to its bases, then constructor bodies from the bases down. Like a YAML
/// instruction's inputs, immutables are filled by the position itself and keep their
/// declared integer type.
fn bind_immutables(ctx: &Ctx<'_>) -> R<HashMap<VariableId, DynSolValue>> {
    let gcx = ctx.gcx;
    let bases = gcx.hir.contract(ctx.contract).linearized_bases;
    for &base in bases {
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
            let Val::Lit(value) = lw.expr(rhs)? else {
                let help = "set immutables from constants or constructor parameters";
                return Err(ctx.reject(rhs.span, "an immutable computed at run time", help));
            };
            // An untyped number such as `14400` arrives as `uint256`. Solar has checked that it
            // fits the immutable's type, so the raw word only takes that type.
            let ty = ctx.sol_type(gcx.type_of_item(vid.into()), gcx.hir.variable(vid).span)?;
            let value = match (value, ty) {
                (DynSolValue::Uint(v, _), DynSolType::Uint(bits)) => DynSolValue::Uint(v, bits),
                (DynSolValue::Uint(v, _), DynSolType::Int(bits)) => {
                    DynSolValue::Int(I256::from_raw(v), bits)
                }
                (DynSolValue::Int(v, _), DynSolType::Int(bits)) => DynSolValue::Int(v, bits),
                (value, _) => value,
            };
            lw.locals.insert(vid, Val::Lit(value.clone()));
            immutables.insert(vid, value);
        }
    }
    Ok(immutables)
}
