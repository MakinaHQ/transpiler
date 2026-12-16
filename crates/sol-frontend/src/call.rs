//! Calls: external calls on constants or immutables, `@custom:array` functions, and
//! `abi.encode` around an earlier call's whole return.

use std::collections::BTreeMap;

use alloy_dyn_abi::DynSolType;
use alloy_primitives::{Selector, keccak256};
use solar::sema::{
    hir::{self, ExprKind, FunctionId},
    ty::TyKind,
};

use crate::{R, expr::Val, function::FnLowerer, plan::PendingCall, types::literal_value};

impl<'g> FnLowerer<'_, 'g> {
    pub(crate) fn call(
        &mut self,
        e: &'g hir::Expr<'g>,
        fid: FunctionId,
        callee: &'g hir::Expr<'g>,
        args: &hir::CallArgs<'g>,
    ) -> R<Val<'g>> {
        let (ctx, gcx) = (self.ctx, self.ctx.gcx);
        let f = gcx.hir.function(fid);
        let args = ctx.unnamed(args, e.span)?;
        if matches!(callee.kind, ExprKind::CallOptions(..)) {
            return Err(ctx.reject(
                callee.span,
                "call options such as `{value: ...}`",
                "native value is not supported by this frontend yet",
            ));
        }
        let tags = ctx.tags(fid);
        if tags.iter().any(|t| t.name == "array") {
            return self.array(e, fid, args);
        }
        let recv = match &callee.kind {
            ExprKind::Member(recv, _)
                if (gcx.type_of_expr(recv.id))
                    .is_some_and(|t| matches!(t.kind, TyKind::Contract(_))) =>
            {
                recv
            }
            _ => {
                return Err(ctx.reject(
                    e.span,
                    "a call that is not an external call",
                    "call functions of an interface on a constant or immutable",
                ));
            }
        };
        if let Some(t) = tags
            .iter()
            .find(|t| t.name != "notice" && t.name != "selector")
        {
            let msg = format!("unsupported tag `@custom:{}` on a called function", t.name);
            return Err(ctx.error(t.span, msg, "here", None));
        }
        let target = match self.expr(recv)? {
            Val::Lit(l) => literal_value(&l).as_address(),
            _ => None,
        };
        let target = target.ok_or_else(|| {
            let help = "call targets must be constants or immutables";
            ctx.reject(recv.span, "a call target computed at run time", help)
        })?;
        let mut ops = vec![];
        let mut with_calls = 0;
        for (a, &p) in args.iter().zip(f.parameters) {
            let before = self.plan.calls.len();
            let v = self.passed(a, gcx.type_of_item(p.into()))?;
            with_calls += usize::from(self.plan.calls.len() > before);
            ops.push(self.plan.operand(ctx, v, a.span)?);
        }
        if with_calls > 1 {
            return Err(ctx.reject(
                e.span,
                "a call with more than one argument that makes a call",
                "Solidity does not fix the order of argument evaluation; bind those calls to locals first",
            ));
        }
        let returns: Vec<_> = f
            .returns
            .iter()
            .map(|&r| gcx.type_of_item(r.into()))
            .collect();
        // A static struct return is read through its words; anything else is passed whole.
        let single_struct = match returns[..] {
            [t] if matches!(t.peel_refs().kind, TyKind::Struct(_)) => {
                ctx.static_words(t).map(|_| t)
            }
            _ => None,
        };
        let returns = match returns.as_slice() {
            [] => None,
            [t] => Some(ctx.sol_type(*t, e.span)?),
            ts => {
                let ts = ts.iter().map(|&t| ctx.sol_type(t, e.span));
                Some(DynSolType::Tuple(ts.collect::<R<_>>()?))
            }
        };
        // `@custom:selector <signature>` plans the call with the deployed function's selector
        // where the interface declares a different shape for it.
        let selector = match tags.iter().find(|t| t.name == "selector") {
            Some(t) => Selector::from_slice(&keccak256(t.content.as_bytes())[..4]),
            None => gcx.function_selector(fid),
        };
        self.plan.calls.push(PendingCall {
            target,
            selector,
            args: ops,
            function: fid,
            returns,
            used: false,
            extracts: BTreeMap::new(),
            span: e.span,
        });
        let call = self.plan.calls.len() - 1;
        Ok(match single_struct {
            Some(ty) => Val::ReturnWords {
                call,
                offset: 0,
                ty,
            },
            None => Val::Ret(call),
        })
    }

    /// A call to a `@custom:array` function: a pure function that returns its arguments as a
    /// dynamic array, since Solidity has no dynamic array literals.
    fn array(
        &mut self,
        e: &'g hir::Expr<'g>,
        fid: FunctionId,
        args: &'g [hir::Expr<'g>],
    ) -> R<Val<'g>> {
        let (ctx, gcx) = (self.ctx, self.ctx.gcx);
        let f = gcx.hir.function(fid);
        let ret = f
            .returns
            .first()
            .map(|&r| gcx.type_of_item(r.into()).peel_refs().kind);
        let element_params = f.parameters.iter().all(|&p| {
            matches!(ret, Some(TyKind::DynArray(t)) if t.peel_refs() == gcx.type_of_item(p.into()).peel_refs())
        });
        if f.contract.is_some() || f.returns.len() != 1 || !element_params {
            return Err(ctx.reject(
                e.span,
                "this `@custom:array` function",
                "it must be a free function returning its parameters as one dynamic array of their type",
            ));
        }
        let vals = args.iter().map(|a| self.expr(a)).collect::<R<_>>()?;
        Ok(Val::DynArray(vals))
    }

    /// `abi.encode(x)` where `x` is the whole static return value of an earlier call, as the
    /// first argument of an explicit extraction. Lowers to that call's raw return.
    pub(crate) fn abi_encode(
        &mut self,
        e: &'g hir::Expr<'g>,
        args: &hir::CallArgs<'g>,
    ) -> R<Val<'g>> {
        let (ctx, gcx) = (self.ctx, self.ctx.gcx);
        let args = ctx.unnamed(args, e.span)?;
        let vals = args.iter().map(|a| self.expr(a)).collect::<R<Vec<_>>>()?;
        // `abi.encode(a, b)` of every value a call returned, in order, as in
        // `(int56[] memory a, uint160[] memory b) = pool.observe(...)`.
        if let Some(Val::ReturnValue { call, .. }) = vals.first()
            && matches!(&self.plan.calls[*call].returns, Some(DynSolType::Tuple(ts)) if ts.len() == vals.len())
            && vals.iter().enumerate().all(
                |(i, v)| matches!(v, Val::ReturnValue { call: c, index } if c == call && *index == i),
            )
        {
            return Ok(Val::Ret(*call));
        }
        // `abi.encode(s)` of a struct a call returned whole.
        if let [
            Val::ReturnWords {
                call,
                offset: 0,
                ty,
            },
        ] = vals[..]
            && let [r] = gcx.hir.function(self.plan.calls[call].function).returns
            && gcx.type_of_item((*r).into()) == ty
        {
            return Ok(Val::Ret(call));
        }
        Err(ctx.reject(
            e.span,
            &format!("`{}`", ctx.snippet(e.span)),
            "abi.encode is accepted only around the whole return value of an earlier call",
        ))
    }
}
