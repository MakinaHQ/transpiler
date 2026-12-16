//! Expressions to values. A value is what an expression means to a Weiroll program: a
//! literal, an input slot, or all or part of an earlier call's return.

use alloy_dyn_abi::DynSolValue;
use solar::sema::hir::{self, ExprKind, ItemId, Res, VariableId};
use solar::sema::{
    builtins::Builtin,
    ty::{Ty, TyKind},
};
use solar::{
    ast::ElementaryType,
    interface::{Ident, Span},
};
use transpiler::core::ir;

use crate::{R, function::FnLowerer, plan::SlotKey, types::same_word};

#[derive(Clone)]
pub(crate) enum Val<'g> {
    Lit(ir::Literal),
    /// A parameter, or one field of a meta-type struct parameter.
    Slot(SlotKey),
    /// A meta-type struct parameter, by index; read through its fields.
    Meta(usize),
    /// The whole return value of a pending call.
    Ret(usize),
    /// A static part of type `ty` of a pending call's return, from word `offset` on.
    ReturnWords {
        call: usize,
        offset: usize,
        ty: Ty<'g>,
    },
    /// Value `index` of a pending call that returns several, bound by `(a, b) = c.f()`.
    ReturnValue {
        call: usize,
        index: usize,
    },
    /// A struct built in place, `S(a, b, ...)`.
    Tuple(Vec<Val<'g>>),
    /// An inline array, `[a, b]`.
    FixedArray(Vec<Val<'g>>),
    /// A dynamic array built by a `@custom:array` function.
    DynArray(Vec<Val<'g>>),
}

impl<'g> FnLowerer<'_, 'g> {
    fn variable(&self, id: VariableId, span: Span) -> R<Val<'g>> {
        match self.locals.get(&id) {
            Some(v) => Ok(v.clone()),
            None => self.ctx.constant(id, span).map(Val::Lit),
        }
    }

    pub(crate) fn expr(&mut self, e: &'g hir::Expr<'g>) -> R<Val<'g>> {
        let (ctx, gcx) = (self.ctx, self.ctx.gcx);
        let e = e.peel_parens();
        let is_struct = |e: &hir::Expr<'_>| {
            (gcx.type_of_expr(e.id))
                .is_some_and(|t| matches!(t.peel_refs().kind, TyKind::Struct(_)))
        };
        let struct_member = matches!(&e.kind, ExprKind::Member(base, _) if is_struct(base));
        if !struct_member && let Some(id) = gcx.resolved_variable(e) {
            return self.variable(id, e.span);
        }
        match &e.kind {
            ExprKind::Call(callee, args) => {
                let callee_ty = gcx.type_of_expr(callee.id);
                if callee_ty.is_some_and(|t| matches!(t.kind, TyKind::Type(_))) {
                    return self.conversion(e, callee, args);
                }
                match gcx.resolved_call(e).map(|r| r.res) {
                    Some(Res::Item(ItemId::Function(fid))) => {
                        return self.call(e, fid, callee, args);
                    }
                    Some(Res::Builtin(Builtin::AbiEncode)) => return self.abi_encode(e, args),
                    _ => {}
                }
            }
            ExprKind::Member(base, field) if struct_member => return self.field(e, base, *field),
            ExprKind::Array(items) => return Ok(Val::FixedArray(self.exprs(items, None, e.span)?)),
            _ => {}
        }
        if let Ok(c) = gcx.const_eval().eval_expr(e) {
            let v = ctx.const_value(c, gcx.type_of_expr(e.id), e.span)?;
            return Ok(Val::Lit(ir::Literal::Scalar(v)));
        }
        let (what, help) = match &e.kind {
            ExprKind::Binary(..) | ExprKind::Unary(..) => (
                "arithmetic on runtime values",
                "a Weiroll program only passes values between calls; compute through a helper contract call",
            ),
            ExprKind::Ternary(..) => (
                "a conditional expression",
                "positions are straight-line code",
            ),
            ExprKind::Index(..) | ExprKind::Slice(..) => {
                ("indexing", "pass whole values between calls")
            }
            ExprKind::New(..) => ("`new`", "positions cannot allocate or deploy"),
            _ => (
                "this expression",
                "use parameters, constants, immutables, calls and struct fields",
            ),
        };
        let what = format!("{what} (`{}`)", ctx.snippet(e.span));
        Err(ctx.reject(e.span, &what, help))
    }

    /// `x.field` of a meta-type parameter (its own slot) or of a struct an earlier call
    /// returned (the field's words in its return data).
    fn field(&mut self, e: &'g hir::Expr<'g>, base: &'g hir::Expr<'g>, field: Ident) -> R<Val<'g>> {
        let (ctx, gcx) = (self.ctx, self.ctx.gcx);
        let base_ty = gcx.type_of_expr(base.id).unwrap();
        let TyKind::Struct(sid) = base_ty.peel_refs().kind else {
            unreachable!()
        };
        let fields = gcx.hir.strukt(sid).fields;
        let idx = (fields
            .iter()
            .position(|&f| gcx.hir.variable(f).name == Some(field)))
        .unwrap();
        let base_val = self.expr(base)?;
        if let Val::Meta(param) = base_val {
            return Ok(Val::Slot(SlotKey {
                param,
                field: Some(idx),
            }));
        }
        if ctx.static_words(base_ty).is_none() {
            return Err(ctx.reject(
                e.span,
                "reading a field of a struct with dynamic members (bytes, string or arrays)",
                "only static structs can be split into words for the caliber helper",
            ));
        }
        let Val::ReturnWords { call, offset, .. } = base_val else {
            let help = "fields can only be read from a struct that an earlier call returned";
            return Err(ctx.reject(e.span, "this field read", help));
        };
        let types = gcx.struct_field_types(sid);
        let before: usize = types[..idx]
            .iter()
            .map(|&t| ctx.static_words(t).unwrap())
            .sum();
        let (offset, ty) = (offset + before, types[idx]);
        Ok(Val::ReturnWords { call, offset, ty })
    }

    /// `S(a, b)` builds a struct. `address(x)`, `IERC20(x)` and other conversions that keep
    /// the ABI word change nothing on the wire, so they lower to their argument.
    fn conversion(
        &mut self,
        e: &'g hir::Expr<'g>,
        callee: &'g hir::Expr<'g>,
        args: &hir::CallArgs<'g>,
    ) -> R<Val<'g>> {
        let (ctx, gcx) = (self.ctx, self.ctx.gcx);
        let args = ctx.unnamed(args, e.span)?;
        if let Some(TyKind::Type(t)) = gcx.type_of_expr(callee.id).map(|t| t.kind)
            && let TyKind::Struct(sid) = t.kind
        {
            let fields = gcx.struct_field_types(sid);
            return Ok(Val::Tuple(self.exprs(args, Some(fields), e.span)?));
        }
        let abi = |e: &hir::Expr<'_>| ctx.sol_type(gcx.type_of_expr(e.id)?, e.span).ok();
        // A conversion that cannot change the ABI word is transparent: the value keeps the
        // type it had. Converting a number literal gives it the target type.
        if let (Some(from), Some(to)) = (abi(&args[0]), abi(e))
            && same_word(&from, &to)
        {
            return self.expr(&args[0]);
        }
        if let Ok(c) = gcx.const_eval().eval_expr(e) {
            let v = ctx.const_value(c, gcx.type_of_expr(e.id), e.span)?;
            return Ok(Val::Lit(ir::Literal::Scalar(v)));
        }
        Err(ctx.reject(
            e.span,
            &format!("the conversion `{}`", ctx.snippet(e.span)),
            "only conversions that keep the ABI word, such as widening, and constant conversions are accepted",
        ))
    }

    /// Lowers a list of arguments, each where a value of its type in `tys` is expected, if
    /// given. Solidity does not fix the order in which arguments are evaluated, so at most one
    /// of them may make calls; one argument's own nested calls, as in `f(g(h()))`, are ordered.
    pub(crate) fn exprs(
        &mut self,
        args: &'g [hir::Expr<'g>],
        tys: Option<&[Ty<'g>]>,
        span: Span,
    ) -> R<Vec<Val<'g>>> {
        let mut vals = vec![];
        let mut with_calls = 0;
        for (i, a) in args.iter().enumerate() {
            let before = self.plan.calls.len();
            vals.push(match tys {
                Some(tys) => self.passed(a, tys[i])?,
                None => self.expr(a)?,
            });
            with_calls += usize::from(self.plan.calls.len() > before);
        }
        if with_calls > 1 {
            return Err(self.ctx.reject(
                span,
                "more than one argument that makes a call",
                "Solidity does not fix the order of argument evaluation; bind those calls to locals first",
            ));
        }
        Ok(vals)
    }

    /// Lowers `a` where a value of type `ty` is expected. A string literal has no type of its
    /// own in Solidity, so it becomes a `string` where one is expected and `bytes` elsewhere.
    pub(crate) fn passed(&mut self, a: &'g hir::Expr<'g>, ty: Ty<'g>) -> R<Val<'g>> {
        let to_string = |v| match v {
            DynSolValue::Bytes(b) => DynSolValue::String(String::from_utf8_lossy(&b).into_owned()),
            v => v,
        };
        let string = matches!(
            ty.peel_refs().kind,
            TyKind::Elementary(ElementaryType::String)
        );
        Ok(match self.expr(a)? {
            Val::Lit(ir::Literal::Input(v)) if string => Val::Lit(ir::Literal::Input(to_string(v))),
            Val::Lit(ir::Literal::Scalar(v)) if string => {
                Val::Lit(ir::Literal::Scalar(to_string(v)))
            }
            v => v,
        })
    }
}
