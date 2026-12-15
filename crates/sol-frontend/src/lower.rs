//! Expression- and statement-level lowering of position functions into IR calls.

use std::{
    collections::{BTreeMap, BTreeSet, HashMap},
    fmt::Display,
    ops::ControlFlow,
    path::{Path, PathBuf},
};

use alloy_dyn_abi::{DynSolType, DynSolValue};
use alloy_primitives::{Address, B256, Selector, U256, keccak256};
use miette::{LabeledSpan, NamedSource, miette};
use solar::{
    ast::ElementaryType,
    interface::{
        Session, Span,
        source_map::{FileName, SourceMap},
    },
    sema::{
        Compiler,
        builtins::Builtin,
        eval::ConstValue,
        hir::{self, CallArgsKind, ContractId, ExprKind, FunctionId, ItemId, Res, StmtKind},
        hir::{StructId, VariableId},
        ty::{Gcx, Ty, TyKind},
    },
};
use transpiler::core::{ir, validate::validate_program};

pub(crate) type R<T> = miette::Result<T>;

/// The caliber helper's struct-field getter, which the frontend calls for every struct field
/// a position reads (Weiroll cannot pass a struct from one call to the next).
const EXTRACT: &str = "extractElementFromStaticTuple(bytes,uint256)";

/// Lowers every concrete contract defined in `source` to one position each, in source order.
/// Position IDs come from `lock`, a TOML map from contract name to decimal ID. Relative
/// imports resolve from the importing file.
pub fn lower(source: &Path, lock: &Path) -> R<ir::Program> {
    let source = source
        .canonicalize()
        .map_err(|e| miette!("{}: {e}", source.display()))?;
    let root = source.parent().unwrap().to_path_buf();
    let lock = crate::position::read_lock(lock)?;

    // Without a base path, relative imports resolve from the importing file's absolute path.
    let sess = Session::builder().with_stderr_emitter().build();
    let mut compiler = Compiler::new(sess);
    let analysed = compiler.enter_mut(|c| -> solar::interface::Result<bool> {
        let mut pcx = c.parse();
        pcx.load_files([source.as_path()])?;
        pcx.parse();
        if c.lower_asts()? == ControlFlow::Break(()) {
            return Ok(false);
        }
        let analysed = c.analysis()? == ControlFlow::Continue(());
        // Some errors, such as a bad address checksum, do not stop analysis.
        c.sess().dcx.has_errors()?;
        Ok(analysed)
    });
    if !matches!(analysed, Ok(true)) {
        return Err(miette!(
            "Solar could not analyse {} (errors above)",
            source.display()
        ));
    }

    let program = compiler.enter(|c| {
        let gcx = c.gcx();
        let sm = c.sess().source_map();
        let in_source = |span: Span| {
            matches!(&sm.lookup_source_file(span.lo()).name, FileName::Real(p) if *p == source)
        };
        let mut contracts: Vec<_> = gcx
            .hir
            .contracts_enumerated()
            .filter(|(_, c)| c.kind.is_contract() && !c.is_abstract() && in_source(c.span))
            .collect();
        contracts.sort_by_key(|(_, c)| c.span.lo());

        let mut positions = vec![];
        for (cid, _) in &contracts {
            let mut lw = Lowerer::new(gcx, sm, root.clone(), *cid);
            lw.bind_immutables()?;
            positions.push(lw.position(&lock)?);
        }
        let names: Vec<_> = contracts.iter().map(|(_, c)| c.name.to_string()).collect();
        if let Some(extra) = lock.keys().find(|k| !names.contains(k)) {
            return Err(miette!(
                "positions.lock lists `{extra}`, which is not a contract in {}",
                source.display()
            ));
        }
        Ok(ir::Program {
            tokens: BTreeMap::new(),
            positions,
        })
    })?;
    validate_program(&program)?;
    Ok(program)
}

/// A value during lowering.
#[derive(Clone)]
pub(crate) enum Val {
    Lit(ir::Literal),
    /// A parameter of the entry function, or one field of a meta-type struct parameter.
    Slot(SlotKey),
    /// A meta-type struct parameter, by index; read through its fields.
    Meta(usize),
    /// The whole return value of a pending call.
    Ret(usize),
    /// A static part of a pending call's return value, starting at word `offset` of the
    /// return data: a struct (`sid`) or, when `sid` is `None`, one word.
    Sub {
        call: usize,
        offset: usize,
        sid: Option<StructId>,
    },
    /// `abi.encode(...)` of a pending call's whole return value: its raw return bytes.
    Encoded(usize),
    /// Value `index` of a pending call that returns several, bound by `(a, b) = c.f()`.
    Part {
        call: usize,
        index: usize,
    },
    /// A struct built in place, `S(a, b, ...)`.
    Tuple(Vec<Val>),
    /// A dynamic array built by a `@custom:array` function, or (`true`) an inline fixed array.
    Array(Vec<Val>, bool),
}

/// `(parameter index, meta-type field index)`.
pub(crate) type SlotKey = (usize, Option<usize>);

/// An operand that still refers to pending calls.
pub(crate) enum Op {
    Lit(ir::Literal),
    Slot(SlotKey),
    Ret(usize),
    /// Word `.1` of call `.0`'s return, extracted through the caliber helper.
    Field(usize, usize),
    Tuple(Vec<Op>),
    Array(Vec<Op>, bool),
}

pub(crate) struct PendingCall {
    target: Address,
    selector: Selector,
    args: Vec<Op>,
    returns: Option<DynSolType>,
    /// The static return data as words, with the type the helper returns for each; `None`
    /// when the return holds dynamic data.
    words: Option<Vec<DynSolType>>,
    /// Each returned value's first word and struct, when `words` is known.
    parts: Vec<(usize, Option<StructId>)>,
    used: bool,
    /// Words read, so extracted right after this call in word order.
    extracts: BTreeSet<usize>,
    span: Span,
}

pub(crate) struct Lowerer<'g> {
    pub(crate) gcx: Gcx<'g>,
    pub(crate) sm: &'g SourceMap,
    pub(crate) root: PathBuf,
    pub(crate) contract: ContractId,
    pub(crate) env: HashMap<VariableId, Val>,
    pub(crate) calls: Vec<PendingCall>,
    /// Parameters the current function reads, and their slot order once known.
    pub(crate) used_slots: BTreeSet<SlotKey>,
    pub(crate) slot_index: HashMap<SlotKey, usize>,
}

impl<'g> Lowerer<'g> {
    fn new(gcx: Gcx<'g>, sm: &'g SourceMap, root: PathBuf, contract: ContractId) -> Self {
        Self {
            gcx,
            sm,
            root,
            contract,
            env: HashMap::new(),
            calls: vec![],
            used_slots: BTreeSet::new(),
            slot_index: HashMap::new(),
        }
    }

    // ---- diagnostics ----

    pub(crate) fn error(
        &self,
        span: Span,
        msg: impl Display,
        label: &str,
        help: Option<&str>,
    ) -> miette::Report {
        let file = self.sm.lookup_source_file(span.lo());
        let start = (span.lo().0 - file.start_pos.0) as usize;
        let len = (span.hi().0 - span.lo().0) as usize;
        let name = match &file.name {
            FileName::Real(p) => p
                .strip_prefix(&self.root)
                .unwrap_or(p)
                .display()
                .to_string(),
            other => format!("{other:?}"),
        };
        let labels = vec![LabeledSpan::at(start..start + len, label)];
        let report = match help {
            Some(help) => miette!(labels = labels, help = help.to_owned(), "{msg}"),
            None => miette!(labels = labels, "{msg}"),
        };
        report.with_source_code(NamedSource::new(name, file.src.to_string()))
    }

    pub(crate) fn reject(&self, span: Span, what: &str, help: &str) -> miette::Report {
        self.error(
            span,
            format!("{what} is outside the position subset"),
            "not lowerable",
            Some(help),
        )
    }

    fn snippet(&self, span: Span) -> String {
        self.sm.span_to_snippet(span).unwrap_or_default()
    }

    // ---- values ----

    pub(crate) fn variable(&mut self, id: VariableId, span: Span) -> R<Val> {
        if let Some(v) = self.env.get(&id) {
            return Ok(v.clone());
        }
        let var = self.gcx.hir.variable(id);
        let name = var.name.map(|n| n.to_string()).unwrap_or_default();
        if var.is_constant() {
            let c = self.gcx.const_eval().eval_var(id).map_err(|e| {
                self.error(
                    span,
                    format!("could not fold constant `{name}`: {e:?}"),
                    "here",
                    None,
                )
            })?;
            let v = self.const_value(c, Some(self.gcx.type_of_item(id.into())), span)?;
            // A constant of the position contract itself plays the role of an instruction
            // input; other constants are blueprint scalars.
            return Ok(Val::Lit(if var.contract == Some(self.contract) {
                ir::Literal::Input(v)
            } else {
                ir::Literal::Scalar(v)
            }));
        }
        if var.is_immutable() {
            return Err(self.error(
                span,
                format!("immutable `{name}` is not set from a constructor argument chain"),
                "unbound",
                Some("set it in a constructor from a parameter that a derived contract passes"),
            ));
        }
        Err(self.reject(
            span,
            &format!("reading `{name}`"),
            "positions read only parameters, locals, constants and immutables",
        ))
    }

    /// `ty` is the Solidity type of the expression or constant as written: an integer keeps
    /// it, such as `uint160(0)`, `int24(-1)` or `type(uint128).max`, and an untyped number
    /// such as `0` lowers as `uint256` (`int256` below zero), the word YAML blueprints mostly
    /// declare.
    fn const_value(&self, c: &ConstValue, ty: Option<Ty<'g>>, span: Span) -> R<DynSolValue> {
        Ok(match c {
            ConstValue::Int(i) => {
                let ty = ty
                    .and_then(|t| self.sol_type(t, span).ok())
                    .filter(|t| matches!(t, DynSolType::Uint(_) | DynSolType::Int(_)))
                    .unwrap_or(match i.is_negative() {
                        true => DynSolType::Int(256),
                        false => DynSolType::Uint(256),
                    });
                integer(&ty, &i.as_bigint().to_string()).ok_or_else(|| {
                    self.reject(span, &format!("the value {i:?}"), "it must fit its type")
                })?
            }
            ConstValue::Bool(b) => DynSolValue::Bool(*b),
            ConstValue::FixedBytes(b) => {
                DynSolValue::FixedBytes(B256::right_padding_from(b.as_slice()), b.size().into())
            }
            ConstValue::Address(a) | ConstValue::Contract(_, a) => DynSolValue::Address(*a),
            ConstValue::Udvt(_, inner) => self.const_value(inner, None, span)?,
            ConstValue::Bytes(s, solar::sema::eval::BytesKind::String) => {
                DynSolValue::String(String::from_utf8_lossy(s.as_byte_str()).into_owned())
            }
            ConstValue::Bytes(s, _) => DynSolValue::Bytes(s.as_byte_str().to_vec()),
            other => {
                return Err(self.reject(
                    span,
                    &format!("the constant value {other:?}"),
                    "constants must be integers, booleans, addresses, fixed bytes or bytes",
                ));
            }
        })
    }

    fn is_struct(&self, e: &hir::Expr<'_>) -> bool {
        self.gcx
            .type_of_expr(e.id)
            .is_some_and(|t| matches!(t.peel_refs().kind, TyKind::Struct(_)))
    }

    pub(crate) fn expr(&mut self, e: &'g hir::Expr<'g>) -> R<Val> {
        let e = e.peel_parens();
        let struct_member = matches!(&e.kind, ExprKind::Member(base, _) if self.is_struct(base));
        if !struct_member && let Some(id) = self.gcx.resolved_variable(e) {
            return self.variable(id, e.span);
        }
        match &e.kind {
            ExprKind::Call(callee, args) => {
                if self
                    .gcx
                    .type_of_expr(callee.id)
                    .is_some_and(|t| matches!(t.kind, TyKind::Type(_)))
                {
                    return self.conversion(e, callee, args);
                }
                match self.gcx.resolved_call(e).map(|r| r.res) {
                    Some(Res::Item(ItemId::Function(fid))) => {
                        return self.call(e, fid, callee, args);
                    }
                    Some(Res::Builtin(Builtin::AbiEncode)) => return self.abi_encode(e, args),
                    _ => {}
                }
            }
            ExprKind::Member(base, field) if struct_member => {
                return self.field(e, base, *field);
            }
            ExprKind::Array(items) => {
                let vals = items.iter().map(|i| self.expr(i)).collect::<R<_>>()?;
                return Ok(Val::Array(vals, true));
            }
            _ => {}
        }
        if let Ok(c) = self.gcx.const_eval().eval_expr(e) {
            let ty = self.gcx.type_of_expr(e.id);
            return Ok(Val::Lit(ir::Literal::Scalar(
                self.const_value(c, ty, e.span)?,
            )));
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
        Err(self.reject(
            e.span,
            &format!("{what} (`{}`)", self.snippet(e.span)),
            help,
        ))
    }

    /// `x.field` of a struct an earlier call returned: the field's words in its return data.
    fn field(
        &mut self,
        e: &'g hir::Expr<'g>,
        base: &'g hir::Expr<'g>,
        field: solar::interface::Ident,
    ) -> R<Val> {
        let base_ty = self.gcx.type_of_expr(base.id).unwrap();
        let TyKind::Struct(sid) = base_ty.peel_refs().kind else {
            unreachable!()
        };
        let fields = self.gcx.hir.strukt(sid).fields;
        let idx = fields
            .iter()
            .position(|&f| self.gcx.hir.variable(f).name == Some(field))
            .unwrap();
        let base_val = self.expr(base)?;
        if let Val::Meta(p) = base_val {
            return Ok(Val::Slot((p, Some(idx))));
        }
        if self.words_of(base_ty).is_none() {
            return Err(self.reject(
                e.span,
                "reading a field of a struct with dynamic members (bytes, string or arrays)",
                "only static structs can be split into words for the caliber helper",
            ));
        }
        let Val::Sub { call, offset, .. } = base_val else {
            return Err(self.reject(
                e.span,
                "this field read",
                "fields can only be read from a struct that an earlier call returned",
            ));
        };
        let types = self.gcx.struct_field_types(sid);
        let before: usize = types[..idx]
            .iter()
            .map(|&t| self.words_of(t).map_or(0, |w| w.len()))
            .sum();
        let sid = match types[idx].peel_refs().kind {
            TyKind::Struct(s) => Some(s),
            _ => None,
        };
        Ok(Val::Sub {
            call,
            offset: offset + before,
            sid,
        })
    }

    pub(crate) fn unnamed(&self, args: &hir::CallArgs<'g>, span: Span) -> R<&'g [hir::Expr<'g>]> {
        match args.kind {
            CallArgsKind::Unnamed(a) => Ok(a),
            CallArgsKind::Named(_) => {
                Err(self.reject(span, "named arguments", "pass arguments by position"))
            }
        }
    }

    /// `address(x)`, `IERC20(x)` and other conversions between address-like types change
    /// nothing on the wire, so they lower to their argument.
    fn conversion(
        &mut self,
        e: &'g hir::Expr<'g>,
        callee: &'g hir::Expr<'g>,
        args: &hir::CallArgs<'g>,
    ) -> R<Val> {
        let args = self.unnamed(args, e.span)?;
        if let Some(TyKind::Type(t)) = self.gcx.type_of_expr(callee.id).map(|t| t.kind)
            && let TyKind::Struct(sid) = t.kind
        {
            let fields = self.gcx.struct_field_types(sid);
            return Ok(Val::Tuple(
                args.iter()
                    .zip(fields)
                    .map(|(a, &t)| self.passed(a, t))
                    .collect::<R<_>>()?,
            ));
        }
        let from = self.gcx.type_of_expr(args[0].id);
        let to = self.gcx.type_of_expr(callee.id).map(|t| match t.kind {
            TyKind::Type(inner) => inner,
            _ => t,
        });
        // A conversion that cannot change the ABI word is transparent: the value keeps the
        // type it had. Converting a number literal gives it the target type.
        if let (Some(from), Some(to)) = (from.and_then(word_kind), to.and_then(word_kind))
            && same_word(from, to)
        {
            return self.expr(&args[0]);
        }
        if let Ok(c) = self.gcx.const_eval().eval_expr(e) {
            let ty = self.gcx.type_of_expr(e.id);
            return Ok(Val::Lit(ir::Literal::Scalar(
                self.const_value(c, ty, e.span)?,
            )));
        }
        Err(self.reject(
            e.span,
            &format!("the conversion `{}`", self.snippet(e.span)),
            "only conversions that keep the ABI word, such as widening, and constant conversions are accepted",
        ))
    }

    /// `abi.encode(x)` where `x` is the whole static return value of an earlier call, as the
    /// first argument of an explicit extraction. Lowers to that call's raw return.
    fn abi_encode(&mut self, e: &'g hir::Expr<'g>, args: &hir::CallArgs<'g>) -> R<Val> {
        let args = self.unnamed(args, e.span)?;
        let vals = args.iter().map(|a| self.expr(a)).collect::<R<Vec<_>>>()?;
        let subs: Vec<_> = vals
            .iter()
            .filter_map(|v| match v {
                Val::Sub { call, offset, sid } => Some((*call, (*offset, *sid))),
                _ => None,
            })
            .collect();
        // `abi.encode(a, b)` of every value a call returned, in order, as in
        // `(int56[] memory a, uint160[] memory b) = pool.observe(...)`.
        if let Some(Val::Part { call, .. }) = vals.first()
            && matches!(&self.calls[*call].returns, Some(DynSolType::Tuple(ts)) if ts.len() == vals.len())
            && vals
                .iter()
                .enumerate()
                .all(|(i, v)| matches!(v, Val::Part { call: c, index } if c == call && *index == i))
        {
            return Ok(Val::Encoded(*call));
        }
        if let Some(&(call, _)) = subs.first()
            && subs.len() == vals.len()
            && subs.iter().all(|(c, _)| *c == call)
            && subs
                .iter()
                .map(|(_, p)| *p)
                .eq(self.calls[call].parts.iter().copied())
        {
            return Ok(Val::Encoded(call));
        }
        Err(self.reject(
            e.span,
            &format!("`{}`", self.snippet(e.span)),
            "abi.encode is accepted only around the whole return value of an earlier call",
        ))
    }

    /// Flattens a static type into the words a helper returns for it; `None` if dynamic.
    pub(crate) fn words_of(&self, ty: Ty<'g>) -> Option<Vec<DynSolType>> {
        Some(match ty.peel_refs().kind {
            TyKind::Struct(sid) => {
                let mut out = vec![];
                for &t in self.gcx.struct_field_types(sid) {
                    out.extend(self.words_of(t)?);
                }
                out
            }
            TyKind::Array(t, n) => {
                let w = self.words_of(t)?;
                (0..n.to::<usize>()).flat_map(|_| w.clone()).collect()
            }
            _ => vec![word_type(self.sol_type(ty, Span::DUMMY).ok()?)?],
        })
    }

    fn call(
        &mut self,
        e: &'g hir::Expr<'g>,
        fid: FunctionId,
        callee: &'g hir::Expr<'g>,
        args: &hir::CallArgs<'g>,
    ) -> R<Val> {
        let gcx = self.gcx;
        let f = gcx.hir.function(fid);
        let args = self.unnamed(args, e.span)?;
        if matches!(callee.kind, ExprKind::CallOptions(..)) {
            return Err(self.reject(
                callee.span,
                "call options such as `{value: ...}`",
                "native value is not supported by this frontend yet",
            ));
        }
        if self.tags(fid).iter().any(|t| t.name == "array") {
            return self.array(e, fid, args);
        }
        let ExprKind::Member(recv, _) = &callee.kind else {
            return Err(self.reject(
                e.span,
                "a call that is not an external call",
                "call functions of an interface on a constant or immutable",
            ));
        };
        if !gcx
            .type_of_expr(recv.id)
            .is_some_and(|t| matches!(t.kind, TyKind::Contract(_)))
        {
            return Err(self.reject(
                e.span,
                "a call that is not an external call",
                "call functions of an interface on a constant or immutable",
            ));
        }
        let tags = self.tags(fid);
        if let Some(t) = tags
            .iter()
            .find(|t| t.name != "notice" && t.name != "selector")
        {
            return Err(self.error(
                t.span,
                format!("unsupported tag `@custom:{}` on a called function", t.name),
                "here",
                None,
            ));
        }
        let target = match self.expr(recv)? {
            Val::Lit(l) if literal_value(&l).as_address().is_some() => {
                literal_value(&l).as_address().unwrap()
            }
            _ => {
                return Err(self.reject(
                    recv.span,
                    "a call target computed at run time",
                    "call targets must be constants or immutables",
                ));
            }
        };
        let mut ops = vec![];
        let mut with_calls = 0;
        for (a, &p) in args.iter().zip(f.parameters) {
            let before = self.calls.len();
            let v = self.passed(a, gcx.type_of_item(p.into()))?;
            with_calls += usize::from(self.calls.len() > before);
            ops.push(self.operand(v, a.span)?);
        }
        if with_calls > 1 {
            return Err(self.reject(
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
        let flat: Option<Vec<Vec<DynSolType>>> =
            returns.iter().map(|&t| self.words_of(t)).collect();
        let struct_of = |t: Ty<'_>| match t.peel_refs().kind {
            TyKind::Struct(sid) => Some(sid),
            _ => None,
        };
        let (words, parts) = match flat {
            Some(flat) => {
                let mut parts = vec![];
                let mut offset = 0;
                for (t, w) in returns.iter().zip(&flat) {
                    parts.push((offset, struct_of(*t)));
                    offset += w.len();
                }
                (Some(flat.concat()), parts)
            }
            None => (None, vec![]),
        };
        let single_struct = match returns.as_slice() {
            [t] if words.is_some() => struct_of(*t),
            _ => None,
        };
        let returns = match returns.as_slice() {
            [] => None,
            [t] => Some(self.sol_type(*t, e.span)?),
            ts => Some(DynSolType::Tuple(
                ts.iter()
                    .map(|&t| self.sol_type(t, e.span))
                    .collect::<R<_>>()?,
            )),
        };
        // `@custom:selector <signature>` plans the call with the deployed function's selector
        // where the interface declares a different shape for it.
        let selector = match tags.iter().find(|t| t.name == "selector") {
            Some(t) => Selector::from_slice(&keccak256(t.content.as_bytes())[..4]),
            None => gcx.function_selector(fid),
        };
        self.calls.push(PendingCall {
            target,
            selector,
            args: ops,
            returns,
            words,
            parts,
            used: false,
            extracts: BTreeSet::new(),
            span: e.span,
        });
        let call = self.calls.len() - 1;
        Ok(match single_struct {
            Some(sid) => Val::Sub {
                call,
                offset: 0,
                sid: Some(sid),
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
    ) -> R<Val> {
        let f = self.gcx.hir.function(fid);
        let ret = f
            .returns
            .first()
            .map(|&r| self.gcx.type_of_item(r.into()).peel_refs().kind);
        let element_params = f.parameters.iter().all(|&p| {
            matches!(ret, Some(TyKind::DynArray(t)) if t.peel_refs() == self.gcx.type_of_item(p.into()).peel_refs())
        });
        if f.contract.is_some() || f.returns.len() != 1 || !element_params {
            return Err(self.reject(
                e.span,
                "this `@custom:array` function",
                "it must be a free function returning its parameters as one dynamic array of their type",
            ));
        }
        Ok(Val::Array(
            args.iter().map(|a| self.expr(a)).collect::<R<_>>()?,
            false,
        ))
    }

    /// Lowers `a` where a value of type `ty` is expected. A string literal has no type of its
    /// own in Solidity, so it becomes a `string` where one is expected and `bytes` elsewhere.
    fn passed(&mut self, a: &'g hir::Expr<'g>, ty: Ty<'g>) -> R<Val> {
        let to_string = |v| match v {
            DynSolValue::Bytes(b) => DynSolValue::String(String::from_utf8_lossy(&b).into_owned()),
            v => v,
        };
        Ok(match self.expr(a)? {
            Val::Lit(l)
                if matches!(
                    ty.peel_refs().kind,
                    TyKind::Elementary(ElementaryType::String)
                ) =>
            {
                Val::Lit(match l {
                    ir::Literal::Input(v) => ir::Literal::Input(to_string(v)),
                    ir::Literal::Scalar(v) => ir::Literal::Scalar(to_string(v)),
                })
            }
            v => v,
        })
    }

    pub(crate) fn operand(&mut self, v: Val, span: Span) -> R<Op> {
        Ok(match v {
            Val::Lit(l) => Op::Lit(l),
            Val::Slot(k) => {
                self.used_slots.insert(k);
                Op::Slot(k)
            }
            Val::Ret(i) | Val::Encoded(i) => {
                self.calls[i].used = true;
                Op::Ret(i)
            }
            Val::Tuple(vals) => Op::Tuple(
                vals.into_iter()
                    .map(|v| self.operand(v, span))
                    .collect::<R<_>>()?,
            ),
            Val::Array(vals, fixed) => Op::Array(
                vals.into_iter()
                    .map(|v| self.operand(v, span))
                    .collect::<R<_>>()?,
                fixed,
            ),
            Val::Part { .. } => {
                return Err(self.reject(
                    span,
                    "one value of a call that returns several",
                    "pass all of them to `abi.encode` for a helper that reads its words",
                ));
            }
            Val::Meta(_) => {
                return Err(self.reject(
                    span,
                    "passing a meta-type parameter whole",
                    "read its fields; each field is its own input slot",
                ));
            }
            Val::Sub { call, offset, sid } => {
                if self.calls[call].words.is_none() {
                    return Err(self.reject(
                        span,
                        "passing on a struct with dynamic members",
                        "only static structs can be split into words for the caliber helper",
                    ));
                }
                match sid {
                    // A struct is passed as a tuple of its fields, each extracted.
                    Some(sid) => {
                        let mut ops = vec![];
                        let mut off = offset;
                        for &t in self.gcx.struct_field_types(sid) {
                            let sub = match t.peel_refs().kind {
                                TyKind::Struct(s) => Some(s),
                                _ => None,
                            };
                            ops.push(self.operand(
                                Val::Sub {
                                    call,
                                    offset: off,
                                    sid: sub,
                                },
                                span,
                            )?);
                            off += self.words_of(t).map_or(0, |w| w.len());
                        }
                        Op::Tuple(ops)
                    }
                    None => {
                        self.calls[call].extracts.insert(offset);
                        Op::Field(call, offset)
                    }
                }
            }
        })
    }

    pub(crate) fn sol_type(&self, ty: Ty<'g>, span: Span) -> R<DynSolType> {
        Ok(match ty.peel_refs().kind {
            TyKind::Elementary(el) => match el {
                ElementaryType::Address(_) => DynSolType::Address,
                ElementaryType::Bool => DynSolType::Bool,
                ElementaryType::String => DynSolType::String,
                ElementaryType::Bytes => DynSolType::Bytes,
                ElementaryType::Int(s) => DynSolType::Int(s.bits().into()),
                ElementaryType::UInt(s) => DynSolType::Uint(s.bits().into()),
                ElementaryType::FixedBytes(s) => DynSolType::FixedBytes(s.bytes().into()),
            },
            TyKind::Contract(_) => DynSolType::Address,
            TyKind::Udvt(inner, _) => self.sol_type(inner, span)?,
            TyKind::Struct(sid) => DynSolType::Tuple(
                self.gcx
                    .struct_field_types(sid)
                    .iter()
                    .map(|&t| self.sol_type(t, span))
                    .collect::<R<_>>()?,
            ),
            TyKind::DynArray(t) => DynSolType::Array(Box::new(self.sol_type(t, span)?)),
            TyKind::Array(t, n) => {
                DynSolType::FixedArray(Box::new(self.sol_type(t, span)?), n.to())
            }
            _ => {
                return Err(self.reject(
                    span,
                    &format!("the type {}", ty.display(self.gcx)),
                    "use ABI types",
                ));
            }
        })
    }

    // ---- statements ----

    /// Walks straight-line statements; returns the values of a `return`, if any.
    pub(crate) fn block(&mut self, stmts: &'g [hir::Stmt<'g>]) -> R<Option<Vec<Val>>> {
        for s in stmts {
            match &s.kind {
                StmtKind::DeclSingle(id) => {
                    let Some(init) = self.gcx.hir.variable(*id).initializer else {
                        return Err(self.reject(
                            s.span,
                            "a local without a value",
                            "initialise locals where they are declared",
                        ));
                    };
                    let v = self.expr(init)?;
                    // A named result keeps its return type even if unused, like a YAML `return:`.
                    if let Val::Ret(i) = v {
                        self.calls[i].used = true;
                    }
                    self.env.insert(*id, v);
                }
                StmtKind::DeclMulti(ids, init) => {
                    let Val::Ret(call) = self.expr(init)? else {
                        return Err(self.reject(
                            s.span,
                            "this declaration",
                            "declare several locals only from a call that returns several values",
                        ));
                    };
                    self.calls[call].used = true;
                    for (index, id) in ids.iter().enumerate() {
                        if let Some(id) = id {
                            self.env.insert(*id, Val::Part { call, index });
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
                    return items
                        .into_iter()
                        .map(|i| self.expr(i))
                        .collect::<R<_>>()
                        .map(Some);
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
                    return Err(self.reject(s.span, what, help));
                }
            }
        }
        Ok(None)
    }

    /// Numbers the pending calls, inserting each struct's field extractions right after the
    /// call that returned it, and resolves operands to IR operands.
    pub(crate) fn finalize(&self) -> R<(Vec<ir::Call>, impl Fn(&Op) -> ir::Operand + use<>)> {
        type Index = HashMap<(usize, Option<usize>), usize>;
        fn resolve(index: &Index, slots: &HashMap<SlotKey, usize>, op: &Op) -> ir::Operand {
            match op {
                Op::Lit(l) => ir::Operand::Literal(l.clone()),
                Op::Slot(k) => ir::Operand::Slot(slots[k]),
                Op::Ret(i) => ir::Operand::Return(index[&(*i, None)]),
                Op::Field(i, f) => ir::Operand::Return(index[&(*i, Some(*f))]),
                Op::Tuple(ops) => {
                    ir::Operand::Tuple(ops.iter().map(|o| resolve(index, slots, o)).collect())
                }
                Op::Array(ops, fixed) => {
                    let ops = ops.iter().map(|o| resolve(index, slots, o)).collect();
                    match fixed {
                        true => ir::Operand::FixedArray(ops),
                        false => ir::Operand::Array(ops),
                    }
                }
            }
        }
        let extract = Selector::from_slice(&keccak256(EXTRACT)[..4]);
        let slots = self.slot_index.clone();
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
            let helper = self
                .immutable_address("CALIBER_HELPER")
                .filter(|a| !a.is_zero())
                .ok_or_else(|| {
                    self.error(
                        c.span,
                        "reading struct fields needs the machine's `CALIBER_HELPER`",
                        "returns a struct",
                        None,
                    )
                })?;
            for &f in &c.extracts {
                index.insert((i, Some(f)), calls.len());
                calls.push(ir::Call {
                    target: helper,
                    selector: extract,
                    args: vec![
                        ir::Operand::Return(index[&(i, None)]),
                        ir::Operand::Literal(ir::Literal::Scalar(DynSolValue::Uint(
                            U256::from(f),
                            256,
                        ))),
                    ],
                    value: None,
                    returns: Some(c.words.as_ref().unwrap()[f].clone()),
                });
            }
        }
        Ok((calls, move |op: &Op| resolve(&index, &slots, op)))
    }
}

pub(crate) fn literal_value(l: &ir::Literal) -> &DynSolValue {
    match l {
        ir::Literal::Input(v) | ir::Literal::Scalar(v) => v,
    }
}

/// The type a struct-field extraction returns: the field's own type, which fits one word.
fn word_type(ty: DynSolType) -> Option<DynSolType> {
    matches!(
        ty,
        DynSolType::Address
            | DynSolType::Bool
            | DynSolType::Uint(_)
            | DynSolType::Int(_)
            | DynSolType::FixedBytes(_)
    )
    .then_some(ty)
}

/// An integer of type `ty` (`uintN` or `intN`) from its decimal digits; `None` if it does
/// not fit.
pub(crate) fn integer(ty: &DynSolType, digits: &str) -> Option<DynSolValue> {
    ty.coerce_str(digits).ok()
}

/// How a value type is laid out in its ABI word.
#[derive(Clone, Copy)]
enum Word {
    Address,
    Uint(u16),
    Int(u16),
    Bytes(u16),
}

fn word_kind(t: Ty<'_>) -> Option<Word> {
    Some(match t.peel_refs().kind {
        TyKind::Contract(_) | TyKind::Elementary(ElementaryType::Address(_)) => Word::Address,
        TyKind::Elementary(ElementaryType::UInt(s)) => Word::Uint(s.bits()),
        TyKind::Elementary(ElementaryType::Int(s)) => Word::Int(s.bits()),
        TyKind::Elementary(ElementaryType::FixedBytes(s)) => Word::Bytes(s.bytes().into()),
        TyKind::Udvt(inner, _) => return word_kind(inner),
        _ => return None,
    })
}

/// Whether converting `from` to `to` leaves every value's ABI word unchanged: widening keeps
/// unsigned (zero-padded), signed (sign-extended) and fixed-bytes (right-padded) words, an
/// address is a `uint160`, and the 32-byte types share one word.
fn same_word(from: Word, to: Word) -> bool {
    use Word::*;
    let full = |w| matches!(w, Uint(256) | Int(256) | Bytes(32));
    match (from, to) {
        (Address, Address) | (Address, Uint(160)) | (Uint(160), Address) => true,
        (Uint(a), Uint(b)) | (Int(a), Int(b)) | (Bytes(a), Bytes(b)) => a <= b,
        _ => full(from) && full(to),
    }
}
