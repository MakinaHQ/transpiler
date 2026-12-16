//! What every stage of one contract's lowering reads: Solar's context, the contract, its
//! bound immutables, and diagnostics that point into the Solidity sources.

use std::{collections::HashMap, fmt::Display, path::PathBuf};

use alloy_primitives::Address;
use miette::{LabeledSpan, NamedSource, miette};
use solar::interface::{Span, source_map::FileName, source_map::SourceMap};
use solar::sema::{hir, hir::CallArgsKind, hir::ContractId, hir::VariableId, ty::Gcx};
use transpiler::core::ir;

use crate::{R, types::literal_value};

pub(crate) struct Ctx<'g> {
    pub(crate) gcx: Gcx<'g>,
    sm: &'g SourceMap,
    root: PathBuf,
    pub(crate) contract: ContractId,
    /// The contract's immutables, set from its constructor chain by `contract::lower`.
    pub(crate) immutables: HashMap<VariableId, ir::Literal>,
}

impl<'g> Ctx<'g> {
    pub(crate) fn new(gcx: Gcx<'g>, sm: &'g SourceMap, root: PathBuf, id: ContractId) -> Self {
        Self {
            gcx,
            sm,
            root,
            contract: id,
            immutables: HashMap::new(),
        }
    }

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

    /// Rejects syntax outside the subset this frontend lowers.
    pub(crate) fn reject(&self, span: Span, what: &str, help: &str) -> miette::Report {
        let msg = format!("{what} is outside the position subset");
        self.error(span, msg, "not lowerable", Some(help))
    }

    pub(crate) fn snippet(&self, span: Span) -> String {
        self.sm.span_to_snippet(span).unwrap_or_default()
    }

    pub(crate) fn unnamed(&self, args: &hir::CallArgs<'g>, span: Span) -> R<&'g [hir::Expr<'g>]> {
        match args.kind {
            CallArgsKind::Unnamed(a) => Ok(a),
            CallArgsKind::Named(_) => {
                Err(self.reject(span, "named arguments", "pass arguments by position"))
            }
        }
    }

    /// A constant or bound immutable. A constant of the position contract itself plays the
    /// role of an instruction input, like an immutable; other constants are blueprint scalars.
    pub(crate) fn constant(&self, id: VariableId, span: Span) -> R<ir::Literal> {
        if let Some(l) = self.immutables.get(&id) {
            return Ok(l.clone());
        }
        let var = self.gcx.hir.variable(id);
        let name = var.name.map(|n| n.to_string()).unwrap_or_default();
        if var.is_constant() {
            let c = self.gcx.const_eval().eval_var(id).map_err(|e| {
                let msg = format!("could not fold constant `{name}`: {e:?}");
                self.error(span, msg, "here", None)
            })?;
            let v = self.const_value(c, Some(self.gcx.type_of_item(id.into())), span)?;
            return Ok(match var.contract == Some(self.contract) {
                true => ir::Literal::Input(v),
                false => ir::Literal::Scalar(v),
            });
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

    /// The address an immutable named `name` holds, such as `CALIBER_HELPER`.
    pub(crate) fn immutable_address(&self, name: &str) -> Option<Address> {
        self.immutables.iter().find_map(|(&id, l)| {
            if self.gcx.hir.variable(id).name?.as_str() != name {
                return None;
            }
            literal_value(l).as_address()
        })
    }
}
