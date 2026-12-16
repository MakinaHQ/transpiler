//! Spike: a Solidity-subset frontend. Lowers position contracts through Solar's typed HIR into
//! the transpiler's bound IR (`ir::Program`), independently of the YAML frontend, so the two
//! can be compared. It accepts only what its parity cases use and rejects everything else with
//! a diagnostic.
//!
//! Each concrete contract becomes a position (`contract`) and each external function an
//! instruction (`function`). A body lowers to values (`expr`, `call`), then to a plan of
//! pending calls (`plan`), which is numbered into IR calls last.

mod call;
mod contract;
mod ctx;
mod expr;
mod function;
mod natspec;
mod plan;
mod types;

use std::{
    collections::{BTreeMap, HashMap},
    ops::ControlFlow,
    path::Path,
};

use miette::miette;
use solar::{
    interface::{Session, source_map::FileName},
    sema::Compiler,
};
use transpiler::core::{ir, validate::validate_program};

pub(crate) type R<T> = miette::Result<T>;

/// Lowers every concrete contract defined in `source` to one position each, in source order.
/// Each position's ID is its contract's own `@custom:id`, unique within the program, which is
/// one Caliber. Relative imports resolve from the importing file.
pub fn lower(source: &Path) -> R<ir::Program> {
    let source = source
        .canonicalize()
        .map_err(|e| miette!("{}: {e}", source.display()))?;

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
        let (gcx, sm) = (c.gcx(), c.sess().source_map());
        let mut contracts: Vec<_> = gcx
            .hir
            .contracts_enumerated()
            .filter(|(_, c)| {
                let file = &sm.lookup_source_file(c.span.lo()).name;
                c.kind.is_contract()
                    && !c.is_abstract()
                    && matches!(file, FileName::Real(p) if *p == source)
            })
            .collect();
        contracts.sort_by_key(|(_, c)| c.span.lo());

        let root = source.parent().unwrap();
        let ctx = |id| ctx::Ctx::new(gcx, sm, root.into(), id);
        for (id, c) in gcx.hir.contracts_enumerated() {
            if contracts.iter().any(|&(p, _)| p == id) {
                continue;
            }
            if let Some(t) = ctx(id).tag(id, "id") {
                let msg = format!("`{}` is not a position, so it has no ID", c.name);
                let help = "IDs are not inherited; put `@custom:id` on each concrete position";
                return Err(ctx(id).error(t.span, msg, "here", Some(help)));
            }
        }
        let mut positions = vec![];
        let mut seen = HashMap::new();
        for &(id, c) in &contracts {
            let position = contract::lower(ctx(id))?;
            if let Some(first) = seen.insert(position.id, c.name) {
                let ctx = ctx(id);
                let msg = format!("`{}` has the same ID as `{first}`", c.name);
                let help = "position IDs must be unique within a Caliber";
                // Lowering succeeded, so the contract has its `@custom:id`.
                let span = ctx.tag(id, "id").unwrap().span;
                return Err(ctx.error(span, msg, "duplicate ID", Some(help)));
            }
            positions.push(position);
        }
        Ok(ir::Program {
            tokens: BTreeMap::new(),
            positions,
        })
    })?;
    validate_program(&program)?;
    Ok(program)
}
