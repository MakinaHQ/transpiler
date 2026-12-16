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

use std::{collections::BTreeMap, ops::ControlFlow, path::Path};

use miette::miette;
use solar::{
    interface::{Session, source_map::FileName},
    sema::Compiler,
};
use transpiler::core::{ir, validate::validate_program};

pub(crate) type R<T> = miette::Result<T>;

/// Lowers every concrete contract defined in `source` to one position each, in source order.
/// Position IDs come from `lock`, a TOML map from contract name to decimal ID. Relative
/// imports resolve from the importing file.
pub fn lower(source: &Path, lock: &Path) -> R<ir::Program> {
    let source = source
        .canonicalize()
        .map_err(|e| miette!("{}: {e}", source.display()))?;
    let text = std::fs::read_to_string(lock).map_err(|e| miette!("{}: {e}", lock.display()))?;
    let lock: BTreeMap<String, String> =
        toml::from_str(&text).map_err(|e| miette!("{}: {e}", lock.display()))?;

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
        let positions = contracts
            .iter()
            .map(|&(id, _)| contract::lower(ctx::Ctx::new(gcx, sm, root.into(), id), &lock))
            .collect::<R<_>>()?;
        if let Some(extra) = lock
            .keys()
            .find(|k| !contracts.iter().any(|(_, c)| c.name.as_str() == k.as_str()))
        {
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
