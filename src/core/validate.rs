//! Whole-program rules checked on bound IR before codegen.

use std::collections::BTreeMap;

use miette::miette;

use crate::{core::ir, types::InstructionType};

/// Checks every rule a bound program must satisfy before lowering.
pub fn validate_program(program: &ir::Program) -> miette::Result<()> {
    for (index, position) in program.positions.iter().enumerate() {
        // A second accounting instruction would let the operator choose the valuation.
        let accounting = position
            .instructions
            .iter()
            .filter(|inst| inst.instruction_type == InstructionType::Accounting)
            .count();
        if accounting > 1 {
            return Err(position_error(
                index,
                position,
                format!(
                    "position must have at most one accounting instruction, found {accounting}"
                ),
            ));
        }

        // `manageFlashLoan` reverts with `InvalidDebtFlag` for a debt position, so such an
        // instruction could never run.
        if position.is_debt
            && let Some(inst) = position
                .instructions
                .iter()
                .find(|inst| inst.instruction_type == InstructionType::FlashloanManagement)
        {
            return Err(position_error(
                index,
                position,
                format!(
                    "debt position cannot have a flashloan management instruction \
                     (protocol \"{}\", action \"{}\", label \"{}\")",
                    inst.protocol, inst.name, inst.label
                ),
            ));
        }

        // A call declares its return type exactly when its result is consumed, so every
        // frontend produces the same IR for the same calls.
        for inst in &position.instructions {
            let action = &inst.action;
            for (c, call) in action.calls.iter().enumerate() {
                let problem = match (call.returns.is_some(), action.consumes_return(c)) {
                    (true, false) => "declares a return that no operand or output consumes",
                    (false, true) => "has a consumed return but declares no return type",
                    _ => continue,
                };
                return Err(position_error(
                    index,
                    position,
                    format!(
                        "call {c} of instruction (protocol \"{}\", action \"{}\", label \"{}\") \
                         {problem}",
                        inst.protocol, inst.name, inst.label
                    ),
                ));
            }
        }
    }
    check_unique_keys(program)
}

fn position_error(index: usize, position: &ir::Position, msg: String) -> miette::Report {
    match &position.location {
        Some(location) => location.error(msg).into(),
        None => miette!("positions[{index}] (id {}): {msg}", position.id),
    }
}

/// The rootfile is keyed by `(protocol, action name, label)`, so two instructions with the
/// same key would silently overwrite each other.
fn check_unique_keys(program: &ir::Program) -> miette::Result<()> {
    let mut seen = BTreeMap::new();
    for (p, position) in program.positions.iter().enumerate() {
        for (i, inst) in position.instructions.iter().enumerate() {
            let key = (&inst.protocol, &inst.name, &inst.label);
            if let Some((first_p, first_i, first_id)) = seen.insert(key, (p, i, position.id)) {
                return Err(miette!(
                    "duplicate rootfile key (protocol \"{}\", action \"{}\", label \"{}\"): \
                     positions[{first_p}].instructions[{first_i}] (position id {first_id}) and \
                     positions[{p}].instructions[{i}] (position id {})",
                    inst.protocol,
                    inst.name,
                    inst.label,
                    position.id
                ));
            }
        }
    }
    Ok(())
}
