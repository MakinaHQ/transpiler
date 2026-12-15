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

#[cfg(test)]
mod test {
    use std::path::PathBuf;

    use alloy::dyn_abi::DynSolValue;

    use crate::{
        core::{
            codegen::lower_program,
            ir,
            parser::{
                common::ParserError,
                positions::{parser::PositionParser, types::Root},
            },
            transpiler::bind_program,
        },
        types::InstructionType,
    };

    fn parse(file: &str) -> Root {
        PositionParser::new(
            PathBuf::from("test_data").join(file),
            Some(PathBuf::from("test_data/token_lists/test.json")),
        )
        .unwrap()
        .parse()
        .unwrap()
    }

    fn compile(root: &Root) -> miette::Result<usize> {
        lower_program(&bind_program(&root.positions, &root.tokens)?)
            .map(|rootfile| rootfile.all_instructions().len())
    }

    fn located_error(result: miette::Result<usize>) -> String {
        let error = result.unwrap_err().downcast::<ParserError>().unwrap();
        error.msg().into()
    }

    #[test]
    fn allows_at_most_one_accounting_instruction() {
        let two = parse("caliber_two_accounting.yaml");
        assert!(
            located_error(compile(&two)).contains("at most one accounting instruction, found 2")
        );

        assert_eq!(
            compile(&parse("caliber_without_accounting.yaml")).unwrap(),
            1
        );

        let mut mixed = parse("caliber_two_accounting.yaml");
        mixed.positions[0].instructions[1].instruction_type = InstructionType::Harvest;
        mixed.positions[0].instructions[2].instruction_type = InstructionType::Harvest;
        mixed.positions[0].instructions[2].definition.label = "weth2".into();
        assert_eq!(compile(&mixed).unwrap(), 3);
    }

    #[test]
    fn rejects_mixed_debt_flags_in_a_position() {
        let error = PositionParser::new(PathBuf::from("test_data/caliber_mixed_debt.yaml"), None)
            .unwrap()
            .parse()
            .unwrap_err()
            .downcast::<ParserError>()
            .unwrap();
        assert_eq!(
            error.msg(),
            "instructions of a position must agree on is_debt"
        );
    }

    #[test]
    fn rejects_flashloan_instructions_in_debt_positions() {
        let root = parse("caliber_with_token_list_vars.yaml");
        let mut program = bind_program(&root.positions, &root.tokens).unwrap();
        program.positions[0].is_debt = true;
        let debt: Vec<_> = lower_program(&program)
            .unwrap()
            .all_instructions()
            .into_iter()
            .map(|inst| (inst.token_name, inst.inner.is_debt))
            .collect();
        assert_eq!(
            debt,
            [
                ("deth", false),
                ("dusd", true),
                ("deth", false),
                ("dusd", true)
            ]
            .map(|(label, is_debt)| (label.to_string(), is_debt))
        );

        program.positions[0].instructions[0].instruction_type =
            InstructionType::FlashloanManagement;
        let lowered = lower_program(&program).map(|rootfile| rootfile.all_instructions().len());
        assert!(located_error(lowered).contains(
            "debt position cannot have a flashloan management instruction \
             (protocol \"aavev3\", action \"deposit\", label \"dusd\")"
        ));

        program.positions[0].is_debt = false;
        assert_eq!(lower_program(&program).unwrap().all_instructions().len(), 4);
    }

    #[test]
    fn requires_returns_exactly_when_consumed() {
        let root = parse("caliber_with_token_list_vars.yaml");
        let mut program = bind_program(&root.positions, &root.tokens).unwrap();
        let account = &mut program.positions[0].instructions[1];
        assert_eq!(account.name, "account");
        assert_eq!(account.action.outputs[0], ir::Output::Return(0));
        account.action.outputs[0] = ir::Output::Literal(DynSolValue::Bool(true));
        let lowered = lower_program(&program).map(|rootfile| rootfile.all_instructions().len());
        assert!(located_error(lowered).contains(
            "call 0 of instruction (protocol \"aavev3\", action \"account\", label \"dusd\") \
             declares a return that no operand or output consumes"
        ));

        let account = &mut program.positions[0].instructions[1].action;
        account.calls[0].returns = None;
        assert_eq!(lower_program(&program).unwrap().all_instructions().len(), 4);

        let account = &mut program.positions[0].instructions[1].action;
        account.outputs[0] = ir::Output::Return(0);
        let lowered = lower_program(&program).map(|rootfile| rootfile.all_instructions().len());
        assert!(located_error(lowered).contains(
            "call 0 of instruction (protocol \"aavev3\", action \"account\", label \"dusd\") \
             has a consumed return but declares no return type"
        ));
    }

    #[test]
    fn rejects_duplicate_rootfile_keys() {
        let mut root = parse("caliber_with_token_list_vars.yaml");
        assert_eq!(compile(&root).unwrap(), 4);

        root.positions[1].instructions[0].definition.label = "dusd".into();
        let err = compile(&root).unwrap_err().to_string();
        assert!(err.contains(
            "duplicate rootfile key (protocol \"aavev3\", action \"deposit\", label \"dusd\")"
        ));
        assert!(err.contains(
            "positions[0].instructions[0] (position id 241963968685402655309198654686298022078)"
        ));
        assert!(err.contains(
            "positions[1].instructions[0] (position id 123456789012345678901234567890123456789)"
        ));

        let mut root = parse("caliber_with_token_list_vars.yaml");
        root.positions[1].id = root.positions[0].id;
        root.positions[1].instructions[1].definition.label = "dusd".into();
        root.positions[1].instructions[1].definition.override_name = Some("balance".into());
        assert_eq!(compile(&root).unwrap(), 4);

        root.positions[0].instructions[1].definition.override_name = Some("balance".into());
        let err = compile(&root).unwrap_err().to_string();
        assert!(err.contains("action \"balance\", label \"dusd\""));
        assert!(err.contains("positions[0].instructions[1]"));
        assert!(err.contains("positions[1].instructions[1]"));

        let mut root = parse("caliber_with_token_list_vars.yaml");
        root.positions[0].instructions[1].definition.override_name = Some("deposit".into());
        let err = compile(&root).unwrap_err().to_string();
        assert!(err.contains("action \"deposit\", label \"dusd\""));
        assert!(err.contains("positions[0].instructions[0]"));
        assert!(err.contains("positions[0].instructions[1]"));

        let root = parse("caliber_with_token_list_vars.yaml");
        let mut program = bind_program(&root.positions, &root.tokens).unwrap();
        program.positions[1].instructions[0].label = "dusd".into();
        let err = lower_program(&program).unwrap_err().to_string();
        assert!(err.contains("duplicate rootfile key"));
        program.positions[1].instructions[0].protocol = "aavev3-fork".into();
        assert_eq!(lower_program(&program).unwrap().all_instructions().len(), 4);
    }
}
