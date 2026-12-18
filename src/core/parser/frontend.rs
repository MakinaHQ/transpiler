//! YAML frontend: parses a caliber file, loads its blueprints and returns a bound,
//! validated [ir::Program] ready for [crate::core::codegen::lower_program].

use std::path::Path;

use miette::miette;

use crate::core::{
    ir,
    parser::{bind::bind_program, positions::parser::PositionParser},
    validate::validate_program,
};

/// Parses `input`, binds every instruction to its blueprint and validates the program.
pub fn program_from_yaml(input: &Path, token_list: Option<&Path>) -> miette::Result<ir::Program> {
    for (kind, path) in [("input", Some(input)), ("token list", token_list)] {
        if let Some(path) = path
            && !path.is_file()
        {
            return Err(miette!(
                "IO error: {kind} file {} not found",
                path.display()
            ));
        }
    }

    let root =
        PositionParser::new(input.to_path_buf(), token_list.map(Path::to_path_buf))?.parse()?;
    let program = bind_program(&root.positions, &root.tokens)?;
    validate_program(&program)?;
    Ok(program)
}

#[cfg(test)]
mod test {
    use std::path::PathBuf;

    use alloy::dyn_abi::DynSolValue;

    use crate::{
        core::{
            codegen::lower_program,
            ir::{self, SourceError},
            parser::{
                bind::bind_program,
                common::ParserError,
                positions::{parser::PositionParser, types::Root},
            },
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
        let error = result.unwrap_err().downcast::<SourceError>().unwrap();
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
