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
            let msg = format!(
                "position must have at most one accounting instruction, found {accounting}"
            );
            return Err(match &position.location {
                Some(location) => location.error(msg).into(),
                None => miette!("positions[{index}] (id {}): {msg}", position.id),
            });
        }
    }
    check_unique_keys(program)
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

    use crate::{
        core::{
            codegen::lower_program,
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
