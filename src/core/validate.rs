//! Whole-program rules checked on bound IR before codegen.

use std::collections::BTreeMap;

use miette::miette;

use crate::{
    core::ir,
    types::{InstructionType, Target},
};

/// Checks every rule a bound program must satisfy before lowering. `target` selects the
/// accounting rule: makina-x allows positions without an accounting instruction.
pub fn validate_program(program: &ir::Program, target: Target) -> miette::Result<()> {
    for (index, position) in program.positions.iter().enumerate() {
        let error = |msg: String| match &position.location {
            Some(location) => location.error(msg).into(),
            None => miette!("positions[{index}] (id {}): {msg}", position.id),
        };
        let count = |ty| {
            position
                .instructions
                .iter()
                .filter(|inst| inst.instruction_type == ty)
                .count()
        };
        let accounting = count(InstructionType::Accounting);
        let harvest_only = count(InstructionType::Harvest) == position.instructions.len();
        match target {
            Target::MakinaCore if accounting != 1 && !harvest_only => {
                return Err(error(format!(
                    "position must have exactly one accounting instruction, found {accounting}"
                )));
            }
            Target::MakinaX if accounting > 1 => {
                return Err(error(format!(
                    "makina-x position must have at most one accounting instruction, \
                     found {accounting}"
                )));
            }
            _ => {}
        }
        if let Some((action, tag)) = position.unmatched_tags.first() {
            return Err(error(format!(
                "invalid tag \"{tag}:{action}\", no action with name \"{action}\" exists"
            )));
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
            transpiler::{bind_program, get_rootfile_from_positions},
        },
        types::{InstructionType, Target},
    };

    fn parse(file: &str) -> Root {
        PositionParser::new(
            PathBuf::from("test_data").join(file),
            Some(PathBuf::from("test_data/token_lists/test.json")),
            None,
        )
        .unwrap()
        .parse()
        .unwrap()
    }

    fn compile(root: &Root) -> miette::Result<usize> {
        get_rootfile_from_positions(&root.positions, &root.tokens, root.target)
            .map(|rootfile| rootfile.all_instructions().len())
    }

    fn located_error(result: miette::Result<usize>) -> String {
        let error = result.unwrap_err().downcast::<ParserError>().unwrap();
        error.msg().into()
    }

    #[test]
    fn enforces_accounting_count() {
        fn err(root: &Root) -> String {
            located_error(compile(root))
        }

        let mut two = parse("caliber_two_accounting.yaml");
        let none = parse("caliber_without_accounting.yaml");
        assert!(err(&two).contains("exactly one accounting instruction, found 2"));
        assert!(err(&none).contains("exactly one accounting instruction, found 0"));
        two.target = Target::MakinaX;
        assert!(
            err(&two).contains(
                "makina-x position must have at most one accounting instruction, found 2"
            )
        );

        let makina_x = parse("caliber_makina_x.yaml");
        assert_eq!(makina_x.target, Target::MakinaX);
        assert_eq!(compile(&makina_x).unwrap(), 1);

        let mut harvest = parse("caliber_without_accounting.yaml");
        harvest.positions[0].instructions[0].instruction_type = InstructionType::Harvest;
        assert_eq!(compile(&harvest).unwrap(), 1);

        let mut mixed = parse("caliber_two_accounting.yaml");
        mixed.positions[0].instructions[1].instruction_type = InstructionType::Harvest;
        mixed.positions[0].instructions[2].instruction_type = InstructionType::Harvest;
        mixed.positions[0].instructions[2].definition.label = "weth2".into();
        assert!(err(&mixed).contains("found 0"));
        mixed.target = Target::MakinaX;
        assert_eq!(compile(&mixed).unwrap(), 3);
    }

    #[test]
    fn rejects_unknown_target() {
        let err = PositionParser::new(
            PathBuf::from("test_data/caliber_unknown_target.yaml"),
            None,
            None,
        )
        .unwrap()
        .parse()
        .unwrap_err()
        .downcast::<ParserError>()
        .unwrap();
        assert_eq!(err.msg(), "target must be \"makina-core\" or \"makina-x\"");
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
        let err = lower_program(&program, Target::MakinaCore)
            .unwrap_err()
            .to_string();
        assert!(err.contains("duplicate rootfile key"));
        program.positions[1].instructions[0].protocol = "aavev3-fork".into();
        assert_eq!(
            lower_program(&program, Target::MakinaCore)
                .unwrap()
                .all_instructions()
                .len(),
            4
        );
    }

    #[test]
    fn rejects_unmatched_tags() {
        let mut root = parse("caliber_with_token_list_vars.yaml");
        root.positions[1].global_tags = vec![("deposit".into(), "ok".into())];
        assert_eq!(compile(&root).unwrap(), 4);

        root.positions[1]
            .global_tags
            .push(("withdraw".into(), "bad".into()));
        assert!(located_error(compile(&root)).contains("invalid tag \"bad:withdraw\""));

        let mut program = bind_program(&root.positions, &root.tokens).unwrap();
        program.positions[1].location = None;
        let err = lower_program(&program, Target::MakinaCore)
            .unwrap_err()
            .to_string();
        assert!(err.contains("positions[1] (id 123456789012345678901234567890123456789)"));
        assert!(err.contains("invalid tag \"bad:withdraw\""));
    }
}
