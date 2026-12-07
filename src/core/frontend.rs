//! YAML frontend: parses a caliber file, loads its blueprints and returns a bound,
//! validated [ir::Program] ready for [crate::core::codegen::lower_program].

use std::path::Path;

use miette::miette;

use crate::core::{
    ir,
    parser::positions::{parser::PositionParser, types::Root},
    transpiler::bind_program,
    validate::validate_program,
};

pub struct Frontend {
    /// The parsed caliber file, for consumers that need its config or source paths.
    pub root: Root,
    pub program: ir::Program,
}

/// Parses `input`, binds every instruction to its blueprint and validates the program.
/// `lite` applies the Makina Lite accounting rule.
pub fn program_from_yaml(
    input: &Path,
    token_list: Option<&Path>,
    helpers: Option<&Path>,
    lite: bool,
) -> miette::Result<Frontend> {
    for (kind, path) in [
        ("input", Some(input)),
        ("token list", token_list),
        ("helpers list", helpers),
    ] {
        if let Some(path) = path
            && !path.is_file()
        {
            return Err(miette!(
                "IO error: {kind} file {} not found",
                path.display()
            ));
        }
    }

    let root = PositionParser::new(
        input.to_path_buf(),
        token_list.map(Path::to_path_buf),
        helpers.map(Path::to_path_buf),
    )?
    .parse()?;
    let program = bind_program(&root.positions, &root.tokens)?;
    validate_program(&program, lite)?;
    Ok(Frontend { root, program })
}
