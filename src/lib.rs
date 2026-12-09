pub mod check;
pub mod cli;
pub mod core;
pub mod errors;
pub mod etherscan;
pub mod helpers_list;
pub mod merkletree;
pub mod meta_sol_types;
pub mod token_list;
pub mod types;

use core::codegen::lower_program;
use core::frontend::{Frontend, program_from_yaml};
use std::path::{Path, PathBuf};

use eyre::eyre;
use miette::miette;

use crate::check::Check;
use crate::cli::Command;
use crate::errors::Result;
use crate::types::Rootfile;

pub async fn run(cli: &cli::Cli) -> miette::Result<()> {
    match cli.command() {
        Command::Transpile => {
            let rootfile = compile(cli)?.1;
            write_rootfile(&rootfile, &cli.output_file).map_err(|err| miette!("{}", err))
        }
        Command::Check { github_errors } => {
            let root = compile(cli)?.0.root;
            let check = Check::new(cli.input_file.clone(), root, github_errors);
            check
                .all_addresses_verified()
                .await
                .map_err(|err| miette!("{}", err))
        }
        Command::Root { rootfile } => {
            let rootfile = if let Some(path) = rootfile {
                read_rootfile(&path)?
            } else {
                compile(cli)?.1
            };
            println!("{}", rootfile.root());
            Ok(())
        }
    }
}

fn read_rootfile(path: &Path) -> miette::Result<Rootfile> {
    let content = std::fs::read_to_string(path)
        .map_err(|err| miette!("could not read rootfile {}: {}", path.display(), err))?;
    content
        .parse()
        .map_err(|err| miette!("could not parse rootfile {}: {}", path.display(), err))
}

/// Runs the frontend on the CLI's input files, then lowers the program to a rootfile.
fn compile(cli: &cli::Cli) -> miette::Result<(Frontend, Rootfile)> {
    let frontend = program_from_yaml(
        &cli.input_file,
        cli.token_list.as_deref(),
        cli.helpers.as_deref(),
        cli.lite,
    )?;
    let rootfile = lower_program(&frontend.program, cli.lite)?;
    Ok((frontend, rootfile))
}

/// Writes formatted rootfile to path
fn write_rootfile(content: &Rootfile, out: &PathBuf) -> Result<()> {
    if let Some(parent) = out.parent() {
        std::fs::create_dir_all(parent).map_err(|e| {
            eyre!(
                "Failed to create output directory '{}': {}",
                parent.display(),
                e
            )
        })?;
    }

    let text = toml::to_string_pretty(content)?;

    let format_resp = dprint_plugin_toml::format_text(
        // path to cargo.toml - ignored in our case
        &PathBuf::default(),
        &text,
        &dprint_plugin_toml::configuration::ConfigurationBuilder::new().build(),
    )
    .map_err(|err| eyre!("could not format generated rootfile: {}", err.to_string()))?;

    // `dprint_plugin_toml` returns None if the  text is already formatted correctly
    // in that case we just use the original text
    let formatted = match format_resp {
        Some(formatted) => formatted,
        None => text,
    };

    std::fs::write(
        out,
        format!(
            "# this is a generated file - do not edit manually\n# root: {}\n\n{}",
            content.root(),
            formatted
        ),
    )?;

    println!("✅ Rootfile successfully transpiled to: {}", out.display());

    Ok(())
}

#[cfg(test)]
mod tests {
    use std::fs;

    use alloy::primitives::FixedBytes;

    use super::read_rootfile;

    #[test]
    fn rootfile_comment_does_not_determine_root() {
        let path = std::env::temp_dir().join(format!(
            "transpiler-rootfile-test-{}.toml",
            std::process::id()
        ));
        fs::write(
            &path,
            "# root: 0xffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff\n[instructions]\n",
        )
        .unwrap();

        let rootfile = read_rootfile(&path).unwrap();
        fs::remove_file(path).unwrap();

        assert_eq!(rootfile.root(), FixedBytes::<32>::ZERO);
    }
}
