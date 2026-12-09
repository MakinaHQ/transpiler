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

    std::fs::write(out, rootfile_toml(content)?)?;

    println!("✅ Rootfile successfully transpiled to: {}", out.display());

    Ok(())
}

/// Renders the rootfile file contents. Pretty-prints like `toml::to_string_pretty`, but
/// indents multi-line array items by two spaces, the style rootfiles were formatted with.
fn rootfile_toml(rootfile: &Rootfile) -> Result<String> {
    use toml_edit::visit_mut::{self, VisitMut};

    #[derive(Default)]
    struct Pretty {
        is_value: bool,
    }

    impl VisitMut for Pretty {
        fn visit_item_mut(&mut self, node: &mut toml_edit::Item) {
            let parent = self.is_value;
            if !parent {
                let other = std::mem::take(node);
                let other = other
                    .into_table()
                    .map(toml_edit::Item::Table)
                    .unwrap_or_else(|i| i);
                let other = other
                    .into_array_of_tables()
                    .map(toml_edit::Item::ArrayOfTables)
                    .unwrap_or_else(|i| i);
                self.is_value = other.is_value();
                *node = other;
            }
            visit_mut::visit_item_mut(self, node);
            self.is_value = parent;
        }

        fn visit_table_mut(&mut self, node: &mut toml_edit::Table) {
            node.decor_mut().clear();
            if !node.is_empty() {
                node.set_implicit(true);
            }
            visit_mut::visit_table_mut(self, node);
        }

        fn visit_value_mut(&mut self, node: &mut toml_edit::Value) {
            node.decor_mut().clear();
            visit_mut::visit_value_mut(self, node);
        }

        fn visit_array_mut(&mut self, node: &mut toml_edit::Array) {
            visit_mut::visit_array_mut(self, node);
            if node.len() <= 1 {
                node.set_trailing("");
                node.set_trailing_comma(false);
            } else {
                for item in node.iter_mut() {
                    item.decor_mut().set_prefix("\n  ");
                }
                node.set_trailing("\n");
                node.set_trailing_comma(true);
            }
        }
    }

    let mut table = toml_edit::ser::to_document(rootfile)
        .map_err(|err| eyre!("could not serialize rootfile: {err}"))?
        .as_table()
        .clone();
    Pretty::default().visit_table_mut(&mut table);
    Ok(format!(
        "# this is a generated file - do not edit manually\n# root: {}\n\n{}",
        rootfile.root(),
        toml_edit::DocumentMut::from(table)
    ))
}

#[cfg(test)]
mod tests {
    use std::fs;

    use alloy::primitives::FixedBytes;

    use super::{read_rootfile, rootfile_toml};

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

    #[test]
    fn rootfile_toml_matches_golden_file() {
        let golden =
            fs::read_to_string("test_data/caliber_with_token_list_vars.rootfile.toml").unwrap();
        let rootfile =
            read_rootfile("test_data/caliber_with_token_list_vars.rootfile.toml".as_ref()).unwrap();

        assert_eq!(rootfile_toml(&rootfile).unwrap(), golden);
    }
}
