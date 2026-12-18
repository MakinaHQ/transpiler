use clap::Parser;
use transpiler::cli;

fn main() -> miette::Result<()> {
    let cli = cli::Cli::parse();
    transpiler::run(&cli)
}
