## Overview

Makina Transpiler is a Rust compiler that converts YAML-based DSL files into TOML rootfiles for the Makina Protocol. The output is used by Makina CLI tool that generates transactions compatible with Weiroll VM (https://github.com/EnsoBuild/enso-weiroll) found in the Caliber contract. 

## Build Commands

```bash
# Format check
cargo fmt --all --check

# Run all tests
cargo test --locked

# Lint with clippy
cargo clippy --all-targets --all-features --locked --frozen

# Build release
cargo build --release
```

## Running the Transpiler

`-o` and `-t` are top-level options and must come before the subcommand; only `-i` is accepted after it. `-o` defaults to `rootfile.toml` and the subcommand defaults to `transpile`.

```bash
# Basic transpilation
cargo run -p transpiler -- -o rootfile.toml transpile -i input.yaml

# With token list
cargo run -p transpiler -- -o rootfile.toml -t token_list.json transpile -i input.yaml

# Calculate merkle root (the actual hash)
cargo run -p transpiler -- -t token_list.json root -i input.yaml

# Print the bound, validated program IR (debug output, not a stable format; no rootfile is written)
cargo run -p transpiler -- -t token_list.json inspect ir -i input.yaml
```

## General notes

* Use miette for rich error handling
* Prefer using crate:: to super::;
* Only add comments when code has a non obvious nuance or it's not clear what the context is
* Before handoff run format and tests
* Keep files small < ~1050 LOC; suggest to split/refactor as needed
* Don't use 3rd party APIs in tests or mock important functionality
* Prefer strong types over strings
* “Make a note” => update this AGENTS.md (shortcut; not a blocker). Ignore CLAUDE.md.

## Critical Thinking
* Fix root cause (not band-aid)
* Unsure: read more code; if still stuck, ask w/ short options
* Conflicts: call out; pick safer path
* Unrecognized changes: assume other agent; keep going; focus your changes. If it causes issues, stop + ask user.
* Leave breadcrumb notes in thread.

### Architecture

The workspace has four crates:

- `crates/core` (package `transpiler-core`) - frontend-agnostic IR, validation, weiroll codegen, rootfile types, merkle tree and token list. Doesn't depend on YAML or CLI crates.
- `crates/yaml-frontend` (package `yaml-frontend`) - the YAML DSL frontend; depends on core.
- `crates/cli` (package `transpiler`, binary `transpiler`) - clap CLI and rootfile TOML writing; depends on core and yaml-frontend. This is the package `dist` releases.
- `crates/weiroll` - the vendored weiroll planner.

The transpiler has a three-stage pipeline:

1. **Parsing** (`crates/yaml-frontend/src/`) - Parses YAML position files, resolves `!include` directives, and validates Solidity types
2. **Binding** (`crates/yaml-frontend/src/bind.rs`) - Binds parsed positions to their blueprints, producing the frontend-agnostic `ir::Program`; `crates/core/src/codegen.rs` then lowers it to MakinaInstructions using weiroll's Planner
3. **Output** (`crates/core/src/merkletree.rs`, `crates/cli/src/lib.rs`) - Builds merkle tree from instructions and generates formatted TOML rootfile

Tests live with the code they test and run from their crate's directory, so they reach fixtures as `../../test_data/...`.

### Key Modules

- `crates/cli/src/cli.rs` - CLI with three subcommands: `transpile`, `root`, `inspect` (`inspect ir`)
- `crates/yaml-frontend/src/frontend.rs` - `program_from_yaml`: parses a caliber file, loads each blueprint once and returns a bound, validated `ir::Program` for `codegen::lower_program`
- `crates/yaml-frontend/src/positions/parser.rs` - Main YAML parser for position definitions
- `crates/yaml-frontend/src/blueprint/parser.rs` - Blueprint template resolution
- `crates/yaml-frontend/src/sol_types.rs` - Solidity type parsing via alloy's DynSolType
- `crates/core/src/types.rs` - Core types: MakinaInstruction, Rootfile, InputSlotType, InstructionType
- `crates/core/src/token_list.rs` - Token metadata management

## DSL Structure

**Position files** define positions with instructions. Positions can have variables that instructions can refer to.
**Instruction files** define per protocol (or protocol variation) templates for entering, exiting and accounting for positions.
**Blueprint files** are reusable templates included via `!include` directives. Template variables use `${config.NAME}`, `${inputs.NAME}`, `${returns.NAME}`, and `${builtins.UINT256_MAX}` syntax.

Test data in `test_data/` contains working examples of all DSL features.

## Notable dependencies

- Vendors the weiroll planner in `crates/weiroll`
- alloy for Ethereum types and ABI encoding
- saphyr for YAML parsing with source location preservation
