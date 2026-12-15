//! Spike: a Solidity-subset frontend. Lowers position contracts through Solar's typed HIR into
//! the transpiler's bound IR (`ir::Program`), independently of the YAML frontend, so the two
//! can be compared. It accepts only what its parity cases use and rejects everything else with
//! a diagnostic.

mod lower;
mod position;

pub use lower::lower;
