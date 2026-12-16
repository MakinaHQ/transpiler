//! Parity: every folder under `tests/parity/` holds a YAML caliber (`caliber.yaml`) and the
//! Solidity positions it should match (`Positions.sol`, with IDs in `positions.lock`). Each
//! side is lowered on its own and the two `ir::Program`s must be equal. Only source locations
//! are cleared; everything else, including the `tokens` table, is compared as is.
//! Solidity shared between cases (interfaces, protocol contracts) lives in `tests/sol/`.

use std::path::{Path, PathBuf};

use transpiler::core::{frontend::program_from_yaml, ir};

const FILES: [&str; 3] = ["caliber.yaml", "Positions.sol", "positions.lock"];

fn cases() -> Vec<PathBuf> {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/parity");
    let mut cases: Vec<_> = std::fs::read_dir(&dir)
        .unwrap()
        .map(|e| e.unwrap().path())
        .filter(|p| p.is_dir())
        .collect();
    cases.sort();
    cases
}

fn yaml(case: &Path) -> miette::Result<ir::Program> {
    Ok(program_from_yaml(&case.join("caliber.yaml"), None)?.program)
}

fn sol(case: &Path) -> miette::Result<ir::Program> {
    sol_frontend::lower(&case.join("Positions.sol"), &case.join("positions.lock"))
}

fn without_locations(mut program: ir::Program) -> ir::Program {
    for position in &mut program.positions {
        position.location = None;
    }
    program
}

/// Lowers both sides of a case; returns why they differ, or `None` when they are equal.
fn compare(case: &Path, sol: miette::Result<ir::Program>) -> Option<String> {
    let name = case.file_name().unwrap().to_string_lossy();
    if let Some(missing) = FILES.iter().find(|f| !case.join(f).is_file()) {
        return Some(format!("{name}: missing {missing}"));
    }
    let (yaml, sol) = match (yaml(case), sol) {
        (Ok(y), Ok(s)) => (without_locations(y), without_locations(s)),
        (y, s) => {
            let err = |side, r: miette::Result<_>| r.err().map(|e| format!("{side}: {e:?}"));
            let errs: Vec<_> = [err("yaml", y), err("sol", s)]
                .into_iter()
                .flatten()
                .collect();
            return Some(format!("{name}: lowering failed\n{}", errs.join("\n")));
        }
    };
    if yaml.positions.iter().all(|p| p.instructions.is_empty()) {
        return Some(format!("{name}: the YAML side has no instructions"));
    }
    (yaml != sol).then(|| {
        format!(
            "{name}: IR differs (- yaml, + sol)\n{}",
            pretty_assertions::Comparison::new(&yaml, &sol)
        )
    })
}

fn strip_ansi(bytes: &[u8]) -> Vec<u8> {
    let mut out = vec![];
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == 0x1b {
            while i < bytes.len() && bytes[i] != b'm' {
                i += 1;
            }
        } else {
            out.push(bytes[i]);
        }
        i += 1;
    }
    out
}

#[test]
fn parity() {
    let cases = cases();
    assert!(!cases.is_empty(), "no parity cases found");
    let failures: Vec<_> = cases
        .iter()
        .filter_map(|case| compare(case, sol(case)))
        .collect();
    assert!(failures.is_empty(), "\n{}", failures.join("\n\n"));
}

/// A fixed array inside a returned struct spans several words, so it cannot be passed on as
/// one extracted word.
#[test]
fn rejects_fixed_array_from_returned_struct() {
    let case = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/reject/fixed_array_field");
    let err = sol(&case).expect_err("a fixed array field must not lower");
    let plain = String::from_utf8(strip_ansi(format!("{err:?}").as_bytes())).unwrap();
    assert!(plain.contains("passing on a fixed array"), "{plain}");
    assert!(plain.contains("s.amounts"), "{plain}");
}

/// Negative control: one changed Solidity operand must fail parity, with a diff naming it.
/// `repayAsset` repays with `shares = 0`; the mutant passes `1`.
#[test]
fn changed_operand_fails_parity() {
    let tests = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests");
    let case = tests.join("parity/morpho_wsteth_usdc");
    // Mirror the `parity/<case>` and `sol` layout so relative imports still resolve.
    let tmp = std::env::temp_dir().join(format!("sol-frontend-mutant-{}", std::process::id()));
    let (tmp_case, tmp_sol) = (tmp.join("parity/case"), tmp.join("sol"));
    for (from, to) in [(&case, &tmp_case), (&tests.join("sol"), &tmp_sol)] {
        std::fs::create_dir_all(to).unwrap();
        for entry in std::fs::read_dir(from).unwrap() {
            let path = entry.unwrap().path();
            if path.extension().is_some_and(|e| e == "sol" || e == "lock") {
                std::fs::copy(&path, to.join(path.file_name().unwrap())).unwrap();
            }
        }
    }
    let original = "MORPHO.repay(params, amount_to_repay, 0, CALIBER, \"\");";
    let morpho = std::fs::read_to_string(tmp_sol.join("Morpho.sol")).unwrap();
    assert_eq!(morpho.matches(original).count(), 1);
    std::fs::write(
        tmp_sol.join("Morpho.sol"),
        morpho.replace(original, &original.replace(", 0,", ", 1,")),
    )
    .unwrap();

    let failure = compare(&case, sol(&tmp_case)).expect("the mutant must not match the YAML");
    std::fs::remove_dir_all(&tmp).unwrap();
    assert!(failure.contains("IR differs"), "{failure}");
    // pretty_assertions marks lines with `<` (yaml) and `>` (sol), wrapped in ANSI colors.
    let plain = String::from_utf8(strip_ansi(failure.as_bytes())).unwrap();
    let changed: Vec<_> = plain
        .lines()
        .filter(|l| l.starts_with('<') || l.starts_with('>'))
        .map(|l| l.split_whitespace().collect::<String>())
        .collect();
    assert_eq!(changed, ["<0,", ">1,"], "{plain}");
}
