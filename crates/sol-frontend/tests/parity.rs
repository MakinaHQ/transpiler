//! Parity: every folder under `tests/parity/` holds a YAML caliber (`caliber.yaml`) and the
//! Solidity positions it should match (`Positions.sol`, each with its `@custom:id`). Each
//! side is lowered on its own and the two `ir::Program`s must be equal. Only source locations
//! are cleared; everything else, including the `tokens` table, is compared as is.
//! Solidity shared between cases (interfaces, protocol contracts) lives in `tests/sol/`.

use std::path::{Path, PathBuf};

use transpiler_core::ir;
use yaml_frontend::frontend::program_from_yaml;

const FILES: [&str; 2] = ["caliber.yaml", "Positions.sol"];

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
    program_from_yaml(&case.join("caliber.yaml"), None)
}

fn sol(case: &Path) -> miette::Result<ir::Program> {
    sol_frontend::lower(&case.join("Positions.sol"))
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

/// The plain-text diagnostic for `tests/reject/<file>`, which must not lower.
fn rejection(file: &str) -> String {
    let path = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/reject")
        .join(file);
    let err = sol_frontend::lower(&path).expect_err(file);
    let plain = String::from_utf8(strip_ansi(format!("{err:?}").as_bytes())).unwrap();
    // miette wraps help text, so compare with whitespace collapsed.
    plain.split_whitespace().collect::<Vec<_>>().join(" ")
}

#[test]
fn rejects_missing_id() {
    let plain = rejection("position_id/missing.sol");
    assert!(plain.contains("missing `@custom:id"), "{plain}");
    assert!(plain.contains("Missing"), "{plain}");
}

#[test]
fn rejects_malformed_ids() {
    for (file, content) in [
        ("hex", "`0x2a` "),
        ("two_numbers", "`1 2` "),
        ("too_large", ""),
    ] {
        let plain = rejection(&format!("position_id/{file}.sol"));
        assert!(
            plain.contains(&format!("{content}is not a position ID")),
            "{plain}"
        );
        assert!(plain.contains(&format!("{file}.sol")), "{plain}");
    }
}

/// Tag readers take a tag's first occurrence, so a tag that is repeated, loose or names no
/// parameter must fail instead of being dropped.
#[test]
fn rejects_ambiguous_tags() {
    for (file, message) in [
        ("slot_typo", "`@custom:slot` names no parameter `amout`"),
        ("repeated_slot", "repeated `@custom:slot` for `amount`"),
        ("repeated_label", "repeated `@custom:label`"),
        ("hex_group", "`0x10` is not a group ID"),
    ] {
        let plain = rejection(&format!("natspec/{file}.sol"));
        assert!(plain.contains(message), "{plain}");
    }
}

/// A position sets its own group and label; neither is inherited from a base.
#[test]
fn rejects_position_tags_on_bases() {
    for tag in ["label", "group"] {
        let plain = rejection(&format!("natspec/base_{tag}.sol"));
        assert!(
            plain.contains(&format!("`@custom:{tag}` on a base contract")),
            "{plain}"
        );
    }
}

/// Struct fields and array items are arguments too, so two of them cannot both make calls.
#[test]
fn rejects_unordered_calls_in_nested_arguments() {
    for file in ["struct_fields", "array_items"] {
        let plain = rejection(&format!("argument_order/{file}.sol"));
        assert!(
            plain.contains("more than one argument that makes a call"),
            "{plain}"
        );
    }
}

/// `return c.f()` with two return values must not lower to a single tuple output.
#[test]
fn rejects_returning_several_values_at_once() {
    let plain = rejection("return/several_values.sol");
    assert!(
        plain.contains("returning several values at once"),
        "{plain}"
    );
}

#[test]
fn rejects_zero_id() {
    let plain = rejection("position_id/zero.sol");
    assert!(plain.contains("position ID 0 is reserved"), "{plain}");
}

#[test]
fn rejects_repeated_id_tag() {
    let plain = rejection("position_id/repeated.sol");
    assert!(plain.contains("repeated `@custom:id`"), "{plain}");
}

/// IDs are not inherited, so an abstract base, used or not, cannot carry one.
#[test]
fn rejects_id_on_abstract_base() {
    let plain = rejection("position_id/abstract_base.sol");
    assert!(
        plain.contains("`Base` is not a position, so it has no ID"),
        "{plain}"
    );
}

/// A copied contract copies its ID; the Caliber keeps one set of IDs.
#[test]
fn rejects_duplicate_ids() {
    let plain = rejection("position_id/duplicate.sol");
    assert!(
        plain.contains("`Copy` has the same ID as `Original`"),
        "{plain}"
    );
    assert!(plain.contains("@custom:id 1000"), "{plain}");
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
            if path.extension().is_some_and(|e| e == "sol") {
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
