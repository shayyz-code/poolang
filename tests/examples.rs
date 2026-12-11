//! Spec for the sample programs (`spec_examples_*`): every
//! `examples/*.poo` runs cleanly through `poo run`, the same way each time.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

fn examples() -> Vec<PathBuf> {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples");
    let mut examples: Vec<PathBuf> = fs::read_dir(&dir)
        .unwrap_or_else(|error| panic!("cannot read {}: {error}", dir.display()))
        .filter_map(|entry| entry.ok().map(|entry| entry.path()))
        .filter(|path| path.extension().is_some_and(|ext| ext == "poo"))
        .collect();
    examples.sort();
    examples
}

#[test]
fn spec_examples_run_cleanly() {
    let examples = examples();
    assert!(!examples.is_empty(), "no examples/*.poo found");
    for example in &examples {
        let run = || {
            Command::new(env!("CARGO_BIN_EXE_poo"))
                .arg("run")
                .arg(example)
                .current_dir(env!("CARGO_MANIFEST_DIR"))
                .output()
                .unwrap_or_else(|error| panic!("cannot run poo: {error}"))
        };
        let first = run();
        let name = example.display();
        let stdout = String::from_utf8_lossy(&first.stdout);
        let stderr = String::from_utf8_lossy(&first.stderr);
        assert!(
            first.status.success(),
            "{name} failed with {}:\n{stdout}{stderr}",
            first.status
        );
        assert_eq!(stderr, "", "{name} wrote to stderr");
        assert!(!stdout.is_empty(), "{name} printed nothing");
        assert_eq!(run().stdout, first.stdout, "{name} is not deterministic");
    }
}
