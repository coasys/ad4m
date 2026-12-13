//! The custody service's boundary with the executor — custody imports nothing from
//! `rust_executor`: the executor runs language code fetched from the network, so the
//! master key must never be in a crate that links it. Custody reaches it over RPC.

use std::path::{Path, PathBuf};

fn crate_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
}

fn rust_files(dir: &Path, out: &mut Vec<PathBuf>) {
    for entry in std::fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();
        if path.is_dir() {
            rust_files(&path, out);
        } else if path.extension().is_some_and(|e| e == "rs") {
            out.push(path);
        }
    }
}

#[test]
fn custody_names_no_executor_crate_in_its_code() {
    let mut files = Vec::new();
    rust_files(&crate_dir().join("src"), &mut files);
    assert!(!files.is_empty());
    for file in files {
        let text = std::fs::read_to_string(&file).unwrap();
        for forbidden in ["rust_executor", "ad4m_executor"] {
            assert!(
                !text.contains(forbidden),
                "{} names {forbidden}",
                file.display()
            );
        }
    }
}

#[test]
fn custody_depends_on_no_executor_crate() {
    let manifest = std::fs::read_to_string(crate_dir().join("Cargo.toml")).unwrap();
    let dependencies: Vec<&str> = manifest
        .lines()
        .filter(|l| !l.trim_start().starts_with('#'))
        .collect();
    for line in &dependencies {
        assert!(
            !line.contains("ad4m-executor") && !line.contains("rust-executor"),
            "Cargo.toml: {line}"
        );
    }
    // And nothing it depends on brings the executor in either: the package's whole dependency
    // graph (every kind, every target; the workspace lockfile also holds the executor's, so it
    // is not the graph) names none of the executor's crates.
    let tree = std::process::Command::new(env!("CARGO"))
        .args([
            "tree",
            "-p",
            env!("CARGO_PKG_NAME"),
            "-e",
            "all",
            "--target",
            "all",
            "--prefix",
            "none",
            "--offline",
            "--locked",
        ])
        .current_dir(crate_dir())
        .output()
        .unwrap();
    assert!(
        tree.status.success(),
        "{}",
        String::from_utf8_lossy(&tree.stderr)
    );
    let tree = String::from_utf8(tree.stdout).unwrap();
    let names: Vec<&str> = tree.lines().filter_map(|l| l.split(' ').next()).collect();
    assert!(names.contains(&"ad4m-identity-client"), "{tree}");
    for name in ["ad4m-executor", "rust-executor", "deno_core", "holochain"] {
        assert!(!names.contains(&name), "the dependency graph holds {name}");
    }
}
