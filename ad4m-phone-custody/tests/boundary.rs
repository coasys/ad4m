//! The phone's custody keeps a master key, so it must not link the executor: the executor runs
//! language code fetched from the network. The phone reaches the identity store directly.

use std::path::PathBuf;

#[test]
fn phone_custody_depends_on_no_executor_crate() {
    // The package's whole dependency graph (every kind, every target): the workspace lockfile
    // also holds the executor's, so it is not the graph.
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
        .current_dir(PathBuf::from(env!("CARGO_MANIFEST_DIR")))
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
