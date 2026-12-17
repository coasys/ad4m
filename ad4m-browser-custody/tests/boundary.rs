//! The browser keeps no master key and runs no executor, so its dependency graph holds neither
//! the executor, nor the desktop custody service, nor the phone's custody (files, `flock`,
//! uniffi: none builds for wasm32). The page reaches the identity store only through `fetch`.

use std::path::PathBuf;

#[test]
fn browser_custody_depends_on_no_executor_or_other_custody_crate() {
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
    for name in [
        "ad4m-executor",
        "rust-executor",
        "deno_core",
        "holochain",
        "ad4m-custody",
        "ad4m-phone-custody",
        "tokio-tungstenite",
    ] {
        assert!(!names.contains(&name), "the dependency graph holds {name}");
    }
}

/// The normal (non-dev) graph for wasm32 has no runtime and no threads: the page's event loop is
/// the only one.
#[test]
fn the_wasm_build_links_no_async_runtime() {
    let tree = std::process::Command::new(env!("CARGO"))
        .args([
            "tree",
            "-p",
            env!("CARGO_PKG_NAME"),
            "-e",
            "normal",
            "--target",
            "wasm32-unknown-unknown",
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
    assert!(names.contains(&"wasm-bindgen-futures"), "{tree}");
    assert!(!names.contains(&"tokio"), "the wasm graph holds tokio");
}
