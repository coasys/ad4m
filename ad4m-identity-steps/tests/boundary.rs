//! The shared steps name no transport, no executor and no platform: the desktop runs them over
//! the executor's RPC and the phone over the identity store's HTTPS, and neither may leak into
//! the other through this crate.

use std::path::PathBuf;

fn crate_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
}

#[test]
fn the_steps_depend_on_no_executor_transport_or_platform() {
    // The graph this package builds for the host, from the workspace lockfile (`--offline`,
    // `--locked`): the lockfile also lists the executor's and target-only crates that never
    // build here.
    let tree = std::process::Command::new(env!("CARGO"))
        .args([
            "tree",
            "-p",
            env!("CARGO_PKG_NAME"),
            "-e",
            "normal",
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
    for name in [
        "ad4m-executor",
        "rust-executor",
        "deno_core",
        "holochain",
        "ad4m-client",
        "tokio",
        "uniffi",
        "jni",
        "secret-service",
    ] {
        assert!(!names.contains(&name), "the crate builds {name}");
    }
}
