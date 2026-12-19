//! Exercise selection in separate real executor processes: the process-wide selector cannot
//! be switched repeatedly by a unit test. No server starts and no network request is made.
#![cfg(unix)]

use serde_json::Value;
use std::path::Path;
use std::process::{Command, Output};

fn executor(home: &Path, args: &[&str], trust_override: bool) -> Output {
    let mut command = Command::new(env!("CARGO_BIN_EXE_ad4m-executor"));
    command.env("HOME", home).args(args);
    for key in [
        "AD4M_NETWORK",
        "AD4M_NETWORK_BOOTSTRAP_SEED",
        "AD4M_APP_DATA_PATH",
        "AD4M_CONFIG",
        "AD4M_UNYT_TRUSTED_SIGNERS",
        "AD4M_UNYT_BOOTSTRAP_URL",
        "AD4M_UNYT_RELAY_URL",
        "AD4M_UNYT_AUTH_URL",
        "AD4M_UNYT_MAINNET_BOOTSTRAP_URL",
        "AD4M_UNYT_MAINNET_RELAY_URL",
        "AD4M_UNYT_MAINNET_AUTH_URL",
        "AD4M_HC_BOOTSTRAP_URL",
        "AD4M_HC_RELAY_URL",
        "AD4M_HC_PROXY_URL",
    ] {
        command.env_remove(key);
    }
    if trust_override {
        command.env("AD4M_UNYT_TRUSTED_SIGNERS", "test-override");
    }
    command.output().expect("executor process runs")
}

#[test]
fn init_selects_each_embedded_seed_and_keeps_default_folders_separate() {
    let home = tempfile::tempdir().unwrap();
    for (network, suffix, index) in [
        ("development", "-dev", "https://hosting-dev.coasys.app"),
        ("staging", "-staging", "https://hosting.ad4m.dev"),
        ("production", "", "https://hosting.coasys.app"),
    ] {
        let output = executor(home.path(), &["init", "--network", network], false);
        assert!(output.status.success(), "{network}: {output:?}");
        let path = home.path().join(format!(".ad4m{suffix}/mainnet_seed.seed"));
        let seed: Value = serde_json::from_slice(&std::fs::read(&path).unwrap()).unwrap();
        assert_eq!(seed["network"], network);
        assert_eq!(seed["hostingIndex"], index);
        // An explicitly matching existing network is accepted; no automatic adoption occurs.
        let again = executor(home.path(), &["init", "--network", network], false);
        assert!(again.status.success(), "{network}: {again:?}");
    }
    let production = home.path().join(".ad4m");
    let before = std::fs::read(production.join("mainnet_seed.seed")).unwrap();
    let output = executor(
        home.path(),
        &[
            "init",
            "--network",
            "development",
            "--data-path",
            production.to_str().unwrap(),
        ],
        false,
    );
    assert!(!output.status.success());
    assert_eq!(
        std::fs::read(production.join("mainnet_seed.seed")).unwrap(),
        before
    );
}

#[test]
fn run_selection_refuses_release_network_environment_overrides_before_services_start() {
    let home = tempfile::tempdir().unwrap();
    for network in ["staging", "production"] {
        let output = executor(
            home.path(),
            &[
                "run",
                "--network",
                network,
                "--insecure-no-admin-credential",
            ],
            true,
        );
        assert!(!output.status.success(), "{output:?}");
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains("AD4M_UNYT_TRUSTED_SIGNERS"), "{stderr}");
        assert!(stderr.contains(network), "{stderr}");
        assert!(
            !home.path().join(".ad4m").exists(),
            "refusal must precede data writes"
        );
    }
}

/// `AD4M_NETWORK` and `--network` both pick the network `config print` resolves for, and the flag wins.
#[test]
fn config_print_follows_the_selected_network() {
    let home = tempfile::tempdir().unwrap();
    let print = |args: &[&str], env: Option<&str>| {
        let mut command = Command::new(env!("CARGO_BIN_EXE_ad4m-executor"));
        command
            .env("HOME", home.path())
            .args(["config", "print"])
            .args(args);
        for key in [
            "AD4M_NETWORK",
            "AD4M_CONFIG",
            "AD4M_APP_DATA_PATH",
            "AD4M_NETWORK_BOOTSTRAP_SEED",
        ] {
            command.env_remove(key);
        }
        if let Some(network) = env {
            command.env("AD4M_NETWORK", network);
        }
        let output = command.output().expect("executor process runs");
        assert!(output.status.success(), "{output:?}");
        String::from_utf8_lossy(&output.stdout).into_owned()
    };
    let by_flag = print(&["--network", "staging"], None);
    assert!(by_flag.contains(".ad4m-staging"), "{by_flag}");
    let by_env = print(&[], Some("staging"));
    assert!(by_env.contains(".ad4m-staging"), "{by_env}");
    let flag_wins = print(&["--network", "development"], Some("staging"));
    assert!(flag_wins.contains(".ad4m-dev"), "{flag_wins}");
    assert!(!flag_wins.contains(".ad4m-staging"), "{flag_wins}");
}
