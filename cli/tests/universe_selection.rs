//! Exercise selection in separate real executor processes: the process-wide selector cannot
//! be switched repeatedly by a unit test. No server starts and no universe request is made.
#![cfg(unix)]

use serde_json::Value;
use std::path::Path;
use std::process::{Command, Output};

fn executor(home: &Path, args: &[&str], trust_override: bool) -> Output {
    let mut command = Command::new(env!("CARGO_BIN_EXE_ad4m-executor"));
    command.env("HOME", home).args(args);
    for key in [
        "AD4M_UNIVERSE",
        "AD4M_BOOTSTRAP_SEED",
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
    for (universe, suffix, identity_services) in [
        ("development", "-dev", "https://dev.coasys.id"),
        ("staging", "-staging", "https://staging.coasys.id"),
        ("production", "", "https://coasys.id"),
    ] {
        let output = executor(home.path(), &["init", "--universe", universe], false);
        assert!(output.status.success(), "{universe}: {output:?}");
        let path = home.path().join(format!(".ad4m{suffix}/mainnet_seed.seed"));
        let seed: Value = serde_json::from_slice(&std::fs::read(&path).unwrap()).unwrap();
        assert_eq!(seed["network"], universe);
        assert_eq!(seed["identityServices"], identity_services);
        // An explicitly matching existing universe is accepted; no automatic adoption occurs.
        let again = executor(home.path(), &["init", "--universe", universe], false);
        assert!(again.status.success(), "{universe}: {again:?}");
    }
    let production = home.path().join(".ad4m");
    let before = std::fs::read(production.join("mainnet_seed.seed")).unwrap();
    let output = executor(
        home.path(),
        &[
            "init",
            "--universe",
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
fn run_selection_refuses_release_universe_environment_overrides_before_services_start() {
    let home = tempfile::tempdir().unwrap();
    for universe in ["staging", "production"] {
        let output = executor(
            home.path(),
            &[
                "run",
                "--universe",
                universe,
                "--insecure-no-admin-credential",
            ],
            true,
        );
        assert!(!output.status.success(), "{output:?}");
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains("AD4M_UNYT_TRUSTED_SIGNERS"), "{stderr}");
        assert!(stderr.contains(universe), "{stderr}");
        assert!(
            !home.path().join(".ad4m").exists(),
            "refusal must precede data writes"
        );
    }
}

/// `AD4M_UNIVERSE` and `--universe` both pick the universe `config print` resolves for, and the flag wins.
#[test]
fn config_print_follows_the_selected_universe() {
    let home = tempfile::tempdir().unwrap();
    let print = |args: &[&str], env: Option<&str>| {
        let mut command = Command::new(env!("CARGO_BIN_EXE_ad4m-executor"));
        command
            .env("HOME", home.path())
            .args(["config", "print"])
            .args(args);
        for key in [
            "AD4M_UNIVERSE",
            "AD4M_CONFIG",
            "AD4M_APP_DATA_PATH",
            "AD4M_BOOTSTRAP_SEED",
        ] {
            command.env_remove(key);
        }
        if let Some(universe) = env {
            command.env("AD4M_UNIVERSE", universe);
        }
        let output = command.output().expect("executor process runs");
        assert!(output.status.success(), "{output:?}");
        String::from_utf8_lossy(&output.stdout).into_owned()
    };
    let by_flag = print(&["--universe", "staging"], None);
    assert!(by_flag.contains(".ad4m-staging"), "{by_flag}");
    let by_env = print(&[], Some("staging"));
    assert!(by_env.contains(".ad4m-staging"), "{by_env}");
    let flag_wins = print(&["--universe", "development"], Some("staging"));
    assert!(flag_wins.contains(".ad4m-dev"), "{flag_wins}");
    assert!(!flag_wins.contains(".ad4m-staging"), "{flag_wins}");
}
