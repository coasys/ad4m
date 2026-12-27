use ad4m_client::connect::TokenStore;
use anyhow::{Context, Result};
use std::path::{Path, PathBuf};

/// `name` for the universe this CLI runs on (selected, else built for): unchanged for production, with `-staging` or
/// `-dev` after it otherwise, so a development, a staging and a production copy on one computer
/// keep their own folders.
fn per_universe(name: &str) -> String {
    format!(
        "{name}{}",
        rust_executor::runtime_service::selected_universe().folder_suffix()
    )
}

/// The CLI's own folder: `~/.ad4m-cli`, `~/.ad4m-cli-staging` or `~/.ad4m-cli-dev`.
pub fn data_path() -> Result<PathBuf> {
    let home_dir = dirs::home_dir().expect("Could not get home directory");
    let data_path = home_dir.join(per_universe(".ad4m-cli"));
    if !data_path.exists() {
        std::fs::create_dir_all(&data_path)
            .with_context(|| format!("Could not create directory `{}`", data_path.display()))?;
    }
    Ok(data_path)
}

/// The CLI app identity shared by login and fresh-init cleanup.
pub const CLI_APP_NAME: &str = "AD4M cli";

/// `AD4M_TOKEN_DIR`, else the `ad4m-connect` folder of the config directory, with the universe's
/// suffix (`ad4m-connect-staging`, `ad4m-connect-dev`) so logins of one universe never reach
/// another's executor.
pub fn token_dir() -> PathBuf {
    match std::env::var_os("AD4M_TOKEN_DIR") {
        Some(dir) if !dir.is_empty() => PathBuf::from(dir),
        _ => {
            let default = ad4m_client::connect::default_token_dir();
            match default.file_name() {
                Some(name) => default.with_file_name(per_universe(&name.to_string_lossy())),
                None => default,
            }
        }
    }
}

/// Capture the port BEFORE reset removes the old executor-port file.
/// A custom data folder must not borrow a different executor's port file.
/// The port recorded in the data folder, or `None` when the folder has no
/// `executor-port` file. A missing file is not port 12000: that guess would
/// drop a different executor's login.
pub fn reset_executor_port(data_path: Option<&str>) -> Result<Option<u16>> {
    let folder = data_path
        .map(PathBuf::from)
        .unwrap_or_else(executor_data_path);
    match std::fs::read_to_string(folder.join("executor-port")) {
        Ok(port) => Ok(Some(
            port.trim()
                .parse()
                .context("invalid executor-port before reset")?,
        )),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(None),
        Err(e) => Err(e).context("cannot read executor-port before reset"),
    }
}

/// The executor's default data folder for this build's universe (`~/.ad4m`, `~/.ad4m-staging`,
/// `~/.ad4m-dev`): the one the executor of the same build uses.
pub fn executor_data_path() -> PathBuf {
    rust_executor::utils::ad4m_data_directory()
}

/// The `ad4m` side of `ad4m-executor init --reset`: the cached capability token
/// (`cli_dir/cap_token`, `~/.ad4m-cli`) and the saved Unyt host session
/// (`session_file`) with its provision caches. Both name the agent the reset
/// deleted: kept, the next call presents a dead token and `unyt join` reuses a
/// provision bound to a key that is gone. Only those files are removed — the
/// folders stay with whatever else they hold, and a `--data-path` naming one of
/// them keeps the state `init` just wrote. Whatever resolves to the file
/// `held` locks is skipped, never unlinked.
fn clear_login_state_under(
    cap_token: &Path,
    session_file: &Path,
    held: &rust_executor::exit::DataFolderLock,
) -> Result<()> {
    if !held.holds_file(cap_token) && cap_token.exists() {
        std::fs::remove_file(cap_token)
            .with_context(|| format!("Could not remove `{}`", cap_token.display()))?;
    }
    crate::unyt::remove_saved_session(session_file, held)
}

/// Drop only this local executor's CLI tokens (including older same-minor
/// copies), not remote sessions or other apps. A `tokens.json` with no
/// `sessions.json` is imported by the removal and left as it was; its
/// seed-less `url|app` tokens are no universe's and are never carried over.
/// Keep files that name the held reset lock; in particular never acquire that
/// same lock via the store's lock file. Nothing on disk yet: do not create the
/// directory.
fn clear_stored_login_under(
    store: &TokenStore,
    port: u16,
    held: &rust_executor::exit::DataFolderLock,
) -> Result<()> {
    let legacy = store
        .path()
        .with_file_name(ad4m_client::connect::LEGACY_STORE_FILE);
    if held.holds_file(store.path()) || held.holds_file(&store.path().with_extension("json.lock")) {
        return Ok(());
    }
    if !store.path().exists() && !legacy.exists() {
        return Ok(());
    }
    store.remove_loopback_at_port(port, CLI_APP_NAME)
}

/// Removes the `ad4m` CLI's per-URL login for the captured local executor
/// port, its legacy `~/.ad4m-cli/cap_token`, and the host
/// session at `session_file` with its `.proof-<hash>.json` caches. `held` is
/// the lock the reset holds on the wiped folder: whatever names its file is
/// skipped, never unlinked.
/// `ad4m-executor init --reset` calls it once the data folder is wiped.
pub fn clear_login_state(
    executor_port: Option<u16>,
    session_file: &Path,
    held: &rust_executor::exit::DataFolderLock,
) -> Result<()> {
    clear_login_state_under(&data_path()?.join("cap_token"), session_file, held)?;
    clear_stored_port(&TokenStore::new(token_dir()), executor_port, held)
}

/// `None` records nothing: do not guess 12000 and drop another executor.
fn clear_stored_port(
    store: &TokenStore,
    port: Option<u16>,
    held: &rust_executor::exit::DataFolderLock,
) -> Result<()> {
    if let Some(port) = port {
        clear_stored_login_under(store, port, held)?;
    }
    Ok(())
}

pub fn get_executor_port() -> Result<u16> {
    let executor_data_path = executor_data_path();
    let file_path = executor_data_path.join("executor-port");
    let executor_port = std::fs::read_to_string(file_path.clone()).with_context(|| {
        format!(
            "Could not get executor port file `{}`!\nIs AD4M executor running?",
            file_path.display()
        )
    });
    match executor_port {
        Ok(port) => Ok(port.parse::<u16>().unwrap()),
        Err(err) => {
            println!("{}", err);
            println!("Attempting to connect on default port 12000...\n");
            Ok(12000)
        }
    }
}

/// Resolve an override first, then the last login, without probing the local executor.
pub fn resolve_executor_url(
    explicit: Option<&str>,
    store: &TokenStore,
    local: impl FnOnce() -> Result<String>,
) -> Result<(String, bool)> {
    if let Some(url) = explicit {
        return Ok((ad4m_client::connect::normalize_base_url(url), false));
    }
    if let Some(remembered) = store.last_url(CLI_APP_NAME)? {
        return Ok((
            ad4m_client::connect::normalize_base_url(&remembered.url),
            true,
        ));
    }
    Ok((local()?, false))
}

pub fn get_executor_url() -> Result<String> {
    let (url, remembered) =
        resolve_executor_url(None, &TokenStore::new(token_dir()), local_executor_url)?;
    static ANNOUNCED: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);
    if remembered
        && !is_loopback_url(&url)
        && !ANNOUNCED.swap(true, std::sync::atomic::Ordering::Relaxed)
    {
        eprintln!("→ {url}  (from `ad4m login`; use -e to override)");
    }
    Ok(url)
}

fn is_loopback_url(url: &str) -> bool {
    url::Url::parse(url)
        .ok()
        .and_then(|u| u.host_str().map(|h| h.to_string()))
        .is_some_and(|h| {
            h.eq_ignore_ascii_case("localhost")
                || h.trim_matches(['[', ']'])
                    .parse::<std::net::IpAddr>()
                    .is_ok_and(|ip| ip.is_loopback())
        })
}

pub fn local_executor_url() -> Result<String> {
    let port = get_executor_port()?;
    Ok(format!("http://127.0.0.1:{}", port))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The seed hash the fixtures' token keys are written under; the store
    /// keys on it and a test that does not name it must still pass.
    const SEED: &str = "sha256:test-seed";

    #[test]
    fn default_url_resolution_remembers_login_and_explicit_wins() {
        let dir = tempfile::tempdir().unwrap();
        let store = TokenStore::new(dir.path());
        let local = || Ok("http://127.0.0.1:12000".to_string());
        assert_eq!(
            resolve_executor_url(None, &store, local).unwrap(),
            ("http://127.0.0.1:12000".into(), false)
        );
        store
            .set_last_url(CLI_APP_NAME, "wss://STAGING.example:443/", true, None)
            .unwrap();
        assert_eq!(
            resolve_executor_url(None, &store, || panic!("must not read local port")).unwrap(),
            ("https://staging.example".into(), true)
        );
        assert_eq!(
            resolve_executor_url(Some("http://localhost:9000/"), &store, local).unwrap(),
            ("http://localhost:9000".into(), false)
        );
    }

    #[test]
    fn reset_clears_only_the_local_cli_session_and_older_copies() {
        let root = tempfile::tempdir().unwrap();
        let held = rust_executor::exit::DataFolderLock::take(&root.path().join("data")).unwrap();
        let dir = root.path().join("tokens");
        let older = TokenStore::with_version(&dir, "0.13.0");
        let store = TokenStore::with_version(&dir, "0.13.1");
        let newer = TokenStore::with_version(&dir, "0.13.2");
        let url = "http://127.0.0.1:12345";
        older.set_token(url, SEED, CLI_APP_NAME, "old").unwrap();
        store.set_token(url, SEED, CLI_APP_NAME, "current").unwrap();
        store
            .set_token("ws://localhost:12345", SEED, CLI_APP_NAME, "localhost")
            .unwrap();
        store
            .set_token("http://[::1]:12345", SEED, CLI_APP_NAME, "ipv6")
            .unwrap();
        store
            .set_token(
                "http://127.0.0.2:12345",
                SEED,
                CLI_APP_NAME,
                "other-loopback",
            )
            .unwrap();
        store
            .set_token(url, SEED, "other app", "other-app-token")
            .unwrap();
        store
            .set_token("https://remote.example", SEED, CLI_APP_NAME, "remote")
            .unwrap();
        store
            .set_token("http://127.0.0.1:12346", SEED, CLI_APP_NAME, "other-port")
            .unwrap();
        newer.set_token(url, SEED, CLI_APP_NAME, "newer").unwrap();

        clear_stored_login_under(&store, 12345, &held).unwrap();
        for local in [
            url,
            "ws://localhost:12345",
            "http://[::1]:12345",
            "http://127.0.0.2:12345",
        ] {
            assert_eq!(store.token(local, SEED, CLI_APP_NAME).unwrap(), None);
            assert_eq!(older.token(local, SEED, CLI_APP_NAME).unwrap(), None);
        }
        assert_eq!(
            store.token(url, SEED, "other app").unwrap().as_deref(),
            Some("other-app-token")
        );
        assert_eq!(
            store
                .token("https://remote.example", SEED, CLI_APP_NAME)
                .unwrap()
                .as_deref(),
            Some("remote")
        );
        assert_eq!(
            store
                .token("http://127.0.0.1:12346", SEED, CLI_APP_NAME)
                .unwrap()
                .as_deref(),
            Some("other-port")
        );
        assert_eq!(
            newer.token(url, SEED, CLI_APP_NAME).unwrap().as_deref(),
            Some("newer")
        );
    }

    #[test]
    fn reset_does_not_replace_or_relock_the_held_file_as_a_token_store() {
        let root = tempfile::tempdir().unwrap();
        let data = root.path().join("data");
        let held = rust_executor::exit::DataFolderLock::take(&data).unwrap();
        let store = TokenStore::new(root.path().join("tokens"));
        std::fs::create_dir_all(store.path().parent().unwrap()).unwrap();
        std::fs::hard_link(data.join("executor.lock"), store.path()).unwrap();
        clear_stored_login_under(&store, 12000, &held).unwrap();
        assert!(held.holds_file(store.path()));
        std::fs::remove_file(store.path()).unwrap();
        store
            .set_token("http://127.0.0.1:12000", SEED, CLI_APP_NAME, "keep")
            .unwrap();
        let lock = store.path().with_extension("json.lock");
        std::fs::remove_file(&lock).unwrap();
        std::fs::hard_link(data.join("executor.lock"), &lock).unwrap();
        clear_stored_login_under(&store, 12000, &held).unwrap();
        assert_eq!(
            store
                .token("http://127.0.0.1:12000", SEED, CLI_APP_NAME)
                .unwrap()
                .as_deref(),
            Some("keep")
        );
        assert!(held.holds_file(&lock));
    }

    #[test]
    fn reset_captures_the_custom_port_before_the_data_folder_is_wiped() {
        let root = tempfile::tempdir().unwrap();
        let path = root.path().to_str().unwrap();
        assert_eq!(reset_executor_port(Some(path)).unwrap(), None);
        std::fs::write(root.path().join("executor-port"), "12345\n").unwrap();
        let port = reset_executor_port(Some(path)).unwrap();
        std::fs::remove_file(root.path().join("executor-port")).unwrap();
        assert_eq!(port, Some(12345));
        assert_eq!(reset_executor_port(Some(path)).unwrap(), None);
        std::fs::write(root.path().join("executor-port"), "not-a-port").unwrap();
        assert!(reset_executor_port(Some(path)).is_err());
    }

    /// A data folder that never recorded a port must not be treated as the
    /// default executor. Clearing "port 12000" would drop a different login.
    #[test]
    fn an_unknown_port_does_not_drop_the_default_executor_login() {
        let root = tempfile::tempdir().unwrap();
        let path = root.path().to_str().unwrap();
        let port = reset_executor_port(Some(path)).unwrap();
        assert_eq!(port, None);
        let held = rust_executor::exit::DataFolderLock::take(&root.path().join("data")).unwrap();
        let dir = root.path().join("tokens");
        let store = TokenStore::with_version(&dir, "0.13.1");
        store
            .set_token("http://127.0.0.1:12000", SEED, CLI_APP_NAME, "default-port")
            .unwrap();
        clear_stored_port(&store, port, &held).unwrap();
        assert_eq!(
            store
                .token("http://127.0.0.1:12000", SEED, CLI_APP_NAME)
                .unwrap()
                .as_deref(),
            Some("default-port")
        );
        clear_stored_port(&store, Some(12000), &held).unwrap();
        assert_eq!(
            store
                .token("http://127.0.0.1:12000", SEED, CLI_APP_NAME)
                .unwrap(),
            None
        );
    }

    /// A login that still lives only in `tokens.json` is seed-less `url|app`:
    /// no universe may claim it, so the reset imports the file — which it
    /// never rewrites — and none of it is read back.
    #[test]
    fn reset_clears_a_legacy_store_when_sessions_json_is_absent() {
        let root = tempfile::tempdir().unwrap();
        let held = rust_executor::exit::DataFolderLock::take(&root.path().join("data")).unwrap();
        let dir = root.path().join("tokens");
        std::fs::create_dir_all(&dir).unwrap();
        let legacy = dir.join(ad4m_client::connect::LEGACY_STORE_FILE);
        let body = format!(
            r#"{{"tokens":{{"http://127.0.0.1:12345|{CLI_APP_NAME}":"old-local","https://remote.example|{CLI_APP_NAME}":"remote"}}}}"#
        );
        std::fs::write(&legacy, &body).unwrap();
        let store = TokenStore::with_version(&dir, "0.13.1");
        assert!(!store.path().exists());

        clear_stored_login_under(&store, 12345, &held).unwrap();

        assert_eq!(std::fs::read_to_string(&legacy).unwrap(), body);
        let sessions = std::fs::read_to_string(store.path()).unwrap();
        assert!(!sessions.contains("old-local"), "{sessions}");
        assert!(!sessions.contains("remote"), "{sessions}");
        assert_eq!(
            store
                .token("http://127.0.0.1:12345", SEED, CLI_APP_NAME)
                .unwrap(),
            None
        );
        assert_eq!(
            store
                .token("https://remote.example", SEED, CLI_APP_NAME)
                .unwrap(),
            None
        );
    }

    /// `init --reset` removes only the CLI's own login files — the capability
    /// token, and the Unyt host session the resolver names (here an
    /// `AD4M_HOSTING_SESSION`-style override path) with its `.proof-<hash>.json`
    /// caches. The folders and every unrelated file in them stay — a
    /// `--data-path` may put freshly initialized executor state there, or the
    /// override's parent may hold other files. A file that is the lock the
    /// reset holds is skipped by identity, whatever its name.
    #[test]
    fn a_reset_removes_only_the_cli_login_files() {
        let root = std::env::temp_dir().join(format!("ad4m-cli-loginstate-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        let cli_dir = root.join("ad4m-cli");
        let session_dir = root.join("custom-config");
        let held_dir = root.join("data");
        std::fs::create_dir_all(&held_dir).unwrap();
        let held = rust_executor::exit::DataFolderLock::take(&held_dir).unwrap();
        let cap_token = cli_dir.join("cap_token");
        let session = session_dir.join("my-session.json");
        std::fs::create_dir_all(&cli_dir).unwrap();
        std::fs::create_dir_all(&session_dir).unwrap();
        std::fs::write(&cap_token, "jwt").unwrap();
        // Stand-ins for a `--data-path` equal to one of these directories: the
        // state `init` just wrote stays.
        std::fs::write(cli_dir.join("other.json"), "{}").unwrap();
        std::fs::write(cli_dir.join("last-seen-version"), "1.0.0").unwrap();
        std::fs::write(cli_dir.join("mainnet_seed.seed"), "{}").unwrap();
        std::fs::write(&session, "{}").unwrap();
        // Two provision caches, named as `proof_path` writes them:
        // `.proof-` plus the 64 lowercase hex of the key hash, plus `.json`.
        let cache = |hex: &str| format!("my-session.json.proof-{hex}.json");
        std::fs::write(session_dir.join(cache(&"d".repeat(64))), "{}").unwrap();
        std::fs::write(session_dir.join(cache(&"0123456789abcdef".repeat(4))), "{}").unwrap();
        std::fs::write(session_dir.join("unrelated.txt"), "keep me").unwrap();
        // A different session file's caches are not touched.
        std::fs::write(
            session_dir.join("other-session.json.proof-cafebabe.json"),
            "{}",
        )
        .unwrap();

        clear_login_state_under(&cap_token, &session, &held).unwrap();
        assert!(!cap_token.exists());
        assert!(!session.exists());
        assert!(!session_dir.join(cache(&"d".repeat(64))).exists());
        assert!(!session_dir
            .join(cache(&"0123456789abcdef".repeat(4)))
            .exists());
        assert!(cli_dir.join("other.json").exists());
        assert!(cli_dir.join("last-seen-version").exists());
        assert!(cli_dir.join("mainnet_seed.seed").exists());
        assert!(session_dir.join("unrelated.txt").exists());
        assert!(session_dir
            .join("other-session.json.proof-cafebabe.json")
            .exists());
        // Missing files are fine, and no folder is ever removed.
        clear_login_state_under(&cap_token, &session, &held).unwrap();
        assert!(cli_dir.exists() && session_dir.exists());
        // The lock the reset holds keeps all of its names.
        let lock_alias = session_dir.join("held-lock.json");
        std::fs::hard_link(held_dir.join("executor.lock"), &lock_alias).unwrap();
        clear_login_state_under(&cap_token, &lock_alias, &held).unwrap();
        assert!(lock_alias.exists() && held_dir.join("executor.lock").exists());
        let _ = std::fs::remove_dir_all(&root);
    }
}
