use anyhow::{Context, Result};
use std::path::{Path, PathBuf};

pub fn data_path() -> Result<PathBuf> {
    let home_dir = dirs::home_dir().expect("Could not get home directory");
    let data_path = home_dir.join(".ad4m-cli");
    if !data_path.exists() {
        std::fs::create_dir_all(&data_path)
            .with_context(|| format!("Could not create directory `{}`", data_path.display()))?;
    }
    Ok(data_path)
}

pub fn executor_data_path() -> PathBuf {
    let home_dir = dirs::home_dir().expect("Could not get home directory");

    home_dir.join(".ad4m")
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

/// Removes the `ad4m` CLI's login state: `~/.ad4m-cli/cap_token` and the host
/// session at `session_file` with its `.proof-<hash>.json` caches. `held` is
/// the lock the reset holds on the wiped folder: whatever names its file is
/// skipped, never unlinked.
/// `ad4m-executor init --reset` calls it once the data folder is wiped.
pub fn clear_login_state(
    session_file: &Path,
    held: &rust_executor::exit::DataFolderLock,
) -> Result<()> {
    clear_login_state_under(&data_path()?.join("cap_token"), session_file, held)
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

pub fn get_executor_url() -> Result<String> {
    let port = get_executor_port()?;
    Ok(format!("http://127.0.0.1:{}", port))
}

#[cfg(test)]
mod tests {
    use super::*;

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
