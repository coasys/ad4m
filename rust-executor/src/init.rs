use deno_core::anyhow::bail;
use deno_core::error::AnyError;
use log::{info, warn};
use semver::{Version, VersionReq};
use std::error::Error;
use std::fs;
use std::path::{Path, PathBuf};

use super::utils::ad4m_data_directory;
use crate::exit::DataFolderLock;
use crate::globals::{AD4M_VERSION, MAINNET_JSON, OLDEST_VERSION};

/// Sets up the ad4m data directory and config files ready for the executor to consume
pub fn init(
    data_path: Option<String>,
    network_bootstrap_seed: Option<String>,
) -> Result<(), Box<dyn Error>> {
    // Initialize CLI logging with default configuration
    crate::logging::init_cli_logging(None);

    //Get the default data path if none is provided
    let app_data_path = match data_path {
        Some(data_path) => Path::new(&data_path).to_path_buf(),
        None => ad4m_data_directory(),
    };

    // last-seen-version file path
    let last_seen_file = app_data_path.join("last-seen-version");

    // Check the ad4m data directory exists
    if !app_data_path.exists() {
        // Create the data path
        fs::create_dir_all(&app_data_path)?;

        //Create the last seen version file
        fs::write(&last_seen_file, AD4M_VERSION.to_string())?;
    };

    if !last_seen_file.exists() {
        //Create the last seen version file
        fs::write(&last_seen_file, AD4M_VERSION.to_string())?;
    }

    let latest_seen_version = fs::read_to_string(&last_seen_file)?;
    info!("Current last seen version is: {}", latest_seen_version);
    let last_seen_version = Version::parse(&latest_seen_version)?;
    let version_comparison =
        format!(">={}, <={}", &OLDEST_VERSION.version, *AD4M_VERSION).to_string();
    let compare = VersionReq::parse(&version_comparison)?;

    if !compare.matches(&last_seen_version) {
        // Agents old ad4m version is too old, lets clean their state
        warn!("Agents old ad4m version is too old, lets clean their state");
        clean_ad4m_data(&app_data_path, OLDEST_VERSION.clear_state, false)?;
        //Create the last seen version file
        fs::write(last_seen_file, AD4M_VERSION.to_string())?;
    }

    //Write the mainnet seed to the data directory
    write_seed_config(&app_data_path, network_bootstrap_seed)?;

    Ok(())
}

/// Names that mark a folder as an executor's data folder. A reset empties only a
/// folder holding at least one, so `init --reset` with a mistyped `--data-path` does
/// not delete an unrelated folder's contents.
const STATE_MARKERS: &[&str] = &[
    "ad4m",
    "ad4m_db.sqlite",
    "ad4m_db.sqlite-wal",
    "ad4m_db.sqlite-shm",
    "ad4m.log",
    "ad4m-host-config.json",
    "apps_data.json",
    "executor.lock",
    "executor-port",
    "last-seen-version",
    "launcher-state.json",
    "mainnet_seed.seed",
    "mainnet_seed.json",
];

/// Empties an executor's data folder: the agent file with the keystore, the SQLite
/// database, the perspectives, the conductor's data, the seed, the launcher's config —
/// everything `init` and `run` ever wrote. The `init` after it starts the folder from
/// nothing, so the next `run` holds no agent and `agent.generate` makes a new DID.
/// The folder itself stays (it may be a mount point, and `init` repopulates it) and so
/// does the lock file: taking that lock is what keeps a fresh `run` from starting on a
/// half-wiped folder while the wipe runs.
///
/// Refuses while another executor holds the folder's lock (`DataFolderBusy`): wiping
/// under a running executor would corrupt its state. A missing or empty folder is not
/// an error — there is nothing to reset. A non-empty folder without any
/// [`STATE_MARKERS`] entry is refused: a reset must not empty a folder that is not the
/// executor's.
pub fn reset_data_folder(app_data_path: &Path) -> Result<(), AnyError> {
    let entries = match fs::read_dir(app_data_path) {
        Ok(entries) => entries.collect::<Result<Vec<_>, _>>()?,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(()),
        Err(e) => return Err(e.into()),
    };
    if entries.is_empty() {
        return Ok(());
    }
    if !entries
        .iter()
        .any(|entry| STATE_MARKERS.contains(&entry.file_name().to_string_lossy().as_ref()))
    {
        bail!(
            "Refusing to reset {}: it holds no executor state, so it does not look like \
             an executor's data folder. Check --data-path, or empty the folder by hand \
             if it is meant to be one.",
            app_data_path.display()
        );
    }
    let _lock = DataFolderLock::take(app_data_path)?;
    for entry in entries {
        if entry.file_name() == DataFolderLock::FILE_NAME {
            continue;
        }
        let path = entry.path();
        if entry.file_type()?.is_dir() {
            fs::remove_dir_all(&path)?;
        } else {
            fs::remove_file(&path)?;
        }
    }
    Ok(())
}

fn write_seed_config(
    app_data_path: &Path,
    network_bootstrap_seed: Option<String>,
) -> Result<(), Box<dyn Error>> {
    let target_seed_path = app_data_path.join("mainnet_seed.seed");
    if network_bootstrap_seed.is_none() {
        info!("No bootstrap seed supplied... using the one found in local files");
        let seed_file_data = MAINNET_JSON;
        fs::write(target_seed_path, seed_file_data)?;
        info!("wrote seed file");
    } else {
        let seed_path = PathBuf::from(network_bootstrap_seed.unwrap());
        let seed_file_data = fs::read_to_string(seed_path)?;
        fs::write(target_seed_path, seed_file_data)?;
    };
    Ok(())
}

fn clean_ad4m_data(
    app_data_path: &Path,
    should_clear_state: bool,
    should_clear_everything: bool,
) -> Result<(), Box<dyn Error>> {
    if app_data_path.exists() {
        let binary_path = app_data_path.join("binary");
        let config_path = app_data_path.join("ad4m-host-config.json");
        let bootstrap_seed_path = app_data_path.join("mainnet_seed.json");
        let holochain_data_path = app_data_path.join("ad4m").join("h");
        let languages_path = app_data_path.join("ad4m").join("languages");

        // Delete all the data which may conflict with the new version
        info!("Deleting binary path");
        if fs::metadata(&binary_path).is_ok() {
            fs::remove_dir_all(binary_path)?;
        }
        info!("Deleting config path");
        if fs::metadata(&config_path).is_ok() {
            fs::remove_file(config_path)?;
        }
        info!("Deleting bootstrap seed path");
        if fs::metadata(&bootstrap_seed_path).is_ok() {
            fs::remove_file(bootstrap_seed_path)?;
        }
        info!("Deleting holochain data path");
        if fs::metadata(&holochain_data_path).is_ok() {
            fs::remove_dir_all(holochain_data_path)?;
        }
        info!("Deleting languages path");
        if fs::metadata(&languages_path).is_ok() {
            fs::remove_dir_all(languages_path)?;
        }

        if should_clear_state {
            let db_path = app_data_path.join("ad4m").join("data").join("db.json");
            let languages_path = app_data_path.join("ad4m").join("languages");
            let perspective_path = app_data_path.join("ad4m").join("perspectives.json");

            info!("Deleting db path");
            if fs::metadata(&db_path).is_ok() {
                fs::remove_file(db_path)?;
            }
            info!("Deleting languages path");
            if fs::metadata(&languages_path).is_ok() {
                fs::remove_dir_all(languages_path)?;
            }
            info!("Deleting perspectives path");
            if fs::metadata(&perspective_path).is_ok() {
                fs::remove_file(perspective_path)?;
            }
        };

        if should_clear_everything {
            let swipl_path = app_data_path.join("swipl");
            if fs::metadata(&swipl_path).is_ok() {
                fs::remove_dir_all(swipl_path)?;
            };
            let ipfs_path = app_data_path.join("ipfs");
            if fs::metadata(&ipfs_path).is_ok() {
                fs::remove_dir_all(ipfs_path)?;
            };
            let ad4m_path = app_data_path.join("ad4m");
            if fs::metadata(&ad4m_path).is_ok() {
                fs::remove_dir_all(ad4m_path)?;
            };
            let binary_path = app_data_path.join("binary");
            if fs::metadata(&binary_path).is_ok() {
                fs::remove_dir_all(binary_path)?;
            };
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exit::{exit_code_of, ExitReason};

    /// The state `init` + `run` + `agent.generate` leave in a data folder.
    fn used_data_folder(dir: &Path) {
        fs::create_dir_all(dir.join("ad4m").join("h").join("c")).unwrap();
        fs::create_dir_all(dir.join("ad4m").join("h").join("d")).unwrap();
        fs::create_dir_all(dir.join("ad4m").join("languages")).unwrap();
        fs::create_dir_all(dir.join("perspectives").join("a-uuid")).unwrap();
        fs::create_dir_all(dir.join("local-ai")).unwrap();
        fs::write(dir.join("ad4m").join("agent.json"), "{}").unwrap();
        fs::write(dir.join("ad4m").join("agentProfile.json"), "{}").unwrap();
        fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        fs::write(dir.join("ad4m_db.sqlite-wal"), "wal").unwrap();
        fs::write(dir.join("mainnet_seed.seed"), "{}").unwrap();
        fs::write(dir.join("last-seen-version"), "0.0.0").unwrap();
        fs::write(dir.join("executor-port"), "12000").unwrap();
        fs::write(dir.join("launcher-state.json"), "{}").unwrap();
        fs::write(dir.join("ad4m.log"), "log").unwrap();
        fs::write(dir.join(DataFolderLock::FILE_NAME), "").unwrap();
    }

    /// A reset empties the folder `run` used — agent, database, perspectives,
    /// conductor, seed — and `init` then repopulates it, so `run` starts with no
    /// agent and `agent.generate` makes a new DID.
    #[test]
    fn reset_empties_a_used_data_folder_and_init_repopulates_it() {
        let dir = tempfile::tempdir().unwrap();
        used_data_folder(dir.path());
        reset_data_folder(dir.path()).unwrap();
        let rest: Vec<_> = fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name())
            .collect();
        assert_eq!(
            rest,
            vec![std::ffi::OsString::from(DataFolderLock::FILE_NAME)],
            "only the lock file stays"
        );
        init(Some(dir.path().to_string_lossy().into_owned()), None).unwrap();
        assert!(dir.path().join("last-seen-version").exists());
        assert!(dir.path().join("mainnet_seed.seed").exists());
    }

    /// A non-empty folder with no executor-state marker is not emptied: a mistyped
    /// `--data-path` must not delete it.
    #[test]
    fn reset_refuses_a_folder_without_executor_state() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join("notes.txt"), "mine").unwrap();
        let err = reset_data_folder(dir.path()).unwrap_err().to_string();
        assert!(
            err.contains("does not look like an executor's data folder"),
            "{err}"
        );
        assert!(dir.path().join("notes.txt").exists());
    }

    /// While an executor holds the folder's lock, a reset is refused (79) and the
    /// folder keeps its state.
    #[test]
    fn reset_refuses_while_an_executor_holds_the_folder() {
        let dir = tempfile::tempdir().unwrap();
        fs::create_dir_all(dir.path().join("ad4m")).unwrap();
        let _held = DataFolderLock::take(dir.path()).unwrap();
        let err = reset_data_folder(dir.path()).unwrap_err();
        assert_eq!(exit_code_of(&err), ExitReason::DataFolderBusy.code());
        assert!(dir.path().join("ad4m").exists());
    }

    /// Nothing to reset is not an error.
    #[test]
    fn reset_accepts_an_empty_or_missing_folder() {
        let dir = tempfile::tempdir().unwrap();
        reset_data_folder(dir.path()).unwrap();
        reset_data_folder(&dir.path().join("not-there")).unwrap();
    }
}
