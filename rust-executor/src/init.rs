use log::{info, warn};
use semver::{Version, VersionReq};
use std::error::Error;
use std::fs;
use std::path::{Path, PathBuf};

use super::utils::ad4m_data_directory;
use crate::globals::{AD4M_VERSION, MAINNET_JSON, OLDEST_VERSION};
use crate::runtime_service::{built_for, check_seed, BootstrapSeed};
use ad4m_ldk::network::Network;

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

    // Nothing is touched before the seed and the data folder are known to be this build's
    // network: the cleanup below deletes state.
    let seed_file_data = read_seed(network_bootstrap_seed)?;
    check_seed_network(&seed_file_data, &app_data_path)?;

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
    write_seed_config(&app_data_path, &seed_file_data)?;

    Ok(())
}

fn write_seed_config(app_data_path: &Path, seed_file_data: &str) -> Result<(), Box<dyn Error>> {
    fs::write(app_data_path.join(SEED_FILE), seed_file_data)?;
    info!("wrote seed file");
    Ok(())
}

const SEED_FILE: &str = "mainnet_seed.seed";

/// The seed to write: the one at `network_bootstrap_seed`, else the compiled-in one.
fn read_seed(network_bootstrap_seed: Option<String>) -> Result<String, Box<dyn Error>> {
    Ok(match network_bootstrap_seed {
        None => {
            info!("No bootstrap seed supplied... using the one found in local files");
            MAINNET_JSON.to_string()
        }
        Some(seed_path) => fs::read_to_string(PathBuf::from(seed_path))?,
    })
}

/// The network checks `init` makes before it touches the data folder, without touching it: the
/// seed (the file at `network_bootstrap_seed`, else this build's) and the folder are this build's
/// network. For a caller that writes into the folder before `init` runs.
pub fn check_network(
    app_data_path: &Path,
    network_bootstrap_seed: Option<&str>,
) -> Result<(), Box<dyn Error>> {
    let seed = read_seed(network_bootstrap_seed.map(str::to_string))?;
    check_seed_network(&seed, app_data_path)
}

/// A data folder belongs to one network. Refuses a seed of another network than this build's, and
/// a seed over a data folder whose seed file is another network's (a folder without the field is
/// staging's): the folder holds that network's agents and store.
fn check_seed_network(seed: &str, app_data_path: &Path) -> Result<(), Box<dyn Error>> {
    let new = serde_json::from_str::<BootstrapSeed>(seed)
        .map_err(|e| format!("The bootstrap seed does not parse: {e}"))?;
    check_seed(&new, "the bootstrap seed")?;
    check_data_folder_network(app_data_path)
}

/// Refuses a data folder whose seed file is another network's. A folder without a seed file is
/// new; a seed file that cannot be read or parsed leaves the folder's network unknown, which is
/// refused too. Runs before anything is written, deleted or opened in the folder.
pub fn check_data_folder_network(app_data_path: &Path) -> Result<(), Box<dyn Error>> {
    let seed_path = app_data_path.join(SEED_FILE);
    let text = match fs::read_to_string(&seed_path) {
        Ok(text) => text,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(()),
        Err(e) => {
            return Err(format!(
                "Cannot read the data folder's {SEED_FILE} ({e}): its network is unknown"
            )
            .into())
        }
    };
    let existing = serde_json::from_str::<BootstrapSeed>(&text).map_err(|e| {
        format!("The data folder's {SEED_FILE} does not parse ({e}): its network is unknown")
    })?;
    check_seed(&existing, "the data folder's mainnet_seed.seed")?;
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

    fn seed_of(network: &str) -> String {
        let mut seed: serde_json::Value = serde_json::from_str(MAINNET_JSON).unwrap();
        seed["network"] = network.into();
        seed.to_string()
    }

    fn other_network() -> &'static str {
        match built_for() {
            Network::Staging => "production",
            Network::Production => "staging",
        }
    }

    /// A data folder with state `init`'s cleanup deletes, a last-seen version old enough to
    /// trigger it, and `seed_text` as its seed file (none when `None`).
    fn folder_with_old_state(seed_text: Option<&str>) -> tempfile::TempDir {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path();
        fs::write(root.join("last-seen-version"), "0.0.1").unwrap();
        fs::create_dir_all(root.join("binary")).unwrap();
        fs::write(root.join("binary").join("holochain"), "bin").unwrap();
        fs::write(root.join("ad4m-host-config.json"), "{}").unwrap();
        fs::create_dir_all(root.join("ad4m").join("h")).unwrap();
        fs::write(root.join("ad4m").join("h").join("conductor"), "state").unwrap();
        fs::create_dir_all(root.join("ad4m").join("languages")).unwrap();
        if let Some(text) = seed_text {
            fs::write(root.join(SEED_FILE), text).unwrap();
        }
        dir
    }

    fn assert_untouched(dir: &Path, seed_text: Option<&str>) {
        assert_eq!(
            fs::read_to_string(dir.join("last-seen-version")).unwrap(),
            "0.0.1"
        );
        assert!(dir.join("binary").join("holochain").exists());
        assert!(dir.join("ad4m-host-config.json").exists());
        assert!(dir.join("ad4m").join("h").join("conductor").exists());
        assert!(dir.join("ad4m").join("languages").exists());
        assert_eq!(
            fs::read_to_string(dir.join(SEED_FILE)).ok().as_deref(),
            seed_text
        );
    }

    #[test]
    fn init_writes_its_own_seed() {
        let dir = tempfile::tempdir().unwrap();
        init(Some(dir.path().to_string_lossy().into_owned()), None).unwrap();
        assert_eq!(
            fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
            MAINNET_JSON
        );
    }

    #[test]
    fn init_refuses_a_seed_of_another_network_before_touching_the_folder() {
        let dir = folder_with_old_state(None);
        let foreign = dir.path().join("foreign.json");
        fs::write(&foreign, seed_of(other_network())).unwrap();
        let err = init(
            Some(dir.path().to_string_lossy().into_owned()),
            Some(foreign.to_string_lossy().into_owned()),
        )
        .unwrap_err()
        .to_string();
        assert!(err.contains("cannot run another's"), "{err}");
        assert_untouched(dir.path(), None);
    }

    #[test]
    fn init_refuses_a_data_folder_of_another_network_and_keeps_its_state() {
        let foreign_seed = seed_of(other_network());
        let dir = folder_with_old_state(Some(&foreign_seed));
        let err = init(Some(dir.path().to_string_lossy().into_owned()), None)
            .unwrap_err()
            .to_string();
        assert!(err.contains("data folder"), "{err}");
        assert_untouched(dir.path(), Some(&foreign_seed));
    }

    #[test]
    fn init_refuses_a_data_folder_whose_network_stamp_is_unreadable() {
        let dir = folder_with_old_state(Some("{ not json"));
        let err = init(Some(dir.path().to_string_lossy().into_owned()), None)
            .unwrap_err()
            .to_string();
        assert!(err.contains("network is unknown"), "{err}");
        assert_untouched(dir.path(), Some("{ not json"));
    }

    #[test]
    fn the_run_check_refuses_another_networks_or_an_unreadable_folder() {
        let dir = tempfile::tempdir().unwrap();
        assert!(check_data_folder_network(dir.path()).is_ok());
        fs::write(dir.path().join(SEED_FILE), MAINNET_JSON).unwrap();
        assert!(check_data_folder_network(dir.path()).is_ok());
        fs::write(dir.path().join(SEED_FILE), seed_of(other_network())).unwrap();
        assert!(check_data_folder_network(dir.path()).is_err());
        fs::write(dir.path().join(SEED_FILE), "").unwrap();
        assert!(check_data_folder_network(dir.path()).is_err());
    }
}
