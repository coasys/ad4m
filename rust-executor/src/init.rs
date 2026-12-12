use log::{info, warn};
use semver::{Version, VersionReq};
use std::error::Error;
use std::fs;
use std::path::{Path, PathBuf};

use super::utils::ad4m_data_directory;
use crate::globals::{AD4M_VERSION, MAINNET_JSON, OLDEST_VERSION};
use crate::runtime_service::{BootstrapSeed, Network};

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

fn write_seed_config(
    app_data_path: &Path,
    network_bootstrap_seed: Option<String>,
) -> Result<(), Box<dyn Error>> {
    let target_seed_path = app_data_path.join("mainnet_seed.seed");
    let seed_file_data = match network_bootstrap_seed {
        None => {
            info!("No bootstrap seed supplied... using the one found in local files");
            MAINNET_JSON.to_string()
        }
        Some(seed_path) => fs::read_to_string(PathBuf::from(seed_path))?,
    };
    check_seed_network(&seed_file_data, &target_seed_path)?;
    fs::write(target_seed_path, seed_file_data)?;
    info!("wrote seed file");
    Ok(())
}

/// A data folder belongs to one network. Refuses a seed of another network than this build's, and
/// a seed over a data folder whose seed file is another network's (a folder without the field is
/// staging's): the folder holds that network's agents and store.
fn check_seed_network(seed: &str, target_seed_path: &Path) -> Result<(), Box<dyn Error>> {
    let parse = |text: &str| serde_json::from_str::<BootstrapSeed>(text);
    let new = parse(seed).map_err(|e| format!("The bootstrap seed does not parse: {e}"))?;
    Network::check_seed(&new, "the bootstrap seed")?;
    if let Ok(existing) = fs::read_to_string(target_seed_path) {
        if let Ok(existing) = parse(&existing) {
            Network::check_seed(&existing, "the data folder's mainnet_seed.seed")?;
        }
    }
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
        match Network::built_for() {
            Network::Staging => "production",
            Network::Production => "staging",
        }
    }

    #[test]
    fn the_build_writes_its_own_seed_and_no_other() {
        let dir = tempfile::tempdir().unwrap();
        let seed = dir.path().join("mainnet_seed.seed");
        write_seed_config(dir.path(), None).unwrap();
        assert_eq!(fs::read_to_string(&seed).unwrap(), MAINNET_JSON);

        let foreign = dir.path().join("foreign.json");
        fs::write(&foreign, seed_of(other_network())).unwrap();
        let err = write_seed_config(dir.path(), Some(foreign.to_string_lossy().into_owned()))
            .unwrap_err()
            .to_string();
        assert!(err.contains("cannot run another's"), "{err}");
        assert_eq!(fs::read_to_string(&seed).unwrap(), MAINNET_JSON);
    }

    #[test]
    fn a_data_folder_of_another_network_is_not_rewritten() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(
            dir.path().join("mainnet_seed.seed"),
            seed_of(other_network()),
        )
        .unwrap();
        let err = write_seed_config(dir.path(), None).unwrap_err().to_string();
        assert!(err.contains("data folder"), "{err}");
    }
}
