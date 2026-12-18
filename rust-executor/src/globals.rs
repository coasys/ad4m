use lazy_static::lazy_static;

lazy_static! {
    /// The current version of AD4M
    pub static ref AD4M_VERSION: String = String::from("0.13.1-staging.30");
    /// The commit this executor was built from, embedded by `build.rs`. None when the build had no
    /// git checkout to read it from, such as a source tarball.
    pub static ref AD4M_COMMIT: Option<String> =
        Some(env!("AD4M_GIT_COMMIT").to_string()).filter(|commit| !commit.is_empty());
}

/// Struct representing oldest supported version and indicator if state should be cleared if update is required
#[cfg(not(target_arch = "wasm32"))]
pub struct OldestVersion {
    pub version: String,
    pub clear_state: bool,
}

#[cfg(not(target_arch = "wasm32"))]
lazy_static! {
    /// The oldest version of the AD4M protocol that this executor supports
    pub static ref OLDEST_VERSION: OldestVersion = OldestVersion {
        version: String::from("0.8.1"),
        clear_state: true,
    };
}

/// Raw JSON data for the mainnet seed, included at buildtime from the mainnet_seed.json file
#[cfg(not(target_arch = "wasm32"))]
pub const MAINNET_JSON: &str = include_str!("mainnet_seed.json");
