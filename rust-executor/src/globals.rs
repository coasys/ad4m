use lazy_static::lazy_static;

lazy_static! {
    /// The current version of AD4M
    pub static ref AD4M_VERSION: String = String::from("0.13.1-staging.31");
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

/// Compatibility name for tests of the build-default embedded seed.
#[cfg(all(not(target_arch = "wasm32"), test))]
pub const MAINNET_JSON: &str = match include_str!("../../seeds/default-universe.txt").as_bytes()[0]
{
    b'd' => include_str!("../../seeds/development.json"),
    b's' => include_str!("../../seeds/staging.json"),
    b'p' => include_str!("../../seeds/production.json"),
    _ => panic!("invalid default universe marker"),
};

/// Kept in the binary for the release's post-build seal check. Every seed is embedded, so the
/// presence of a seed cannot identify which one is the default.
#[cfg(not(target_arch = "wasm32"))]
#[used]
pub static DEFAULT_UNIVERSE_MARKER: &str = concat!(
    "ad4m-default-universe:",
    include_str!("../../seeds/default-universe.txt"),
    "\0"
);
