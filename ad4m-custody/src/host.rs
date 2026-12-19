//! What every desktop host starts the custody service with: the folder its keys live in. The Tauri
//! app and the sidecar (`sidecar`) both read it here, so the two shells keep the same keys in the
//! same place.
//!
//! Nothing here says which identity store the executor uses or whether it trusts one: custody asks
//! the executor (`identity.status`), and a host only passes `AD4M_IDENTITY_STORE_URL` and
//! `AD4M_IDENTITY_STORE_KEYS` on to the executor it starts.

use std::path::{Path, PathBuf};

/// The network an app was built for: its custody service keeps its own folder, and its own names
/// in the computer's secret store, so a staging and a production app on one computer share no
/// master key, no pending incept and no keychain item. Hosts name it here
/// (`ad4m_custody::host::Network`).
pub use ad4m_ldk::network::Network;

/// What a name in the secret store starts with: nothing for staging, which keeps the names that
/// every build made before the networks split already uses (those builds are staging builds).
pub fn secret_namespace(network: Network) -> &'static str {
    match network {
        Network::Production => "production:",
        Network::Staging => "",
        Network::Development => "development:",
        Network::Local => "local:",
    }
}

/// `<data dir>/coasys/custody` (staging, the folder every build made before the networks split
/// already uses), `<data dir>/coasys-production/custody` (production) or
/// `<data dir>/coasys-dev/custody` (development), shared by every account and every desktop app
/// of that network on this computer: `$XDG_DATA_HOME` (or
/// `~/.local/share`) on Linux, `~/Library/Application Support` on macOS.
pub fn custody_dir(home: &Path, network: Network) -> PathBuf {
    dirs::data_dir()
        .unwrap_or_else(|| home.join(".local/share"))
        .join(match network {
            Network::Production => "coasys-production",
            Network::Staging => "coasys",
            Network::Development => "coasys-dev",
            Network::Local => "coasys-local",
        })
        .join("custody")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_network_has_its_own_custody_folder() {
        let home = Path::new("/home/someone");
        let production = custody_dir(home, Network::Production);
        let staging = custody_dir(home, Network::Staging);
        let development = custody_dir(home, Network::Development);
        assert!(development.ends_with("coasys-dev/custody"));
        assert_ne!(development, staging);
        assert_ne!(development, production);
        let local = custody_dir(home, Network::Local);
        assert!(local.ends_with("coasys-local/custody"));
        assert_ne!(local, development);
        // Staging keeps the folder of the builds made before the split: their keys stay found.
        assert!(staging.ends_with("coasys/custody"));
        assert!(production.ends_with("coasys-production/custody"));
        assert_ne!(production, staging);
    }

    #[test]
    fn production_names_in_the_secret_store_are_prefixed() {
        assert_eq!(secret_namespace(Network::Staging), "");
        assert_eq!(secret_namespace(Network::Production), "production:");
        assert_eq!(secret_namespace(Network::Development), "development:");
        assert_eq!(secret_namespace(Network::Local), "local:");
    }
}
