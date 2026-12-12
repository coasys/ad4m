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
/// master key, no pending incept and no keychain item.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Network {
    Staging,
    Production,
}

impl Network {
    pub fn parse(name: &str) -> Result<Network, String> {
        match name {
            "staging" => Ok(Network::Staging),
            "production" => Ok(Network::Production),
            other => Err(format!(
                "unknown network `{other}`: it is `staging` or `production`"
            )),
        }
    }

    /// What a name in the secret store starts with: nothing for production, which keeps the names
    /// its apps already use.
    pub fn secret_namespace(self) -> &'static str {
        match self {
            Network::Production => "",
            Network::Staging => "staging:",
        }
    }
}

/// `<data dir>/coasys/custody` (production) or `<data dir>/coasys-staging/custody` (staging),
/// shared by every account and every desktop app of that network on this computer:
/// `$XDG_DATA_HOME` (or `~/.local/share`) on Linux, `~/Library/Application Support` on macOS.
pub fn custody_dir(home: &Path, network: Network) -> PathBuf {
    dirs::data_dir()
        .unwrap_or_else(|| home.join(".local/share"))
        .join(match network {
            Network::Production => "coasys",
            Network::Staging => "coasys-staging",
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
        assert!(production.ends_with("coasys/custody"));
        assert!(staging.ends_with("coasys-staging/custody"));
        assert_ne!(production, staging);
    }

    #[test]
    fn the_network_is_named_or_refused() {
        assert_eq!(Network::parse("staging"), Ok(Network::Staging));
        assert_eq!(Network::parse("production"), Ok(Network::Production));
        assert!(Network::parse("").is_err());
        assert!(Network::parse("testnet").is_err());
    }
}
