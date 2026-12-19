//! The network a build belongs to, shared by the executor and the desktop custody service.
//!
//! Native builds embed every network seed and select a build default. Explicit executor
//! `--network` selection may choose another network. Every network keeps
//! its own data folder and custody keys, so nothing of one is read by the other, and
//! one copy of each can run on one computer at once. The names every side derives from the network
//! (data folder suffix) live here; what each side does with the network (the
//! executor's seed check, custody's folder and secret-store names) lives in that side's crate.

use std::fmt;
use std::str::FromStr;

use serde::{Deserialize, Serialize};

/// `development`, `staging`, `production` or `local`; the JSON form is the lowercase name. A seed or data
/// folder that names none is staging's. A development build is any build nobody sealed: the
/// committed seed names `development`, and a release seals it as `staging` or `production`.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum Network {
    Development,
    #[default]
    Staging,
    Production,
    /// Every service on this computer: the languages are the plain-JS ones of
    /// `bootstrap-languages/local`, the stores are local, nothing leaves the machine.
    Local,
}

impl Network {
    /// Every network, in the order of `networks.json`.
    pub const ALL: [Network; 4] = [
        Network::Development,
        Network::Staging,
        Network::Production,
        Network::Local,
    ];

    /// Whether the environment may replace this network's service URLs and Unyt signers
    /// (with a warning). Only the networks of a developer's own computer or test bed may.
    pub fn accepts_overrides(&self) -> bool {
        matches!(self, Network::Development | Network::Local)
    }

    pub fn as_str(&self) -> &'static str {
        match self {
            Network::Development => "development",
            Network::Staging => "staging",
            Network::Production => "production",
            Network::Local => "local",
        }
    }

    /// What a per-network folder name appends to its production name: nothing for production
    /// (which keeps the names every build made before the networks split uses), `-staging` and
    /// `-dev` for the others. The executor's data folder (`.ad4m`), the CLI's own
    /// folders (`.ad4m-cli`, `.ad4m-publish`, `ad4m-connect`) take it.
    pub fn folder_suffix(&self) -> &'static str {
        match self {
            Network::Development => "-dev",
            Network::Staging => "-staging",
            Network::Production => "",
            Network::Local => "-local",
        }
    }

    pub fn parse(name: &str) -> Result<Network, String> {
        match name {
            "development" => Ok(Network::Development),
            "staging" => Ok(Network::Staging),
            "production" => Ok(Network::Production),
            "local" => Ok(Network::Local),
            other => Err(format!(
                "unknown network `{other}`: it is `development`, `staging`, `production` or `local`"
            )),
        }
    }
}

impl FromStr for Network {
    type Err = String;

    fn from_str(name: &str) -> Result<Network, String> {
        Network::parse(name)
    }
}

impl fmt::Display for Network {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_network_is_named_or_refused() {
        assert_eq!(Network::parse("development"), Ok(Network::Development));
        assert_eq!(Network::parse("staging"), Ok(Network::Staging));
        assert_eq!(Network::parse("production"), Ok(Network::Production));
        assert_eq!(Network::parse("local"), Ok(Network::Local));
        assert_eq!("production".parse(), Ok(Network::Production));
        assert!(Network::parse("").is_err());
        assert!(Network::parse("testnet").is_err());
        assert!(Network::parse("Staging").is_err());
    }

    #[test]
    fn the_name_round_trips_through_json_and_display() {
        for network in Network::ALL {
            let json = serde_json::to_string(&network).unwrap();
            assert_eq!(json, format!("\"{}\"", network.as_str()));
            assert_eq!(serde_json::from_str::<Network>(&json).unwrap(), network);
            assert_eq!(network.to_string(), network.as_str());
        }
        assert_eq!(Network::default(), Network::Staging);
    }

    #[test]
    fn each_network_has_its_own_folder_suffix() {
        let all = Network::ALL;
        assert_eq!(Network::Local.folder_suffix(), "-local");
        assert_eq!(Network::Production.folder_suffix(), "");
        assert_eq!(Network::Staging.folder_suffix(), "-staging");
        assert_eq!(Network::Development.folder_suffix(), "-dev");
        for (i, a) in all.iter().enumerate() {
            for b in &all[i + 1..] {
                assert_ne!(a.folder_suffix(), b.folder_suffix());
            }
        }
    }
}
