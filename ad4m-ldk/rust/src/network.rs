//! The network a build belongs to, shared by the executor and the desktop custody service.
//!
//! A build is fixed to one network when it is built. Staging and production keep separate
//! identity stores, data folders and custody keys, so nothing of one is read by the other. What
//! each side does with the network (the executor's seed check, custody's folder and secret-store
//! names) lives in that side's crate.

use std::fmt;
use std::str::FromStr;

use serde::{Deserialize, Serialize};

/// `staging` or `production`; the JSON form is the lowercase name.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum Network {
    #[default]
    Staging,
    Production,
}

impl Network {
    pub fn as_str(&self) -> &'static str {
        match self {
            Network::Staging => "staging",
            Network::Production => "production",
        }
    }

    pub fn parse(name: &str) -> Result<Network, String> {
        match name {
            "staging" => Ok(Network::Staging),
            "production" => Ok(Network::Production),
            other => Err(format!(
                "unknown network `{other}`: it is `staging` or `production`"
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
        assert_eq!(Network::parse("staging"), Ok(Network::Staging));
        assert_eq!(Network::parse("production"), Ok(Network::Production));
        assert_eq!("production".parse(), Ok(Network::Production));
        assert!(Network::parse("").is_err());
        assert!(Network::parse("testnet").is_err());
        assert!(Network::parse("Staging").is_err());
    }

    #[test]
    fn the_name_round_trips_through_json_and_display() {
        for network in [Network::Staging, Network::Production] {
            let json = serde_json::to_string(&network).unwrap();
            assert_eq!(json, format!("\"{}\"", network.as_str()));
            assert_eq!(serde_json::from_str::<Network>(&json).unwrap(), network);
            assert_eq!(network.to_string(), network.as_str());
        }
        assert_eq!(Network::default(), Network::Staging);
    }
}
