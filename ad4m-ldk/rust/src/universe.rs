//! The universe a build belongs to, shared by the executor and the desktop custody service.
//!
//! Native builds embed every universe seed and select a build default. Explicit executor
//! `--universe` selection may choose another universe. Every universe keeps
//! its own data folder and custody keys, so nothing of one is read by the other, and
//! one copy of each can run on one computer at once. The names every side derives from the universe
//! (data folder suffix) live here; what each side does with the universe (the
//! executor's seed check, custody's folder and secret-store names) lives in that side's crate.

use std::fmt;
use std::str::FromStr;

use serde::{Deserialize, Serialize};

/// `development`, `staging`, `production` or `local`; the JSON form is the lowercase name. A seed or data
/// folder that names none is staging's. A development build is any build nobody sealed: the
/// committed seed names `development`, and a release seals it as `staging` or `production`.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum Universe {
    Development,
    #[default]
    Staging,
    Production,
    /// Every service on this computer: the languages are the plain-JS ones of
    /// `bootstrap-languages/local`, the stores are local, nothing leaves the machine.
    Local,
}

impl Universe {
    /// Every universe, in the order of `universes.json`.
    pub const ALL: [Universe; 4] = [
        Universe::Development,
        Universe::Staging,
        Universe::Production,
        Universe::Local,
    ];

    /// Whether the environment may replace this universe's service URLs and Unyt signers
    /// (with a warning). Only the universes of a developer's own computer or test bed may.
    pub fn accepts_overrides(&self) -> bool {
        matches!(self, Universe::Development | Universe::Local)
    }

    /// Whether a `unytJoin` may resolve to no auth server URL (a Unyt network with no
    /// hc-auth, like the development universe's `bootstrap.ad4m.dev`). The same
    /// universes that accept overrides: staging and production always authenticate.
    pub fn accepts_unyt_no_auth(&self) -> bool {
        self.accepts_overrides()
    }

    pub fn as_str(&self) -> &'static str {
        match self {
            Universe::Development => "development",
            Universe::Staging => "staging",
            Universe::Production => "production",
            Universe::Local => "local",
        }
    }

    /// What a per-universe folder name appends to its production name: nothing for production
    /// (which keeps the names every build made before the universes split uses), `-staging` and
    /// `-dev` for the others. The executor's data folder (`.ad4m`), the CLI's own
    /// folders (`.ad4m-cli`, `.ad4m-publish`, `ad4m-connect`) take it.
    pub fn folder_suffix(&self) -> &'static str {
        match self {
            Universe::Development => "-dev",
            Universe::Staging => "-staging",
            Universe::Production => "",
            Universe::Local => "-local",
        }
    }

    pub fn parse(name: &str) -> Result<Universe, String> {
        match name {
            "development" => Ok(Universe::Development),
            "staging" => Ok(Universe::Staging),
            "production" => Ok(Universe::Production),
            "local" => Ok(Universe::Local),
            other => Err(format!(
                "unknown universe `{other}`: it is `development`, `staging`, `production` or `local`"
            )),
        }
    }
}

impl FromStr for Universe {
    type Err = String;

    fn from_str(name: &str) -> Result<Universe, String> {
        Universe::parse(name)
    }
}

impl fmt::Display for Universe {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_universe_is_named_or_refused() {
        assert_eq!(Universe::parse("development"), Ok(Universe::Development));
        assert_eq!(Universe::parse("staging"), Ok(Universe::Staging));
        assert_eq!(Universe::parse("production"), Ok(Universe::Production));
        assert_eq!(Universe::parse("local"), Ok(Universe::Local));
        assert_eq!("production".parse(), Ok(Universe::Production));
        assert!(Universe::parse("").is_err());
        assert!(Universe::parse("testnet").is_err());
        assert!(Universe::parse("Staging").is_err());
    }

    #[test]
    fn the_name_round_trips_through_json_and_display() {
        for universe in Universe::ALL {
            let json = serde_json::to_string(&universe).unwrap();
            assert_eq!(json, format!("\"{}\"", universe.as_str()));
            assert_eq!(serde_json::from_str::<Universe>(&json).unwrap(), universe);
            assert_eq!(universe.to_string(), universe.as_str());
        }
        assert_eq!(Universe::default(), Universe::Staging);
    }

    #[test]
    fn only_a_developers_universe_accepts_env_overrides_and_unyt_no_auth() {
        for universe in Universe::ALL {
            let own = matches!(universe, Universe::Development | Universe::Local);
            assert_eq!(universe.accepts_overrides(), own, "{universe}");
            assert_eq!(universe.accepts_unyt_no_auth(), own, "{universe}");
        }
    }

    #[test]
    fn each_universe_has_its_own_folder_suffix() {
        let all = Universe::ALL;
        assert_eq!(Universe::Local.folder_suffix(), "-local");
        assert_eq!(Universe::Production.folder_suffix(), "");
        assert_eq!(Universe::Staging.folder_suffix(), "-staging");
        assert_eq!(Universe::Development.folder_suffix(), "-dev");
        for (i, a) in all.iter().enumerate() {
            for b in &all[i + 1..] {
                assert_ne!(a.folder_suffix(), b.folder_suffix());
            }
        }
    }
}
