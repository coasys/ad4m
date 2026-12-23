//! The executor's report of its usage to the platform's billing service, and its question
//! to that service before an action that costs money.
//!
//! The contract is the billing Worker's (`packages/ledger-core/src/contract.ts` in the
//! platform repo): this module does not define a second one. The types below are the same
//! shapes in Rust, with the same JSON names.
//!
//! ```text
//!  meter::IntervalReader --(interval)--> UsageBatch --> disk buffer --> POST /v1/internal/usage
//!  AI call --> usage::admit_ai --------------------------------------> POST /v1/internal/admit
//! ```
//!
//! With `usage_service_url` unset nothing here runs, and [`admit_ai`] allows every call.
//! See [`client`] for the buffer, the retries and the signature.

pub mod client;

use std::path::PathBuf;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use serde::{Deserialize, Serialize};

use crate::config::Ad4mConfig;
use crate::secret::Secret;

pub use client::{AdmitOutcome, Drain, UsageClient};

/// The usage route of the billing service.
pub const USAGE_PATH: &str = "/v1/internal/usage";
/// The admit route of the billing service.
pub const ADMIT_PATH: &str = "/v1/internal/admit";
/// One report per this many seconds, unless `usage.interval_secs` says otherwise.
pub const DEFAULT_INTERVAL_SECS: u64 = 60;

/// The action `admit` is asked about for an AI call, and the op of the AI line of a batch.
pub const AI_ACTION: &str = "ai.completion";

/// What was used, priced by the ledger as `quantity x rate`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct UsageLine {
    pub op: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    pub quantity: u64,
    /// The executor's own price, for audit. The ledger never charges it. This executor has
    /// no price of its own for a line, so it sends 0.
    pub micro: u64,
}

/// One interval of one tenant's usage. `batch_id` is the idempotency key.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct UsageBatch {
    pub batch_id: String,
    pub executor_id: String,
    pub account_did: String,
    /// Interval start and end, in milliseconds since the epoch.
    pub from: u64,
    pub to: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub lease_id: Option<String>,
    pub lines: Vec<UsageLine>,
}

/// The billing service's answer to a batch. A refusal has the HTTP status 400, 402, 404 or 422
/// and the same body shape.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(tag = "status", rename_all = "lowercase")]
pub enum UsageReply {
    Counted {
        #[serde(rename = "chargedMicro")]
        charged_micro: u64,
        #[serde(rename = "balanceMicro")]
        balance_micro: u64,
    },
    Duplicate {
        #[serde(rename = "chargedMicro")]
        charged_micro: u64,
        #[serde(rename = "balanceMicro")]
        balance_micro: u64,
    },
    Refused {
        reason: String,
    },
}

/// Asked before an action that costs money.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct AdmitQuery {
    pub tenant: String,
    pub action: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub lease_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub estimate_micro: Option<u64>,
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(tag = "status", rename_all = "lowercase")]
pub enum AdmitReply {
    Allowed,
    Denied { reason: String },
}

/// The `usage` group of the config file. The service token and the HMAC secret are not in it:
/// `AD4M_USAGE_SERVICE_TOKEN` and `AD4M_USAGE_HMAC_SECRET` (each with a `_FILE` variant) carry
/// them.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case", deny_unknown_fields)]
pub struct UsageConfigSection {
    /// The billing service's base URL. Unset: no report and no admit question.
    pub service_url: Option<String>,
    /// The tenant the report is for (`UsageBatch.accountDid`).
    pub account_did: Option<String>,
    /// Seconds between reports; default [`DEFAULT_INTERVAL_SECS`].
    pub interval_secs: Option<u64>,
    /// Names this executor in a batch. Unset: a random id kept in the buffer folder.
    pub executor_id: Option<String>,
}

/// Everything the client needs, once the config is read.
#[derive(Clone)]
pub struct UsageSettings {
    pub service_url: String,
    pub account_did: String,
    /// `None`: the id kept in the buffer folder.
    pub executor_id: Option<String>,
    pub interval: Duration,
    pub token: Secret,
    pub hmac_secret: Secret,
    /// The folder of the disk buffer: `<data folder>/usage`.
    pub buffer_dir: PathBuf,
    /// The folder whose size the storage line reports.
    pub data_folder: PathBuf,
}

impl UsageSettings {
    /// `Ok(None)` when `usage_service_url` is unset. `Err` names what is missing when it is set
    /// without the rest.
    pub fn from_config(config: &Ad4mConfig) -> Result<Option<Self>, String> {
        let Some(url) = config.usage_service_url.clone() else {
            return Ok(None);
        };
        let account_did = config
            .usage_account_did
            .clone()
            .ok_or("usage.account_did is not set")?;
        let token = config
            .usage_service_token
            .clone()
            .ok_or("the usage service token is not set (AD4M_USAGE_SERVICE_TOKEN[_FILE])")?;
        let hmac_secret = config
            .usage_hmac_secret
            .clone()
            .ok_or("the usage HMAC secret is not set (AD4M_USAGE_HMAC_SECRET[_FILE])")?;
        let data_folder = config.data_folder();
        Ok(Some(UsageSettings {
            service_url: url,
            account_did,
            executor_id: config.usage_executor_id.clone(),
            interval: Duration::from_secs(
                config
                    .usage_interval_secs
                    .unwrap_or(DEFAULT_INTERVAL_SECS)
                    .max(1),
            ),
            token,
            hmac_secret,
            buffer_dir: data_folder.join("usage"),
            data_folder,
        }))
    }
}

static CLIENT: Mutex<Option<Arc<UsageClient>>> = Mutex::new(None);

/// The running client, if the config asked for one.
pub fn installed() -> Option<Arc<UsageClient>> {
    CLIENT.lock().unwrap_or_else(|e| e.into_inner()).clone()
}

/// Makes `client` the one [`admit_ai`] asks.
pub fn install(client: Arc<UsageClient>) {
    *CLIENT.lock().unwrap_or_else(|e| e.into_inner()) = Some(client);
}

/// Removes the installed client (a test that swaps it).
#[cfg(test)]
pub(crate) fn uninstall() {
    *CLIENT.lock().unwrap_or_else(|e| e.into_inner()) = None;
}

/// Starts the report loop when `usage_service_url` is set. Without it, does nothing. A config
/// that sets the URL without the account or a secret is logged as an error and leaves the
/// executor without metering.
pub fn start(config: &Ad4mConfig) {
    let settings = match UsageSettings::from_config(config) {
        Ok(None) => return,
        Ok(Some(settings)) => settings,
        Err(missing) => {
            log::error!("usage reporting is off: {missing}");
            return;
        }
    };
    match UsageClient::new(settings) {
        Ok(client) => {
            let client = Arc::new(client);
            install(client.clone());
            crate::rt::spawn(client.run());
            log::info!("usage reporting is on");
        }
        Err(e) => log::error!("usage reporting is off: {e:#}"),
    }
}

/// An AI call the billing service did not admit.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Refused {
    /// The service's reason: `insufficient-credits`, `unknown-account`, `lease-expired`, ...
    pub reason: String,
}

impl std::fmt::Display for Refused {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if self.reason == "insufficient-credits" {
            f.write_str("Insufficient compute credits")
        } else {
            write!(
                f,
                "The billing service did not admit the call: {}",
                self.reason
            )
        }
    }
}

impl std::error::Error for Refused {}

/// Asks the billing service whether the managed agent `agent_did` may start an AI call. A
/// caller that pays nothing (`None`: the operator, the main agent, an app) and an executor
/// with no billing service are always admitted. A service that cannot be reached admits the
/// call: the run is counted and reaches the ledger in the next report.
pub async fn admit_ai(agent_did: Option<&str>) -> Result<(), Refused> {
    if agent_did.is_none() {
        return Ok(());
    }
    let Some(client) = installed() else {
        return Ok(());
    };
    match client.admit(AI_ACTION).await {
        AdmitOutcome::Allowed | AdmitOutcome::Unavailable(_) => Ok(()),
        AdmitOutcome::Denied(reason) => Err(Refused { reason }),
    }
}

#[cfg(test)]
mod tests;
