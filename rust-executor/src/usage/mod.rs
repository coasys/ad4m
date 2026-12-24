//! Hosted billing: the executor's own billing, mirrored to the platform's ledger.
//!
//! The executor bills as it always does: [`crate::billing::bill_compute`] takes the credits
//! from the local balance and writes a `compute_log` row, with no network on the call path, and
//! `check_credits` is the only gate. In hosted mode a loop here walks the new `compute_log` rows,
//! sends them to the platform's billing service, and applies the credits the service answers
//! with. The contract is the service's (`packages/ledger-core/src/contract.ts` in the platform
//! repo); the types below are the same shapes with the same JSON names.
//!
//! ```text
//!  bill_compute --> compute_log --(rows after billing_sync.last_id)--> POST /v1/internal/usage
//!  remaining_credits <--(settle_incoming_payment, id platform:<grant id>)-- reply.grants
//! ```
//!
//! **Buffer.** `compute_log` is the buffer. `billing_sync.last_id`, in the executor's settings
//! table, is the last row the service took. It moves only after an answer, so a failed or lost
//! send sends the same rows again, and a failure loses nothing.
//!
//! **Idempotency.** An entry's key is [`entry_key`]: the row id and a hash of the row's content.
//! A resend has the same key, and the service counts it once. A restore of the executor from a
//! backup brings back an older `compute_log` and an older `last_id` together, and the new rows
//! reuse ids the service has seen. Their timestamp and content differ, so their keys differ and
//! the service counts them. Only a row that is the same, id and content, is a duplicate.
//!
//! **Grants.** A platform top-up is one more settlement source, on the path a Unyt payment
//! takes: [`apply_grant`] records `unyt_settlements` row `platform:<grant id>` (network id
//! [`GRANT_NETWORK`]) and settles it, which credits the member once and marks the row `settled`.
//! A repeat finds the row and credits nothing. The member of the sync pays for their own use,
//! so the grant credits that member's DID, as a Unyt payment credits its payee.
//!
//! **Credits.** The executor counts credits as `f64`, the ledger as whole micro-credits. The one
//! conversion is [`micro_of`] and [`credits_of`]: nearest micro, 1 credit = 1 000 000 micro.
//!
//! **Signature.** Every call carries `Authorization: Bearer <service token>`,
//! `X-Coasys-Timestamp: <ms>` and `X-Coasys-Signature: v1=<hex HMAC-SHA256>`. The HMAC covers
//! `timestamp \n METHOD \n path \n raw body` (the platform's `service-auth.ts`).
//!
//! With `usage.service_url` unset nothing here runs.

use std::sync::{Arc, Mutex};
use std::time::Duration;

use anyhow::{anyhow, Result};
use hmac::{Hmac, Mac};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use crate::config::Ad4mConfig;
use crate::db::ComputeLogEntry;
use crate::db_backend::db_backend;
use crate::node::supervisor::Backoff;
use crate::secret::Secret;

/// The usage route of the billing service.
pub const USAGE_PATH: &str = "/v1/internal/usage";
/// One sync per this many seconds, unless `usage.interval_secs` says otherwise.
pub const DEFAULT_INTERVAL_SECS: u64 = 60;
/// The setting that holds the id of the last `compute_log` row the service took.
pub const LAST_ID_SETTING: &str = "billing_sync.last_id";
/// The network id of the settlements a platform grant makes. The settlement id is
/// `platform:<grant id>`, the same `<network>:<id>` shape the Unyt settlements have.
pub const GRANT_NETWORK: &str = "platform";
/// Rows per request. The service takes at most 500.
const BATCH_ROWS: i64 = 200;
const REQUEST_TIMEOUT: Duration = Duration::from_secs(30);
const MICRO_PER_CREDIT: f64 = 1_000_000.0;

/// One priced `compute_log` row on the wire.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct UsageEntry {
    pub key: String,
    pub operation: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub summary: Option<String>,
    pub cost_micro: u64,
    /// Milliseconds since the epoch.
    pub at: u64,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct UsageRequest {
    pub account_did: String,
    pub entries: Vec<UsageEntry>,
    /// The grants applied since the last request. The service stops sending them.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub applied_grants: Vec<i64>,
}

/// A credit the platform made that the executor has not yet applied.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
pub struct Grant {
    pub id: i64,
    pub micro: u64,
}

/// The service's answer. A refusal has the HTTP status 400 or 404 and the same body shape.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(tag = "status", rename_all = "lowercase")]
pub enum UsageReply {
    Ok {
        counted: u64,
        duplicates: u64,
        balance_micro: u64,
        grants: Vec<Grant>,
    },
    Refused {
        reason: String,
    },
}

/// The `usage` group of the config file. The service token and the HMAC secret are not in it:
/// `AD4M_USAGE_SERVICE_TOKEN` and `AD4M_USAGE_HMAC_SECRET` (each with a `_FILE` variant) carry
/// them.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case", deny_unknown_fields)]
pub struct UsageConfigSection {
    /// The billing service's base URL. Unset: no sync.
    pub service_url: Option<String>,
    /// The tenant: the executor user the platform's credits go to, and the account the service
    /// bills.
    pub account_did: Option<String>,
    /// Seconds between syncs; default [`DEFAULT_INTERVAL_SECS`].
    pub interval_secs: Option<u64>,
}

/// Everything the sync needs, once the config is read.
#[derive(Clone)]
pub struct UsageSettings {
    pub service_url: String,
    pub account_did: String,
    pub interval: Duration,
    pub token: Secret,
    pub hmac_secret: Secret,
}

impl UsageSettings {
    /// `Ok(None)` when `usage_service_url` is unset. `Err` names what is missing when it is set
    /// without the rest.
    pub fn from_config(config: &Ad4mConfig) -> Result<Option<Self>, String> {
        let Some(url) = config.usage_service_url.clone() else {
            return Ok(None);
        };
        Ok(Some(UsageSettings {
            service_url: url,
            account_did: config
                .usage_account_did
                .clone()
                .ok_or("usage.account_did is not set")?,
            interval: Duration::from_secs(
                config
                    .usage_interval_secs
                    .unwrap_or(DEFAULT_INTERVAL_SECS)
                    .max(1),
            ),
            token: config
                .usage_service_token
                .clone()
                .ok_or("the usage service token is not set (AD4M_USAGE_SERVICE_TOKEN[_FILE])")?,
            hmac_secret: config
                .usage_hmac_secret
                .clone()
                .ok_or("the usage HMAC secret is not set (AD4M_USAGE_HMAC_SECRET[_FILE])")?,
        }))
    }
}

/// The text of the `X-Coasys-Signature` header for one request.
pub fn sign(secret: &str, timestamp_ms: u64, method: &str, path: &str, body: &str) -> String {
    let mut mac =
        Hmac::<Sha256>::new_from_slice(secret.as_bytes()).expect("HMAC takes a key of any length");
    mac.update(
        format!(
            "{timestamp_ms}\n{}\n{path}\n{body}",
            method.to_ascii_uppercase()
        )
        .as_bytes(),
    );
    format!("v1={}", hex::encode(mac.finalize().into_bytes()))
}

/// Credits to whole micro-credits: rounded to the nearest micro. A negative, NaN or infinite
/// amount is 0 and one beyond `u64` saturates. The only place credits become micro.
pub fn micro_of(credits: f64) -> u64 {
    if !credits.is_finite() || credits <= 0.0 {
        return 0;
    }
    (credits * MICRO_PER_CREDIT).round() as u64
}

/// Micro-credits to credits. The only place micro become credits.
pub fn credits_of(micro: u64) -> f64 {
    micro as f64 / MICRO_PER_CREDIT
}

/// The idempotency key of a row: its id and the first 16 hex digits of a SHA-256 over the row's
/// agent, timestamp, operation, summary and cost.
pub fn entry_key(row: &ComputeLogEntry) -> String {
    let mut hash = Sha256::new();
    for part in [
        row.agent_did.as_str(),
        row.timestamp.as_str(),
        row.operation.as_str(),
        row.summary.as_deref().unwrap_or(""),
        &row.cost.to_bits().to_string(),
    ] {
        hash.update((part.len() as u64).to_be_bytes());
        hash.update(part.as_bytes());
    }
    format!("{}-{}", row.id, hex::encode(&hash.finalize()[..8]))
}

/// The settlement id of a platform grant.
pub fn grant_settlement_id(grant_id: i64) -> String {
    format!("{GRANT_NETWORK}:{grant_id}")
}

/// Credits `did` with a platform grant, once, through the calls a Unyt payment uses
/// (`record_unyt_settlement`, then `settle_incoming_payment`). `true` when this call credited it.
/// An error leaves the row `pending`, and the next call for the same grant settles it.
pub fn apply_grant(did: &str, grant: &Grant) -> Result<bool> {
    let db = db_backend();
    let id = grant_settlement_id(grant.id);
    let status =
        serde_json::json!({ "source": GRANT_NETWORK, "grant": grant.id, "micro": grant.micro });
    db.record_unyt_settlement(&id, GRANT_NETWORK, &status.to_string())?;
    let credited = db.settle_incoming_payment(&id, did, credits_of(grant.micro), None)?;
    if credited {
        crate::pubsub::mark_credits_dirty(did);
    }
    Ok(credited)
}

fn entry_of(row: &ComputeLogEntry) -> UsageEntry {
    let at = chrono::DateTime::parse_from_rfc3339(&row.timestamp)
        .map(|t| t.timestamp_millis().max(0) as u64)
        .unwrap_or_else(|_| crate::metrics::now_unix_ms());
    UsageEntry {
        key: entry_key(row),
        operation: row.operation.clone(),
        summary: row.summary.clone(),
        cost_micro: micro_of(row.cost),
        at,
    }
}

/// What one call of [`Syncer::sync_once`] did.
#[derive(Debug, Default, PartialEq, Eq)]
pub struct Synced {
    pub sent: usize,
    pub counted: u64,
    pub duplicates: u64,
    pub grants_applied: usize,
    /// The service's balance after the sync, in micro-credits.
    pub balance_micro: u64,
    /// The batch was full: more rows may wait.
    pub more: bool,
}

pub struct Syncer {
    settings: UsageSettings,
    http: reqwest::Client,
    backoff: Backoff,
    /// Grants applied and not yet reported to the service.
    applied: Mutex<Vec<i64>>,
}

impl Syncer {
    pub fn new(settings: UsageSettings) -> Result<Self> {
        Ok(Syncer {
            settings,
            http: reqwest::Client::builder().build()?,
            backoff: Backoff {
                first: Duration::from_secs(1),
                max: Duration::from_secs(60),
            },
            applied: Mutex::new(Vec::new()),
        })
    }

    #[cfg(test)]
    pub(crate) fn with_backoff(mut self, backoff: Backoff) -> Self {
        self.backoff = backoff;
        self
    }

    async fn post(&self, body: String) -> Result<(u16, String)> {
        let url = format!(
            "{}{USAGE_PATH}",
            self.settings.service_url.trim_end_matches('/')
        );
        let signed_path = reqwest::Url::parse(&url)?.path().to_string();
        let timestamp = crate::metrics::now_unix_ms();
        let signature = sign(
            self.settings.hmac_secret.expose(),
            timestamp,
            "POST",
            &signed_path,
            &body,
        );
        let response = self
            .http
            .post(&url)
            .timeout(REQUEST_TIMEOUT)
            // The token must reach the service in the header: this is its one use.
            .bearer_auth(self.settings.token.expose())
            .header("X-Coasys-Timestamp", timestamp.to_string())
            .header("X-Coasys-Signature", signature)
            .header("Content-Type", "application/json")
            .body(body)
            .send()
            .await?;
        let status = response.status().as_u16();
        Ok((status, response.text().await?))
    }

    /// One request: the rows after `billing_sync.last_id`, and the grants applied so far. The
    /// setting moves, and the grants of the reply are applied, only after the service answered
    /// `ok`.
    pub async fn sync_once(&self) -> Result<Synced> {
        let db = db_backend();
        let last_id: i64 = db
            .get_setting(LAST_ID_SETTING)?
            .and_then(|v| v.parse().ok())
            .unwrap_or(0);
        let rows = db.compute_log_after(last_id, BATCH_ROWS)?;
        let acked = self
            .applied
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .clone();
        let request = UsageRequest {
            account_did: self.settings.account_did.clone(),
            entries: rows.iter().map(entry_of).collect(),
            applied_grants: acked.clone(),
        };
        let (status, text) = self.post(serde_json::to_string(&request)?).await?;
        let reply: UsageReply =
            serde_json::from_str(&text).map_err(|_| anyhow!("HTTP {status}: unreadable answer"))?;
        let (counted, duplicates, balance_micro, grants) = match reply {
            UsageReply::Ok {
                counted,
                duplicates,
                balance_micro,
                grants,
            } => (counted, duplicates, balance_micro, grants),
            UsageReply::Refused { reason } => {
                return Err(anyhow!("the billing service refused the sync: {reason}"))
            }
        };

        if let Some(last) = rows.last() {
            db.set_setting(LAST_ID_SETTING, &last.id.to_string())?;
        }
        let mut applied = self.applied.lock().unwrap_or_else(|e| e.into_inner());
        applied.retain(|id| !acked.contains(id));
        let mut grants_applied = 0;
        for grant in grants {
            if apply_grant(&self.settings.account_did, &grant)? {
                grants_applied += 1;
            }
            // The service sends a grant until it is acked, applied now or before.
            if !applied.contains(&grant.id) {
                applied.push(grant.id);
            }
        }
        Ok(Synced {
            sent: rows.len(),
            counted,
            duplicates,
            grants_applied,
            balance_micro,
            more: rows.len() as i64 == BATCH_ROWS,
        })
    }

    /// Syncs every interval, and again after [`Backoff::delay`] while it fails.
    pub async fn run(self: Arc<Self>) {
        use crate::rt::time::sleep;
        let mut failures: u32 = 0;
        loop {
            match self.sync_once().await {
                Ok(synced) => {
                    failures = 0;
                    if synced.more {
                        continue;
                    }
                    sleep(self.settings.interval).await;
                }
                Err(e) => {
                    failures = failures.saturating_add(1);
                    log::warn!("billing sync failed ({failures} in a row): {e:#}");
                    sleep(self.backoff.delay(failures).min(self.settings.interval)).await;
                }
            }
        }
    }
}

/// Starts the sync loop when `usage_service_url` is set. Without it, does nothing. A config that
/// sets the URL without the account or a secret is logged as an error and leaves the executor
/// without sync.
pub fn start(config: &Ad4mConfig) {
    let settings = match UsageSettings::from_config(config) {
        Ok(None) => return,
        Ok(Some(settings)) => settings,
        Err(missing) => {
            log::error!("billing sync is off: {missing}");
            return;
        }
    };
    match Syncer::new(settings) {
        Ok(syncer) => {
            crate::rt::spawn(Arc::new(syncer).run());
            log::info!("billing sync is on");
        }
        Err(e) => log::error!("billing sync is off: {e:#}"),
    }
}

#[cfg(test)]
mod tests;
