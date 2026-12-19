//! The hosting types that need no host: the refusals, the event payloads, the policy and the
//! index config and listing.
//! The web executor's `crate::hosting` stub includes this file by path, so its event list
//! keeps the host topics and its config file parses as on native.

use serde::{Deserialize, Serialize};
use ts_rs::TS;

use crate::api::ws_handler::WsRpcError;

/// Why a call on the host was refused (AR-05 4.13.3). The `code` is the first word of the
/// message, as the other refusals of the executor.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum HostRefusal {
    NotAHost,
    SignupsClosed,
    InviteInvalid,
    AlreadyATenant,
    HostFull,
    UnknownIdentity,
    OfferInvalid,
    RateLimited { retry_after_secs: u64 },
    StoreUnreachable,
    PinnedByConfig,
    NotAdmitted,
    NotATenant,
    KeepDataUnavailable,
    Internal(String),
}

impl HostRefusal {
    pub fn internal(text: impl Into<String>) -> Self {
        HostRefusal::Internal(text.into())
    }

    /// The fixed code of the refusal.
    pub fn code(&self) -> &'static str {
        match self {
            HostRefusal::NotAHost => "not-a-host",
            HostRefusal::SignupsClosed => "signups-closed",
            HostRefusal::InviteInvalid => "invite-invalid",
            HostRefusal::AlreadyATenant => "already-a-tenant",
            HostRefusal::HostFull => "host-full",
            HostRefusal::UnknownIdentity => "unknown-identity",
            HostRefusal::OfferInvalid => "offer-invalid",
            HostRefusal::RateLimited { .. } => "rate-limited",
            HostRefusal::StoreUnreachable => "store-unreachable",
            HostRefusal::PinnedByConfig => "pinned-by-config",
            HostRefusal::NotAdmitted => "not-admitted",
            HostRefusal::NotATenant => "not-a-tenant",
            HostRefusal::KeepDataUnavailable => "keep-data-unavailable",
            HostRefusal::Internal(_) => "internal",
        }
    }

    /// The HTTP-equivalent status.
    pub fn status(&self) -> u16 {
        match self {
            HostRefusal::NotAHost | HostRefusal::UnknownIdentity => 404,
            HostRefusal::SignupsClosed
            | HostRefusal::InviteInvalid
            | HostRefusal::NotAdmitted
            | HostRefusal::NotATenant => 403,
            HostRefusal::AlreadyATenant
            | HostRefusal::PinnedByConfig
            | HostRefusal::KeepDataUnavailable => 409,
            HostRefusal::HostFull | HostRefusal::StoreUnreachable => 503,
            HostRefusal::OfferInvalid => 400,
            HostRefusal::RateLimited { .. } => 429,
            HostRefusal::Internal(_) => 500,
        }
    }
}

impl std::fmt::Display for HostRefusal {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let text = match self {
            HostRefusal::NotAHost => "multi-user mode is off",
            HostRefusal::SignupsClosed => {
                "the host's sign-up setting refuses this sign-up: No one, or By invite without an invite"
            }
            HostRefusal::InviteInvalid => "no invite, or it is used, revoked, expired or unknown",
            HostRefusal::AlreadyATenant => "a live record exists for this identity",
            HostRefusal::HostFull => "the host has reached its tenant cap",
            HostRefusal::UnknownIdentity => "the store has no key log for this identity",
            HostRefusal::OfferInvalid => {
                "the offer link fails to parse, is expired, or names another identity"
            }
            HostRefusal::RateLimited { .. } => "too many requests",
            HostRefusal::StoreUnreachable => "the shared store or the key index does not answer",
            HostRefusal::PinnedByConfig => "the config file fixes this field",
            HostRefusal::NotAdmitted => "this tenant is held: only reads, exports, usage and leave",
            HostRefusal::NotATenant => "the session is the operator or the main agent",
            HostRefusal::KeepDataUnavailable => {
                "an email account has no key log to reattach kept data to: leave without keepData"
            }
            HostRefusal::Internal(text) => text,
        };
        write!(f, "{}: {text}", self.code())
    }
}

impl From<HostRefusal> for WsRpcError {
    fn from(refusal: HostRefusal) -> Self {
        let data = match &refusal {
            HostRefusal::RateLimited { retry_after_secs } => {
                Some(serde_json::json!({ "retryAfter": retry_after_secs }))
            }
            _ => None,
        };
        WsRpcError {
            code: refusal.status(),
            message: refusal.to_string(),
            data,
        }
    }
}

/// `tenant-joined`: a record became `Active`. To the operator.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct TenantJoinedEvent {
    pub tenant_id: String,
    pub did_scid: String,
    pub route: String,
}

/// `tenant-left`: a record became `Detached` or `Deleted`. To the operator.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct TenantLeftEvent {
    pub tenant_id: String,
    pub did_scid: String,
    pub kept: bool,
    /// `leave`, `revoked` or `removed`.
    pub cause: String,
}

/// `tenant-usage-changed`: a tenant's usage moved. To the tenant's agent.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct TenantUsageChangedEvent {
    pub tenant_id: String,
}

/// Who may join through `host.join`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "snake_case")]
#[ts(export)]
pub enum SignupPolicy {
    Anyone,
    ByInvite,
    /// A new executor's value, until its operator chooses.
    NoOne,
}

/// A field the config file fixes, so `host.setPolicy` refuses it.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "snake_case")]
#[ts(export)]
pub enum PinnedField {
    Signup,
}

/// What the chrome shows of the host.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "snake_case")]
#[ts(export)]
pub struct HostDisplay {
    pub name: String,
    /// A label only: the hosting index decides which hosts are run by Coasys.
    pub run_by_coasys: bool,
}

impl Default for HostDisplay {
    fn default() -> Self {
        HostDisplay {
            name: "This executor".into(),
            run_by_coasys: false,
        }
    }
}

/// The host's settings. The config file's `host` section has this shape.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "snake_case", deny_unknown_fields)]
#[ts(export)]
pub struct HostPolicy {
    pub signup: SignupPolicy,
    /// The cap on `Active` plus `Pending` tenants; `None` for none.
    pub max_tenants: Option<u32>,
    pub display: HostDisplay,
    pub pinned: Vec<PinnedField>,
}

impl Default for HostPolicy {
    fn default() -> Self {
        HostPolicy {
            signup: SignupPolicy::NoOne,
            max_tenants: None,
            display: HostDisplay::default(),
            pinned: Vec::new(),
        }
    }
}

/// The `host` section of the config file: every field optional, as the file sets some.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub struct HostConfigSection {
    pub signup: Option<SignupPolicy>,
    pub max_tenants: Option<u32>,
    pub display: Option<HostDisplay>,
    pub pinned: Option<Vec<PinnedField>>,
    /// Withdrawn fields (no allowlist, no per-tenant limits): read so a file that carries
    /// them loads, and logged once at start.
    #[serde(default)]
    pub language_policy: Option<serde_json::Value>,
    #[serde(default)]
    pub default_limits: Option<serde_json::Value>,
}

/// `host.policy` and `host.setPolicy`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct HostPolicyView {
    pub signup: SignupPolicy,
    pub max_tenants: Option<u32>,
    pub display: HostDisplay,
    pub pinned: Vec<PinnedField>,
    /// True while no policy was ever saved: the operator has not chosen (the notice
    /// "No one - choose who may join this device").
    pub choice_needed: bool,
}

/// What `host.setPolicy` changes. A field left out stays.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct HostPolicyPatch {
    pub signup: Option<SignupPolicy>,
    /// The cap; 0 takes the cap away.
    pub max_tenants: Option<u32>,
    pub display_name: Option<String>,
}

/// Where this executor's index is and whether it may call it (AR-07 4.3.3 `IndexConfig`). Kept
/// in the `settings` table (`hosting_index.config`); the default is off, so no call ever leaves
/// for an index until the operator sets one.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase", default)]
#[ts(export)]
pub struct IndexConfig {
    /// The index's base URL, e.g. `https://api.coasys.app/v1/index`. Empty: none.
    pub url: String,
    /// `false`: no call leaves for the index, a withdrawal included. To take a listing down,
    /// call `index.withdraw` first, then turn the index off: a listing left standing stays until
    /// the index's health check stops matching `host.info`.
    pub enabled: bool,
}

/// An AI model a listing shows.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct ListedModel {
    pub name: String,
    /// `llm`, `embedding` or `transcription`.
    pub kind: String,
}

/// One per-operation rate a listing shows.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct PricingItem {
    pub description: String,
    #[serde(rename = "priceInHOT")]
    #[ts(rename = "priceInHOT")]
    pub price_in_hot: f64,
    /// Always `credits`.
    pub unit: String,
}

/// The listing as the index shows it to the operator (the platform's `OwnListing`).
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct OwnListing {
    pub listing_id: String,
    pub name: String,
    pub description: String,
    pub location: String,
    pub url: String,
    pub executor_did: String,
    pub operator_did: String,
    pub run_by_coasys: bool,
    pub ai_models: Vec<ListedModel>,
    pub rates: Vec<PricingItem>,
    /// `anyone`, `by_invite` or `no_one`.
    pub signup: String,
    pub admits_guests: bool,
    pub free_access: bool,
    pub full: bool,
    #[ts(type = "{ kind: string, since: string }")]
    pub approval: serde_json::Value,
    pub last_seen_at: String,
    pub version: String,
    /// `listed`, `unreachable`, `delisted` or `withdrawn`.
    pub state: String,
    pub reason: Option<String>,
}
