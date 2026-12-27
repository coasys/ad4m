//! An executor as a host (AR-05): tenants, the sign-up setting, invites, the join gate, the
//! tenant's usage and its leave.
//!
//! | File | What |
//! |---|---|
//! | `entitlement.rs` | `verify_entitlement`: checks the Coasys entitlement token (a JWS signed by the platform); `entitlement-v1.json` is a copy of the platform's fixture |
//! | `entitlement_gate.rs` | The entitlement gate of `host.join`: `check`, `EntitlementGate` (pool: the joiner presents a token; fleet: the executor fetches its own), `FleetEntitlement` and its refresher; off unless `entitlementJwks` is configured |
//! | `export.rs` | `ExportFile`, `export_owned` and `import_into`: links move with their proofs as stored |
//! | `live.rs` | `LiveEnv`: the real wallet, users table and identity service |
//! | `policy.rs` | `HostPolicy` (sign-up setting, cap, label, pinned fields) in the `settings` row `host_policy`; `seed_from_config` |
//! | `tenants.rs` | `TenantRecord`, its states, the gate and `join`, activation, expiry and the revocation sweep, `leave`, `remove_tenant`, `admit_claimed_guest`, `admit_call` (the Held rule, and the refusal after a pool tenant's entitlement `exp`), `renew` (`host.renew`), invites |
//! | `meter.rs` | `host.usage` (AR-05 4.6): spaces, private perspectives, storage (re-measured every 15 minutes), AI runs counted per tenant per day, spend |
//! | `transfer.rs` | The chunked carriage of an export and of an import: gzip, 1 MiB chunks, one at a time per person, 4 exports an hour, 15 minutes to expiry |
//! | `types.rs` | `HostRefusal`, the event payloads and the policy types: the part the web executor's stub includes by path |
//!
//! Every effect outside the tenants table goes through [`HostEnv`], so the gate and the
//! states run in unit tests without a wallet, a keyring or a store.

pub mod entitlement;
pub mod entitlement_gate;
pub mod export;
pub mod live;
pub mod meter;
pub mod policy;
pub mod tenants;
pub mod transfer;
mod types;

use async_trait::async_trait;
use serde::{Deserialize, Serialize};
use ts_rs::TS;

pub use types::{HostRefusal, TenantJoinedEvent, TenantLeftEvent, TenantUsageChangedEvent};

/// What the store's claim answer says of the offer (C8).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ClaimFacts {
    /// The stored offer's kind is `node`.
    pub is_node: bool,
    /// When the stored offer expires, unix seconds.
    pub expires: u64,
}

/// What the person's key log says of a tenant's device key.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum KeyStanding {
    /// Valid at the log's head, no bot flag.
    Valid,
    /// Not valid: revoked, never listed, or a bot key.
    Gone,
    /// The log cannot be read now: no verdict.
    Unknown,
}

/// A host event as the tenants logic raises it; [`HostEvent::publish`] sends it to the
/// operator.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum HostEvent {
    TenantJoined {
        tenant_id: String,
        did_scid: String,
        route: String,
    },
    TenantLeft {
        tenant_id: String,
        did_scid: String,
        kept: bool,
        /// `leave`, `revoked` or `removed`.
        cause: String,
    },
}

impl HostEvent {
    /// Publishes the event to the operator's sockets.
    pub fn publish(self) {
        use crate::events::{Audience, Event, Topic};
        let pubsub = crate::pubsub::get_global_pubsub_sync();
        match self {
            HostEvent::TenantJoined {
                tenant_id,
                did_scid,
                route,
            } => pubsub.publish_event(Event::new(
                Topic::TenantJoined,
                Audience::Operator,
                TenantJoinedEvent {
                    tenant_id,
                    did_scid,
                    route,
                },
            )),
            HostEvent::TenantLeft {
                tenant_id,
                did_scid,
                kept,
                cause,
            } => pubsub.publish_event(Event::new(
                Topic::TenantLeft,
                Audience::Operator,
                TenantLeftEvent {
                    tenant_id,
                    did_scid,
                    kept,
                    cause,
                },
            )),
        }
    }
}

/// Everything the host does outside its own tables.
#[async_trait]
pub trait HostEnv: Send + Sync {
    /// Unix seconds.
    fn now(&self) -> u64;
    /// Whether multi-user mode is on.
    fn multi_user(&self) -> bool;
    /// The entitlement gate of `host.join`, when this host is configured to ask for one.
    fn entitlement_gate(&self) -> Option<&entitlement_gate::EntitlementGate> {
        None
    }
    /// The store's log of `did_scid`: `unknown-identity` for none, `store-unreachable` when
    /// it does not answer.
    async fn log_known(&self, did_scid: &str) -> Result<(), HostRefusal>;
    /// Makes the tenant's device key (wallet key, saved) and nothing else: the caller records
    /// the key on the tenant's record before it makes the account
    /// ([`HostEnv::make_account`]), so an interrupted join leaves nothing the record does not
    /// name. Answers `(key name, did:key)`.
    async fn make_device(&self, tenant_id: &str) -> Result<(String, String), String>;
    /// Makes the `users` account of a first join, keyed by its device key's DID. A rejoin makes
    /// none: nothing of the kept account moves until the offer is claimed
    /// ([`HostEnv::move_kept_account`]).
    fn make_account(&self, device_did: &str) -> Result<(), String>;
    /// Moves the kept account of a rejoin and its data from the DID `from` (empty when the
    /// record kept none) to the DID `to`, with its credits, perspectives, notifications, flow
    /// bookkeeping, tasks, AI sessions and billing rows. It runs from the previous key to the
    /// new one, and, to undo a move, the other way. Run again after a failure or a stop it
    /// moves what is left, so a caller finishes or reverses an interrupted move by calling it.
    async fn move_kept_account(&self, from: &str, to: &str) -> Result<(), String>;
    /// Whether a `users` account is keyed by `did`.
    fn holds_account(&self, did: &str) -> Result<bool, String>;
    /// Claims `offer` for the tenant's device key (`ClaimService::claim_for_tenant`).
    async fn claim(&self, device_did: &str, offer: &str) -> Result<ClaimFacts, HostRefusal>;
    /// Whether the person's log holds `device_did` valid.
    async fn key_standing(&self, did_scid: &str, device_did: &str) -> KeyStanding;
    /// Records that the agent `device_did` speaks for `did_scid` (key login finds it there).
    fn bind_device(&self, device_did: &str, did_scid: &str, now: u64) -> Result<(), String>;
    /// Removes the record that the agent `device_did` speaks for a person (the key stays).
    fn unbind_device(&self, device_did: &str) -> Result<(), String>;
    /// Ends the tenant's sessions and its binding, then destroys its wallet key (saved).
    fn end_device(&self, device_did: &str, key_name: &str) -> Result<(), String>;
    /// Removes the key (`(did, key name)`, when it was made) of a first join that did not
    /// complete, its data, and its `users` account, with nothing else of the tenant's. With no
    /// recorded device there is no account to find: nothing is removed.
    async fn undo_first_join(
        &self,
        tenant_id: &str,
        device: Option<(&str, &str)>,
    ) -> Result<(), String>;
    /// The wallet key (`(key name, did:key)`) of the guest's managed agent `guest_did`, which
    /// a claimed guest keeps as its device key.
    fn guest_device(&self, guest_did: &str) -> Result<(String, String), String>;
    /// The tenant's data, kept or deleted: a deleted tenant loses the perspectives it solely
    /// owns and its name on the ones it shares.
    async fn leave_person(&self, tenant_id: &str, keep_data: bool) -> Result<LeaveResult, String>;
    /// Stores the empty profile a new tenant's managed agent starts with (when it has none)
    /// and publishes it to the agent language, in the background and best-effort: the person is
    /// findable by DID on the agent language as a first join's or a rejoin's agent. Called
    /// once the tenant is active.
    fn publish_profile(&self, device_did: &str);
    fn emit(&self, event: HostEvent);
}

/// What `host.leave` did (AR-05 4.13.1).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct LeaveResult {
    pub kept: bool,
    pub removed_perspectives: u32,
    pub left_shared_perspectives: u32,
}
