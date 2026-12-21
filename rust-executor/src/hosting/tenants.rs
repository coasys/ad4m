//! Tenants (AR-05 4.4, 4.5, 4.9): the states, the join gate and its sequence, activation and
//! expiry, the revocation sweep, leaving, removal, and the gate for a claimed guest.

use std::collections::{HashMap, HashSet};
use std::sync::Mutex;

use ad4m_identity_core::link::OfferString;
use ad4m_identity_core::{did_of, scid_of};
use base64::engine::general_purpose::URL_SAFE_NO_PAD;
use base64::Engine;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use ts_rs::TS;

use crate::db::{InviteRow, Promotion, TenantInsert, TenantRow};
use crate::db_backend::db_backend;

use super::policy::{self, SignupPolicy};
use super::{HostEnv, HostEvent, HostRefusal, KeyStanding, LeaveResult};

/// How long a `Pending` record lives: the offer's 5 minutes plus the confirm step.
pub const PENDING_SECS: u64 = 600;
/// Open invites a host keeps (AR-05 6.3).
pub const MAX_OPEN_INVITES: u32 = 100;
/// `host.join` calls per network address per window (AR-05 6.3).
pub const JOINS_PER_HOUR: usize = 10;

/// Where a tenant is in its life on this host.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "snake_case")]
#[ts(export)]
pub enum TenantState {
    /// Admitted, the offer claimed, the key not yet in the person's log.
    Pending,
    /// The device key holds validity in the person's log: sessions open.
    Active,
    /// A claimed guest the setting or the capacity did not admit: reads, exports, usage and
    /// leave only.
    Held,
    /// The person left (or the key was revoked) and the leave is not done: the record keeps
    /// the device key and the choice, and the sweep finishes it. Reads only. `LeavingKeep`
    /// ends as `Detached`.
    LeavingKeep,
    /// As `LeavingKeep`, ending as `Deleted`.
    LeavingDelete,
    /// The person left with keep, or the key was revoked elsewhere: no device key, data stays.
    Detached,
    /// The data, its key and the record's content are gone; a tombstone stays.
    Deleted,
}

impl TenantState {
    /// Whether the record is a leave that is not done.
    pub fn is_leaving(self) -> bool {
        matches!(self, TenantState::LeavingKeep | TenantState::LeavingDelete)
    }

    pub fn as_str(self) -> &'static str {
        match self {
            TenantState::Pending => "pending",
            TenantState::Active => "active",
            TenantState::Held => "held",
            TenantState::LeavingKeep => "leaving_keep",
            TenantState::LeavingDelete => "leaving_delete",
            TenantState::Detached => "detached",
            TenantState::Deleted => "deleted",
        }
    }

    fn parse(text: &str) -> Result<Self, HostRefusal> {
        Ok(match text {
            "pending" => TenantState::Pending,
            "active" => TenantState::Active,
            "held" => TenantState::Held,
            "leaving_keep" => TenantState::LeavingKeep,
            "leaving_delete" => TenantState::LeavingDelete,
            "detached" => TenantState::Detached,
            "deleted" => TenantState::Deleted,
            other => {
                return Err(HostRefusal::internal(format!(
                    "unknown tenant state {other}"
                )))
            }
        })
    }
}

/// How the tenant came in, kept as the JSON of the record's `joined_via`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase", tag = "kind")]
#[ts(export)]
pub enum JoinRoute {
    /// The setting was `Anyone`.
    Anyone,
    /// An invite admitted it.
    #[serde(rename_all = "camelCase")]
    Invite { invite_id: String },
    /// A `Detached` record reattached. `invite_id` is the invite this attempt reserved (the
    /// setting asked for one), which the abandon of the attempt gives back and no other.
    #[serde(rename_all = "camelCase")]
    Rejoin {
        previous_device_did: String,
        invite_id: Option<String>,
    },
    /// A guest's "Keep this" on this host.
    GuestClaim,
    /// An email and password sign-up (`user.create`): an agent of this host with no key log,
    /// so the sweep never asks the store about it.
    Email,
}

impl JoinRoute {
    fn json(&self) -> String {
        serde_json::to_string(self).expect("a route is plain data")
    }

    fn of(row: &TenantRow) -> Result<Self, HostRefusal> {
        serde_json::from_str(&row.joined_via)
            .map_err(|e| HostRefusal::internal(format!("unreadable join route: {e}")))
    }

    /// The route's name in `tenant-joined`.
    pub fn name(&self) -> &'static str {
        match self {
            JoinRoute::Anyone => "anyone",
            JoinRoute::Invite { .. } => "invite",
            JoinRoute::Rejoin { .. } => "rejoin",
            JoinRoute::GuestClaim => "guest-claim",
            JoinRoute::Email => "email",
        }
    }
}

/// `host.join`'s params.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct JoinRequest {
    pub did_scid: String,
    /// The `coasys:offer:1:...` string or link.
    pub offer: String,
    /// Base64url, from the invite link's fragment.
    pub invite_secret: Option<String>,
    /// The handle of this person's own pending join, when this request retries it. Only the
    /// attempt that got the handle may replace a pending record before it expires, so an
    /// offer replayed by someone else cannot cancel a join in progress.
    #[serde(default)]
    #[ts(optional)]
    pub join_handle: Option<String>,
}

/// `host.join`'s answer.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct JoinResult {
    pub join_handle: String,
    pub tenant_id: String,
    pub device_did: String,
    /// Kept data was reattached.
    pub rejoin: bool,
}

/// `host.joinStatus`'s answer.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct HostJoinStatus {
    /// `pending`, `active`, `expired` or `failed`.
    pub state: String,
    pub reason: Option<String>,
}

/// What `admit_claimed_guest` decided (AR-05 4.5.7).
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ClaimAdmission {
    /// The host serves the person as a tenant from now on.
    Admitted { tenant_id: String },
    /// The setting or the capacity does not admit the person: the record is `Held`.
    HeldOnly {
        tenant_id: String,
        reason: HostRefusal,
    },
    /// No record made.
    Refused(HostRefusal),
}

/// A tenant as a record shows it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Tenant {
    pub row: TenantRow,
    pub state: TenantState,
}

impl Tenant {
    pub fn of(row: TenantRow) -> Result<Self, HostRefusal> {
        let state = TenantState::parse(&row.state)?;
        Ok(Tenant { row, state })
    }
}

fn db_err(e: impl std::fmt::Display) -> HostRefusal {
    HostRefusal::internal(e.to_string())
}

/// The tenant record `id`, in any state.
pub fn tenant(id: &str) -> Result<Option<Tenant>, HostRefusal> {
    db_backend()
        .tenant(id)
        .map_err(db_err)?
        .map(Tenant::of)
        .transpose()
}

/// The live (not deleted) record of `did_scid`.
pub fn live_tenant_of(did_scid: &str) -> Result<Option<Tenant>, HostRefusal> {
    db_backend()
        .live_tenant_of(did_scid)
        .map_err(db_err)?
        .map(Tenant::of)
        .transpose()
}

/// The live record whose device key is `device_did`: the tenant a session of that managed
/// agent acts as.
pub fn live_tenant_of_device(device_did: &str) -> Result<Option<Tenant>, HostRefusal> {
    db_backend()
        .live_tenant_of_device(device_did)
        .map_err(db_err)?
        .map(Tenant::of)
        .transpose()
}

/// Whether a call by the managed agent `device_did` is admitted (AR-05 4.5.7, R64): a `Held`
/// tenant's session may only read, export (`data.export*`), see its usage, leave and join (its
/// own promotion); every other call answers `not-admitted`. A tenant that is leaving (its record says so, so a
/// restart keeps it) may only read (AR-05 4.9.2 step 1). `read` is whether the method is an idempotent read. Every other
/// agent, and a tenant in any other state, is admitted here.
pub fn admit_call(device_did: &str, method: &str, read: bool) -> Result<(), HostRefusal> {
    if read {
        return Ok(());
    }
    // `host.join` from the held device is how a guest is promoted: the handler checks that the
    // caller is the record's own device, the offer, the policy and the key.
    let held_may = method.starts_with("data.export")
        || matches!(method, "host.usage" | "host.leave" | "host.join");
    match live_tenant_of_device(device_did)? {
        Some(t) if t.state.is_leaving() || is_leaving(&t.row.id) => Err(HostRefusal::NotAdmitted),
        Some(t) if t.state == TenantState::Held && !held_may => Err(HostRefusal::NotAdmitted),
        _ => Ok(()),
    }
}

/// Every live record.
pub fn live_tenants() -> Result<Vec<Tenant>, HostRefusal> {
    db_backend()
        .live_tenants()
        .map_err(db_err)?
        .into_iter()
        .map(Tenant::of)
        .collect()
}

// ---- Rate limit -----------------------------------------------------------------------

/// A sliding window of calls per key.
pub struct RateLimiter {
    max: usize,
    window_secs: u64,
    hits: Mutex<HashMap<String, Vec<u64>>>,
}

impl RateLimiter {
    pub fn new(max: usize, window_secs: u64) -> Self {
        RateLimiter {
            max,
            window_secs,
            hits: Mutex::new(HashMap::new()),
        }
    }

    /// Counts a call of `key` at `now`; `rate-limited` with the seconds until the oldest call
    /// leaves the window, when `max` calls are in it.
    pub fn check(&self, key: &str, now: u64) -> Result<(), HostRefusal> {
        let mut hits = self.hits.lock().unwrap_or_else(|e| e.into_inner());
        let calls = hits.entry(key.to_string()).or_default();
        calls.retain(|at| at + self.window_secs > now);
        if calls.len() >= self.max {
            let oldest = calls.iter().copied().min().unwrap_or(now);
            return Err(HostRefusal::RateLimited {
                retry_after_secs: (oldest + self.window_secs).saturating_sub(now).max(1),
            });
        }
        calls.push(now);
        Ok(())
    }
}

/// The `user.create` limiter of this executor: new email sign-ups per network address, as many
/// as `host.join` allows.
pub fn signup_limiter() -> &'static RateLimiter {
    static LIMITER: std::sync::OnceLock<RateLimiter> = std::sync::OnceLock::new();
    LIMITER.get_or_init(|| RateLimiter::new(JOINS_PER_HOUR, 3600))
}

/// The `host.join` limiter of this executor.
pub fn join_limiter() -> &'static RateLimiter {
    static LIMITER: std::sync::OnceLock<RateLimiter> = std::sync::OnceLock::new();
    LIMITER.get_or_init(|| RateLimiter::new(JOINS_PER_HOUR, 3600))
}

// ---- Invites --------------------------------------------------------------------------

fn secret_hash(secret: &str) -> Result<Vec<u8>, HostRefusal> {
    let bytes = URL_SAFE_NO_PAD
        .decode(secret.trim())
        .map_err(|_| HostRefusal::InviteInvalid)?;
    Ok(Sha256::digest(bytes).to_vec())
}

/// Makes an invite; answers its id, its secret (base64url, shown once) and the exact time it
/// expires.
pub fn create_invite(
    env: &dyn HostEnv,
    created_by: &str,
    expires_in_days: Option<u32>,
    note: Option<String>,
) -> Result<(String, String, u64), HostRefusal> {
    let days = expires_in_days.unwrap_or(7);
    if !(1..=30).contains(&days) {
        return Err(HostRefusal::internal("expiresInDays is 1 to 30"));
    }
    let now = env.now();
    if db_backend().count_open_invites(now).map_err(db_err)? >= MAX_OPEN_INVITES {
        return Err(HostRefusal::internal(format!(
            "this host keeps at most {MAX_OPEN_INVITES} open invites"
        )));
    }
    let secret: [u8; 32] = rand::random();
    let id = format!("i-{}", uuid::Uuid::new_v4());
    let expires_at = now + u64::from(days) * 86_400;
    db_backend()
        .insert_invite(&InviteRow {
            id: id.clone(),
            secret_hash: Sha256::digest(secret).to_vec(),
            created_by: created_by.to_string(),
            created_at: now,
            expires_at,
            used_by: None,
            revoked: false,
            note,
        })
        .map_err(db_err)?;
    Ok((id, URL_SAFE_NO_PAD.encode(secret), expires_at))
}

/// Every invite, without secrets.
pub fn list_invites() -> Result<Vec<InviteRow>, HostRefusal> {
    db_backend().invites().map_err(db_err)
}

/// Revokes invite `id`; `false` when there is none.
pub fn revoke_invite(id: &str) -> Result<bool, HostRefusal> {
    db_backend().revoke_invite(id).map_err(db_err)
}

/// The invite `secret` names, when it is not used, revoked or expired. A used invite passes for
/// the retry of a pending attempt that reserved it: `reusable` is that attempt's tenant id and
/// the invite its route names; an invite another admission of the tenant spent does not.
fn open_invite(
    secret: &str,
    now: u64,
    reusable: Option<(&str, &str)>,
) -> Result<InviteRow, HostRefusal> {
    let hash = secret_hash(secret)?;
    let invite = db_backend()
        .invite_by_hash(&hash)
        .map_err(db_err)?
        .ok_or(HostRefusal::InviteInvalid)?;
    let used = invite
        .used_by
        .as_deref()
        .is_some_and(|by| reusable != Some((by, invite.id.as_str())));
    if used || invite.revoked || invite.expires_at <= now {
        return Err(HostRefusal::InviteInvalid);
    }
    Ok(invite)
}

// ---- The gate ---------------------------------------------------------------------------

/// Check 6: the sign-up setting. Answers the invite it needs, when it does.
fn setting_gate(
    signup: SignupPolicy,
    invite_secret: Option<&str>,
    now: u64,
    reusable: Option<(&str, &str)>,
) -> Result<Option<InviteRow>, HostRefusal> {
    match signup {
        SignupPolicy::NoOne => Err(HostRefusal::SignupsClosed),
        SignupPolicy::Anyone => Ok(None),
        SignupPolicy::ByInvite => {
            let secret = invite_secret.ok_or(HostRefusal::InviteInvalid)?;
            open_invite(secret, now, reusable).map(Some)
        }
    }
}

/// Check 7: the cap on `Active` plus `Pending`; `freed` records leave the count first.
fn capacity_gate(max_tenants: Option<u32>, freed: u32) -> Result<(), HostRefusal> {
    let Some(cap) = max_tenants else {
        return Ok(());
    };
    let serving = db_backend().count_serving_tenants().map_err(db_err)?;
    if serving.saturating_sub(freed) + 1 > cap {
        return Err(HostRefusal::HostFull);
    }
    Ok(())
}

/// Held while the capacity is checked and the write that takes the slot is made: two joins that
/// both passed check 7 earlier cannot both take the last slot. A join holds it from the removal
/// of the pending record it replaces to the write of the new one, so the slot it frees is not
/// taken in between.
static ADMISSION: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());

/// The proof that [`ADMISSION`] is held.
type Admission = tokio::sync::MutexGuard<'static, ()>;

async fn admission() -> Admission {
    ADMISSION.lock().await
}

/// Check 7 again and `write` (the insert or the transition that makes a record serve) as one
/// step, under the admission lock `_held` proves.
fn take_slot<R>(
    _held: &Admission,
    max_tenants: Option<u32>,
    write: impl FnOnce() -> Result<R, HostRefusal>,
) -> Result<R, HostRefusal> {
    capacity_gate(max_tenants, 0)?;
    write()
}

/// Checks 1 and 3: multi-user mode, and a key log at the store for `did_scid`.
async fn identity_gate(env: &dyn HostEnv, did_scid: &str) -> Result<(), HostRefusal> {
    if !env.multi_user() {
        return Err(HostRefusal::NotAHost);
    }
    if scid_of(did_scid).is_none_or(str::is_empty) {
        return Err(HostRefusal::UnknownIdentity);
    }
    env.log_known(did_scid).await
}

/// Whether the host takes no more tenants (`HostInfo.full`). The answer does not depend on
/// who asks: `host.join` alone admits a person's own pending join at the cap.
pub fn is_full() -> Result<bool, HostRefusal> {
    Ok(capacity_gate(policy::current()?.max_tenants, 0).is_err())
}

// ---- Join -------------------------------------------------------------------------------

/// Join handles, held in memory: a handle reveals nothing but the state.
fn handles() -> &'static Mutex<HashMap<String, Attempt>> {
    static HANDLES: std::sync::OnceLock<Mutex<HashMap<String, Attempt>>> =
        std::sync::OnceLock::new();
    HANDLES.get_or_init(|| Mutex::new(HashMap::new()))
}

/// The join attempt a handle names: its tenant id, and the device key it joins with. A rejoin
/// reuses the tenant id with a new device.
struct Attempt {
    tenant_id: String,
    device_did: Option<String>,
}

impl Attempt {
    fn is(&self, tenant_id: &str, device_did: Option<&str>) -> bool {
        self.tenant_id == tenant_id && self.device_did.as_deref() == device_did
    }
}

/// A handle for the join attempt that now holds `tenant_id` with `device_did`. A rejoin or a
/// reactivation reuses the tenant id, so the handles of earlier attempts expire here: they
/// answer `expired`, never the new attempt's state.
fn new_handle(tenant_id: &str, device_did: Option<&str>) -> String {
    let handle = hex::encode(rand::random::<[u8; 32]>());
    let mut handles = handles().lock().unwrap_or_else(|e| e.into_inner());
    handles.retain(|_, attempt| attempt.tenant_id != tenant_id);
    handles.insert(
        handle.clone(),
        Attempt {
            tenant_id: tenant_id.to_string(),
            device_did: device_did.map(str::to_string),
        },
    );
    handle
}

/// `host.joinStatus`: where the join of `handle` stands. An unknown handle is `expired`.
pub fn join_status(handle: &str) -> Result<HostJoinStatus, HostRefusal> {
    let id = handles()
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .get(handle)
        .map(|attempt| attempt.tenant_id.clone());
    let state = |state: &str, reason: Option<&str>| HostJoinStatus {
        state: state.into(),
        reason: reason.map(str::to_string),
    };
    let Some(id) = id else {
        return Ok(state("expired", None));
    };
    Ok(match tenant(&id)? {
        None => state("expired", None),
        Some(t) => match t.state {
            TenantState::Pending => state("pending", None),
            TenantState::Active | TenantState::Held => state("active", None),
            TenantState::LeavingKeep | TenantState::LeavingDelete | TenantState::Detached => {
                state("failed", Some("the tenant left or its key was revoked"))
            }
            TenantState::Deleted => state("failed", Some("the tenant was removed")),
        },
    })
}

fn pending_row(
    row: &TenantRow,
    key: Option<(String, String)>,
    route: &JoinRoute,
    now: u64,
) -> TenantRow {
    TenantRow {
        device_key_name: key.as_ref().map(|k| k.0.clone()),
        device_did: key.map(|k| k.1),
        state: TenantState::Pending.as_str().into(),
        joined_via: route.json(),
        activated_at: None,
        detached_at: None,
        pending_expires_at: Some(now + PENDING_SECS),
        moving_to: None,
        ..row.clone()
    }
}

/// Undoes a `Pending` record: its key, its person (a first join) and its invite. A record
/// that reattached kept data goes back to `Detached`; any other is removed. The invite the
/// attempt reserved is given back in the same transaction as that change, so no stop leaves it
/// spent with no record to retry from. `false` when `row` is a stale read of a record that still
/// names its device: nothing changes, and the next pass reads the record again.
async fn abandon(env: &dyn HostEnv, row: &TenantRow) -> Result<bool, HostRefusal> {
    let route = JoinRoute::of(row)?;
    let rejoin = matches!(route, JoinRoute::Rejoin { .. });
    let device = row
        .device_did
        .as_deref()
        .zip(row.device_key_name.as_deref());
    // Only the invite this attempt reserved: a rejoin reuses the tenant's id, and the invite
    // an earlier admission spent stays spent.
    let release = match &route {
        JoinRoute::Invite { invite_id }
        | JoinRoute::Rejoin {
            invite_id: Some(invite_id),
            ..
        } => Some(invite_id.as_str()),
        _ => None,
    };
    // The running mark comes before any teardown: while the move forward of a rejoin holds it,
    // the device is the one that move finishes with, and while the sweep activates the record
    // with it, the device is in use.
    let Some(_running) = begin_leaving(&row.id) else {
        return Err(HostRefusal::internal(
            "the tenant is moving or turning active: it is not abandoned yet",
        ));
    };
    // Under the mark the read must still be the record: a join that finished its move since
    // (`moving_to` cleared) or an activation changed it, and its device is in use.
    let stale = tenant(&row.id)?.is_some_and(|now| {
        now.row.device_did == row.device_did
            && (now.state != TenantState::Pending
                || now.row.pending_expires_at != row.pending_expires_at
                || now.row.moving_to != row.moving_to)
    });
    if stale {
        return Ok(false);
    }
    if rejoin {
        if let Some((did, key)) = device {
            env.end_device(did, key).map_err(HostRefusal::internal)?;
        }
        // A move of the kept data that was started (the record says so) goes back to the key
        // the tenant had, the part that moved included. A move back that fails leaves the
        // record `Pending` with its marker, and the next pass tries again. It does not start
        // while the move forward still runs (the join that started it holds the tenant's mark):
        // the next pass tries again then too.
        if let (
            Some(to),
            JoinRoute::Rejoin {
                previous_device_did,
                ..
            },
        ) = (&row.moving_to, &route)
        {
            if !previous_device_did.is_empty() {
                env.move_kept_account(to, previous_device_did)
                    .await
                    .map_err(HostRefusal::internal)?;
            }
        }
        // The record keeps the DID that owns the kept account and data: the new key's once
        // `move_kept_account` moved them to it, else the key the tenant had.
        let moved = match device {
            Some((did, _)) => env.holds_account(did).map_err(HostRefusal::internal)?,
            None => false,
        };
        let back = TenantRow {
            device_key_name: None,
            device_did: match &route {
                _ if moved => row.device_did.clone(),
                JoinRoute::Rejoin {
                    previous_device_did,
                    ..
                } if !previous_device_did.is_empty() => Some(previous_device_did.clone()),
                _ => None,
            },
            state: TenantState::Detached.as_str().into(),
            pending_expires_at: None,
            moving_to: None,
            detached_at: Some(env.now()),
            ..row.clone()
        };
        db_backend()
            .abandon_tenant(row, Some(&back), release)
            .map_err(db_err)?;
    } else {
        env.undo_first_join(&row.id, device)
            .await
            .map_err(HostRefusal::internal)?;
        db_backend()
            .abandon_tenant(row, None, release)
            .map_err(db_err)?;
    }
    // Only this attempt's handles end: a newer rejoin reuses the tenant id, but not the device.
    handles()
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .retain(|_, attempt| !attempt.is(&row.id, row.device_did.as_deref()));
    Ok(true)
}

/// Binds the row's device to the person, then turns the row `Active` with one conditional
/// write: it must still be the attempt `row` was read as (a retry that replaced it since is not
/// activated), no move of kept data may be outstanding, and with `spend` the invite is spent in
/// the same transaction. The bind comes first, while the row is still `from`: a write that fails
/// or loses undoes the bind of a `Pending` row (a `Held` row was bound when it was claimed), and
/// a bind that fails changes no row. No `Active` tenant is left whose device cannot call, and
/// the next pass or join retries.
fn activate_and_bind(
    env: &dyn HostEnv,
    row: &TenantRow,
    from: &[&str],
    route: &JoinRoute,
    spend: Option<&str>,
) -> Result<Promotion, HostRefusal> {
    if let Some(device) = &row.device_did {
        env.bind_device(device, &row.did_scid, env.now())
            .map_err(HostRefusal::internal)?;
    }
    let now = env.now();
    let active = TenantRow {
        state: TenantState::Active.as_str().into(),
        activated_at: Some(now),
        pending_expires_at: None,
        detached_at: None,
        moving_to: None,
        ..row.clone()
    };
    let promoted = db_backend()
        .promote_tenant(&row.id, from, row, &active, spend.map(|id| (id, now)))
        .map_err(db_err);
    if !matches!(promoted, Ok(Promotion::Done)) && from.contains(&"pending") {
        if let Some(device) = &row.device_did {
            if let Err(e) = env.unbind_device(device) {
                log::error!("the binding of {device} for a join that did not activate stayed: {e}");
            }
        }
    }
    let promoted = promoted?;
    if promoted == Promotion::Done {
        env.emit(HostEvent::TenantJoined {
            tenant_id: row.id.clone(),
            did_scid: row.did_scid.clone(),
            route: route.name().into(),
        });
    }
    Ok(promoted)
}

/// `host.join` (AR-05 4.5.3): the gate in order, then the record, the key, the person and the
/// claim. `peer` is the caller's network address.
pub async fn join(
    env: &dyn HostEnv,
    limiter: &RateLimiter,
    peer: &str,
    request: JoinRequest,
    caller_device: Option<&str>,
) -> Result<JoinResult, HostRefusal> {
    // 1 multi-user mode, 2 rate limit, 3 a key log at the store.
    if !env.multi_user() {
        return Err(HostRefusal::NotAHost);
    }
    limiter.check(peer, env.now())?;
    identity_gate(env, &request.did_scid).await?;
    let now = env.now();

    // 4 and 5: the record this identity has.
    let existing = live_tenant_of(&request.did_scid)?;
    if let Some(t) = &existing {
        if t.state == TenantState::Active {
            return Err(HostRefusal::AlreadyATenant);
        }
        // `host.join` is open and the DID is public: a held record changes only on a call
        // of its own device, which is a session of this host already.
        if t.state == TenantState::Held && !caller_is_device(caller_device, &t.row) {
            return Err(HostRefusal::AlreadyATenant);
        }
        // A pending record is replaced only by the attempt that holds its handle, or once it
        // expired: an offer is no proof (it can be replayed), the handle is.
        if t.state == TenantState::Pending && !may_replace_pending(&t.row, &request, now) {
            return Err(HostRefusal::AlreadyATenant);
        }
    }
    let state = existing.as_ref().map(|t| t.state);

    // 6 the setting, 7 capacity.
    let policy = policy::current()?;
    // The retry of a pending attempt may name the invite that attempt reserved, and no other
    // that is spent.
    let reserved = match existing
        .as_ref()
        .filter(|t| t.state == TenantState::Pending)
        .map(|t| (t, JoinRoute::of(&t.row)))
    {
        Some((t, Ok(JoinRoute::Invite { invite_id })))
        | Some((
            t,
            Ok(JoinRoute::Rejoin {
                invite_id: Some(invite_id),
                ..
            }),
        )) => Some((t.row.id.clone(), invite_id)),
        _ => None,
    };
    let invite = setting_gate(
        policy.signup,
        request.invite_secret.as_deref(),
        now,
        reserved
            .as_ref()
            .map(|(tenant, invite)| (tenant.as_str(), invite.as_str())),
    )?;
    let freed = u32::from(state == Some(TenantState::Pending));
    capacity_gate(policy.max_tenants, freed)?;

    // 8 the offer link, and that it names this identity: checked before any record changes,
    // the held branch's included.
    let offer = crate::identity::service::parse_offer(&request.offer)
        .map_err(|_| HostRefusal::OfferInvalid)?;
    check_offer_names(&offer, &request.did_scid)?;

    let route = match &invite {
        Some(invite) => JoinRoute::Invite {
            invite_id: invite.id.clone(),
        },
        None => JoinRoute::Anyone,
    };

    // A held record turns active with its key; no offer is claimed.
    if let Some(held) = existing.as_ref().filter(|t| t.state == TenantState::Held) {
        // The held device key must still be valid in the person's log, before the invite is
        // spent or the row changes: a key revoked meanwhile detaches the record, and the join
        // goes on as a rejoin with a new key.
        let standing = match &held.row.device_did {
            Some(device) => env.key_standing(&request.did_scid, device).await,
            None => KeyStanding::Gone,
        };
        match standing {
            KeyStanding::Unknown => return Err(HostRefusal::StoreUnreachable),
            KeyStanding::Gone => detach(env, &held.row, "revoked").await?,
            KeyStanding::Valid => {
                // The invite is spent in the write that activates the record, so a join that
                // does not happen leaves it unspent.
                let slot = admission().await;
                let promoted = take_slot(&slot, policy.max_tenants, || {
                    activate_and_bind(
                        env,
                        &held.row,
                        &["held"],
                        &route,
                        invite.as_ref().map(|i| i.id.as_str()),
                    )
                })?;
                drop(slot);
                match promoted {
                    Promotion::Done => {}
                    Promotion::InviteUnavailable => return Err(HostRefusal::InviteInvalid),
                    Promotion::RowChanged => return Err(HostRefusal::AlreadyATenant),
                }
                let device_did = held.row.device_did.clone().unwrap_or_default();
                return Ok(JoinResult {
                    join_handle: new_handle(&held.row.id, held.row.device_did.as_deref()),
                    tenant_id: held.row.id.clone(),
                    device_did,
                    rejoin: false,
                });
            }
        }
    }

    // A pending record is replaced: its key, person and invite go first. The admission lock is
    // taken before, and held until the new record is written: the slot the removal frees is the
    // one that record takes, and no other join can take it in between.
    let slot = admission().await;
    if let Some(pending) = existing
        .as_ref()
        .filter(|t| t.state == TenantState::Pending)
    {
        abandon(env, &pending.row).await?;
    }
    let existing = live_tenant_of(&request.did_scid)?;

    // The record, the invite spent with it in the same transaction: a record that names an
    // invite it did not spend would give back one an earlier admission spent, and an invite
    // spent for a record that was not written would be lost.
    let spend = invite.as_ref().map(|i| (i.id.as_str(), now));
    let (row, rejoin) = match existing {
        Some(detached) if detached.state == TenantState::Detached => {
            let route = JoinRoute::Rejoin {
                previous_device_did: detached.row.device_did.clone().unwrap_or_default(),
                invite_id: invite.as_ref().map(|i| i.id.clone()),
            };
            let next = pending_row(&detached.row, None, &route, now);
            let promoted = take_slot(&slot, policy.max_tenants, || {
                db_backend()
                    .promote_tenant(&detached.row.id, &["detached"], &detached.row, &next, spend)
                    .map_err(db_err)
            })?;
            match promoted {
                Promotion::Done => {}
                Promotion::InviteUnavailable => return Err(HostRefusal::InviteInvalid),
                Promotion::RowChanged => return Err(HostRefusal::AlreadyATenant),
            }
            (next, true)
        }
        Some(_) => return Err(HostRefusal::AlreadyATenant),
        None => {
            let id = format!("t-{}", uuid::Uuid::new_v4());
            let next = TenantRow {
                id,
                did_scid: request.did_scid.clone(),
                device_key_name: None,
                device_did: None,
                state: TenantState::Pending.as_str().into(),
                joined_via: route.json(),
                created_at: now,
                activated_at: None,
                detached_at: None,
                pending_expires_at: Some(now + PENDING_SECS),
                moving_to: None,
            };
            let inserted = take_slot(&slot, policy.max_tenants, || {
                db_backend()
                    .insert_tenant_spending(&next, spend)
                    .map_err(db_err)
            })?;
            match inserted {
                Promotion::Done => {}
                Promotion::InviteUnavailable => return Err(HostRefusal::InviteInvalid),
                Promotion::RowChanged => return Err(HostRefusal::AlreadyATenant),
            }
            (next, false)
        }
    };
    drop(slot);

    // The device key, which the record names before anything else is made for it; then, for a
    // first join, the person; then the claim.
    let previous_did = match JoinRoute::of(&row)? {
        JoinRoute::Rejoin {
            previous_device_did,
            ..
        } => Some(previous_device_did),
        _ => None,
    };
    let key = match env.make_device(&row.id).await {
        Ok(key) => key,
        Err(e) => {
            abandon(env, &row).await?;
            return Err(HostRefusal::internal(e));
        }
    };
    let keyed = TenantRow {
        device_key_name: Some(key.0.clone()),
        device_did: Some(key.1.clone()),
        ..row.clone()
    };
    match db_backend().transition_tenant(&row.id, &["pending"], &keyed) {
        Ok(true) => {}
        Ok(false) => {
            // The record changed under this attempt (expired, removed): the key is the only
            // thing this attempt made, it has no person yet, and no offer is claimed. A rejoin
            // has moved no account.
            env.end_device(&key.1, &key.0)
                .map_err(HostRefusal::internal)?;
            return Err(HostRefusal::AlreadyATenant);
        }
        Err(e) => {
            abandon(env, &keyed).await?;
            return Err(db_err(e));
        }
    }
    // The person of a first join is made once the record names its key: an expiry that finds
    // the record then removes the key and the person together. A rejoin's key has no person:
    // the kept one moves to it once the offer is claimed (`move_kept_account`).
    if !rejoin {
        if let Err(e) = env.make_account(&key.1) {
            abandon(env, &keyed).await?;
            return Err(HostRefusal::internal(e));
        }
    }
    let claimed = match env.claim(&key.1, &request.offer).await {
        Ok(claimed) => claimed,
        Err(refusal) => {
            abandon(env, &keyed).await?;
            return Err(refusal);
        }
    };
    if !claimed.is_node || claimed.expires <= env.now() {
        abandon(env, &keyed).await?;
        return Err(HostRefusal::OfferInvalid);
    }
    // The offer proved the person: only now does the kept account move to the new key.
    if let Some(previous) = &previous_did {
        // The target is written to the record before anything moves: until the move is done
        // the record cannot turn `Active`, and an abandon or the sweep of an interrupted move
        // moves the data back.
        let marked = TenantRow {
            moving_to: Some(key.1.clone()),
            ..keyed.clone()
        };
        if !db_backend()
            .transition_tenant_if(&row.id, &["pending"], &keyed, &marked)
            .map_err(db_err)?
        {
            abandon(env, &keyed).await?;
            return Err(HostRefusal::AlreadyATenant);
        }
        // The tenant's mark is held while the data moves and until the record says so, so the
        // sweep does not move it back under this move; it is let go before any abandon, which
        // takes it itself.
        let Some(running) = begin_leaving(&row.id) else {
            // Another step holds the tenant. The record keeps its mark: it cannot turn `Active`
            // with the kept data still under the old key, and the abandon at its expiry puts
            // the data back and lets the person join again. The person is no tenant yet, so
            // this is not `AlreadyATenant`.
            return Err(HostRefusal::internal(
                "the tenant is changing: the join did not finish, and is undone when it expires",
            ));
        };
        if let Err(e) = env.move_kept_account(previous, &key.1).await {
            drop(running);
            abandon(env, &marked).await?;
            return Err(HostRefusal::internal(e));
        }
        let written = db_backend().transition_tenant_if(&row.id, &["pending"], &marked, &keyed);
        drop(running);
        if !written.map_err(db_err)? {
            // The record changed under this attempt: its data goes back with it.
            abandon(env, &marked).await?;
            return Err(HostRefusal::AlreadyATenant);
        }
    }
    Ok(JoinResult {
        join_handle: new_handle(&row.id, Some(&key.1)),
        tenant_id: row.id,
        device_did: key.1,
        rejoin,
    })
}

/// Whether the caller's session is the device of the held record `row`.
fn caller_is_device(caller_device: Option<&str>, row: &TenantRow) -> bool {
    matches!((caller_device, row.device_did.as_deref()), (Some(c), Some(d)) if c == d)
}

/// Whether `request` may replace the pending record `row`: it carries the record's join
/// handle, or the record is past its time.
fn may_replace_pending(row: &TenantRow, request: &JoinRequest, now: u64) -> bool {
    if row.pending_expires_at.is_some_and(|at| at <= now) {
        return true;
    }
    let Some(handle) = request.join_handle.as_deref() else {
        return false;
    };
    handles()
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .get(handle)
        .is_some_and(|attempt| attempt.tenant_id == row.id)
}

fn check_offer_names(offer: &OfferString, did_scid: &str) -> Result<(), HostRefusal> {
    if did_of(&offer.scid) == did_scid {
        Ok(())
    } else {
        Err(HostRefusal::OfferInvalid)
    }
}

// ---- Activation, expiry, revocation ------------------------------------------------------

/// What one pass of [`sweep`] did.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct SweepReport {
    pub activated: Vec<String>,
    pub expired: Vec<String>,
    pub detached: Vec<String>,
    /// Leaves that had stopped and were finished.
    pub left: Vec<String>,
}

/// One pass over the records (AR-05 4.5.5, 4.5.6): a `Pending` tenant whose key holds
/// validity becomes `Active`, one past its time is removed with its key, person and invite,
/// an `Active` or `Held` tenant whose key is no longer valid becomes `Detached`, and a leave
/// that stopped is finished.
pub async fn sweep(env: &dyn HostEnv) -> Result<SweepReport, HostRefusal> {
    sweep_with(env, true).await
}

/// The pass that only settles `Pending` tenants (the 5 s poll): it asks the store about no
/// `Active` or `Held` tenant's key.
pub async fn sweep_pending(env: &dyn HostEnv) -> Result<SweepReport, HostRefusal> {
    sweep_with(env, false).await
}

async fn sweep_with(env: &dyn HostEnv, check_active: bool) -> Result<SweepReport, HostRefusal> {
    let mut report = SweepReport::default();
    let now = env.now();
    for t in live_tenants()? {
        // A row whose step fails stays as it is for the next pass; the other rows go on.
        if let Err(e) = sweep_row(env, &t, now, check_active, &mut report).await {
            log::warn!("The sweep of tenant {} did not finish: {e:?}", t.row.id);
        }
    }
    Ok(report)
}

async fn sweep_row(
    env: &dyn HostEnv,
    t: &Tenant,
    now: u64,
    check_active: bool,
    report: &mut SweepReport,
) -> Result<(), HostRefusal> {
    match t.state {
        TenantState::Pending => {
            let standing = match &t.row.device_did {
                Some(device) => env.key_standing(&t.row.did_scid, device).await,
                None => KeyStanding::Unknown,
            };
            // The store call took time: the verdict is for the key this row had then, and
            // counts only while the row is still that attempt.
            let same = tenant(&t.row.id)?.is_some_and(|f| {
                f.state == TenantState::Pending
                    && f.row.device_did == t.row.device_did
                    && f.row.pending_expires_at == t.row.pending_expires_at
                    && f.row.moving_to == t.row.moving_to
            });
            if !same {
                return Ok(());
            }
            // A record whose kept data is still moving is not activated: the move ends, or
            // the abandon at its expiry puts the data back.
            if standing == KeyStanding::Valid && t.row.moving_to.is_none() {
                // The activation holds the tenant's mark, so an abandon (a join's retry) does
                // not end the device under it; a mark held elsewhere leaves the row for the
                // next pass.
                let Some(_running) = begin_leaving(&t.row.id) else {
                    return Ok(());
                };
                let route = JoinRoute::of(&t.row)?;
                if activate_and_bind(env, &t.row, &["pending"], &route, None)? == Promotion::Done {
                    report.activated.push(t.row.id.clone());
                }
            } else if t.row.pending_expires_at.is_some_and(|at| at <= now)
                && abandon(env, &t.row).await?
            {
                report.expired.push(t.row.id.clone());
            }
        }
        TenantState::Active | TenantState::Held
            if check_active && JoinRoute::of(&t.row)? != JoinRoute::Email =>
        {
            if let Some(device) = t.row.device_did.clone() {
                if env.key_standing(&t.row.did_scid, &device).await == KeyStanding::Gone {
                    detach(env, &t.row, "revoked").await?;
                    report.detached.push(t.row.id.clone());
                }
            }
        }
        TenantState::LeavingKeep | TenantState::LeavingDelete => {
            if let Some(_running) = begin_leaving(&t.row.id) {
                complete_leave(env, &t.row, t.state == TenantState::LeavingKeep, "leave").await?;
                report.left.push(t.row.id.clone());
            }
        }
        TenantState::Active | TenantState::Held | TenantState::Detached | TenantState::Deleted => {}
    }
    Ok(())
}

/// The tenant's device key is gone: end its sessions and key, keep its data, `Detached`.
async fn detach(env: &dyn HostEnv, row: &TenantRow, cause: &str) -> Result<(), HostRefusal> {
    if let (Some(did), Some(key)) = (&row.device_did, &row.device_key_name) {
        env.end_device(did, key).map_err(HostRefusal::internal)?;
    }
    let detached = TenantRow {
        device_key_name: None,
        state: TenantState::Detached.as_str().into(),
        detached_at: Some(env.now()),
        ..row.clone()
    };
    if db_backend()
        .transition_tenant(&row.id, &["active", "held"], &detached)
        .map_err(db_err)?
    {
        env.emit(HostEvent::TenantLeft {
            tenant_id: row.id.clone(),
            did_scid: row.did_scid.clone(),
            kept: true,
            cause: cause.into(),
        });
    }
    Ok(())
}

// ---- Leave and removal -------------------------------------------------------------------

/// Tenants whose leave runs: they take no new writes (AR-05 4.9.2 step 1).
fn leaving() -> &'static Mutex<HashSet<String>> {
    static LEAVING: std::sync::OnceLock<Mutex<HashSet<String>>> = std::sync::OnceLock::new();
    LEAVING.get_or_init(|| Mutex::new(HashSet::new()))
}

/// Whether `tenant_id`'s leave is running.
pub fn is_leaving(tenant_id: &str) -> bool {
    leaving()
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .contains(tenant_id)
}

fn did_hash(did_scid: &str) -> String {
    hex::encode(Sha256::digest(did_scid.as_bytes()))
}

/// `host.leave` (AR-05 4.9.2): the record turns `leaving_keep` or `leaving_delete` first, with
/// its key name and the choice, so a leave that stops half way is finished by the sweep. Then
/// the tenant's data stays (`Detached`) or is deleted (`Deleted`), and its sessions and key end.
pub async fn leave(
    env: &dyn HostEnv,
    tenant_id: &str,
    keep_data: bool,
) -> Result<LeaveResult, HostRefusal> {
    let t = tenant(tenant_id)?.ok_or(HostRefusal::NotATenant)?;
    if !matches!(t.state, TenantState::Active | TenantState::Held) {
        return Err(HostRefusal::NotATenant);
    }
    // An email account has no key log to reattach kept data to: its leave deletes.
    if keep_data && JoinRoute::of(&t.row)? == JoinRoute::Email {
        return Err(HostRefusal::KeepDataUnavailable);
    }
    let Some(_running) = begin_leaving(tenant_id) else {
        return Err(HostRefusal::NotATenant);
    };
    let state = if keep_data {
        TenantState::LeavingKeep
    } else {
        TenantState::LeavingDelete
    };
    let leaving = TenantRow {
        state: state.as_str().into(),
        ..t.row.clone()
    };
    let moved = db_backend()
        .transition_tenant(&t.row.id, &["active", "held"], &leaving)
        .map_err(db_err)?;
    if !moved {
        return Err(HostRefusal::NotATenant);
    }
    complete_leave(env, &t.row, keep_data, "leave").await
}

/// Marks `tenant_id`'s leave, removal or move of kept data (forward or reversal) as running
/// until the returned guard drops, also when the caller's future is dropped half way. `None`
/// when one runs already.
fn begin_leaving(tenant_id: &str) -> Option<Leaving> {
    leaving()
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .insert(tenant_id.to_string())
        .then(|| Leaving(tenant_id.to_string()))
}

/// The mark of a running leave; dropping it clears the mark.
struct Leaving(String);

impl Drop for Leaving {
    fn drop(&mut self) {
        leaving()
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .remove(&self.0);
    }
}

/// Runs the steps of a leave in order: the person's data, the key and its sessions, then the
/// final state. A failed step leaves the record in its leaving state, key name kept, for the
/// sweep to run again.
async fn complete_leave(
    env: &dyn HostEnv,
    row: &TenantRow,
    keep_data: bool,
    cause: &str,
) -> Result<LeaveResult, HostRefusal> {
    let result = env
        .leave_person(&row.id, keep_data)
        .await
        .map_err(HostRefusal::internal)?;
    // The key and its sessions end last, with nothing awaited after: ending the session drops
    // the session's calls in flight at their next await, and this call must still answer.
    if let (Some(did), Some(key)) = (&row.device_did, &row.device_key_name) {
        env.end_device(did, key).map_err(HostRefusal::internal)?;
    }
    let now = env.now();
    if keep_data {
        let detached = TenantRow {
            device_key_name: None,
            state: TenantState::Detached.as_str().into(),
            detached_at: Some(now),
            ..row.clone()
        };
        // A record that is no longer `leaving_keep` was changed by something else: the leave
        // did not finish, and no `TenantLeft` is said for it.
        if !db_backend()
            .transition_tenant(&row.id, &["leaving_keep"], &detached)
            .map_err(db_err)?
        {
            return Err(HostRefusal::internal(
                "the record is not leaving: its leave did not finish",
            ));
        }
    } else {
        tombstone(row, now)?;
    }
    env.emit(HostEvent::TenantLeft {
        tenant_id: row.id.clone(),
        did_scid: row.did_scid.clone(),
        kept: keep_data,
        cause: cause.into(),
    });
    Ok(result)
}

fn tombstone(row: &TenantRow, now: u64) -> Result<(), HostRefusal> {
    db_backend().delete_ai_runs(&row.id).map_err(db_err)?;
    if !db_backend()
        .tombstone_tenant(&row.id, &did_hash(&row.did_scid), now)
        .map_err(db_err)?
    {
        return Err(HostRefusal::internal(
            "the record is not being deleted: its leave did not finish",
        ));
    }
    Ok(())
}

/// `host.removeTenant` (AR-05 4.13.1): deletes a `Detached` tenant's data. `false` when there
/// is no such record or it is deleted already; an `Active`, `Held` or `Pending` one is
/// refused: the person leaves or revokes the key first.
pub async fn remove_tenant(env: &dyn HostEnv, tenant_id: &str) -> Result<bool, HostRefusal> {
    let Some(t) = tenant(tenant_id)? else {
        return Ok(false);
    };
    match t.state {
        TenantState::Deleted => Ok(false),
        TenantState::Detached => {
            let Some(_running) = begin_leaving(tenant_id) else {
                return Err(HostRefusal::AlreadyATenant);
            };
            // The record leaves `detached` before any data is touched: a rejoin that got there
            // first (the record is `pending` now) is not undone, and one that comes later finds
            // a live record and joins nothing. The sweep finishes a removal that stops half way.
            let removing = TenantRow {
                state: TenantState::LeavingDelete.as_str().into(),
                ..t.row.clone()
            };
            if !db_backend()
                .transition_tenant(&t.row.id, &["detached"], &removing)
                .map_err(db_err)?
            {
                return Err(HostRefusal::AlreadyATenant);
            }
            complete_leave(env, &t.row, false, "removed").await?;
            Ok(true)
        }
        _ => Err(HostRefusal::AlreadyATenant),
    }
}

// ---- A claimed guest ----------------------------------------------------------------------

/// The gate for a guest who kept their work (AR-05 4.5.7): checks 1, 3, 5, then 6 (only
/// `Anyone` admits: a claim carries no invite) and 7. Called by the guest claim inside the
/// executor, not an RPC method. The record keeps the guest's `users` account and wallet key;
/// the guest's DID is its id.
/// The admission of a person who signs up by email and password (`user.create`): the
/// setting and the cap `host.join` checks, so both entrances admit the same people. An
/// executor whose operator chose no policy is no host yet and keeps its sign-up open, as
/// multi-user mode always had it.
pub fn admit_email_signup() -> Result<(), HostRefusal> {
    let Some(policy) = policy::chosen()? else {
        return Ok(());
    };
    if policy.signup != SignupPolicy::Anyone {
        // A sign-up carries no invite.
        return Err(HostRefusal::SignupsClosed);
    }
    capacity_gate(policy.max_tenants, 0)
}

/// The `Active` record of the email sign-up `agent_did`, so it counts against the cap and
/// `admit_call` sees it as every other tenant. Its identity is the agent's own DID. Not written
/// here: `create_local_user` writes it in the transaction of the account's login, so a stop
/// between the two leaves neither. `AlreadyATenant` when the identity has a live record.
fn email_tenant_row(env: &dyn HostEnv, agent_did: &str) -> Result<TenantRow, HostRefusal> {
    let now = env.now();
    // The wallet key of the account, so a leave ends its sessions and destroys it.
    let (key_name, _) = env.guest_device(agent_did).map_err(HostRefusal::internal)?;
    if live_tenant_of(agent_did)?.is_some() {
        return Err(HostRefusal::AlreadyATenant);
    }
    Ok(TenantRow {
        id: format!("t-{}", uuid::Uuid::new_v4()),
        did_scid: agent_did.to_string(),
        device_key_name: Some(key_name),
        device_did: Some(agent_did.to_string()),
        state: TenantState::Active.as_str().into(),
        joined_via: JoinRoute::Email.json(),
        created_at: now,
        activated_at: Some(now),
        detached_at: None,
        pending_expires_at: None,
        moving_to: None,
    })
}

/// The email sign-up as one step: the setting and the cap (unless `operator` adds the account),
/// `create` (the account, which answers its DID and what `publish` needs) and the tenant
/// record, all under the lock `host.join` takes its slot with, so concurrent sign-ups cannot
/// pass the cap together. `create` makes the account's key, calls `record` with its DID for the
/// tenant record, and writes that record and the login (the password row) in one transaction: a
/// sign-up whose record is refused leaves no account anyone can sign in to, even when taking its
/// key back out fails too, and a stop between the two writes leaves neither. `publish` (the
/// account's shared records) runs only when every write is done.
pub async fn sign_up_email_tenant<P, T>(
    env: &dyn HostEnv,
    operator: bool,
    prepare: impl FnOnce() -> Result<(String, P), String>,
    create: impl FnOnce(
        P,
        &mut dyn FnMut(&str) -> Result<Option<TenantRow>, String>,
    ) -> Result<(String, T), String>,
    publish: impl FnOnce(&str, T),
) -> Result<String, HostRefusal> {
    // A sign-up the setting refuses or the host is full for makes no key; the check is made
    // again under the lock, which is the one that counts.
    if !operator {
        admit_email_signup()?;
    }
    // The account's key and its password hash take time and need no slot: they are made before
    // the lock, which is held only around the cap check and the write.
    let (prepared_did, prepared) = prepare().map_err(HostRefusal::internal)?;
    let one_at_a_time = admission().await;
    let admitted = || -> Result<(String, T), (Option<String>, HostRefusal)> {
        if !operator {
            admit_email_signup().map_err(|e| (Some(prepared_did.clone()), e))?;
        }
        // What `record` saw: the account's DID, or why it refused.
        let mut account = None;
        let mut refused = None;
        let made = create(prepared, &mut |did| {
            account = Some(did.to_string());
            match email_tenant_row(env, did) {
                Ok(row) => Ok(Some(row)),
                Err(e) => {
                    let message = e.to_string();
                    refused = Some(e);
                    Err(message)
                }
            }
        });
        made.map_err(|e| (account, refused.unwrap_or_else(|| HostRefusal::internal(e))))
    };
    let admitted = admitted();
    drop(one_at_a_time);
    match admitted {
        Ok((did, made)) => {
            publish(&did, made);
            Ok(did)
        }
        Err((account, refusal)) => {
            if let Some(did) = account {
                undo_email_account(env, &did).await;
            }
            Err(refusal)
        }
    }
}

/// Removes the account and the key of an email sign-up whose record was not written. A wallet
/// that names keys by email may have handed out a key another account holds (the sign-up
/// cannot know), and destroys no key: the undo leaves it, as no login and no record of the
/// sign-up was written.
async fn undo_email_account(env: &dyn HostEnv, did: &str) {
    if !env.owns_new_keys() {
        return;
    }
    let undone = match env.guest_device(did) {
        Ok((key_name, _)) => env.undo_first_join(did, Some((did, &key_name))).await,
        Err(e) => Err(e),
    };
    if let Err(e) = undone {
        log::error!("the account {did} of a failed sign-up was not removed: {e}");
    }
}

/// Admits a guest whose claim of an identity was read. Under the admission lock it binds the
/// guest's key first and writes the record second, and takes the bind out again when the record
/// is refused or fails, so no outcome leaves a bound key without a record or a record without a
/// bind. A guest the setting or the cap does not admit is `Held`.
pub async fn admit_claimed_guest(
    env: &dyn HostEnv,
    guest_did: &str,
    did_scid: &str,
) -> ClaimAdmission {
    if let Err(refusal) = identity_gate(env, did_scid).await {
        return ClaimAdmission::Refused(refusal);
    }
    let (key_name, device_did) = match env.guest_device(guest_did) {
        Ok(device) => device,
        Err(e) => return ClaimAdmission::Refused(HostRefusal::internal(e)),
    };
    let policy = match policy::current() {
        Ok(policy) => policy,
        Err(e) => return ClaimAdmission::Refused(e),
    };
    let now = env.now();
    // The capacity is checked and the record inserted as one step: a guest that finds the host
    // full is held, and no two guests take the last slot.
    let (row, held_reason) = {
        let _one_at_a_time = admission().await;
        let held_reason = if policy.signup != SignupPolicy::Anyone {
            Some(HostRefusal::SignupsClosed)
        } else {
            capacity_gate(policy.max_tenants, 0).err()
        };
        let state = if held_reason.is_some() {
            TenantState::Held
        } else {
            TenantState::Active
        };
        let row = TenantRow {
            id: guest_did.to_string(),
            did_scid: did_scid.to_string(),
            device_key_name: Some(key_name),
            device_did: Some(device_did),
            state: state.as_str().into(),
            joined_via: JoinRoute::GuestClaim.json(),
            created_at: now,
            activated_at: (state == TenantState::Active).then_some(now),
            detached_at: None,
            pending_expires_at: None,
            moving_to: None,
        };
        // Checked under the lock: a second claim by the same guest must not bind (and then
        // unbind) the device the first one bound for its record.
        match live_tenant_of(did_scid) {
            Ok(None) => {}
            Ok(Some(_)) => return ClaimAdmission::Refused(HostRefusal::AlreadyATenant),
            Err(e) => return ClaimAdmission::Refused(e),
        }
        // The bind comes first, as in `activate_and_bind`: a bind that fails makes no record,
        // so a retry is not told the person is a tenant already, and no slot stays taken.
        if let Some(device) = &row.device_did {
            if let Err(e) = env.bind_device(device, did_scid, now) {
                return ClaimAdmission::Refused(HostRefusal::internal(e));
            }
        }
        let refused = match db_backend().insert_tenant(&row) {
            Ok(TenantInsert::Inserted) => None,
            Ok(TenantInsert::LiveExists) => Some(HostRefusal::AlreadyATenant),
            Err(e) => Some(db_err(e)),
        };
        if let Some(refusal) = refused {
            if let Some(device) = &row.device_did {
                if let Err(e) = env.unbind_device(device) {
                    log::error!("the binding of {device} for a refused guest stayed: {e}");
                }
            }
            return ClaimAdmission::Refused(refusal);
        }
        (row, held_reason)
    };
    match held_reason {
        None => {
            env.emit(HostEvent::TenantJoined {
                tenant_id: row.id.clone(),
                did_scid: did_scid.to_string(),
                route: JoinRoute::GuestClaim.name().into(),
            });
            ClaimAdmission::Admitted { tenant_id: row.id }
        }
        Some(reason) => ClaimAdmission::HeldOnly {
            tenant_id: row.id,
            reason,
        },
    }
}

#[cfg(test)]
mod tests;
