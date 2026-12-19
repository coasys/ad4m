pub mod defs;
pub mod pending;
pub mod token;
pub mod types;

pub use defs::*;
use pending::PendingRequests;
pub use pending::RequestTarget;
pub use pending::MAX_CODE_ATTEMPTS;
pub use token::*;
#[allow(ambiguous_glob_reexports)]
pub use types::*;

use crate::agent::grants::now;
use crate::agent::AgentContext;
use crate::events::Event;
use crate::presence::{last_seen_write_due, LAST_SEEN_CLOCK_SKEW_S};
use crate::pubsub::get_global_pubsub;
use crate::secret::Secret;
use crate::types::*;

use std::collections::HashMap;
#[cfg(test)]
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;
use tokio::sync::RwLock;

pub const DEFAULT_TOKEN_VALID_PERIOD: u64 = 180 * 24 * 60 * 60; // 180 days in seconds

// Cache for last_seen timestamps to avoid repeated database lookups
// Maps agent DID -> (last_checked_timestamp, last_seen_value)
#[derive(Clone)]
struct LastSeenCacheEntry {
    last_checked: i64,    // When we last checked the database
    last_seen_value: i64, // The last_seen value we got from DB
}

lazy_static! {
    static ref LAST_SEEN_CACHE: Arc<RwLock<HashMap<String, LastSeenCacheEntry>>> =
        Arc::new(RwLock::new(HashMap::new()));
}

const CACHE_TTL_SECONDS: i64 = 300; // 5 minutes cache TTL

/// Test seam: the next `users.last_seen` write returns an error, once.
#[cfg(test)]
static FAIL_NEXT_LAST_SEEN_WRITE: AtomicBool = AtomicBool::new(false);

/// Test seam: runs after the due-write decision and before the `UPDATE`, once.
/// A heartbeat can store a later stamp in that window.
#[cfg(test)]
static LAST_SEEN_BEFORE_WRITE: std::sync::Mutex<Option<fn(&str)>> = std::sync::Mutex::new(None);

/// Who can connect to the listener a request arrived on.
///
/// Without an admin credential the executor runs the single-user local trust model: a caller
/// with no token is the operator. That premise holds on a loopback listener and nowhere else,
/// so it is checked per listener instead of assumed (#1059). The API server attaches each
/// listener's reach where it binds it (`api::listener_router`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ListenerReach {
    /// Bound to a loopback address: only processes on this machine connect, including any
    /// proxy or tunnel running here. The API reads a request that carries a `Forwarded`,
    /// `X-Forwarded-For` or `X-Real-IP` header as `Network` (`api::auth::listener_reach`). A
    /// proxy that sets none of them (a raw TCP forward, `ssh -R`) still reads as `Loopback`,
    /// so its remote clients are the operator: an executor behind a proxy needs an admin credential.
    Loopback,
    /// Bound to any other address: whoever can route to it connects.
    Network,
}

impl ListenerReach {
    pub fn of(addr: &std::net::SocketAddr) -> Self {
        if addr.ip().is_loopback() {
            ListenerReach::Loopback
        } else {
            ListenerReach::Network
        }
    }
}

/// Returns true if the given token is the admin_credential that grants launcher-level access.
/// When admin_credential is Some, the token must match it exactly (constant-time).
/// When admin_credential is None (legacy single-user mode), an empty token is treated as admin,
/// but only on a loopback listener. On a network listener it is an anonymous caller (#1059).
pub fn is_admin_credential_token_on(
    token: &str,
    admin_credential: &Option<Secret>,
    reach: ListenerReach,
) -> bool {
    match admin_credential {
        Some(cred) => cred.expose_for_compare(token),
        None => token.is_empty() && reach == ListenerReach::Loopback,
    }
}

pub fn check_capability(
    capabilities: &Result<Vec<Capability>, String>,
    expected: &Capability,
) -> Result<(), String> {
    require_capability(capabilities.as_ref().map_err(|e| e.clone())?, expected)
}

/// `Ok` if any of `capabilities` covers `expected`; otherwise the error a refused call reports.
pub fn require_capability(
    capabilities: &[Capability],
    expected: &Capability,
) -> Result<(), String> {
    if !capability_matches(capabilities, expected) {
        return Err(format!(
            "Capability is not matched, you have capabilities: {:?}, expected: {:?}",
            capabilities, expected
        ));
    }
    Ok(())
}

/// Whether any of `capabilities` covers `expected`: the same domain, every pointer and every
/// action, each of which `*` matches.
pub fn capability_matches(capabilities: &[Capability], expected: &Capability) -> bool {
    capabilities.iter().any(|cap| {
        (cap.with.domain == WILD_CARD || cap.with.domain == expected.with.domain)
            && (cap.with.pointers.contains(&WILD_CARD.to_string())
                || expected
                    .with
                    .pointers
                    .iter()
                    .all(|p| cap.with.pointers.contains(p)))
            && (cap.can.contains(&WILD_CARD.to_string())
                || expected.can.iter().all(|c| cap.can.contains(c)))
    })
}

/// Whether any of `capabilities` covers `expected` on at least one pointer: the same domain
/// and every action, whatever pointers it names (a capability naming none grants nothing).
/// For the methods that list a kind of resource (`Guard::CapAnyPointer`): a caller that may
/// read part of the list is admitted and the handler narrows its answer, instead of
/// refusing everyone without `*`.
pub fn capability_matches_any_pointer(capabilities: &[Capability], expected: &Capability) -> bool {
    capabilities.iter().any(|cap| {
        (cap.with.domain == WILD_CARD || cap.with.domain == expected.with.domain)
            && !cap.with.pointers.is_empty()
            && (cap.can.contains(&WILD_CARD.to_string())
                || expected.can.iter().all(|c| cap.can.contains(c)))
    })
}

/// `Ok` if any of `capabilities` covers `expected` on at least one pointer
/// ([`capability_matches_any_pointer`]); otherwise the error a refused call reports.
pub fn require_capability_any_pointer(
    capabilities: &[Capability],
    expected: &Capability,
) -> Result<(), String> {
    if !capability_matches_any_pointer(capabilities, expected) {
        return Err(format!(
            "Capability is not matched, you have capabilities: {:?}, expected: {:?}",
            capabilities, expected
        ));
    }
    Ok(())
}

/// The pointers of `domain` that `capabilities` grant `action` on: `None` when one names
/// `*` (every pointer of the domain), else the pointers they name. For the handler of a
/// `Guard::CapAnyPointer` method, which keeps the listed entries in the set.
pub fn pointers_covered(
    capabilities: &[Capability],
    domain: &str,
    action: &str,
) -> Option<std::collections::BTreeSet<String>> {
    let mut covered = std::collections::BTreeSet::new();
    for cap in capabilities {
        let domain_matches = cap.with.domain == WILD_CARD || cap.with.domain == domain;
        let action_covered =
            cap.can.contains(&WILD_CARD.to_string()) || cap.can.iter().any(|c| c == action);
        if !domain_matches || !action_covered {
            continue;
        }
        if cap.with.pointers.iter().any(|p| p == WILD_CARD) {
            return None;
        }
        covered.extend(cap.with.pointers.iter().cloned());
    }
    Some(covered)
}

/// Seconds of clock skew that JWT validation allows (jsonwebtoken's default leeway).
pub(crate) const TOKEN_EXPIRY_LEEWAY_SECONDS: u64 = 60;

/// Update the last_seen timestamp of the account that owns the managed agent `agent_did`, the
/// agent the caller's session acts as. See [`track_last_seen_at`].
pub async fn track_last_seen(agent_did: &str) {
    track_last_seen_at(agent_did, chrono::Utc::now().timestamp()).await;
}

/// Record activity by the account that owns `agent_did` at `now` in `users.last_seen`, at most
/// once per [`LAST_SEEN_WRITE_THROTTLE_S`](crate::presence::LAST_SEEN_WRITE_THROTTLE_S). Both the in-memory cache path and the DB path decide
/// through [`last_seen_write_due`], the same rule the presence readers are tested against
/// (#1070). The cache stores the minimum of the DB value and `now` (#1675), and only for a
/// read that does not write: a failed write stays uncached so the next request retries it.
/// An entry is used only while `0 <= now - last_checked < CACHE_TTL_SECONDS`, so a clock
/// that has stepped back does not treat a later fill as fresh. A future DB value must not
/// stay in the cache: a direct write stamps server time and does not touch the cache, and
/// the future value would skip a due write until the cache TTL. A cached value older than
/// the DB only sends the decision on to the DB path. The write stores `now` only when the
/// row still holds the stamp the decision read. A heartbeat that stored another stamp,
/// inside the skew window or past it, blocks the write. A future value the decision itself
/// read is still replaced. The cache records `now` only when the row changed, so the next
/// read sees a heartbeat that landed.
pub(crate) async fn track_last_seen_at(agent_did: &str, now: i64) {
    let agent_did = agent_did.to_string();

    // Check cache first (non-blocking read)
    {
        let cache = LAST_SEEN_CACHE.read().await;
        if let Some(entry) = cache.get(&agent_did) {
            let cache_age = now - entry.last_checked;
            // A negative age is a clock step back: the fill is in the future
            // relative to this request, so the DB has to be read again.
            if (0..CACHE_TTL_SECONDS).contains(&cache_age) {
                // Cache is fresh, check if update is needed based on cached value
                if !last_seen_write_due(Some(entry.last_seen_value), now) {
                    // Still inside the throttle period, no need to update
                    log::trace!(
                        "last_seen tracking for {}: cache hit, no update needed (last_seen={}, age={}s)",
                        agent_did, entry.last_seen_value, now - entry.last_seen_value
                    );
                    return;
                }
            }
        }
    }

    // Cache miss or stale - need to check database
    // Use spawn_blocking to avoid blocking the async runtime
    let agent_did_clone = agent_did.clone();
    let should_update = crate::rt::spawn_blocking(move || {
        let user = crate::db_backend::db_backend().get_user_by_did(&agent_did_clone);
        if let Ok(Some(user)) = user {
            if let Some(last_seen) = user.last_seen {
                if last_seen > now + LAST_SEEN_CLOCK_SKEW_S {
                    log::warn!(
                        "last_seen tracking for {}: unrealistic future timestamp {}, treating as stale",
                        agent_did_clone, last_seen
                    );
                }
                let should_update = last_seen_write_due(Some(last_seen), now);

                log::trace!("last_seen tracking for {}: last_seen={}, should_update={}",
                    agent_did_clone, last_seen, should_update);
                (should_update, Some(last_seen))
            } else {
                log::debug!(
                    "last_seen tracking for {}: never seen before, updating now",
                    agent_did_clone
                );
                (true, None) // Never updated, do it now
            }
        } else {
            log::warn!(
                "last_seen tracking: no user owns the agent {}",
                agent_did_clone
            );
            (false, None) // User not found
        }
    })
    .await;

    let (should_update, last_seen_value) = match should_update {
        Ok((update, value)) => (update, value),
        Err(e) => {
            log::error!(
                "Failed to check last_seen status (spawn_blocking join error): {:?}",
                e
            );
            return;
        }
    };

    if should_update {
        log::debug!("Updating last_seen for agent: {}", agent_did);

        // Perform the update in spawn_blocking. The read is not cached first:
        // a failed write has to be retried on the next request inside the TTL.
        // Caching the clamped read would make that request look fresh.
        // `expected` is the stamp this decision read. The update matches only
        // that value, so a heartbeat that stored another stamp is left in place.
        let agent_did_for_update = agent_did.clone();
        let expected = last_seen_value;
        let update_result = crate::rt::spawn_blocking(move || {
            #[cfg(test)]
            if let Some(hook) = LAST_SEEN_BEFORE_WRITE
                .lock()
                .expect("last_seen write hook")
                .take()
            {
                hook(&agent_did_for_update);
            }
            #[cfg(test)]
            if FAIL_NEXT_LAST_SEEN_WRITE.swap(false, Ordering::SeqCst) {
                return Err(deno_core::anyhow::anyhow!("test: last_seen write failed"));
            }
            crate::db_backend::db_backend().advance_agent_last_seen(
                &agent_did_for_update,
                now,
                expected,
            )
        })
        .await;

        match update_result {
            Ok(Ok(true)) => {
                // The row changed. Refresh the cache with the stamp we stored.
                let mut cache = LAST_SEEN_CACHE.write().await;
                cache.insert(
                    agent_did,
                    LastSeenCacheEntry {
                        last_checked: now,
                        last_seen_value: now,
                    },
                );
            }
            Ok(Ok(false)) => {
                // A newer stamp landed after the decision. Do not cache `now`:
                // the next request has to read the value that was kept.
                log::debug!(
                    "last_seen for {} was left in place; a newer stamp is already stored",
                    agent_did
                );
            }
            Ok(Err(e)) => {
                log::error!(
                    "Failed to update last_seen for agent {}: {:?}",
                    agent_did,
                    e
                );
            }
            Err(e) => {
                log::error!(
                    "Failed to update last_seen for agent {} (spawn_blocking join error): {:?}",
                    agent_did,
                    e
                );
            }
        }
    } else if let Some(last_seen_val) = last_seen_value {
        // A future DB value must not stay here. A direct write stamps server
        // time and does not touch this cache (#1675).
        let mut cache = LAST_SEEN_CACHE.write().await;
        cache.insert(
            agent_did,
            LastSeenCacheEntry {
                last_checked: now,
                last_seen_value: last_seen_val.min(now),
            },
        );
    }
}

/// What a caller without a token may do: request a capability and read whether multi-user
/// mode is on, plus sign up, log in and verify an email when it is. Reading users is left out,
/// so anonymous callers cannot list them.
pub fn anonymous_capabilities() -> Vec<Capability> {
    anonymous_capabilities_when(
        crate::db_backend::db_backend()
            .get_multi_user_enabled()
            .unwrap_or(false),
    )
}

/// [`anonymous_capabilities`] with multi-user mode on or off.
pub fn anonymous_capabilities_when(multi_user_enabled: bool) -> Vec<Capability> {
    if multi_user_enabled {
        vec![
            AGENT_AUTH_CAPABILITY.clone(),
            RUNTIME_USER_MANAGEMENT_CREATE_CAPABILITY.clone(),
            RUNTIME_USER_MANAGEMENT_LOGIN_CAPABILITY.clone(),
            RUNTIME_USER_MANAGEMENT_VERIFY_CAPABILITY.clone(),
            RUNTIME_USER_MANAGEMENT_READ_ENABLED_CAPABILITY.clone(),
        ]
    } else {
        vec![
            AGENT_AUTH_CAPABILITY.clone(),
            RUNTIME_USER_MANAGEMENT_READ_ENABLED_CAPABILITY.clone(),
        ]
    }
}

/// The agent that a capability request names (#1399, D11, D16): `agent` is a managed user's
/// email or an agent's DID; absent or empty, the main agent. An email resolves to its user's
/// DID here, at the edge; an email no user has is taken all the same, as
/// [`RequestTarget::NoAgent`]: anyone may request, and an answer that differed would tell
/// them which emails have accounts. Such a request reaches no one and expires. A DID (public
/// anyway) must be the main agent's or a user's.
pub fn requested_agent(agent: Option<&str>) -> Result<RequestTarget, String> {
    let Some(agent) = agent.map(str::trim).filter(|agent| !agent.is_empty()) else {
        return Ok(AgentContext::main_agent().into());
    };
    if !agent.starts_with("did:") {
        // Read-only: anyone may request, so the lookup imports no user from a shared database
        // (D15); the user is imported when they log in to approve.
        return Ok(
            match crate::agent::AgentService::did_for_email_read_only(&agent.to_lowercase()) {
                Some(did) => AgentContext::managed(did).into(),
                None => RequestTarget::NoAgent,
            },
        );
    }
    if crate::agent::did_for_context(&AgentContext::main_agent()).is_ok_and(|did| did == agent) {
        return Ok(AgentContext::main_agent().into());
    }
    match crate::agent::AgentService::email_for_did(agent) {
        Ok(_) => Ok(AgentContext::managed(agent.to_string()).into()),
        Err(_) => Err(format!("No agent on this executor has the DID {agent}")),
    }
}

/// The email of the user who owns `agent`, as a display hint in the request and the grant's
/// auth info (`AuthInfo.user_email`): the approver sees whose agent it is. Never a key: the
/// agent is its DID (D16).
fn display_email(agent: &AgentContext) -> Option<String> {
    agent
        .managed_did()
        .and_then(|did| crate::agent::AgentService::email_for_did(did).ok())
}

/// Bytes an app's name, description, domain, URL or icon may have in a capability request: the
/// caller chooses them, anonymous callers included, and they are kept in memory and shown in
/// approval prompts.
pub const MAX_AUTH_INFO_FIELD_BYTES: usize = 1024;

/// Bytes the capabilities of a capability request may have as JSON. The caller chooses them
/// like the app fields, and they are kept in memory and shown in approval prompts. Far above
/// what an app asks for: the user default capabilities are a few kilobytes.
pub const MAX_AUTH_INFO_CAPABILITIES_BYTES: usize = 64 * 1024;

/// `Err` naming the first of the app's declared fields in `auth` that is longer than
/// [`MAX_AUTH_INFO_FIELD_BYTES`], or `capabilities` when they are larger than
/// [`MAX_AUTH_INFO_CAPABILITIES_BYTES`] as JSON.
pub fn check_auth_info_bounds(auth: &AuthInfo) -> Result<(), String> {
    let fields = [
        ("appName", Some(&auth.app_name)),
        ("appDesc", Some(&auth.app_desc)),
        ("appDomain", auth.app_domain.as_ref()),
        ("appUrl", auth.app_url.as_ref()),
        ("appIconPath", auth.app_icon_path.as_ref()),
    ];
    match fields
        .iter()
        .find(|(_, value)| value.is_some_and(|v| v.len() > MAX_AUTH_INFO_FIELD_BYTES))
    {
        Some((name, _)) => Err(format!(
            "{name} is longer than {MAX_AUTH_INFO_FIELD_BYTES} bytes"
        )),
        None => {
            let capabilities =
                serde_json::to_vec(&auth.capabilities).map_or(usize::MAX, |v| v.len());
            if capabilities > MAX_AUTH_INFO_CAPABILITIES_BYTES {
                return Err(format!(
                    "capabilities are larger than {MAX_AUTH_INFO_CAPABILITIES_BYTES} bytes as JSON"
                ));
            }
            Ok(())
        }
    }
}

/// Why [`request_capability`] recorded no request.
#[derive(Debug, PartialEq, Eq)]
pub enum RequestCapabilityError {
    /// The request is malformed: a declared field or the capability list is too large
    /// ([`check_auth_info_bounds`]). The WS RPC answers 400.
    Invalid(String),
    /// The store is full and no waiting request may go ([`PendingRequests::request`]); the
    /// app may try again later. The WS RPC answers 429.
    Busy(String),
}

impl std::fmt::Display for RequestCapabilityError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            RequestCapabilityError::Invalid(e) | RequestCapabilityError::Busy(e) => f.write_str(e),
        }
    }
}

/// Records an app's request for capabilities on the agent `target` and returns its id. The
/// request waits in memory ([`pending`]) for the owner of `target` to approve it: the approval
/// request event goes to `target`'s sessions (by DID) that hold AGENT_PERMIT. A request for
/// [`RequestTarget::NoAgent`] publishes nothing. No request is ever approved here: the app
/// name and domain are whatever the (possibly anonymous) caller declares, so they never
/// grant anything. This is the one entry point of every surface (the WS RPC and MCP), so the
/// bounds are checked here: `Err` when a declared field is too long
/// ([`check_auth_info_bounds`]) or too many requests wait ([`pending::MAX_PENDING_REQUESTS`]).
pub async fn request_capability(
    auth_info: AuthInfo,
    target: impl Into<RequestTarget>,
) -> Result<String, RequestCapabilityError> {
    check_auth_info_bounds(&auth_info).map_err(RequestCapabilityError::Invalid)?;
    let target = target.into();
    let request_id = uuid::Uuid::new_v4().to_string();
    // The request names its agent's user in the auth info, so the approver sees whose it is.
    let auth = AuthInfo {
        user_email: target.agent().and_then(display_email),
        ..auth_info
    };
    let pending = PendingRequests::global();
    pending
        .request(request_id.clone(), auth.clone(), target.clone(), now())
        .map_err(RequestCapabilityError::Busy)?;

    let Some(agent) = target.agent() else {
        return Ok(request_id);
    };
    let app_name = auth.app_name.clone();
    let auth_extended = AuthInfoExtended {
        request_id: request_id.clone(),
        auth,
    };
    let exception_info = ExceptionInfo {
        title: "Request to authenticate application".to_string(),
        message: format!(
            "{} is waiting for authentication, open the ADAM Launcher for more information.",
            app_name
        ),
        r#type: ExceptionType::CapabilityRequested,
        addon: Some(serde_json::to_string(&auth_extended).unwrap()),
    };
    get_global_pubsub()
        .await
        .publish_event(Event::approval_request(&exception_info, agent));

    Ok(request_id)
}

/// The agent that the pending request `request_id` is for, while it waits.
pub fn request_target(request_id: &str) -> Option<RequestTarget> {
    PendingRequests::global().target(request_id, now())
}

/// Approves a pending request with `auth_info_extended.auth` as the operator, which holds
/// every capability: [`permit_capability_within`] with no limit beyond the request's agent.
/// For the operator and dev-mode auto-permit; a session approves with its own capabilities.
pub fn permit_capability(auth_info_extended: AuthInfoExtended) -> Result<String, String> {
    permit_capability_within(
        auth_info_extended,
        std::slice::from_ref(&*ALL_CAPABILITY),
        None,
    )
}

/// Approves a pending request with `auth_info_extended.auth`, which may grant less than the
/// app asked for, and returns the code the app redeems: for the approver only. The request's
/// agent stays the one it named. The caller has checked that the approver owns that agent
/// (`agent.permitCapability`'s guard, `api::guards::Owner::Request`, which MCP's auto-permit
/// calls through as its caller). An approver grants no more than it holds itself (`approver`, its
/// session's capabilities): an app with AGENT_PERMIT approves only within its own grant, so
/// it cannot mint a wider one. `session` is the approving session's grant: when it is
/// key-bound, the approval carries its binding and the minted grant inherits it delegated,
/// so the app's token ends with the device and the identity (`grants::mint`), and a
/// request still waiting for its code ends with them too ([`pending::Approval`]). `None`
/// when no key-bound session approves.
pub fn permit_capability_within(
    auth_info_extended: AuthInfoExtended,
    approver: &[Capability],
    session: Option<&crate::agent::grants::LiveGrant>,
) -> Result<String, String> {
    let mut auth = auth_info_extended.auth;
    if let Some(approved) = &auth.capabilities {
        let caps = caps_within(approver, approved);
        if caps.is_empty() {
            return Err(
                "None of the approved capabilities is within the approver's own".to_string(),
            );
        }
        auth.capabilities = Some(caps);
    }
    let code = gen_random_digits();
    PendingRequests::global().approve(
        &auth_info_extended.request_id,
        auth,
        Secret::new(code.clone()),
        now(),
        session.and_then(|g| {
            g.key.as_ref().map(|key| pending::Approval {
                key: key.delegate(),
                grant: g.id.clone(),
            })
        }),
    )?;
    Ok(code)
}

/// What a grant on `agent` may hold of `approved` (D13): all of it on the main agent, which
/// holds every capability; on a managed agent, only what that agent holds itself (its user's
/// capabilities).
pub fn grant_caps_for(agent: &AgentContext, approved: &[Capability]) -> Vec<Capability> {
    if agent.is_main_agent() {
        return approved.to_vec();
    }
    caps_within(&get_user_default_capabilities(), approved)
}

/// The part of `approved` that `held` covers: a capability that one of `held` covers stays;
/// any other narrows to its overlap with each of `held`. A capability is the set of its
/// pointers times its actions on its domain, so `{perspective, [p1], [READ, UPDATE]}` or
/// `{perspective, [p1], [*]}` keeps the actions on `p1` that some held capability allows, while
/// no single one of them holds every action. Nothing outside `held` is ever kept.
pub fn caps_within(held: &[Capability], approved: &[Capability]) -> Vec<Capability> {
    let mut caps: Vec<Capability> = Vec::new();
    for cap in approved {
        let parts = if capability_matches(held, cap) {
            vec![cap.clone()]
        } else {
            held.iter()
                .filter_map(|held| capability_overlap(held, cap))
                .collect()
        };
        for part in parts {
            if !capability_matches(&caps, &part) {
                caps.push(part);
            }
        }
    }
    caps
}

/// What both `a` and `b` allow, if anything: the narrower domain, and the pointers and actions
/// in both (`*` in either is the other's).
fn capability_overlap(a: &Capability, b: &Capability) -> Option<Capability> {
    fn both(a: &[String], b: &[String]) -> Vec<String> {
        if a.iter().any(|x| x == WILD_CARD) {
            b.to_vec()
        } else if b.iter().any(|x| x == WILD_CARD) {
            a.to_vec()
        } else {
            a.iter().filter(|x| b.contains(x)).cloned().collect()
        }
    }
    let domain = if a.with.domain == WILD_CARD {
        b.with.domain.clone()
    } else if b.with.domain == WILD_CARD || b.with.domain == a.with.domain {
        a.with.domain.clone()
    } else {
        return None;
    };
    let pointers = both(&a.with.pointers, &b.with.pointers);
    let can = both(&a.can, &b.can);
    (!pointers.is_empty() && !can.is_empty()).then_some(Capability {
        with: types::Resource { domain, pointers },
        can,
    })
}

/// Redeems an approved request's code for the app's token, in one step: the grant is minted
/// on the request's agent with the approved capabilities, capped by [`grant_caps_for`], and
/// only then does the request go. A mint that fails (a locked wallet, a database that does
/// not take the grant) leaves the request approved, and the same code redeems later. The
/// token goes only to the caller; the grant keeps its id.
pub async fn generate_capability_token(request_id: String, code: String) -> Result<Secret, String> {
    let (token, grant) = PendingRequests::global()
        .redeem(&request_id, &code, now(), |target, auth, approval| {
            // The approving key session must still hold: a revocation that ended it ends
            // what it approved, and a request approved just before (or by a session ended
            // between the drop and the approval) mints nothing.
            // The grant takes the binding of that live session: it holds the key check the
            // session has now, which the copy the approval took does not.
            let key = match approval {
                Some(approval) => {
                    let Some(approver) =
                        crate::agent::grants::Grants::global().get(&approval.grant)
                    else {
                        return Err("The session that approved this request has ended; the \
                                    request must be approved again"
                            .to_string());
                    };
                    Some(
                        approver
                            .key
                            .as_ref()
                            .map_or_else(|| approval.key.clone(), |key| key.delegate()),
                    )
                }
                None => None,
            };
            let capabilities = match &auth.capabilities {
                Some(approved) => {
                    let caps = grant_caps_for(target, approved);
                    if caps.is_empty() {
                        return Err("None of the approved capabilities is within the agent's \
                                    own; the request must be approved again"
                            .to_string());
                    }
                    Some(caps)
                }
                None => None,
            };
            let auth = AuthInfo {
                capabilities,
                user_email: display_email(target),
                ..auth.clone()
            };
            crate::agent::grants::mint(
                target.clone(),
                auth,
                Some(request_id.clone()),
                DEFAULT_TOKEN_VALID_PERIOD,
                key,
            )
        })
        .map_err(|e| e.to_string())?;

    // The event reaches the sessions that may approve apps for the agent the app acts as;
    // the token goes only to the caller.
    get_global_pubsub()
        .await
        .publish_event(Event::apps_changed(&grant.as_app(), &grant.agent));

    Ok(Secret::new(token))
}

pub fn gen_random_digits() -> String {
    use rand::Rng;
    let mut rng = rand::thread_rng();
    rng.gen_range(100000..1000000).to_string()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The writer itself, through the real DB and cache, writes exactly when
    /// [`last_seen_write_due`] says so (#1070). The first call (no cache entry)
    /// takes the DB path at the last not-due second; the second call, one
    /// second later, first passes the cache entry the first call left behind
    /// and then the DB path. An inline comparison on either path that
    /// disagrees with the shared rule fails one of the two asserts.
    #[tokio::test]
    async fn track_last_seen_writes_exactly_when_the_throttle_has_elapsed() {
        use crate::db::Ad4mDb;
        use crate::presence::LAST_SEEN_WRITE_THROTTLE_S;
        crate::perspectives::interpretation_test_support::ensure_db_init();

        let email = "track-last-seen-throttle@test";
        let did = "did:key:track-last-seen-throttle";
        let t0 = chrono::Utc::now().timestamp() - 10_000;
        Ad4mDb::with_global_instance(|db| {
            db.import_from_json(
                serde_json::json!({
                    "users": [{
                        "username": email,
                        "did": did,
                        "password_hash": "x",
                        "last_seen": t0,
                    }],
                    "unyt_settlements": [],
                }),
                None,
            )
        })
        .expect("seed user");
        let stored = || {
            Ad4mDb::with_global_instance(|db| db.get_user_by_did(did))
                .expect("read user")
                .expect("user")
                .last_seen
        };
        assert_eq!(stored(), Some(t0));

        track_last_seen_at(did, t0 + LAST_SEEN_WRITE_THROTTLE_S).await;
        assert_eq!(
            stored(),
            Some(t0),
            "exactly one throttle after the last write is not due yet"
        );

        track_last_seen_at(did, t0 + LAST_SEEN_WRITE_THROTTLE_S + 1).await;
        assert_ne!(
            stored(),
            Some(t0),
            "one second past the throttle the writer must record the activity"
        );
    }

    /// #1675. The cache stores the `last_seen` it read from the DB. A direct
    /// write (`update_agent_last_seen`, the lease heartbeat and the watcher's
    /// first touch) then stamps its own time and does not touch the cache. A
    /// future DB value stays in the cache and, until `CACHE_TTL_SECONDS`, the
    /// cache path says the write is not due. The DB path would write.
    ///
    /// The seeded value is inside the accepted skew, so the fill does not
    /// write. A value past the skew is due, and the successful write replaces
    /// the cache entry with `now`, which hides this. The check is one second
    /// past the throttle: exactly one throttle is not due.
    ///
    /// Both persisted timestamps are fixed. A stall or a wall-clock step must
    /// not move `direct` onto `future` or make the tracked write indistinguishable
    /// from the direct one.
    #[tokio::test]
    async fn track_last_seen_writes_one_throttle_after_a_direct_write_replaces_a_future_value() {
        use crate::db::Ad4mDb;
        use crate::presence::{LAST_SEEN_CLOCK_SKEW_S, LAST_SEEN_WRITE_THROTTLE_S};
        crate::perspectives::interpretation_test_support::ensure_db_init();

        let email = "track-last-seen-future@test";
        let did = "did:key:track-last-seen-future";
        let now = 1_700_000_000_i64;
        let future = now + LAST_SEEN_CLOCK_SKEW_S;
        // Below `future`, and one throttle later is still inside the cache TTL
        // counted from the fill at `now`.
        let direct = future - 1;
        let tracked = direct + LAST_SEEN_WRITE_THROTTLE_S + 1;
        assert!(direct < future);
        assert!(tracked != direct);
        assert!(
            (0..CACHE_TTL_SECONDS).contains(&(tracked - now)),
            "the check must still hit the cache filled at {now} (check {tracked})"
        );

        // `import_from_json` refuses a users payload with no settlement ledger,
        // and a ledger that omits users already in this shared test database.
        Ad4mDb::with_global_instance(|db| {
            db.add_user(did, Some(email), None)?;
            db.update_agent_last_seen_at(did, future)
        })
        .expect("seed user");
        let stored = || {
            Ad4mDb::with_global_instance(|db| db.get_user_by_did(did))
                .expect("read user")
                .expect("user")
                .last_seen
        };
        assert_eq!(stored(), Some(future));

        track_last_seen_at(did, now).await;
        assert_eq!(
            stored(),
            Some(future),
            "the future value is inside the skew, so filling the cache does not write"
        );

        crate::db_backend::db_backend()
            .update_agent_last_seen_at(did, direct)
            .expect("direct write");
        assert_eq!(stored(), Some(direct));

        track_last_seen_at(did, tracked).await;
        assert_eq!(
            stored(),
            Some(tracked),
            "one second past one throttle after the direct write must record that instant; \
             a cache that kept the future DB value skips this write (#1675)"
        );
    }

    /// A due repair whose write fails must be tried again on the next request
    /// inside the TTL. Caching the clamped read before the write makes that
    /// request look fresh and drops the retry.
    #[tokio::test]
    async fn track_last_seen_retries_a_failed_repair_inside_the_cache_ttl() {
        use crate::db::Ad4mDb;
        use crate::presence::LAST_SEEN_CLOCK_SKEW_S;
        use std::sync::atomic::Ordering;
        crate::perspectives::interpretation_test_support::ensure_db_init();

        let email = "track-last-seen-retry@test";
        let did = "did:key:track-last-seen-retry";
        let now = 1_700_000_100_i64;
        // Still past the skew one second later, so the second request is a
        // repair of the same future value, not a value the clock has caught.
        let seeded = now + LAST_SEEN_CLOCK_SKEW_S + 2;

        struct ClearFail;
        impl Drop for ClearFail {
            fn drop(&mut self) {
                FAIL_NEXT_LAST_SEEN_WRITE.store(false, Ordering::SeqCst);
            }
        }
        let _clear = ClearFail;

        // `import_from_json` refuses a users payload with no settlement ledger,
        // and a ledger that omits users already in this shared test database.
        Ad4mDb::with_global_instance(|db| {
            db.add_user(did, Some(email), None)?;
            db.update_agent_last_seen_at(did, seeded)
        })
        .expect("seed user");
        let stored = || {
            Ad4mDb::with_global_instance(|db| db.get_user_by_did(did))
                .expect("read user")
                .expect("user")
                .last_seen
        };
        assert_eq!(stored(), Some(seeded));

        FAIL_NEXT_LAST_SEEN_WRITE.store(true, Ordering::SeqCst);
        track_last_seen_at(did, now).await;
        assert_eq!(
            stored(),
            Some(seeded),
            "the first repair write failed, so the seeded future value stays"
        );

        track_last_seen_at(did, now + 1).await;
        assert_eq!(
            stored(),
            Some(now + 1),
            "the next request inside the TTL must attempt the repair again"
        );
    }

    /// A cache entry filled ahead of this request (the clock stepped back) must
    /// not suppress a repair. The DB value is one second past the accepted
    /// skew at the stepped-back instant; the clamped cache value is not.
    #[tokio::test]
    async fn track_last_seen_repairs_when_the_cache_was_filled_ahead_of_now() {
        use crate::db::Ad4mDb;
        use crate::presence::LAST_SEEN_CLOCK_SKEW_S;
        crate::perspectives::interpretation_test_support::ensure_db_init();

        let email = "track-last-seen-step-back@test";
        let did = "did:key:track-last-seen-step-back";
        let filled_at = 1_700_000_200_i64;
        let seeded = filled_at + LAST_SEEN_CLOCK_SKEW_S;
        let stepped = filled_at - 1;

        // `import_from_json` refuses a users payload with no settlement ledger,
        // and a ledger that omits users already in this shared test database.
        Ad4mDb::with_global_instance(|db| {
            db.add_user(did, Some(email), None)?;
            db.update_agent_last_seen_at(did, seeded)
        })
        .expect("seed user");
        let stored = || {
            Ad4mDb::with_global_instance(|db| db.get_user_by_did(did))
                .expect("read user")
                .expect("user")
                .last_seen
        };
        assert_eq!(stored(), Some(seeded));

        track_last_seen_at(did, filled_at).await;
        assert_eq!(
            stored(),
            Some(seeded),
            "at the fill instant the seeded value is inside the skew, so nothing is written"
        );

        track_last_seen_at(did, stepped).await;
        assert_eq!(
            stored(),
            Some(stepped),
            "a cache fill ahead of this request must not hide a DB value that is now past the skew"
        );
    }

    /// The decision read and the write are separate tasks. A heartbeat can store
    /// a later stamp in between. That stamp is still inside the skew, so the
    /// due write must leave it. A plain overwrite stores the older decision time
    /// and the online check can then call the agent offline.
    #[tokio::test]
    async fn a_due_last_seen_write_keeps_a_newer_stamp_from_the_window() {
        use crate::db::Ad4mDb;
        use crate::presence::LAST_SEEN_WRITE_THROTTLE_S;
        crate::perspectives::interpretation_test_support::ensure_db_init();

        let email = "track-last-seen-race@test";
        let did = "did:key:track-last-seen-race";
        let now = 1_700_000_400_i64;
        let stale = now - LAST_SEEN_WRITE_THROTTLE_S - 1;
        let heartbeat = now + 5;

        struct ClearHook;
        impl Drop for ClearHook {
            fn drop(&mut self) {
                *LAST_SEEN_BEFORE_WRITE.lock().expect("last_seen write hook") = None;
            }
        }
        let _clear = ClearHook;

        // `import_from_json` refuses a users payload with no settlement ledger,
        // and a ledger that omits users already in this shared test database.
        Ad4mDb::with_global_instance(|db| {
            db.add_user(did, Some(email), None)?;
            db.update_agent_last_seen_at(did, stale)
        })
        .expect("seed user");

        // `now + 5`. A function pointer cannot capture `heartbeat`.
        fn land_heartbeat(agent_did: &str) {
            crate::db_backend::db_backend()
                .update_agent_last_seen_at(agent_did, 1_700_000_405)
                .expect("heartbeat");
        }
        *LAST_SEEN_BEFORE_WRITE.lock().expect("last_seen write hook") = Some(land_heartbeat);

        track_last_seen_at(did, now).await;
        let stored = Ad4mDb::with_global_instance(|db| db.get_user_by_did(did))
            .expect("read user")
            .expect("user")
            .last_seen;
        assert_eq!(
            stored,
            Some(heartbeat),
            "the due write must not replace a newer stamp that landed after the decision"
        );
    }

    /// The decision read and the write are separate tasks. A heartbeat can store
    /// a stamp past the skew window in that gap, when more than
    /// [`LAST_SEEN_CLOCK_SKEW_S`](crate::presence::LAST_SEEN_CLOCK_SKEW_S) seconds
    /// pass after the decision takes `now`. The due write must leave that stamp.
    /// A predicate that also matches every implausibly future value replaces it
    /// with the older decision time.
    #[tokio::test]
    async fn a_due_last_seen_write_keeps_a_heartbeat_past_the_skew_window() {
        use crate::db::Ad4mDb;
        use crate::presence::{LAST_SEEN_CLOCK_SKEW_S, LAST_SEEN_WRITE_THROTTLE_S};
        use std::sync::atomic::{AtomicI64, Ordering};
        crate::perspectives::interpretation_test_support::ensure_db_init();

        // What the hook read back after storing the heartbeat, before it returned
        // to the due write. 0 means the hook did not run.
        static SEEN_BEFORE_DUE_WRITE: AtomicI64 = AtomicI64::new(0);

        let email = "track-last-seen-past-skew@test";
        let did = "did:key:track-last-seen-past-skew";
        let now = 1_700_000_500_i64;
        let stale = now - LAST_SEEN_WRITE_THROTTLE_S - 1;
        // One second past the window. A function pointer cannot capture this.
        let heartbeat = now + LAST_SEEN_CLOCK_SKEW_S + 1;
        assert_eq!(heartbeat, 1_700_000_561);

        struct ClearHook;
        impl Drop for ClearHook {
            fn drop(&mut self) {
                *LAST_SEEN_BEFORE_WRITE.lock().expect("last_seen write hook") = None;
                SEEN_BEFORE_DUE_WRITE.store(0, Ordering::SeqCst);
            }
        }
        let _clear = ClearHook;

        Ad4mDb::with_global_instance(|db| {
            db.add_user(did, Some(email), None)?;
            db.update_agent_last_seen_at(did, stale)
        })
        .expect("seed user");

        fn land_heartbeat(agent_did: &str) {
            crate::db_backend::db_backend()
                .update_agent_last_seen_at(agent_did, 1_700_000_561)
                .expect("heartbeat");
            let seen = crate::db_backend::db_backend()
                .get_user_by_did(agent_did)
                .expect("read user")
                .expect("user")
                .last_seen
                .unwrap_or(0);
            SEEN_BEFORE_DUE_WRITE.store(seen, Ordering::SeqCst);
        }
        *LAST_SEEN_BEFORE_WRITE.lock().expect("last_seen write hook") = Some(land_heartbeat);

        track_last_seen_at(did, now).await;
        let seen = SEEN_BEFORE_DUE_WRITE.load(Ordering::SeqCst);
        assert_eq!(
            seen, heartbeat,
            "the heartbeat must be the stored stamp when the due write runs"
        );
        let stored = Ad4mDb::with_global_instance(|db| db.get_user_by_did(did))
            .expect("read user")
            .expect("user")
            .last_seen;
        assert_eq!(
            stored,
            Some(heartbeat),
            "the due write moved last_seen from {seen} back to {stored:?} (decision time {now})"
        );
    }

    #[test]
    fn all_capability_is_expected() {
        let all_capability = &ALL_CAPABILITY;
        assert_eq!(all_capability.with.domain, "*");
        assert_eq!(all_capability.with.pointers, vec!["*"]);
        assert_eq!(all_capability.can, vec!["*"]);
    }

    #[test]
    fn agent_auth_capability_is_expected() {
        let agent_auth_capability = &AGENT_AUTH_CAPABILITY;
        assert_eq!(agent_auth_capability.with.domain, "agent");
        assert_eq!(agent_auth_capability.with.pointers, vec!["*"]);
        assert_eq!(agent_auth_capability.can, vec!["AUTHENTICATE"]);
    }

    #[test]
    fn agent_read_capability_is_expected() {
        let agent_read_capability = &AGENT_READ_CAPABILITY;
        assert_eq!(agent_read_capability.with.domain, "agent");
        assert_eq!(agent_read_capability.with.pointers, vec!["*"]);
        assert_eq!(agent_read_capability.can, vec!["READ"]);
    }

    #[test]
    fn runtime_user_management_read_enabled_capability_is_expected() {
        let capability = &RUNTIME_USER_MANAGEMENT_READ_ENABLED_CAPABILITY;
        assert_eq!(capability.with.domain, "runtime.user_management");
        assert_eq!(capability.with.pointers, vec!["enabled"]);
        assert_eq!(capability.can, vec!["READ"]);
    }

    #[test]
    fn runtime_user_management_login_capability_is_expected() {
        let capability = &RUNTIME_USER_MANAGEMENT_LOGIN_CAPABILITY;
        assert_eq!(capability.with.domain, "runtime.user_management");
        assert_eq!(capability.with.pointers, vec!["*"]);
        assert_eq!(capability.can, vec!["LOGIN"]);
    }

    #[test]
    fn agent_create_capability_is_expected() {
        let agent_create_capability = &AGENT_CREATE_CAPABILITY;
        assert_eq!(agent_create_capability.with.domain, "agent");
        assert_eq!(agent_create_capability.with.pointers, vec!["*"]);
        assert_eq!(agent_create_capability.can, vec!["CREATE"]);
    }

    #[test]
    fn query_capability_is_expected() {
        let capability = perspective_query_capability(vec!["123".to_string(), "456".to_string()]);
        assert_eq!(capability.with.domain, "perspective");
        assert_eq!(capability.with.pointers, vec!["123", "456"]);
        assert_eq!(capability.can, vec!["READ"]);
    }

    #[test]
    fn agent_with_all_capability_can_permit_an_auth_request() {
        assert!(
            check_capability(&Ok(vec![ALL_CAPABILITY.clone()]), &AGENT_PERMIT_CAPABILITY).is_ok()
        );
    }

    #[test]
    fn agent_with_all_capability_can_request_agent_status() {
        assert!(
            check_capability(&Ok(vec![ALL_CAPABILITY.clone()]), &AGENT_READ_CAPABILITY).is_ok()
        );
    }

    #[test]
    fn agent_with_all_capability_can_mutate_the_agent() {
        assert!(
            check_capability(&Ok(vec![ALL_CAPABILITY.clone()]), &AGENT_CREATE_CAPABILITY).is_ok()
        );
    }

    #[test]
    fn agent_with_agent_auth_capability_cannot_request_the_agent_status() {
        assert!(check_capability(
            &Ok(vec![AGENT_AUTH_CAPABILITY.clone()]),
            &AGENT_READ_CAPABILITY
        )
        .is_err());
    }

    #[test]
    fn agent_with_agent_auth_capability_cannot_mutate_the_agent() {
        assert!(check_capability(
            &Ok(vec![AGENT_AUTH_CAPABILITY.clone()]),
            &AGENT_CREATE_CAPABILITY
        )
        .is_err());
    }

    #[test]
    fn agent_with_agent_auth_capability_can_request_an_auth() {
        assert!(check_capability(
            &Ok(vec![AGENT_AUTH_CAPABILITY.clone()]),
            &AGENT_AUTH_CAPABILITY
        )
        .is_ok());
    }

    #[test]
    fn agent_with_agent_read_capability_can_request_the_agent_status() {
        assert!(check_capability(
            &Ok(vec![AGENT_READ_CAPABILITY.clone()]),
            &AGENT_READ_CAPABILITY
        )
        .is_ok());
    }

    #[test]
    fn agent_with_perspective_query_capability_can_query_a_perspective() {
        let query_capability = perspective_query_capability(vec!["*".to_string()]);
        let expected_capability = perspective_query_capability(vec!["123".to_string()]);
        assert!(check_capability(&Ok(vec![query_capability]), &expected_capability).is_ok());
    }

    #[test]
    fn gen_random_digits_returns_a_6_digit_string() {
        let rand = gen_random_digits();
        assert!(rand.len() == 6 && rand.chars().all(|c| c.is_ascii_digit()));
    }

    #[test]
    fn a_listener_is_loopback_only_on_a_loopback_address() {
        let reach = |addr: &str| ListenerReach::of(&addr.parse().unwrap());
        assert_eq!(reach("127.0.0.1:12000"), ListenerReach::Loopback);
        assert_eq!(reach("[::1]:12000"), ListenerReach::Loopback);
        assert_eq!(reach("0.0.0.0:12000"), ListenerReach::Network);
        assert_eq!(reach("[::]:12000"), ListenerReach::Network);
        assert_eq!(reach("192.168.1.5:12000"), ListenerReach::Network);
    }

    // #1059: without an admin credential, an empty token is the operator only on loopback.
    // On the network it gets what an anonymous caller gets on an executor with a credential:
    // enough to request a capability, nothing to read with.
    #[test]
    fn without_a_credential_an_empty_token_is_the_operator_only_on_loopback() {
        let empty = String::new();
        assert!(is_admin_credential_token_on(
            &empty,
            &None,
            ListenerReach::Loopback
        ));
        assert!(!is_admin_credential_token_on(
            &empty,
            &None,
            ListenerReach::Network
        ));

        let open = |reach| crate::agent::session::Session::open(&empty, &None, reach).unwrap();
        assert!(open(ListenerReach::Loopback).may(&AGENT_READ_CAPABILITY));

        // The anonymous set reads the multi-user setting.
        let _ = crate::db::Ad4mDb::init_global_instance(":memory:");
        let remote = open(ListenerReach::Network);
        assert!(!remote.may(&AGENT_READ_CAPABILITY));
        assert!(remote.may(&AGENT_AUTH_CAPABILITY));
    }

    // The admin credential works on any listener: it is what makes a network listener safe.
    #[test]
    fn the_admin_credential_is_the_operator_on_the_network() {
        let credential = Some(Secret::from("the-admin-credential"));
        assert!(is_admin_credential_token_on(
            "the-admin-credential",
            &credential,
            ListenerReach::Network
        ));
        assert!(!is_admin_credential_token_on(
            "the-admin-credential-",
            &credential,
            ListenerReach::Network
        ));
        let session = crate::agent::session::Session::open(
            "the-admin-credential",
            &credential,
            ListenerReach::Network,
        )
        .unwrap();
        assert!(session.may(&AGENT_READ_CAPABILITY));
    }

    // A caller without a token may always check the multi-user setting and request a
    // capability, and may log in, sign up and verify an email only in multi-user mode.
    #[test]
    fn anonymous_callers_may_check_the_mode_and_log_in_only_in_multi_user_mode() {
        for multi_user in [false, true] {
            let caps = anonymous_capabilities_when(multi_user);
            let may = |cap: &Capability| check_capability(&Ok(caps.clone()), cap).is_ok();
            assert!(may(&RUNTIME_USER_MANAGEMENT_READ_ENABLED_CAPABILITY));
            assert!(may(&AGENT_AUTH_CAPABILITY));
            assert_eq!(may(&RUNTIME_USER_MANAGEMENT_LOGIN_CAPABILITY), multi_user);
            assert_eq!(may(&RUNTIME_USER_MANAGEMENT_CREATE_CAPABILITY), multi_user);
            assert!(!may(&AGENT_READ_CAPABILITY));
        }
    }
}

#[cfg(test)]
mod app_token_tests {
    use super::*;
    use crate::agent::grants::Grants;
    use crate::events::{Audience, Topic};
    use std::time::Duration;

    fn test_auth_info() -> AuthInfo {
        AuthInfo {
            app_name: "Test app".to_string(),
            app_desc: "An app for tests".to_string(),
            app_domain: Some("test.example".to_string()),
            app_url: Some("https://test.example".to_string()),
            app_icon_path: None,
            capabilities: Some(vec![ALL_CAPABILITY.clone()]),
            user_email: None,
        }
    }

    fn setup() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        crate::test_utils::ensure_test_db();
    }

    // `request_capability` is the one path of the WS RPC and MCP: it refuses an overlong
    // field or capability list as `Invalid`, and a full store as `Busy`, recording nothing.
    #[tokio::test]
    async fn request_capability_refuses_an_overlong_request_and_a_full_store() {
        setup();
        let long = "x".repeat(MAX_AUTH_INFO_FIELD_BYTES + 1);
        let overlong = AuthInfo {
            app_name: long.clone(),
            ..test_auth_info()
        };
        let err = request_capability(overlong, AgentContext::main_agent())
            .await
            .unwrap_err();
        assert!(
            matches!(&err, RequestCapabilityError::Invalid(e) if e.contains("appName")),
            "{err:?}"
        );
        let many_caps = AuthInfo {
            capabilities: Some(vec![perspective_query_capability(vec![
                "x".repeat(MAX_AUTH_INFO_CAPABILITIES_BYTES)
            ])]),
            ..test_auth_info()
        };
        let err = request_capability(many_caps, AgentContext::main_agent())
            .await
            .unwrap_err();
        assert!(
            matches!(&err, RequestCapabilityError::Invalid(e) if e.contains("capabilities")),
            "{err:?}"
        );

        let full = {
            let _full = PendingRequests::global().fill_for_test();
            request_capability(test_auth_info(), AgentContext::main_agent()).await
        };
        assert!(
            matches!(&full, Err(RequestCapabilityError::Busy(_))),
            "{full:?}"
        );
    }

    async fn permitted_request() -> (String, String) {
        let request_id = request_capability(test_auth_info(), AgentContext::main_agent())
            .await
            .unwrap();
        let code = permit_capability(AuthInfoExtended {
            request_id: request_id.clone(),
            auth: test_auth_info(),
        })
        .unwrap();
        (request_id, code)
    }

    fn wrong(code: &str) -> String {
        if code == "100000" { "100001" } else { "100000" }.to_string()
    }

    /// Whether `token` opens a session.
    fn opens(token: &str) -> bool {
        crate::agent::session::Session::open(token, &None, ListenerReach::Loopback).is_ok()
    }

    fn grant_of(token: &str) -> std::sync::Arc<crate::agent::grants::LiveGrant> {
        let claims = decode_jwt(token.to_string()).unwrap();
        Grants::global()
            .get(&crate::agent::session::TokenId(claims.nonce().to_string()))
            .expect("the token has an active grant")
    }

    fn caps_text(caps: &[Capability]) -> Vec<String> {
        let mut text: Vec<String> = caps.iter().map(|c| format!("{c:?}")).collect();
        text.sort();
        text
    }

    /// The approval request of `request_id` among the events `events` receives, if one
    /// arrives within `wait`.
    async fn approval_request(
        events: &mut tokio::sync::broadcast::Receiver<std::sync::Arc<Event>>,
        request_id: &str,
        wait: Duration,
    ) -> Option<std::sync::Arc<Event>> {
        let deadline = tokio::time::Instant::now() + wait;
        loop {
            let event = tokio::time::timeout_at(deadline, events.recv())
                .await
                .ok()?
                .ok()?;
            if event.topic == Topic::ExceptionOccurred
                && event.payload.to_string().contains(request_id)
            {
                return Some(event);
            }
        }
    }

    // The code has six digits. Without a limit, anyone who learned a request id could try
    // every code and receive the app's token.
    #[tokio::test]
    async fn a_request_stops_accepting_codes_after_too_many_wrong_ones() {
        setup();
        let (request_id, code) = permitted_request().await;
        let mut last_err = String::new();
        for _ in 0..MAX_CODE_ATTEMPTS {
            last_err = generate_capability_token(request_id.clone(), wrong(&code))
                .await
                .unwrap_err();
        }
        assert!(last_err.contains("Too many wrong codes"), "{}", last_err);
        assert!(generate_capability_token(request_id.clone(), code)
            .await
            .is_err());
    }

    // `agent.generateJwt` needs no token, so anyone can send made-up request ids. They must
    // not leave entries behind, or repeated calls fill memory.
    #[tokio::test]
    async fn made_up_request_ids_leave_no_entries() {
        let ids: Vec<String> = (0..10_000).map(|i| format!("made-up-{i}")).collect();
        for id in &ids {
            let err = generate_capability_token(id.clone(), "100000".to_string())
                .await
                .unwrap_err();
            assert_eq!(err, "Can't find permitted request");
        }
        assert!(!ids.iter().any(|id| PendingRequests::global().contains(id)));
    }

    // The request goes once it runs out of code attempts.
    #[tokio::test]
    async fn a_locked_out_request_is_deleted() {
        setup();
        let (request_id, code) = permitted_request().await;
        assert!(PendingRequests::global().contains(&request_id));
        for _ in 0..MAX_CODE_ATTEMPTS {
            let _ = generate_capability_token(request_id.clone(), wrong(&code)).await;
        }
        assert!(!PendingRequests::global().contains(&request_id));
    }

    // Request ids are UUIDs, which contain dashes; requests used to be stored under
    // `{id}-{code}`. Wrong codes sent for only the start of someone else's id must not lock
    // that request out.
    #[tokio::test]
    async fn wrong_codes_for_a_prefix_of_an_id_leave_that_request_alone() {
        setup();
        let (request_id, code) = permitted_request().await;
        let prefix = request_id.split('-').next().unwrap().to_string();
        assert_ne!(prefix, request_id);
        for _ in 0..MAX_CODE_ATTEMPTS {
            let _ = generate_capability_token(prefix.clone(), "100000".to_string()).await;
        }
        assert!(generate_capability_token(request_id, code).await.is_ok());
    }

    #[tokio::test]
    async fn a_correct_code_after_a_few_wrong_ones_still_works() {
        setup();
        let (request_id, code) = permitted_request().await;
        for _ in 0..MAX_CODE_ATTEMPTS - 1 {
            assert!(generate_capability_token(request_id.clone(), wrong(&code))
                .await
                .is_err());
        }
        assert!(generate_capability_token(request_id, code).await.is_ok());
    }

    // A code redeems once. A token that cannot be issued (a locked wallet) uses up nothing:
    // the app retries with the same code.
    #[tokio::test]
    async fn a_code_redeems_once_and_a_locked_wallet_keeps_the_request() {
        setup();
        let (request_id, code) = permitted_request().await;

        let backend = crate::wallet::wallet_backend();
        backend.lock("pending-locked-test");
        let locked = generate_capability_token(request_id.clone(), code.clone()).await;
        backend
            .unlock("pending-locked-test")
            .expect("restore the shared wallet");
        assert!(locked.unwrap_err().contains("Executor is locked"));
        assert!(PendingRequests::global().has_code(&request_id, &code));

        assert!(generate_capability_token(request_id.clone(), code.clone())
            .await
            .is_ok());
        assert!(!PendingRequests::global().contains(&request_id));
        assert_eq!(
            generate_capability_token(request_id.clone(), code)
                .await
                .unwrap_err(),
            "Can't find permitted request"
        );
    }

    // A database that does not take the grant: the token is never delivered, so no grant may
    // name it, and the app retries with the same code.
    #[tokio::test]
    async fn a_database_that_does_not_take_the_grant_keeps_the_request_and_no_grant() {
        setup();
        let (request_id, code) = permitted_request().await;

        let db = crate::db::Ad4mDb::global_instance();
        let taken = db.lock().unwrap().take();
        let unsaved = generate_capability_token(request_id.clone(), code.clone()).await;
        *db.lock().unwrap() = taken;

        assert!(unsaved.is_err());
        assert!(Grants::global().find(&request_id).is_empty());
        assert!(PendingRequests::global().has_code(&request_id, &code));

        let token = generate_capability_token(request_id.clone(), code)
            .await
            .expect("the same code redeems once the database takes the grant")
            .expose_once();
        assert_eq!(Grants::global().find(&request_id).len(), 1);
        assert!(opens(&token));
    }

    // The `apps-changed` event and the app list reach sessions other than the app, so
    // neither may carry the token. The executor does not store it either: the grant keeps
    // the token's id, which is enough to revoke it.
    #[tokio::test]
    async fn app_events_the_app_list_and_the_grants_carry_no_token() {
        setup();
        let mut events = get_global_pubsub().await.subscribe_events();

        let (request_id, code) = permitted_request().await;
        let token = generate_capability_token(request_id.clone(), code)
            .await
            .unwrap()
            .expose_once();
        assert!(!token.is_empty());

        let event = loop {
            let event = tokio::time::timeout(Duration::from_secs(5), events.recv())
                .await
                .expect("an apps-changed event arrives")
                .unwrap();
            if event.topic != Topic::AppsChanged {
                continue;
            }
            if let Ok(Some(app)) = serde_json::from_value::<Option<Apps>>(event.payload.clone()) {
                if app.request_id == request_id {
                    let main = crate::agent::did();
                    assert_eq!(event.audience, Audience::Dids(vec![main]));
                    assert_eq!(event.capability, *AGENT_PERMIT_CAPABILITY);
                    break app;
                }
            }
        };
        assert!(event.token.is_empty(), "the event carried the app token");

        let apps: Vec<Apps> = Grants::global()
            .list(&AgentContext::main_agent())
            .iter()
            .map(|grant| grant.as_app())
            .collect();
        let listed = apps
            .iter()
            .find(|app| app.request_id == request_id)
            .expect("the app appears in the list");
        assert!(
            listed.token.is_empty(),
            "the app list carried the app token"
        );
        assert!(!serde_json::to_string(&apps).unwrap().contains(&token));
        let rows = crate::db_backend::db_backend().grants().unwrap();
        assert!(rows.iter().any(|row| row.request_id == request_id));
        assert!(!format!("{rows:?}").contains(&token));

        assert!(opens(&token));
        let grants = Grants::global();
        grants.revoke(&grants.find(&request_id)).unwrap();
        assert!(!opens(&token));
    }

    // A removed app's token has no grant and opens no session (#396), and neither does a
    // token that never had one. MCP opens its sessions the same way.
    #[test]
    fn a_token_without_an_active_grant_opens_no_session() {
        setup();
        let token = crate::test_utils::granted_token(test_auth_info());
        assert!(opens(&token));

        let grants = Grants::global();
        let found = grants.find(&token);
        grants.revoke(&found).unwrap();
        grants.remove(&found).unwrap();
        assert!(!opens(&token));

        let (ungranted, _) = token::sign_token("no grant".to_string(), 3600, None).unwrap();
        assert!(!opens(&ungranted));
    }

    // #1399 (D11, D13, D14): a request names a managed agent. Its approval request goes to
    // that agent, the approver narrows it, and the grant acts as that agent with only the
    // approved capabilities.
    #[tokio::test]
    async fn a_request_for_a_managed_agent_mints_a_grant_on_it_with_the_approved_subset() {
        setup();
        let alice_email = crate::test_utils::managed_user("req-alice");
        let alice = crate::agent::AgentService::managed_agent_for_email(&alice_email).unwrap();
        let alice_did = crate::agent::did_for_context(&alice).unwrap();
        let mut events = get_global_pubsub().await.subscribe_events();

        let request_id = request_capability(test_auth_info(), alice.clone())
            .await
            .unwrap();
        assert_eq!(request_target(&request_id), Some(alice.clone().into()));
        let event = approval_request(&mut events, &request_id, Duration::from_secs(5))
            .await
            .expect("the approval request is published");
        assert_eq!(event.audience, Audience::Dids(vec![alice_did.clone()]));
        assert_eq!(event.capability, *AGENT_PERMIT_CAPABILITY);
        assert!(
            event.payload.to_string().contains(&alice_email),
            "the approver sees whose agent the request is for: {}",
            event.payload
        );

        let subset = vec![AGENT_READ_CAPABILITY.clone()];
        let code = permit_capability(AuthInfoExtended {
            request_id: request_id.clone(),
            auth: AuthInfo {
                capabilities: Some(subset.clone()),
                ..test_auth_info()
            },
        })
        .unwrap();
        let token = generate_capability_token(request_id.clone(), code)
            .await
            .unwrap()
            .expose_once();

        let grant = grant_of(&token);
        assert_eq!(grant.agent, alice);
        assert_eq!(grant.did, alice_did);
        assert_eq!(caps_text(&grant.caps), caps_text(&subset));
        assert_eq!(
            decode_jwt(token).unwrap().sub.as_deref(),
            Some(alice_did.as_str()),
            "the token names the agent it acts as"
        );
    }

    // D13: whatever the approver grants, a grant on a managed agent holds no capability its
    // user lacks. `*` narrows to the user's set; a capability outside it is dropped.
    #[test]
    fn a_grant_on_a_managed_agent_is_capped_at_its_users_capabilities() {
        let alice = AgentContext::managed("did:key:z6MkAlice".into());
        let user = get_user_default_capabilities();
        assert_eq!(
            caps_text(&grant_caps_for(
                &alice,
                std::slice::from_ref(&*ALL_CAPABILITY)
            )),
            caps_text(&user)
        );
        assert!(!capability_matches(&user, &AGENT_LOCK_CAPABILITY));
        assert_eq!(
            caps_text(&grant_caps_for(
                &alice,
                &[AGENT_LOCK_CAPABILITY.clone(), AGENT_READ_CAPABILITY.clone()]
            )),
            caps_text(std::slice::from_ref(&*AGENT_READ_CAPABILITY))
        );
        assert!(grant_caps_for(&alice, std::slice::from_ref(&*AGENT_LOCK_CAPABILITY)).is_empty());

        // The main agent holds every capability.
        assert_eq!(
            caps_text(&grant_caps_for(
                &AgentContext::main_agent(),
                std::slice::from_ref(&*ALL_CAPABILITY)
            )),
            caps_text(std::slice::from_ref(&*ALL_CAPABILITY))
        );
    }

    fn perspective_cap(pointers: &[&str], can: &[&str]) -> Capability {
        Capability {
            with: types::Resource {
                domain: PERSPECTIVE.into(),
                pointers: pointers.iter().map(|p| p.to_string()).collect(),
            },
            can: can.iter().map(|c| c.to_string()).collect(),
        }
    }

    // A user holds each perspective action as its own capability on `*`, so no single one
    // covers several actions on a perspective, or `*` actions on it. The approval keeps the
    // actions the user holds instead of dropping the capability.
    #[test]
    fn an_approval_of_several_actions_keeps_those_the_agent_holds() {
        let alice = AgentContext::managed("did:key:x".into());
        let read_update = perspective_cap(&["p1"], &[READ, UPDATE]);
        let caps = grant_caps_for(&alice, std::slice::from_ref(&read_update));
        assert!(!caps.is_empty());
        for action in [READ, UPDATE] {
            assert!(capability_matches(
                &caps,
                &perspective_cap(&["p1"], &[action])
            ));
        }
        assert!(!capability_matches(
            &caps,
            &perspective_cap(&["p2"], &[READ])
        ));

        let all_on_p1 = grant_caps_for(&alice, &[perspective_cap(&["p1"], &[WILD_CARD])]);
        for action in [READ, UPDATE, DELETE, SUBSCRIBE] {
            assert!(
                capability_matches(&all_on_p1, &perspective_cap(&["p1"], &[action])),
                "{action}"
            );
        }
        assert!(!capability_matches(
            &all_on_p1,
            &perspective_cap(&["p2"], &[READ])
        ));
        for cap in &all_on_p1 {
            assert_eq!(cap.with.domain, PERSPECTIVE);
            assert_eq!(cap.with.pointers, vec!["p1".to_string()]);
        }

        // The split grants nothing the approver lacks: one that holds only READ cannot pass
        // UPDATE on.
        let reader = [perspective_query_capability(vec![WILD_CARD.into()])];
        let caps = caps_within(&reader, &[read_update]);
        assert!(capability_matches(
            &caps,
            &perspective_cap(&["p1"], &[READ])
        ));
        assert!(!capability_matches(
            &caps,
            &perspective_cap(&["p1"], &[UPDATE])
        ));
        assert!(caps_within(&reader, &[perspective_cap(&["p1"], &[UPDATE])]).is_empty());
        assert!(caps_within(&reader, std::slice::from_ref(&*AGENT_READ_CAPABILITY)).is_empty());
        let caps = caps_within(&reader, std::slice::from_ref(&*ALL_CAPABILITY));
        assert_eq!(caps_text(&caps), caps_text(&reader));
    }

    /// `capability_matches_any_pointer` admits the capability on any pointer it names (what
    /// `Guard::CapAnyPointer` checks), and `pointers_covered` hands the handler the pointers
    /// it narrows the list by: `None` for `*`, else the named pointers' union.
    #[test]
    fn a_capability_on_any_pointer_covers_a_list_and_names_its_entries() {
        let expected = || perspective_cap(&[WILD_CARD], &[READ]);

        // One pointer admits; none and another domain refuse.
        assert!(capability_matches_any_pointer(
            &[perspective_cap(&["a"], &[READ])],
            &expected()
        ));
        assert!(!capability_matches_any_pointer(
            &[perspective_cap(&[], &[READ])],
            &expected()
        ));
        assert!(!capability_matches_any_pointer(
            std::slice::from_ref(&*AGENT_READ_CAPABILITY),
            &expected()
        ));
        // `*` in pointers, in the domain or in `can` admits as `capability_matches` does.
        assert!(capability_matches_any_pointer(
            &[perspective_cap(&[WILD_CARD], &[READ])],
            &expected()
        ));
        assert!(capability_matches_any_pointer(
            std::slice::from_ref(&*ALL_CAPABILITY),
            &expected()
        ));
        // Every action the expected capability names must be held.
        assert!(!capability_matches_any_pointer(
            &[perspective_cap(&["a"], &[READ])],
            &perspective_cap(&[WILD_CARD], &[READ, UPDATE])
        ));

        // The pointers the caller may read: a set, or every one (`None`) under `*`.
        let caps = [
            perspective_cap(&["a"], &[READ]),
            perspective_cap(&["b"], &[READ, UPDATE]),
            perspective_cap(&["c"], &[UPDATE]),
            AGENT_READ_CAPABILITY.clone(),
        ];
        assert_eq!(
            pointers_covered(&caps, PERSPECTIVE, READ),
            Some(["a".to_string(), "b".to_string()].into())
        );
        assert_eq!(
            pointers_covered(&caps, PERSPECTIVE, UPDATE),
            Some(["b".to_string(), "c".to_string()].into())
        );
        assert_eq!(
            pointers_covered(&[perspective_cap(&[WILD_CARD], &[READ])], PERSPECTIVE, READ),
            None
        );
        assert_eq!(
            pointers_covered(std::slice::from_ref(&*ALL_CAPABILITY), PERSPECTIVE, READ),
            None
        );
        assert_eq!(
            pointers_covered(
                std::slice::from_ref(&*AGENT_READ_CAPABILITY),
                PERSPECTIVE,
                READ
            ),
            Some(std::collections::BTreeSet::new())
        );
    }

    #[tokio::test]
    async fn redeeming_caps_a_wider_approval_at_the_managed_agents_capabilities() {
        setup();
        let alice = crate::agent::AgentService::managed_agent_for_email(
            &crate::test_utils::managed_user("cap-alice"),
        )
        .unwrap();
        let request_id = request_capability(test_auth_info(), alice.clone())
            .await
            .unwrap();
        let code = permit_capability(AuthInfoExtended {
            request_id: request_id.clone(),
            auth: test_auth_info(),
        })
        .unwrap();
        let token = generate_capability_token(request_id, code)
            .await
            .unwrap()
            .expose_once();
        let grant = grant_of(&token);
        assert_eq!(grant.agent, alice);
        assert_eq!(
            caps_text(&grant.caps),
            caps_text(&get_user_default_capabilities()),
            "ALL narrows to the user's capabilities"
        );
    }

    // An app's name and domain are whatever the requester declares, so they grant nothing:
    // whatever app a request claims to be, for the main agent or a managed one, the owner is
    // asked, and neither the empty code nor a guess redeems it. Only the owner's code does.
    #[tokio::test]
    async fn no_app_name_skips_the_owners_approval() {
        setup();
        let alice = crate::agent::AgentService::managed_agent_for_email(
            &crate::test_utils::managed_user("claim-alice"),
        )
        .unwrap();
        let mut events = get_global_pubsub().await.subscribe_events();

        for target in [AgentContext::main_agent(), alice] {
            for (name, app_domain) in [
                ("ADAM Launcher", Some("localhost".to_string())),
                ("Flux", Some("app.flux.social".to_string())),
                ("Any app", None),
            ] {
                let auth = AuthInfo {
                    app_name: name.into(),
                    app_domain,
                    ..test_auth_info()
                };
                let request_id = request_capability(auth.clone(), target.clone())
                    .await
                    .unwrap();
                assert!(
                    approval_request(&mut events, &request_id, Duration::from_secs(5))
                        .await
                        .is_some(),
                    "{name}: the owner is asked"
                );
                assert!(
                    !PendingRequests::global().is_approved(&request_id),
                    "{name}: a request is never approved at the request"
                );
                for code in ["", "000000"] {
                    assert_eq!(
                        generate_capability_token(request_id.clone(), code.to_string())
                            .await
                            .unwrap_err(),
                        "Can't find permitted request",
                        "{name}: {code:?} redeems nothing"
                    );
                }

                let code = permit_capability(AuthInfoExtended {
                    request_id: request_id.clone(),
                    auth,
                })
                .unwrap();
                assert_eq!(
                    generate_capability_token(request_id.clone(), String::new())
                        .await
                        .unwrap_err(),
                    "Can't find permitted request",
                    "{name}: the empty code does not redeem an approved request"
                );
                let token = generate_capability_token(request_id, code)
                    .await
                    .expect("the owner's code redeems")
                    .expose_once();
                assert_eq!(grant_of(&token).agent, target);
            }
        }
    }

    #[test]
    fn a_request_names_its_agent_by_email_or_did() {
        setup();
        let main: RequestTarget = AgentContext::main_agent().into();
        assert_eq!(requested_agent(None).unwrap(), main);
        assert_eq!(requested_agent(Some(" ")).unwrap(), main);
        assert_eq!(requested_agent(Some(&crate::agent::did())).unwrap(), main);
        let email = crate::test_utils::managed_user("named");
        let alice = crate::agent::AgentService::managed_agent_for_email(&email).unwrap();
        assert_eq!(
            requested_agent(Some(&format!(" {} ", email.to_uppercase()))).unwrap(),
            alice.clone().into()
        );
        let did = crate::agent::did_for_context(&alice).unwrap();
        assert_eq!(requested_agent(Some(&did)).unwrap(), alice.into());
        assert!(requested_agent(Some("did:key:z6MkNoSuchAgent")).is_err());
        // An email without a user is taken, as one for nobody: the answer does not say
        // whether the email has an account.
        let users = || crate::db_backend::db_backend().list_users().unwrap().len();
        let before = users();
        assert_eq!(
            requested_agent(Some("nobody-here@example.org")).unwrap(),
            RequestTarget::NoAgent
        );
        // Resolving the email writes nothing: anyone may request (D15).
        assert_eq!(users(), before);
    }
}
