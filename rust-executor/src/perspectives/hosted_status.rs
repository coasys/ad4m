//! Telepresence status of the agents this executor hosts, per neighbourhood.
//!
//! All users of a multi-user executor who join one neighbourhood share the
//! node's single link-language instance, and a link language holds one online
//! status per node. Without this module the last user to set a status
//! overwrites everyone else's, and co-located users see each other with an
//! empty status (the link language never reports its own node).
//!
//! This module keeps each hosted agent's own signed status:
//!
//! - Co-located users read each other's status from here
//!   ([`status_of`], used by `PerspectiveInstance::online_agents`).
//! - Remote nodes get every hosted agent's status in the one status the link
//!   language publishes: a bundle whose links each carry one agent's signed
//!   status ([`to_publish`]). The receiving executor unpacks it into one
//!   `OnlineAgent` per agent ([`unpack`]). It keeps a bundled status only if
//!   the signature verifies against the status's own author, so the publishing
//!   node cannot speak for an agent it does not hold a signature from.
//!
//! ```text
//!   node X (Alice, Bob)                              node Y (Carol)
//!   Alice: set_online_status ─┐
//!   Bob:   set_online_status ─┼─► statuses[nh] = {Alice, Bob}
//!                             └─► link language ── bundle{Alice, Bob} ──► unpack ─► [Alice, Bob]
//!   Bob:   online_agents ◄── statuses[nh][Alice]
//! ```
//!
//! A node whose only status is its main agent's publishes that status
//! unchanged, so a single-user executor looks the same to every peer as
//! before. The store is in memory: after a restart, agents announce again.

use crate::agent::{create_signed_expression, AgentContext};
use crate::types::domain::Perspective;
use crate::types::{
    DecoratedLinkExpression, Link, LinkExpression, LinkStatus, OnlineAgent, PerspectiveExpression,
};
use ad4m_literal::{Literal, LiteralValue};
use anyhow::Error as AnyError;
use std::collections::HashMap;
use std::sync::Mutex;

/// Predicate of a bundle link. Source: the hosted agent's DID. Target: a
/// `literal:json:` of that agent's signed status.
pub const HOSTED_STATUS_PREDICATE: &str = "ad4m://telepresence/hosted-agent-status";

lazy_static! {
    /// Neighbourhood URL → agent DID → that agent's latest signed status.
    static ref STATUSES: Mutex<HashMap<String, HashMap<String, PerspectiveExpression>>> =
        Mutex::new(HashMap::new());
}

/// Record `status` as its author's status in `neighbourhood`. A status with no
/// links clears it.
pub fn record(neighbourhood: &str, status: &PerspectiveExpression) {
    let mut statuses = STATUSES.lock().expect("hosted status lock poisoned");
    let by_agent = statuses.entry(neighbourhood.to_string()).or_default();
    if status.data.links.is_empty() {
        by_agent.remove(&status.author);
    } else {
        by_agent.insert(status.author.clone(), status.clone());
    }
}

/// The status `did` last set in `neighbourhood` on this executor.
pub fn status_of(neighbourhood: &str, did: &str) -> Option<PerspectiveExpression> {
    STATUSES
        .lock()
        .expect("hosted status lock poisoned")
        .get(neighbourhood)
        .and_then(|by_agent| by_agent.get(did))
        .cloned()
}

/// The status the link language should publish for this node after `latest`
/// was recorded. `is_current(did)` says whether a hosted agent still counts as
/// online; `latest`'s author always does, because it just made a request.
///
/// - No status left: `latest` itself (it has no links, so it clears the node's
///   status).
/// - Only the main agent's status: that status, unchanged.
/// - Otherwise: a bundle, signed by `signer`, with one link per agent.
pub fn to_publish(
    neighbourhood: &str,
    latest: &PerspectiveExpression,
    main_agent_did: &str,
    is_current: impl Fn(&str) -> bool,
    signer: &AgentContext,
) -> Result<PerspectiveExpression, AnyError> {
    let mut current: Vec<PerspectiveExpression> = STATUSES
        .lock()
        .expect("hosted status lock poisoned")
        .get(neighbourhood)
        .map(|by_agent| {
            by_agent
                .values()
                .filter(|s| s.author == latest.author || is_current(&s.author))
                .cloned()
                .collect()
        })
        .unwrap_or_default();
    // Stable order, so the same set of statuses publishes the same bundle.
    current.sort_by(|a, b| a.author.cmp(&b.author));

    match current.as_slice() {
        [] => Ok(latest.clone()),
        [only] if only.author == main_agent_did => Ok(only.clone()),
        _ => bundle(&current, signer),
    }
}

fn bundle(
    statuses: &[PerspectiveExpression],
    signer: &AgentContext,
) -> Result<PerspectiveExpression, AnyError> {
    let mut links = Vec::with_capacity(statuses.len());
    for status in statuses {
        let link = Link {
            source: status.author.clone(),
            predicate: Some(HOSTED_STATUS_PREDICATE.to_string()),
            target: Literal::from_json(serde_json::to_value(status)?).to_url()?,
        };
        let signed = LinkExpression::from(create_signed_expression(link, signer)?);
        links.push(DecoratedLinkExpression::from((signed, LinkStatus::Shared)));
    }
    PerspectiveExpression::signed(Perspective { links }, signer)
}

/// One `OnlineAgent` per agent a remote node reported, with every status's
/// signatures checked.
///
/// A node's status that is a bundle becomes one entry per bundled status whose
/// signature verifies against its own author; the node's own entry is dropped
/// (its DID is whichever agent the link language happens to name for the
/// node). Any other status passes through, as before. The first entry for a
/// DID wins.
pub fn unpack(agents: Vec<OnlineAgent>) -> Vec<OnlineAgent> {
    let mut out: Vec<OnlineAgent> = Vec::new();
    let push = |agent: OnlineAgent, out: &mut Vec<OnlineAgent>| {
        if !out.iter().any(|a| a.did == agent.did) {
            out.push(agent);
        }
    };
    for mut agent in agents {
        let bundled: Vec<&DecoratedLinkExpression> = agent
            .status
            .data
            .links
            .iter()
            .filter(|l| l.data.predicate.as_deref() == Some(HOSTED_STATUS_PREDICATE))
            .collect();
        if bundled.is_empty() {
            agent.status.verify_signatures();
            push(agent, &mut out);
            continue;
        }
        for link in bundled {
            let Some(mut status) = bundled_status(&link.data.target) else {
                log::warn!(
                    "hosted_status: unreadable bundled status for {} — skipped",
                    link.data.source
                );
                continue;
            };
            // Judged as signed: `verify_signatures` writes verdicts into the links.
            let shown = is_shown(&status);
            status.verify_signatures();
            if !shown {
                log::warn!(
                    "hosted_status: bundled status for {} does not verify — skipped",
                    status.author
                );
                continue;
            }
            push(
                OnlineAgent {
                    did: status.author.clone(),
                    status,
                },
                &mut out,
            );
        }
    }
    out
}

/// Whether a bundled status is shown: its signature holds under its author's key and no log
/// rules the key out. A status by a tenant whose person's log this node has not read yet
/// (`CantCheck`) is shown, as every display read shows it ([`LinkVerdict::shown`]); only
/// `proof.valid` stays `false` until the log is known. Presence is a display read: a status
/// that only counts as `Valid` once the receiver holds the author's log would hide every
/// tenant of another node. The status is judged on its plain envelope
/// ([`PerspectiveExpression::envelope`]), the bytes its author signed, so the verdicts
/// `verify_signatures` writes into its links do not enter it.
fn is_shown(status: &PerspectiveExpression) -> bool {
    if status.author.is_empty() {
        return false;
    }
    crate::identity::check_signed(&status.envelope())
        .verdict
        .shown()
}

fn bundled_status(target: &str) -> Option<PerspectiveExpression> {
    match Literal::from_url(target.to_string()).ok()?.get().ok()? {
        LiteralValue::Json(json) => serde_json::from_value(json).ok(),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::did_for_context;
    use crate::test_utils::{setup_agent, setup_wallet};
    use std::sync::OnceLock;

    static SETUP: OnceLock<()> = OnceLock::new();

    fn ensure_setup() {
        SETUP.get_or_init(|| {
            setup_wallet();
            setup_agent();
        });
    }

    fn user(email: &str) -> (AgentContext, String) {
        let did = crate::test_utils::create_test_user(email);
        (AgentContext::managed(did.clone()), did)
    }

    fn status(
        ctx: &AgentContext,
        did: &str,
        predicate: &str,
        target: &str,
    ) -> PerspectiveExpression {
        let link = Link {
            source: did.to_string(),
            predicate: Some(predicate.to_string()),
            target: target.to_string(),
        };
        let signed = LinkExpression::from(create_signed_expression(link, ctx).unwrap());
        let links = vec![DecoratedLinkExpression::from((signed, LinkStatus::Shared))];
        PerspectiveExpression::signed(Perspective { links }, ctx).unwrap()
    }

    fn empty(ctx: &AgentContext) -> PerspectiveExpression {
        PerspectiveExpression::signed(Perspective { links: vec![] }, ctx).unwrap()
    }

    /// What a remote node reads: the link language names the node by one DID.
    fn as_remote(node_did: &str, published: PerspectiveExpression) -> Vec<OnlineAgent> {
        // Through JSON, as the status travels.
        let json = serde_json::to_string(&published).unwrap();
        vec![OnlineAgent {
            did: node_did.to_string(),
            status: serde_json::from_str(&json).unwrap(),
        }]
    }

    fn targets(agent: &OnlineAgent) -> Vec<String> {
        agent
            .status
            .data
            .links
            .iter()
            .map(|l| l.data.target.clone())
            .collect()
    }

    #[test]
    fn two_hosted_users_both_reach_a_remote_node_and_each_other() {
        ensure_setup();
        let nh = "neighbourhood://hosted-two-users";
        let (alice_ctx, alice) = user("alice@hosted-status");
        let (bob_ctx, bob) = user("bob@hosted-status");
        let main = did_for_context(&AgentContext::main_agent()).unwrap();

        let alice_status = status(&alice_ctx, &alice, "ad4m://session/in-call", "room-1");
        record(nh, &alice_status);
        let bob_status = status(&bob_ctx, &bob, "ad4m://session/in-call", "room-1");
        record(nh, &bob_status);
        let published = to_publish(nh, &bob_status, &main, |_| true, &bob_ctx).unwrap();

        // Co-located: each reads the other's own status.
        assert_eq!(status_of(nh, &alice).map(|s| s.author), Some(alice.clone()));
        assert_eq!(status_of(nh, &bob).map(|s| s.author), Some(bob.clone()));

        // Remote: the node shows up as both users, each with a verified status,
        // not as the last writer.
        let seen = unpack(as_remote(&alice, published));
        let mut dids: Vec<&str> = seen.iter().map(|a| a.did.as_str()).collect();
        dids.sort();
        let mut expected = vec![alice.as_str(), bob.as_str()];
        expected.sort();
        assert_eq!(dids, expected);
        for agent in &seen {
            assert_eq!(agent.status.proof.valid, Some(true), "{}", agent.did);
            assert_eq!(targets(agent), vec!["room-1".to_string()]);
        }

        // Clearing one status removes only that agent from what is published.
        let cleared = empty(&alice_ctx);
        record(nh, &cleared);
        let published = to_publish(nh, &cleared, &main, |_| true, &alice_ctx).unwrap();
        let seen = unpack(as_remote(&alice, published));
        assert_eq!(
            seen.iter().map(|a| a.did.clone()).collect::<Vec<_>>(),
            vec![bob.clone()]
        );
        assert!(status_of(nh, &alice).is_none());
    }

    /// A remote node has not read the log of a tenant's person yet (`CantCheck`): the tenant
    /// still shows in the call. Only a status whose signature fails drops out.
    #[test]
    fn a_bundled_status_whose_signer_the_node_cannot_check_yet_is_shown() {
        ensure_setup();
        let nh = "neighbourhood://hosted-cant-check";
        let (alice_ctx, alice) = user("alice@hosted-cant-check");
        let main = did_for_context(&AgentContext::main_agent()).unwrap();

        let alice_status = status(&alice_ctx, &alice, "ad4m://session/in-call", "room-1");
        record(nh, &alice_status);
        let published = to_publish(nh, &alice_status, &main, |_| true, &alice_ctx).unwrap();
        let key = crate::identity::resolver::multikey_of(&alice).unwrap();
        crate::identity::cache::global_key_map().note_pending(key);

        let seen = unpack(as_remote(&alice, published));
        assert_eq!(
            seen.iter().map(|a| a.did.clone()).collect::<Vec<_>>(),
            vec![alice.clone()]
        );
        assert_eq!(targets(&seen[0]), vec!["room-1".to_string()]);
    }

    #[test]
    fn a_bundled_status_that_does_not_verify_is_dropped() {
        ensure_setup();
        let nh = "neighbourhood://hosted-forged";
        let (alice_ctx, alice) = user("alice@hosted-forged");
        let (bob_ctx, bob) = user("bob@hosted-forged");
        let main = did_for_context(&AgentContext::main_agent()).unwrap();

        // Alice's genuine status, and one claiming to be Bob's that Alice signed.
        let genuine = status(&alice_ctx, &alice, "ad4m://session/in-call", "room-1");
        let mut forged = status(&alice_ctx, &alice, "ad4m://session/in-call", "room-1");
        forged.author = bob.clone();
        record(nh, &genuine);
        record(nh, &forged);
        let published = to_publish(nh, &genuine, &main, |_| true, &bob_ctx).unwrap();

        let seen = unpack(as_remote(&main, published));
        assert_eq!(
            seen.iter().map(|a| a.did.clone()).collect::<Vec<_>>(),
            vec![alice]
        );
    }

    #[test]
    fn main_agent_alone_publishes_its_status_unchanged() {
        ensure_setup();
        let nh = "neighbourhood://hosted-main-only";
        let main_ctx = AgentContext::main_agent();
        let main = did_for_context(&main_ctx).unwrap();

        let own = status(&main_ctx, &main, "ad4m://app/mood", "literal:string:ok");
        record(nh, &own);
        let published = to_publish(nh, &own, &main, |_| true, &main_ctx).unwrap();
        assert_eq!(published.proof.signature, own.proof.signature);

        // A remote node reads it as before: the node's own entry, verified.
        let seen = unpack(as_remote(&main, published));
        assert_eq!(seen.len(), 1);
        assert_eq!(seen[0].did, main);
        assert_eq!(seen[0].status.proof.valid, Some(true));
    }

    /// The link language reports an agent that never set a status with
    /// `status: null`; that must not fail the whole list.
    #[test]
    fn an_agent_without_a_status_reads_as_empty() {
        let agents: Vec<OnlineAgent> =
            serde_json::from_str(r#"[{"did":"did:key:no-status","status":null}]"#).unwrap();
        let seen = unpack(agents);
        assert_eq!(seen.len(), 1);
        assert_eq!(seen[0].did, "did:key:no-status");
        assert!(seen[0].status.data.links.is_empty());
    }

    #[test]
    fn a_hosted_agent_no_longer_current_is_left_out() {
        ensure_setup();
        let nh = "neighbourhood://hosted-stale";
        let (alice_ctx, alice) = user("alice@hosted-stale");
        let (bob_ctx, bob) = user("bob@hosted-stale");
        let main = did_for_context(&AgentContext::main_agent()).unwrap();

        record(
            nh,
            &status(&alice_ctx, &alice, "ad4m://session/in-call", "room-1"),
        );
        let bob_status = status(&bob_ctx, &bob, "ad4m://session/in-call", "room-1");
        record(nh, &bob_status);
        // Alice went quiet; Bob is the one publishing, so he always counts.
        let published = to_publish(nh, &bob_status, &main, |did| did != alice, &bob_ctx).unwrap();
        let seen = unpack(as_remote(&main, published));
        assert_eq!(
            seen.iter().map(|a| a.did.clone()).collect::<Vec<_>>(),
            vec![bob]
        );
    }

    /// A managed key, the kind `host.join` makes for a guest. No `users` row.
    fn guest(label: &str) -> (AgentContext, String) {
        ensure_setup();
        let did = crate::agent::AgentService::create_managed_agent_key(Some(label))
            .unwrap_or_else(|e| panic!("managed key {label}: {e}"));
        (AgentContext::managed(did.clone()), did)
    }

    /// `HostEnv::make_account`: a `users` row for the device DID, no email, no password.
    /// `last_seen` stays NULL until something writes it.
    fn guest_account(did: &str) {
        let db = crate::db_backend::db_backend();
        if db.get_user_by_did(did).expect("read users").is_none() {
            db.add_user(did, None, None).expect("users row");
        }
    }

    fn stored_last_seen(did: &str) -> Option<i64> {
        crate::db_backend::db_backend()
            .get_user_by_did(did)
            .expect("read users")
            .and_then(|user| user.last_seen)
    }

    fn sorted(mut dids: Vec<String>) -> Vec<String> {
        dids.sort();
        dids
    }

    /// What a peer reads after a publish. `is_current` is the closure in
    /// `PerspectiveInstance::set_online_status`: the main agent, or a `users` row
    /// `presence::is_online` accepts at `now` (`recently_active_users`).
    /// Returns the bundled link sources and the DIDs `unpack` keeps.
    fn publish_at(
        nh: &str,
        latest: &PerspectiveExpression,
        signer: &AgentContext,
        now: i64,
    ) -> (Vec<String>, Vec<String>) {
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        let active: Vec<String> = crate::db_backend::db_backend()
            .list_users()
            .unwrap_or_default()
            .into_iter()
            .filter(|user| crate::presence::is_online(user.last_seen, now))
            .map(|user| user.did)
            .collect();
        let published = to_publish(
            nh,
            latest,
            &main,
            |did| did == main.as_str() || active.iter().any(|user| user.as_str() == did),
            signer,
        )
        .unwrap();
        let bundled = sorted(
            published
                .data
                .links
                .iter()
                .map(|link| link.data.source.clone())
                .collect(),
        );
        let seen = sorted(
            unpack(as_remote(&main, published))
                .into_iter()
                .map(|agent| agent.did)
                .collect(),
        );
        (bundled, seen)
    }

    /// Guest A records a status and has a `users` row whose `last_seen` was never
    /// written. A few seconds later B publishes. A must still be in the bundle:
    /// A set a status and nobody cleared it.
    #[test]
    fn a_guest_without_a_fresh_last_seen_is_dropped_when_another_user_publishes() {
        let (guest_ctx, guest_did) = guest("guest-no-fresh-last-seen");
        let (owner_ctx, owner_did) = guest("owner-publishes-over-stale-guest");
        guest_account(&guest_did);
        assert_eq!(stored_last_seen(&guest_did), None);
        let nh = "neighbourhood://guest-no-fresh-last-seen";
        let now = 1_700_000_000_i64;

        let guest_status = status(&guest_ctx, &guest_did, "ad4m://session/in-call", "room-1");
        record(nh, &guest_status);
        let (bundled, seen) = publish_at(nh, &guest_status, &guest_ctx, now);
        assert_eq!(
            seen,
            vec![guest_did.clone()],
            "the guest's own publish includes them; bundle sources {bundled:?}"
        );

        let owner_status = status(&owner_ctx, &owner_did, "ad4m://session/in-call", "room-1");
        record(nh, &owner_status);
        let (bundled, seen) = publish_at(nh, &owner_status, &owner_ctx, now + 3);
        assert_eq!(
            seen,
            sorted(vec![guest_did.clone(), owner_did.clone()]),
            "guest last_seen={:?}; bundle sources {bundled:?}; B published 3s later",
            stored_last_seen(&guest_did)
        );
    }

    /// The RPC that sets the status writes `last_seen` first (`track_last_seen` on
    /// dispatch). B then publishes every few seconds. The guest stays.
    #[tokio::test]
    async fn a_guest_who_set_status_once_stays_when_another_user_publishes_seconds_later() {
        let (guest_ctx, guest_did) = guest("guest-set-status-once");
        let (owner_ctx, owner_did) = guest("owner-heartbeat");
        guest_account(&guest_did);
        let nh = "neighbourhood://guest-set-status-once";
        crate::agent::capabilities::track_last_seen_at(&guest_did, chrono::Utc::now().timestamp())
            .await;
        let seen_at = stored_last_seen(&guest_did).expect("the status request wrote last_seen");
        record(
            nh,
            &status(&guest_ctx, &guest_did, "ad4m://session/in-call", "room-1"),
        );
        let expected = sorted(vec![guest_did.clone(), owner_did.clone()]);
        for seconds in [3_i64, 6, 9] {
            let owner_status = status(&owner_ctx, &owner_did, "ad4m://session/in-call", "room-1");
            record(nh, &owner_status);
            let (bundled, seen) = publish_at(nh, &owner_status, &owner_ctx, seen_at + seconds);
            assert_eq!(
                seen, expected,
                "after {seconds}s, bundle sources {bundled:?}"
            );
        }
    }

    #[test]
    fn a_guest_with_a_fresh_last_seen_stays_when_another_user_publishes() {
        let (guest_ctx, guest_did) = guest("guest-fresh-last-seen");
        let (owner_ctx, owner_did) = guest("owner-over-fresh-guest");
        guest_account(&guest_did);
        crate::db_backend::db_backend()
            .update_agent_last_seen(&guest_did)
            .unwrap();
        let seen_at = stored_last_seen(&guest_did).expect("fresh last_seen");
        let nh = "neighbourhood://guest-fresh-last-seen";
        record(
            nh,
            &status(&guest_ctx, &guest_did, "ad4m://session/in-call", "room-1"),
        );
        let owner_status = status(&owner_ctx, &owner_did, "ad4m://session/in-call", "room-1");
        record(nh, &owner_status);
        let (bundled, seen) = publish_at(nh, &owner_status, &owner_ctx, seen_at + 5);
        assert_eq!(
            seen,
            sorted(vec![guest_did, owner_did]),
            "bundle sources {bundled:?}"
        );
    }

    #[test]
    fn a_guest_with_no_users_row_is_dropped_when_another_user_publishes() {
        let (guest_ctx, guest_did) = guest("guest-no-users-row");
        let (owner_ctx, owner_did) = guest("owner-over-guest-without-row");
        assert!(crate::db_backend::db_backend()
            .get_user_by_did(&guest_did)
            .expect("read users")
            .is_none());
        let nh = "neighbourhood://guest-no-users-row";
        let now = 1_700_000_000_i64;
        record(
            nh,
            &status(&guest_ctx, &guest_did, "ad4m://session/in-call", "room-1"),
        );
        let owner_status = status(&owner_ctx, &owner_did, "ad4m://session/in-call", "room-1");
        record(nh, &owner_status);
        let (bundled, seen) = publish_at(nh, &owner_status, &owner_ctx, now + 3);
        assert_eq!(
            bundled,
            vec![owner_did.clone()],
            "the publish filter drops the guest before unpack"
        );
        assert_eq!(seen, vec![owner_did]);
    }

    /// `presence::is_online` at an injected `now`: the window boundary is inclusive,
    /// one second past it the next publish leaves the guest out.
    #[test]
    fn a_guest_idle_past_the_online_window_is_dropped_when_another_user_publishes() {
        let (guest_ctx, guest_did) = guest("guest-idle-past-window");
        let (owner_ctx, owner_did) = guest("owner-over-idle-guest");
        guest_account(&guest_did);
        crate::db_backend::db_backend()
            .update_agent_last_seen(&guest_did)
            .unwrap();
        let seen_at = stored_last_seen(&guest_did).expect("last_seen");
        let window = crate::presence::MANAGED_USER_ONLINE_WINDOW_S;
        let nh = "neighbourhood://guest-idle-past-window";
        record(
            nh,
            &status(&guest_ctx, &guest_did, "ad4m://session/in-call", "room-1"),
        );
        let owner_status = status(&owner_ctx, &owner_did, "ad4m://session/in-call", "room-1");
        record(nh, &owner_status);
        let expected = sorted(vec![guest_did.clone(), owner_did.clone()]);
        let (_bundled, at_boundary) = publish_at(nh, &owner_status, &owner_ctx, seen_at + window);
        assert_eq!(at_boundary, expected, "the 600s boundary is inclusive");
        let (bundled, past) = publish_at(nh, &owner_status, &owner_ctx, seen_at + window + 1);
        assert_eq!(
            bundled,
            vec![owner_did.clone()],
            "past the window the filter drops the guest"
        );
        assert_eq!(past, vec![owner_did]);
    }

    /// A new session calls `track_last_seen_at` on connect. At 2 and 3 minutes that
    /// write is inside the throttle, so `last_seen` stays, and the status store is
    /// untouched. Past the throttle a write is due; `last_seen` stays set and the
    /// status stays. Nothing clears either.
    #[tokio::test]
    async fn a_reconnect_every_two_or_three_minutes_does_not_reset_status_or_last_seen() {
        let (guest_ctx, guest_did) = guest("guest-reconnect");
        guest_account(&guest_did);
        crate::db_backend::db_backend()
            .update_agent_last_seen(&guest_did)
            .unwrap();
        let seen_at = stored_last_seen(&guest_did).expect("last_seen");
        let nh = "neighbourhood://guest-reconnect";
        let guest_status = status(&guest_ctx, &guest_did, "ad4m://session/in-call", "room-1");
        record(nh, &guest_status);
        let signature = status_of(nh, &guest_did).unwrap().proof.signature.clone();

        for gap in [120_i64, 180] {
            crate::agent::capabilities::track_last_seen_at(&guest_did, seen_at + gap).await;
            assert_eq!(
                stored_last_seen(&guest_did),
                Some(seen_at),
                "a reconnect at {gap}s does not rewrite last_seen"
            );
            let still = status_of(nh, &guest_did).expect("status still recorded");
            assert_eq!(still.proof.signature, signature);
            assert_eq!(still.author, guest_did);
        }

        let throttle = crate::presence::LAST_SEEN_WRITE_THROTTLE_S;
        crate::agent::capabilities::track_last_seen_at(&guest_did, seen_at + throttle + 1).await;
        let after = stored_last_seen(&guest_did);
        assert!(
            after.is_some() && after.unwrap() >= seen_at,
            "past the throttle last_seen is still set, got {after:?}"
        );
        assert_eq!(
            status_of(nh, &guest_did).unwrap().proof.signature,
            signature,
            "the later write does not clear the status"
        );
    }

    /// `make_account` stores no email. `track_last_seen` looks the agent up by DID.
    #[tokio::test]
    async fn track_last_seen_writes_a_guest_account_that_has_no_email() {
        let (_ctx, guest_did) = guest("guest-no-email");
        guest_account(&guest_did);
        let user = crate::db_backend::db_backend()
            .get_user_by_did(&guest_did)
            .expect("read users")
            .expect("row");
        assert_eq!(user.email, None);
        assert_eq!(user.last_seen, None);
        let now = chrono::Utc::now().timestamp();
        crate::agent::capabilities::track_last_seen_at(&guest_did, now).await;
        let stored = stored_last_seen(&guest_did);
        assert!(
            stored.is_some_and(|seen| (seen - now).abs() <= 10),
            "get_user_by_did found the guest; last_seen={stored:?}"
        );
    }

    #[tokio::test]
    async fn track_last_seen_writes_nothing_when_the_guest_has_no_users_row() {
        let (_ctx, guest_did) = guest("guest-track-without-row");
        let now = chrono::Utc::now().timestamp();
        crate::agent::capabilities::track_last_seen_at(&guest_did, now).await;
        assert!(crate::db_backend::db_backend()
            .get_user_by_did(&guest_did)
            .expect("read users")
            .is_none());
    }
}
