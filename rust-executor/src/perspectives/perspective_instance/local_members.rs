//! Whether every member of a neighbourhood is an agent that this executor
//! hosts. Then local delivery reaches every member, and a broadcast needs
//! no link-language send.
//!
//! The check asks the link language for the members, so the broadcast path
//! does not wait on it: the drain task of the broadcasts runs it
//! ([`check`]), and the verdict stays for [`VERDICT_TTL`]. A member that
//! this executor does not host ends a verdict of "every member local" at
//! once ([`saw_member`]). A member stays a member, so after that the
//! verdict stays "not local", also for a check that was running when the
//! member showed up.

use std::collections::{HashMap, HashSet};
use std::sync::Mutex;
use std::time::Duration;

use anyhow::{anyhow, Error as AnyError};
use lazy_static::lazy_static;
// tokio's clock, so that a paused test clock ages the verdict.
use tokio::time::Instant;

use super::PerspectiveInstance;
use crate::agent::{did_for_context, AgentContext};
use crate::languages::capability::Capability;

/// How long a verdict of a check holds before the next broadcast checks
/// again. A member that joined meanwhile and did not signal yet gets no
/// remote send for up to this long.
pub(crate) const VERDICT_TTL: Duration = Duration::from_secs(60);

/// How long a check waits on the link language. Past it the check fails and
/// changes nothing: the broadcasts go out remotely.
pub(crate) const CHECK_TIMEOUT: Duration = Duration::from_secs(2);

/// What this executor knows about the members of one neighbourhood.
#[derive(Default)]
struct Members {
    /// The members that [`saw_member`] saw, so that a member seen before
    /// costs one lookup.
    seen: HashSet<String>,
    /// A member that this executor does not host was seen.
    remote: bool,
    /// The verdict of the last check, and when it was made.
    verdict: Option<(bool, Instant)>,
}

impl Members {
    fn fresh_verdict(&self) -> Option<bool> {
        self.verdict
            .filter(|(_, at)| at.elapsed() < VERDICT_TTL)
            .map(|(local, _)| local)
    }
}

lazy_static! {
    static ref MEMBERS: Mutex<HashMap<String, Members>> = Mutex::new(HashMap::new());
}

/// `true` when a check found every member of `neighbourhood_url` hosted on
/// this executor less than [`VERDICT_TTL`] ago, and no member from
/// elsewhere showed up since.
pub(crate) fn every_member_local(neighbourhood_url: &str) -> bool {
    MEMBERS
        .lock()
        .expect("members lock")
        .get(neighbourhood_url)
        .is_some_and(|members| !members.remote && members.fresh_verdict() == Some(true))
}

/// `true` when a check can change the verdict: no member from elsewhere was
/// seen, and no verdict is fresh.
pub(crate) fn check_due(neighbourhood_url: &str) -> bool {
    MEMBERS
        .lock()
        .expect("members lock")
        .get(neighbourhood_url)
        .is_none_or(|members| !members.remote && members.fresh_verdict().is_none())
}

/// `did` is a member of the neighbourhood: it signalled there, or the link
/// language listed it online. When this executor does not host it, the
/// verdict "every member local" ends at once, so the next broadcast goes
/// out remotely.
pub(crate) fn saw_member(neighbourhood_url: &str, did: &str) {
    let mut all = MEMBERS.lock().expect("members lock");
    let members = all.entry(neighbourhood_url.to_string()).or_default();
    if members.remote || !members.seen.insert(did.to_string()) {
        return;
    }
    if !hosted_dids().iter().any(|hosted| hosted == did) {
        members.remote = true;
        members.verdict = Some((false, Instant::now()));
    }
}

/// Ask the link language of `perspective` for the members of
/// `neighbourhood_url`, and keep the verdict. A language that cannot list
/// its peers leaves the membership unknown: never "every member local".
/// Fails, and changes nothing, when the language does not answer in
/// [`CHECK_TIMEOUT`].
pub(crate) async fn check(
    perspective: &PerspectiveInstance,
    neighbourhood_url: &str,
) -> Result<bool, AnyError> {
    let members = tokio::time::timeout(CHECK_TIMEOUT, perspective.others())
        .await
        .map_err(|_| anyhow!("the member check did not answer in {CHECK_TIMEOUT:?}"))??;
    // Without it, `members` holds the owners here and nobody else.
    let lists_peers = perspective
        .link_language
        .read()
        .await
        .as_ref()
        .is_some_and(|language| language.has(Capability::PeersRemote));
    let hosted = lists_peers && all_hosted(&members, &hosted_dids());
    let mut all = MEMBERS.lock().expect("members lock");
    let known = all.entry(neighbourhood_url.to_string()).or_default();
    // A member from elsewhere that signalled while the check ran can be
    // one that the language did not list yet.
    let local = hosted && !known.remote;
    known.verdict = Some((local, Instant::now()));
    Ok(local)
}

/// The agents this executor hosts: its users and the main agent.
fn hosted_dids() -> Vec<String> {
    let mut hosted: Vec<String> = crate::db_backend::db_backend()
        .list_users()
        .unwrap_or_default()
        .into_iter()
        .map(|user| user.did)
        .collect();
    hosted.extend(did_for_context(&AgentContext::main_agent()).ok());
    hosted
}

/// A neighbourhood with no known member is not "every member local".
fn all_hosted(members: &[String], hosted: &[String]) -> bool {
    !members.is_empty() && members.iter().all(|did| hosted.contains(did))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_member_is_hosted_only_when_none_is_elsewhere() {
        let s = |v: &[&str]| v.iter().map(|d| d.to_string()).collect::<Vec<_>>();
        let hosted = s(&["did:main", "did:alice", "did:bob"]);
        assert!(all_hosted(&s(&["did:alice", "did:bob"]), &hosted));
        assert!(!all_hosted(&s(&["did:alice", "did:carol"]), &hosted));
        assert!(!all_hosted(&[], &hosted));
    }
}
