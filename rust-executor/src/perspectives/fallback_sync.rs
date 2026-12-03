//! How many of a perspective's shared links one pass of
//! `share_links_missing_remotely` may send. The fallback sync catches up the
//! few links a commit missed; when it finds most of the shared set missing,
//! the link language's view of the remote is wrong (an empty or partial
//! mirror), and sending would push the room's whole set again.
//!
//! A link language with `perspectiveSyncMissing` says which links it lacks
//! (`ask_missing`); one without it renders the whole room
//! (`rendered_remote_links`).

use super::perspective_instance::{links_missing_remotely, PerspectiveInstance, MAX_COMMIT_BYTES};
use super::sparql_store::EvalStop;
use crate::db::{commit_batches, link_identity};
use crate::languages::capability::Capability;
use crate::languages::language::Language;
use crate::types::{LinkExpression, LinkStatus, PerspectiveDiff};
use std::collections::HashSet;
use std::sync::PoisonError;
use tokio::sync::MutexGuard;

/// How a pass of `share_links_missing_remotely` ended.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Pass {
    /// It sent every link it found missing, or queued what it could not send.
    Done,
    /// It sent nothing: the remote, the store or the queue could not be read,
    /// the push was refused, or a failed batch could not be queued.
    NothingSent,
    /// It sent some batches; the rest could not be sent and checked, or queued.
    PartlySent,
}

/// Who asks for the shared links the remote lacks.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ShareScope {
    /// The background fallback sync (`fallback_sync_loop`).
    Fallback,
    /// The neighbourhood's creator, at publish: the links made before the
    /// neighbourhood existed were never sent, so all of them may be missing.
    Publish,
}

/// A fallback pass may always send up to this many links.
pub(crate) const FALLBACK_ALWAYS_SENDS: usize = 20;

/// How many links one `perspectiveSyncMissing` call asks about. The shared
/// set goes to the language in calls of at most this many links, so no call
/// carries the whole set, and each answer is at most this long.
pub(crate) const MISSING_BATCH: usize = 500;

/// Whether a pass that finds `missing` of the perspective's `shared` links
/// absent remotely must send nothing: a fallback pass that would send more
/// than `FALLBACK_ALWAYS_SENDS` links and more than half the shared set.
pub(crate) fn fallback_push_refused(missing: usize, shared: usize, scope: ShareScope) -> bool {
    scope == ShareScope::Fallback && missing > FALLBACK_ALWAYS_SENDS && missing * 2 > shared
}

/// The links of `links` the link language lacks, asked in calls of
/// `MISSING_BATCH`. None when an answer is unknown (null) or fails: the links
/// after it are not asked about.
async fn ask_missing(
    link_language: &mut Language,
    links: &[LinkExpression],
    uuid: &str,
) -> Option<Vec<LinkExpression>> {
    let mut missing = Vec::new();
    for batch in links.chunks(MISSING_BATCH) {
        match link_language.missing(batch).await {
            Ok(Some(lacking)) => missing.extend(lacking),
            Ok(None) => {
                log::warn!(
                    "fallback sync: the link language cannot say yet which links it lacks for perspective {} - skipping this sync attempt",
                    uuid
                );
                return None;
            }
            Err(e) => {
                log::warn!(
                    "fallback sync: missing() failed for perspective {}: {:?} - skipping this sync attempt",
                    uuid, e
                );
                return None;
            }
        }
    }
    Some(missing)
}

/// The links the link language holds, from its whole `render()`. None when the
/// remote state is unknown.
///
/// `current_revision()` returns `Ok(None)` both when the link language
/// genuinely has no committed revision yet AND when it lacks the
/// `PerspectiveCurrentRevision` capability at all (see
/// `Language::current_revision`) — the two cases are indistinguishable from
/// the return value alone. Only trust `Ok(None)` as "nothing committed yet"
/// when the capability is actually present; otherwise go straight to
/// `render()`, which has its own capability check and safely reports
/// "unavailable" as `Ok(None)` too.
///
/// Any other non-success outcome (a transport/timeout error from either call,
/// or an unexpected `Ok(None)` from `render()` despite a revision existing)
/// means we don't actually know the remote state. Treating that the same as
/// "remote is empty" makes every local shared link look "missing", so a single
/// transient timeout resubmits the perspective's *entire* shared link set
/// (SDNA included) as a fresh batch of creates. Return None and let the
/// caller's backoff loop retry once the link language is reachable again.
async fn rendered_remote_links(
    link_language: &mut Language,
    uuid: &str,
) -> Option<Vec<LinkExpression>> {
    if link_language.has(Capability::PerspectiveCurrentRevision) {
        match link_language.current_revision().await {
            Ok(None) => return Some(vec![]),
            Ok(Some(_)) => {}
            Err(e) => {
                log::warn!(
                    "ensure_public_links_are_shared: current_revision() failed for perspective {}: {:?} — skipping this sync attempt",
                    uuid, e
                );
                return None;
            }
        }
    }
    match link_language.render().await {
        Ok(Some(rendered)) => Some(rendered.links),
        Ok(None) => {
            log::warn!(
                "ensure_public_links_are_shared: render() returned no perspective for {} — skipping this sync attempt rather than risk resubmitting the whole shared link set",
                uuid
            );
            None
        }
        Err(e) => {
            log::warn!(
                "ensure_public_links_are_shared: render() failed for perspective {}: {:?} — skipping this sync attempt",
                uuid, e
            );
            None
        }
    }
}

impl PerspectiveInstance {
    /// The background fallback sync: commits the shared links the link
    /// language lacks, unless that is most of them
    /// (`fallback_push_refused`). False when it sent nothing it should have,
    /// so the caller's backoff retries.
    pub async fn ensure_public_links_are_shared(&self) -> bool {
        let sharing = self.share_links_mutex.lock().await;
        self.share_links_missing_remotely(ShareScope::Fallback, &sharing)
            .await
            == Pass::Done
    }

    /// The creator's first push after publishing a perspective as a
    /// neighbourhood: every shared link the new room lacks, however many.
    /// When a commit of that push fails, it and the commits after it go to the
    /// pending-diffs queue; when the language cannot say yet what the room
    /// holds, every shared link no queued diff holds goes there. The
    /// background fallback refuses a push of the whole set, and the queue
    /// retries with backoff, across restarts, until the language takes them.
    /// The lock covers the queueing too: a fallback pass between the push and
    /// the queueing would find the links neither sent nor queued, and ask the
    /// language about the whole set while the commit loop waits for the lock.
    /// Every unsent link is queued only after a push that sent nothing: after
    /// one that sent some batches, it would queue those again.
    pub async fn share_links_after_publish(&self) -> bool {
        let sharing = self.share_links_mutex.lock().await;
        match self
            .share_links_missing_remotely(ShareScope::Publish, &sharing)
            .await
        {
            Pass::Done => true,
            Pass::NothingSent => self.queue_unsent_shared_links(),
            Pass::PartlySent => false,
        }
    }

    /// Commits the Shared links the link language lacks. Callers:
    /// `ensure_public_links_are_shared` and `share_links_after_publish`;
    /// `scope` says how many it may send. A language with
    /// `perspectiveSyncMissing` is asked which links it lacks, in batches
    /// (`ask_missing`), and asked again before the commit; one without it is
    /// compared with its whole `render()` (`rendered_remote_links`).
    /// `_sharing` is the caller's guard of `share_links_mutex`, held for the
    /// whole pass.
    async fn share_links_missing_remotely(
        &self,
        scope: ShareScope,
        _sharing: &MutexGuard<'_, ()>,
    ) -> Pass {
        let uuid = self.uuid.clone();

        // Clone link_language without holding the lock
        let Some(mut link_language) = self.link_language.read().await.clone() else {
            return Pass::NothingSent;
        };
        let Some(local_links) = self.shared_links("ensure_public_links_are_shared") else {
            return Pass::NothingSent;
        };

        let Some(unsent) = self.unsent_additions("ensure_public_links_are_shared") else {
            return Pass::NothingSent;
        };

        let asks_missing = link_language.has(Capability::PerspectiveMissing);
        let missing = if asks_missing {
            let candidates = links_missing_remotely(&local_links, &[], &unsent);
            ask_missing(&mut link_language, &candidates, &uuid).await
        } else {
            rendered_remote_links(&mut link_language, &uuid)
                .await
                .map(|remote| links_missing_remotely(&local_links, &remote, &unsent))
        };
        let Some(mut links_to_commit) = missing else {
            return Pass::NothingSent;
        };
        if links_to_commit.is_empty() {
            return Pass::Done;
        }

        // A fallback sync catches up the few links a commit missed. Most of
        // the shared set missing means the language's view of the remote is
        // wrong (an empty or partial mirror): sending would push the room's
        // whole set again. Send nothing; the caller's backoff retries.
        if fallback_push_refused(links_to_commit.len(), local_links.len(), scope) {
            log::error!(
                "ensure_public_links_are_shared: refusing to commit {} of {} local shared links for perspective {}: the link language lacks most of them, so its view of the remote is incomplete, not the remote",
                links_to_commit.len(), local_links.len(), uuid
            );
            return Pass::NothingSent;
        }

        // The scan took many calls: ask again about the links it found, so a
        // link the room got meanwhile is not sent twice. An immediate commit
        // (outside `share_links_mutex`) that lands after this ask still sends
        // a duplicate. The link server takes a live link's hash once: a
        // commit of only links the room holds appends and broadcasts nothing.
        if asks_missing {
            let Some(still_missing) =
                ask_missing(&mut link_language, &links_to_commit, &uuid).await
            else {
                return Pass::NothingSent;
            };
            links_to_commit = still_missing;
        }

        // The queue may have changed while the language was asked: a link a
        // commit queued meanwhile is the queue's to send. One queued during the
        // commits below is sent twice, which the link server takes once.
        let Some(unsent_now) = self.unsent_additions("ensure_public_links_are_shared") else {
            return Pass::NothingSent;
        };
        let unsent_now: HashSet<_> = unsent_now.iter().map(link_identity).collect();
        links_to_commit.retain(|l| !unsent_now.contains(&link_identity(l)));
        if links_to_commit.is_empty() {
            return Pass::Done;
        }

        // In batches of at most `MAX_COMMIT_BYTES`, a larger link alone: the
        // whole set of a large perspective is more than one commit carries. A
        // failure leaves the batches before it sent. A fallback pass asks about
        // the rest again; at publish the rest goes to the queue, and the
        // batches the room took are not sent again. Each batch, and the rest
        // when it is queued, keeps only the links the store still holds as
        // Shared (`still_shared`): the language was asked, and each commit
        // awaited.
        let links_count = links_to_commit.len();
        let batches = match commit_batches(
            &PerspectiveDiff::from_additions(links_to_commit),
            MAX_COMMIT_BYTES,
        ) {
            Ok(batches) => batches,
            Err(e) => {
                log::error!(
                    "ensure_public_links_are_shared: could not split {} links of perspective {} into commits: {}",
                    links_count, uuid, e
                );
                return Pass::NothingSent;
            }
        };
        let mut on_failure = Pass::NothingSent;
        for (index, batch) in batches.iter().enumerate() {
            let Some(batch) = self.still_shared(batch) else {
                return on_failure;
            };
            if batch.additions.is_empty() {
                continue;
            }
            if let Err(e) = link_language.commit(batch).await {
                log::error!(
                    "Error calling link language's commit in ensure_public_links_are_shared: {:?}",
                    e
                );
                if scope == ShareScope::Publish && self.queue_still_shared(&batches[index..]) {
                    return Pass::Done;
                }
                return on_failure;
            }
            on_failure = Pass::PartlySent;
        }
        log::debug!(
            "Successfully committed {} links to link language in fallback sync",
            links_count
        );
        Pass::Done
    }

    /// `batch` without the links the store no longer holds as Shared: a link
    /// removed since the push read the store. The link server keeps no
    /// tombstone, so sending it would bring it back for every member. One
    /// index lookup per link (`holds_shared`), so the check costs the batch,
    /// not the store. The commit await after it still leaves a short window.
    /// None, after logging, when the store cannot be read.
    fn still_shared(&self, batch: &PerspectiveDiff) -> Option<PerspectiveDiff> {
        let mut kept = Vec::with_capacity(batch.additions.len());
        for link in &batch.additions {
            match self.sparql_store.holds_shared(link) {
                Ok(true) => kept.push(link.clone()),
                Ok(false) => {}
                Err(e) => {
                    log::error!(
                        "ensure_public_links_are_shared: could not read the links of perspective {}: {}",
                        self.uuid,
                        e
                    );
                    return None;
                }
            }
        }
        Some(PerspectiveDiff::from_additions(kept))
    }

    /// The perspective's Shared links, read from the SPARQL store. None, after
    /// logging for `caller`, when the store cannot be read.
    fn shared_links(&self, caller: &str) -> Option<Vec<(LinkExpression, LinkStatus)>> {
        match self.sparql_store.get_all_links(&EvalStop::none()) {
            Ok(links) => Some(
                links
                    .into_iter()
                    .filter(|l| l.status == Some(LinkStatus::Shared))
                    .map(|l| (LinkExpression::from(l), LinkStatus::Shared))
                    .collect(),
            ),
            Err(e) => {
                log::error!(
                    "{}: could not read the links of perspective {}: {}",
                    caller,
                    self.uuid,
                    e
                );
                None
            }
        }
    }

    /// The additions of the queued and parked diffs: their links stay Shared in
    /// the store, but the queue owns them. A queued one would be sent twice, a
    /// parked one after its successors. None, after logging for `caller`, when
    /// the queue cannot be read.
    fn unsent_additions(&self, caller: &str) -> Option<Vec<LinkExpression>> {
        match crate::db_backend::db_backend().get_unsent_additions(&self.uuid) {
            Ok(unsent) => Some(unsent),
            Err(e) => {
                log::warn!(
                    "{}: could not read the queued and parked diffs of perspective {}: {}",
                    caller,
                    self.uuid,
                    e
                );
                None
            }
        }
    }

    /// Queues every Shared link that no queued or parked diff holds, as pending
    /// diffs of at most `MAX_COMMIT_BYTES` each (a larger link alone), so the
    /// queue never reads or rewrites one row holding the whole set
    /// (`queue_still_shared`). A link the room already has is sent again; the
    /// link language drops the duplicate. False when the queue could not be
    /// written.
    fn queue_unsent_shared_links(&self) -> bool {
        let Some(shared) = self.shared_links("share_links_after_publish") else {
            return false;
        };
        let Some(unsent) = self.unsent_additions("share_links_after_publish") else {
            return false;
        };
        let additions = links_missing_remotely(&shared, &[], &unsent);
        if additions.is_empty() {
            return true;
        }
        let count = additions.len();
        match commit_batches(
            &PerspectiveDiff::from_additions(additions),
            MAX_COMMIT_BYTES,
        ) {
            Ok(batches) => self.queue_still_shared(&batches),
            Err(e) => {
                log::error!(
                    "share_links_after_publish: could not split {} shared links of perspective {} into commits: {}",
                    count, self.uuid, e
                );
                false
            }
        }
    }

    /// Queues `batches` for the pending-diffs loop, one row each, without the
    /// links the store no longer holds as Shared (`still_shared`); an emptied
    /// batch is skipped. False when the store or the queue could not be read
    /// or written.
    ///
    /// The check and the queue write hold `persist_lock`, so a local removal
    /// of a link lands wholly before the check or wholly after the write.
    /// Every local store write holds `persist_lock` (`persist_link_diff`,
    /// `commit_batch_if`), and the outbound commit that sends or queues the
    /// removal (`spawn_commit_and_handle_error`) starts after its store write,
    /// or inside the same `persist_lock` section (`commit_batch_if`). A
    /// removal written before this section: the check drops the link. One
    /// written after: its commit starts after these rows are queued, so it
    /// queues the removal behind them (or the loop has sent them), and the
    /// queue's newest operation on the link is the removal. Without the lock,
    /// a removal between the check and the write is queued before the
    /// addition, and the addition, kept as the newest, brings the link back
    /// for every member. No await happens under the lock; the caller's
    /// `share_links_mutex` is taken before it, never after.
    fn queue_still_shared(&self, batches: &[PerspectiveDiff]) -> bool {
        let _persisting = self
            .persist_lock
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        let Some(batches) = batches
            .iter()
            .map(|b| self.still_shared(b))
            .collect::<Option<Vec<_>>>()
        else {
            return false;
        };
        #[cfg(test)]
        test_hooks::run_between_check_and_queue();
        let db = crate::db_backend::db_backend();
        let count: usize = batches.iter().map(|b| b.additions.len()).sum();
        match batches
            .iter()
            .filter(|batch| !batch.additions.is_empty())
            .try_for_each(|batch| db.add_pending_diff(&self.uuid, batch))
        {
            Ok(()) => {
                log::warn!(
                    "share_links_after_publish: the push to the new neighbourhood failed; queued {} shared links of perspective {} for the pending-diffs loop",
                    count, self.uuid
                );
                true
            }
            Err(e) => {
                log::error!(
                    "share_links_after_publish: could not queue {} shared links of perspective {}: {}",
                    count, self.uuid, e
                );
                false
            }
        }
    }
}

/// A test's step between the store check of the links a push queues and their
/// queue write, where a concurrent write could land.
#[cfg(test)]
pub(crate) mod test_hooks {
    use std::cell::RefCell;

    thread_local! {
        static BETWEEN_CHECK_AND_QUEUE: RefCell<Option<Box<dyn FnOnce()>>> = RefCell::new(None);
    }

    /// Runs `step` once, the next time this thread is between the check and the write.
    pub(crate) fn between_check_and_queue(step: impl FnOnce() + 'static) {
        BETWEEN_CHECK_AND_QUEUE.with(|hook| *hook.borrow_mut() = Some(Box::new(step)));
    }

    pub(super) fn run_between_check_and_queue() {
        if let Some(step) = BETWEEN_CHECK_AND_QUEUE.with(|hook| hook.borrow_mut().take()) {
            step();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_fallback_pass_short_of_most_of_the_shared_set_is_refused() {
        // Staging, 2026-11-10: the mirror held about 500 of 12,803 links.
        assert!(fallback_push_refused(12_303, 12_803, ShareScope::Fallback));
        // An empty mirror (staging.6, 2026-11-05).
        assert!(fallback_push_refused(74_838, 74_838, ShareScope::Fallback));
        assert!(fallback_push_refused(21, 41, ShareScope::Fallback));
    }

    #[test]
    fn a_small_catch_up_is_sent() {
        assert!(!fallback_push_refused(0, 12_803, ShareScope::Fallback));
        assert!(!fallback_push_refused(5, 12_803, ShareScope::Fallback));
        assert!(!fallback_push_refused(30, 100, ShareScope::Fallback));
        // Half the set exactly, or at most 20 links, is still a catch-up.
        assert!(!fallback_push_refused(21, 42, ShareScope::Fallback));
        assert!(!fallback_push_refused(20, 20, ShareScope::Fallback));
    }

    #[test]
    fn the_push_after_publish_sends_the_whole_set() {
        assert!(!fallback_push_refused(12_803, 12_803, ShareScope::Publish));
    }
}
