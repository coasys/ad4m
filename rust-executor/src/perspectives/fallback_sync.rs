//! How many of a perspective's shared links one pass of
//! `ensure_public_links_are_shared` may send. The fallback sync catches up the
//! few links a commit missed; when it finds most of the shared set missing,
//! the link language's view of the remote is wrong (an empty or partial
//! mirror), and sending would push the room's whole set again.
//!
//! A link language with `perspectiveSyncMissing` says which links it lacks
//! (`ask_missing`); one without it renders the whole room
//! (`rendered_remote_links`).
//!
//! After a publish, `queue_unsent_shared_links` asks the language nothing: the
//! new room is empty, so it queues the whole shared set for the pending-diffs
//! loop.

use super::perspective_instance::{links_missing_remotely, PerspectiveInstance, MAX_COMMIT_BYTES};
use super::sparql_store::EvalStop;
use crate::db::{commit_batches, link_identity};
use crate::languages::capability::Capability;
use crate::languages::language::Language;
use crate::types::{LinkExpression, LinkStatus, PerspectiveDiff};
use std::collections::HashSet;
use std::sync::atomic::Ordering;
use std::sync::PoisonError;

/// A fallback pass may always send up to this many links.
pub(crate) const FALLBACK_ALWAYS_SENDS: usize = 20;

/// Idle fallback passes between forced compares.
///
/// After a success the loop waits 300s (`fallback_sync_loop`), so 12 idle
/// passes is about an hour. A link language that reports no revision, or
/// the same one, still gets a compare on that pass: that is what repairs a
/// remote that lost links while the local queue stayed empty. Passes that
/// already compare — the first, an unsent diff, a revision change, a
/// link-language change — are not counted.
pub(crate) const FALLBACK_FORCED_COMPARE_EVERY_N_PASSES: u64 = 12;

/// How many links one `perspectiveSyncMissing` call asks about. The shared
/// set goes to the language in calls of at most this many links, so no call
/// carries the whole set, and each answer is at most this long.
pub(crate) const MISSING_BATCH: usize = 500;

/// Whether a pass that finds `missing` of the perspective's `shared` links
/// absent remotely must send nothing: more than `FALLBACK_ALWAYS_SENDS` links
/// and more than half the shared set.
pub(crate) fn fallback_push_refused(missing: usize, shared: usize) -> bool {
    missing > FALLBACK_ALWAYS_SENDS && missing * 2 > shared
}

/// An empty revision is the same as none: server-link-language reports `""`
/// when its cursor has no revision.
fn normalize_revision(revision: Option<String>) -> Option<String> {
    revision.filter(|revision| !revision.is_empty())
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
    /// An idle fallback (this language was compared, nothing queued or parked)
    /// still compares when the remote revision changed, and on every
    /// [`FALLBACK_FORCED_COMPARE_EVERY_N_PASSES`]th such pass.
    ///
    /// `current_revision` does not render. server-link-language returns the
    /// revision stored with its cursor; p-diff-sync returns the revision it
    /// already holds. A failure here is not treated as a change: rendering
    /// the room on a transient error would be the stall this skip exists to
    /// stop, and the forced pass still runs.
    async fn idle_fallback_must_compare(&self, link_language: &mut Language) -> bool {
        let pass = self.fallback_idle_passes.fetch_add(1, Ordering::AcqRel) + 1;
        if pass.is_multiple_of(FALLBACK_FORCED_COMPARE_EVERY_N_PASSES) {
            return true;
        }
        if !link_language.has(Capability::PerspectiveCurrentRevision) {
            return false;
        }
        match link_language.current_revision().await {
            Ok(revision) => normalize_revision(revision) != self.recorded_fallback_revision(),
            Err(e) => {
                log::warn!(
                    "ensure_public_links_are_shared: current_revision() failed on an idle pass for perspective {}: {:?} — not rendering; a later pass still compares",
                    self.uuid, e
                );
                false
            }
        }
    }

    fn recorded_fallback_revision(&self) -> Option<String> {
        self.fallback_compared_revision
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .clone()
    }

    fn record_fallback_revision(&self, revision: Option<String>) {
        *self
            .fallback_compared_revision
            .lock()
            .unwrap_or_else(PoisonError::into_inner) = normalize_revision(revision);
    }

    /// A finished compare records the remote's revision — read again now: a
    /// catch-up or the pass's commits changed it, and the next idle pass
    /// should see the revision this pass left — and the generation the pass
    /// captured at its start, so a later idle pass can skip the whole
    /// compare. A `fallback_generation` bump during the pass (a
    /// link-language change or an import) leaves the stored value not
    /// matching, so the next pass compares again.
    async fn finish_fallback_compare(&self, link_language: &mut Language, generation: u64) {
        let revision = if link_language.has(Capability::PerspectiveCurrentRevision) {
            match link_language.current_revision().await {
                Ok(revision) => revision,
                Err(e) => {
                    log::warn!(
                        "ensure_public_links_are_shared: current_revision() failed after the compare for perspective {}: {:?} — the next idle pass compares if a revision appears",
                        self.uuid, e
                    );
                    None
                }
            }
        } else {
            None
        };
        self.record_fallback_revision(revision);
        self.fallback_compared_generation
            .store(generation, Ordering::Release);
    }

    /// The background fallback sync: commits the Shared links the link
    /// language lacks, unless that is most of them (`fallback_push_refused`).
    /// A language with `perspectiveSyncMissing` is asked which links it lacks,
    /// in batches (`ask_missing`), and asked again before the commit; one
    /// without it is compared with its whole `render()`
    /// (`rendered_remote_links`). Holds `share_links_mutex` for the whole
    /// pass. False when it sent nothing it should have, so the caller's
    /// backoff retries; every false return is logged where it is decided.
    ///
    /// An idle pass — the link language already had a finished compare and
    /// the queue holds nothing — does not ask the language anything unless
    /// the remote's `current_revision` changed or every
    /// [`FALLBACK_FORCED_COMPARE_EVERY_N_PASSES`]th such pass forces one:
    /// `render()` and the `missing()` scan are ordered calls and stall every
    /// other call on that language.
    pub async fn ensure_public_links_are_shared(&self) -> bool {
        let _sharing = self.share_links_mutex.lock().await;
        let uuid = self.uuid.clone();

        // Taken with the clone: a link-language change during the compare
        // bumps `fallback_generation`, and the value stored at the end is
        // this one, so it no longer matches.
        let language_generation = self.fallback_generation.load(Ordering::Acquire);

        // Clone link_language without holding the lock
        let Some(mut link_language) = self.link_language.read().await.clone() else {
            log::warn!(
                "ensure_public_links_are_shared: perspective {} has no link language - skipping this sync attempt",
                uuid
            );
            return false;
        };

        // A completed compare of this link language already ran, and
        // nothing is queued or parked. `render()` is ordered and reads the
        // whole room on the language thread, and the `missing()` scan shares
        // its queue: repeating either on the 5-minute fallback stalls every
        // other call on that language (staging 2026-11-27: ~35–55s every
        // ~6 min on a 307k-link room, with nothing unsent). Skip unless the
        // remote revision changed or this is the periodic forced compare. An
        // import, a link-language change, and a compare that failed leave the
        // generation not matching, so they compare without this check.
        if self.fallback_compared_generation.load(Ordering::Acquire) == language_generation {
            match self.unsent_additions("ensure_public_links_are_shared") {
                Some(unsent) if unsent.is_empty() => {
                    if !self.idle_fallback_must_compare(&mut link_language).await {
                        return true;
                    }
                }
                Some(_) => {}
                None => return false,
            }
        }

        // This pass will compare. Clear the last success first. A failure
        // returns below without storing, and the pending loop may then drain
        // the row that made this pass run. The next fallback would otherwise
        // see the old generation and an empty queue and skip.
        self.fallback_compared_generation
            .store(0, Ordering::Release);

        let Some(local_links) = self.shared_links("ensure_public_links_are_shared") else {
            return false;
        };

        let Some(unsent) = self.unsent_additions("ensure_public_links_are_shared") else {
            return false;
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
            return false;
        };
        if links_to_commit.is_empty() {
            self.finish_fallback_compare(&mut link_language, language_generation)
                .await;
            return true;
        }

        // A fallback sync catches up the few links a commit missed. Most of
        // the shared set missing means the language's view of the remote is
        // wrong (an empty or partial mirror): sending would push the room's
        // whole set again. Send nothing; the caller's backoff retries.
        if fallback_push_refused(links_to_commit.len(), local_links.len()) {
            log::error!(
                "ensure_public_links_are_shared: refusing to commit {} of {} local shared links for perspective {}: the link language lacks most of them, so its view of the remote is incomplete, not the remote",
                links_to_commit.len(), local_links.len(), uuid
            );
            return false;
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
                return false;
            };
            links_to_commit = still_missing;
        }

        // The queue may have changed while the language was asked: a link a
        // commit queued meanwhile is the queue's to send. One queued during the
        // commits below is sent twice, which the link server takes once.
        let Some(unsent_now) = self.unsent_additions("ensure_public_links_are_shared") else {
            return false;
        };
        let unsent_now: HashSet<_> = unsent_now.iter().map(link_identity).collect();
        links_to_commit.retain(|l| !unsent_now.contains(&link_identity(l)));
        if links_to_commit.is_empty() {
            self.finish_fallback_compare(&mut link_language, language_generation)
                .await;
            return true;
        }

        // In batches of at most `MAX_COMMIT_BYTES`, a larger link alone: the
        // whole set of a large perspective is more than one commit carries. A
        // failure leaves the batches before it sent; the next pass asks about
        // the rest again. Each batch keeps only the links the store still
        // holds as Shared (`still_shared`): the language was asked, and each
        // commit awaited.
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
                return false;
            }
        };
        for batch in &batches {
            let Some(batch) = self.still_shared(batch, "ensure_public_links_are_shared") else {
                return false;
            };
            if batch.additions.is_empty() {
                continue;
            }
            if let Err(e) = self.commit_to_language(&mut link_language, batch).await {
                log::error!(
                    "Error calling link language's commit in ensure_public_links_are_shared: {:?}",
                    e
                );
                return false;
            }
        }
        log::debug!(
            "Successfully committed {} links to link language in fallback sync",
            links_count
        );
        self.finish_fallback_compare(&mut link_language, language_generation)
            .await;
        true
    }

    /// `batch` without the links the store no longer holds as Shared: a link
    /// removed since the push read the store. The link server keeps no
    /// tombstone, so sending it would bring it back for every member. One
    /// index lookup per link (`holds_shared`), so the check costs the batch,
    /// not the store. The commit await after it still leaves a short window.
    /// None, after logging for `caller`, when the store cannot be read.
    fn still_shared(&self, batch: &PerspectiveDiff, caller: &str) -> Option<PerspectiveDiff> {
        let mut kept = Vec::with_capacity(batch.additions.len());
        for link in &batch.additions {
            match self.sparql_store.holds_shared(link) {
                Ok(true) => kept.push(link.clone()),
                Ok(false) => {}
                Err(e) => {
                    log::error!(
                        "{}: could not read the links of perspective {}: {}",
                        caller,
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

    /// Whether the pending-diffs queue holds a row to send (a parked row does
    /// not count). False when the queue cannot be read.
    pub(crate) fn has_queued_diffs(&self) -> bool {
        crate::db_backend::db_backend()
            .pending_diff_ids(&self.uuid, 1)
            .is_ok_and(|ids| !ids.is_empty())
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

    /// After a publish, when the link language attaches
    /// (`attach_link_language` in `NeighbourhoodCreationInitiated`): queues
    /// every Shared link that no queued or parked diff holds, for the
    /// pending-diffs loop to send. The links made before the neighbourhood
    /// existed were never sent, and the new room is empty, so the language is
    /// not asked which links it lacks. The rows hold at most `MAX_COMMIT_BYTES`
    /// each (a larger link alone), so the queue never reads or rewrites one
    /// row holding the whole set (`queue_still_shared`). Holds
    /// `share_links_mutex` until the rows are written, so a fallback pass never
    /// finds the links neither sent nor queued. False when the store or the
    /// queue could not be read or written; every failure is logged where it
    /// happens. The rows written before a failure stay queued, and the next
    /// call does not queue their links again.
    pub(crate) async fn queue_unsent_shared_links(&self) -> bool {
        let _sharing = self.share_links_mutex.lock().await;
        let Some(shared) = self.shared_links("queue_unsent_shared_links") else {
            return false;
        };
        let Some(unsent) = self.unsent_additions("queue_unsent_shared_links") else {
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
                    "queue_unsent_shared_links: could not split {} shared links of perspective {} into commits: {}",
                    count, self.uuid, e
                );
                false
            }
        }
    }

    /// Queues `batches` for the pending-diffs loop, one row each, without the
    /// links the store no longer holds as Shared (`still_shared`); an emptied
    /// batch is skipped. False, after logging, when the store or the queue
    /// could not be read or written.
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
            .map(|b| self.still_shared(b, "queue_unsent_shared_links"))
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
                log::info!(
                    "queue_unsent_shared_links: queued {} shared links of perspective {} for the pending-diffs loop",
                    count, self.uuid
                );
                true
            }
            Err(e) => {
                log::error!(
                    "queue_unsent_shared_links: could not queue {} shared links of perspective {}: {}",
                    count, self.uuid, e
                );
                false
            }
        }
    }
}

/// A test's step between the store check of the links
/// `queue_unsent_shared_links` queues and their queue write, where a
/// concurrent write could land.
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
        assert!(fallback_push_refused(12_303, 12_803));
        // An empty mirror (staging.6, 2026-11-05).
        assert!(fallback_push_refused(74_838, 74_838));
        assert!(fallback_push_refused(21, 41));
    }

    #[test]
    fn a_small_catch_up_is_sent() {
        assert!(!fallback_push_refused(0, 12_803));
        assert!(!fallback_push_refused(5, 12_803));
        assert!(!fallback_push_refused(30, 100));
        // Half the set exactly, or at most 20 links, is still a catch-up.
        assert!(!fallback_push_refused(21, 42));
        assert!(!fallback_push_refused(20, 20));
    }
}
