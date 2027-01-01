//! P-B2 executor watcher — pure-logic debounce + batch cap and a one-pass
//! runner that ties [`AutoProcessorConfig`] + the P-A claim + the
//! interpretation engine together.
//!
//! Split into two layers so each is trivially testable in isolation:
//! * [`WatcherState`] — pure observation state: record item arrivals, drain a
//!   ready batch when the quiet window has elapsed and the queue meets
//!   `batch_min`, or the oldest turn still queued has waited `max_wait_ms`
//!   from its own enqueue time. No I/O; unit-tested deterministically with
//!   `now_ms`.
//! * [`run_one_pass`] — the async pass itself: `try_claim`, load shapes,
//!   interpret the drained [`PendingTurn`] payload (no second SPARQL), run
//!   `run_interpretation_with_strategy` with the deserialized dedup strategy.
//!   Standalone and re-triggerable so it can be driven from a test, a REPL, or
//!   the future event-driven watcher loop without changing its guarantees.
//!
//! The eventual watcher loop (P-B2b) wires this to real perspective link
//! events + telepresence presence — it will still delegate the actual pass
//! to [`run_one_pass`], so the coordination contract stays in one place.

use crate::agent::{did_for_context, AgentContext};
use crate::perspectives::interpretation::{
    run_interpretation_with_harness_and_model, run_interpretation_with_strategy_and_model_linked,
    DedupStrategy, InterpretationRunCursor, TranscriptTurn,
};
use crate::perspectives::model_query::load_shape_from_store;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::presence::is_online;

use super::claim::{batch_key, confirm_claim, renew_claim, settle_claim, try_claim, ClaimOutcome};
use super::config::AutoProcessorConfig;
use super::cursor::ProcessedSource;
use super::delta_read::{transcript_order, TranscriptOrder};
use super::events::{
    emit, emit_neighbourhood_state, AutoProcessorEvent, AutoProcessorNeighbourhoodState,
    AutoProcessorStep, NeighbourhoodPhase,
};

use sha2::{Digest, Sha256};
use std::collections::{BTreeMap, HashSet};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;

/// RAII guard that keeps a processing claim alive for the full duration of a
/// pass, turning the claim TTL into a **liveness** parameter (crash-detection
/// speed) rather than a **capacity** parameter (max pass duration).
///
/// A background task fires every `ttl_ms / 3` ms, rewrites the claim's expiry
/// to `now + ttl_ms`, and — for managed users — also touches `last_seen` in the
/// database so a long interpretation pass never makes a user look offline to the
/// `managed_user_auto_processor_supervisor`. When the guard is dropped (on any
/// exit: normal completion, error, or early return), `Drop` aborts the task, and
/// the claim will expire naturally after one more `ttl_ms` window — exactly the
/// crash-detection window the module doc intends.
struct LeaseGuard {
    abort_handle: crate::rt::AbortHandle,
    /// Set to `true` if a renewal write fails. Callers can check this before
    /// committing expensive results to detect the rare case where the claim
    /// expired mid-pass and may have been re-taken by another peer.
    renewal_failed: Arc<AtomicBool>,
}

impl LeaseGuard {
    fn spawn(
        mut perspective: PerspectiveInstance,
        processor: String,
        key: String,
        claimant: String,
        ttl_ms: i64,
        context: AgentContext,
    ) -> Self {
        let renewal_failed = Arc::new(AtomicBool::new(false));
        let rf = renewal_failed.clone();
        // Renew at ttl_ms/3 so three missed beats still leave at least one TTL
        // window before expiry — same safety margin as the lease-heartbeat
        // pattern used in distributed systems.
        let interval_ms = (ttl_ms / 3).max(1_000) as u64;
        let handle = crate::rt::spawn(async move {
            let mut ticker =
                crate::rt::time::interval(tokio::time::Duration::from_millis(interval_ms));
            ticker.tick().await; // skip the immediate first tick; pass just started
            loop {
                ticker.tick().await;
                match renew_claim(
                    &mut perspective,
                    &processor,
                    &key,
                    &claimant,
                    ttl_ms,
                    &context,
                )
                .await
                {
                    Ok(()) => {
                        // Also refresh last_seen so the supervisor sees this
                        // user as still active during a long interpretation
                        // pass (fix for #1010: processing counts as liveness).
                        if let Some(did) = context.managed_did() {
                            if let Err(e) =
                                crate::db_backend::db_backend().update_agent_last_seen(did)
                            {
                                log::debug!(
                                    "lease heartbeat: update_agent_last_seen({did}) failed: {e:#}"
                                );
                            }
                        }
                    }
                    Err(e) => {
                        log::warn!(
                            "claim renewal failed for {processor}/{key}: {e:#}; \
                             pass may be overtaken before it finishes"
                        );
                        rf.store(true, Ordering::Relaxed);
                    }
                }
            }
        });
        Self {
            abort_handle: handle.abort_handle(),
            renewal_failed,
        }
    }

    /// `true` while every renewal has succeeded. A `false` here means the
    /// claim may have expired; another peer could have re-claimed the batch.
    fn is_healthy(&self) -> bool {
        #[cfg(test)]
        if test_hooks::lease_lost() {
            return false;
        }
        !self.renewal_failed.load(Ordering::Relaxed)
    }
}

impl Drop for LeaseGuard {
    fn drop(&mut self) {
        self.abort_handle.abort();
    }
}

/// Stable id for a `(speaker, text, timestamp)` transcript turn — the atom the
/// polling watch loop feeds to [`WatcherState::record_item`] and (indirectly)
/// to [`crate::perspectives::auto_processor::claim::batch_key`]. SHA-256 over
/// `speaker || \0 || text || \0 || timestamp` keeps it injective across field
/// boundaries; a hex prefix keeps claim-link URIs short.
///
/// Identical content at different times is a **new** turn. The same link
/// (same speaker, body, and link timestamp) collapses. The value is only
/// meaningful within a single processor's pending window; consumers should
/// not persist it or compare across processors (until the shared
/// `InterpretationRun.sources` cursor lands).
pub fn turn_id(speaker: &str, text: &str, timestamp: &str) -> String {
    let mut hasher = Sha256::new();
    hasher.update(speaker.as_bytes());
    hasher.update([0u8]);
    hasher.update(text.as_bytes());
    hasher.update([0u8]);
    hasher.update(timestamp.as_bytes());
    let digest = hasher.finalize();
    format!("{:x}", digest)[..16].to_string()
}

/// One pending source turn: the content-hash id plus the payload
/// `run_one_pass` interprets. Kept together so a drained batch is exactly
/// what the LLM sees — no second SPARQL.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PendingTurn {
    pub id: String,
    pub speaker: String,
    pub text: String,
    pub timestamp: String,
}

impl PendingTurn {
    pub fn from_transcript(turn: &TranscriptTurn) -> Self {
        Self {
            id: turn_id(&turn.speaker, &turn.text, &turn.timestamp),
            speaker: turn.speaker.clone(),
            text: turn.text.clone(),
            timestamp: turn.timestamp.clone(),
        }
    }

    pub fn as_transcript(&self) -> TranscriptTurn {
        TranscriptTurn {
            speaker: self.speaker.clone(),
            text: self.text.clone(),
            timestamp: self.timestamp.clone(),
        }
    }
}

#[cfg(test)]
thread_local! {
    static ID_COMPARISONS: std::cell::Cell<u64> = const { std::cell::Cell::new(0) };
}

/// Test-only: how many queued ids this thread compared so far, in the
/// pending queues' duplicate checks.
#[cfg(test)]
pub(crate) fn id_comparisons() -> u64 {
    ID_COMPARISONS.with(|c| c.get())
}

/// A turn id in a pending queue's id set. Equal as its string; in tests each
/// comparison is counted ([`id_comparisons`]), so a test can tell a lookup
/// (about one comparison) from a scan (one per queued id).
#[derive(Debug, Clone, Eq)]
struct QueuedId(String);

impl std::hash::Hash for QueuedId {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.0.hash(state);
    }
}

impl PartialEq for QueuedId {
    fn eq(&self, other: &Self) -> bool {
        #[cfg(test)]
        ID_COMPARISONS.with(|c| c.set(c.get() + 1));
        self.0 == other.0
    }
}

/// Per-processor observation state. Kept in a `BTreeMap` inside
/// [`WatcherState`] so iteration is deterministic (mattering for tests, not
/// correctness).
#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct ProcessorPending {
    /// Source turns seen since the last drained batch, insertion order,
    /// deduplicated by [`PendingTurn::id`].
    pub items: Vec<PendingTurn>,
    /// The ids in `items`. Every tick records each queueable turn again, so
    /// the duplicate check must not scan `items`: over N pending turns that
    /// made a tick N²/2 comparisons.
    ids: HashSet<QueuedId>,
    /// Wall-clock (unix millis) of the most recent [`WatcherState::record_item`]
    /// for this processor. Used to compare against `debounce_ms`.
    pub last_touched_ms: i64,
    /// Wall-clock (unix millis) when the oldest turn still in `items` was
    /// enqueued. Compared with `max_wait_ms`. A later arrival does not move
    /// it. A partial drain or a prune sets it to the enqueue time of the
    /// oldest turn that remains; it does not start again from now.
    pub first_touched_ms: i64,
    /// Enqueue time of each entry in `items`, in the same order.
    enqueued_ms: Vec<i64>,
}

impl ProcessorPending {
    /// `first_touched_ms` is the oldest remaining enqueue time. An empty
    /// queue leaves the clock; the next [`WatcherState::record_item`] starts
    /// it from that arrival.
    fn note_oldest_enqueue(&mut self) {
        if let Some(oldest) = self.enqueued_ms.iter().copied().min() {
            self.first_touched_ms = oldest;
        }
    }
}

/// Container that observes source item arrivals across every declared
/// processor and hands back a ready batch when the debounce window elapses.
/// Pure state — no I/O, no clock — so the debounce + cap rules are testable
/// with hand-picked `now_ms` values.
#[derive(Debug, Default, Clone)]
pub struct WatcherState {
    per_processor: BTreeMap<String, ProcessorPending>,
    /// Per-batch (keyed by [`crate::perspectives::auto_processor::claim::batch_key`])
    /// wall-clock (unix millis) of the first tick we stood down for an *online*
    /// elected author. Drives the stall-fallback: once a deferred batch has
    /// waited past `claim_ttl_ms` without being processed, we escalate straight
    /// to `try_claim`. This covers an elected author that is online but never
    /// actually claims — the claim TTL only recovers a *crashed claimant*, not
    /// an *inactive elected author*.
    standdown_since: BTreeMap<String, i64>,
    /// Per-processor turn id → wall-clock (unix millis) before which the id
    /// must not be re-enqueued, set when a pass backed off to a peer's claim.
    ///
    /// The durable cursor is the winner's `InterpretationRun.sources`, which
    /// only reaches us once their links sync. Without this, the losing peer
    /// re-gathers the same turns every debounce window and calls `try_claim`
    /// again — and `try_claim` *writes* its claim before reading the holders,
    /// so a slow-syncing neighbourhood would see steady claim-link churn. The
    /// deadline is the claim TTL: past it the winner's claim has expired
    /// anyway, so retrying is the intended crashed-claimant recovery rather
    /// than a redundant race.
    deferred: BTreeMap<String, BTreeMap<String, i64>>,
    /// The store reads the last tick made, reused while no link changed.
    pub(crate) reads: TickReads,
    /// The last tick found turns waiting and no model to run them
    /// ([`TickOutcome::NoModel`]); logged once when it starts and ends.
    pub(crate) waiting_for_model: bool,
}

/// Store reads a tick keeps for the next one, each tagged with the store's
/// write generation ([`SparqlStore::write_generation`](crate::perspectives::sparql_store::SparqlStore::write_generation))
/// read before the query. A tick reuses a read while the generation is
/// unchanged: the store answers the same query with the same rows until a
/// write lands. Everything that depends on the tick's `now_ms` (both
/// `source_window_ms` filters, deferrals) is applied to the kept rows at
/// each tick, exactly as to fresh ones.
///
/// The configs and cursor rows are read again after any write. A kept
/// transcript is brought up to date instead when every write since only
/// added links ([`SparqlStore::additions_since`](crate::perspectives::sparql_store::SparqlStore::additions_since)):
/// the tick reads only the rows those links can add
/// ([`delta_query`](super::delta_read::delta_query)) and merges them in
/// ([`Self::merge_transcript`]), so a busy conversation costs a read of its
/// new turns, not of all of them. A removal (an edit or a delete),
/// a log that no longer reaches back to the kept read, or a scope query a
/// delta cannot follow, reads the whole transcript again.
#[derive(Debug, Default, Clone)]
pub(crate) struct TickReads {
    configs: Option<(u64, Arc<Vec<AutoProcessorConfig>>)>,
    /// Per processor id: the generation it is up to date with, its scope
    /// query, and the turns it returned. Only the turns that could still be
    /// queued keep their text (see [`CachedTurn`]). One copy per processor
    /// and per loop, and one loop runs per perspective and per online
    /// managed user.
    transcripts: BTreeMap<String, (u64, String, Arc<Vec<CachedTurn>>)>,
    /// Per processor id: the cursor rows, not yet windowed.
    processed: BTreeMap<String, (u64, Arc<Vec<ProcessedSource>>)>,
}

/// A transcript turn as [`TickReads`] keeps it. A turn that was already
/// consumed (in the processor's cursor) or outside its `source_window_ms` when
/// it was read keeps only its id and timestamp: in a long, mostly interpreted
/// conversation that is nearly every turn, and its text is the bulk of a read.
/// A window only moves forward, so a turn outside it never comes back; a
/// consumed turn comes back only when the run that consumed it ages out of
/// the window, and then the tick reads the transcript again.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum CachedTurn {
    Full(PendingTurn),
    Consumed { id: String, timestamp: String },
}

impl CachedTurn {
    pub(crate) fn id(&self) -> &str {
        match self {
            CachedTurn::Full(t) => &t.id,
            CachedTurn::Consumed { id, .. } => id,
        }
    }

    pub(crate) fn timestamp(&self) -> &str {
        match self {
            CachedTurn::Full(t) => &t.timestamp,
            CachedTurn::Consumed { timestamp, .. } => timestamp,
        }
    }
}

impl TickReads {
    pub(crate) fn configs(&self, generation: u64) -> Option<Arc<Vec<AutoProcessorConfig>>> {
        self.configs
            .as_ref()
            .filter(|(g, _)| *g == generation)
            .map(|(_, c)| c.clone())
    }

    /// Keep `configs`, and drop the reads of processors no longer declared.
    pub(crate) fn set_configs(
        &mut self,
        generation: u64,
        configs: Vec<AutoProcessorConfig>,
    ) -> Arc<Vec<AutoProcessorConfig>> {
        let declared: HashSet<&str> = configs.iter().map(|c| c.processor_id.as_str()).collect();
        self.transcripts
            .retain(|id, _| declared.contains(id.as_str()));
        self.processed
            .retain(|id, _| declared.contains(id.as_str()));
        let configs = Arc::new(configs);
        self.configs = Some((generation, configs.clone()));
        configs
    }

    /// The kept transcript of `cfg`'s scope query, with the generation it is
    /// up to date with.
    pub(crate) fn transcript(
        &self,
        cfg: &AutoProcessorConfig,
    ) -> Option<(u64, Arc<Vec<CachedTurn>>)> {
        self.transcripts
            .get(&cfg.processor_id)
            .filter(|(_, query, _)| *query == cfg.source_scope_query)
            .map(|(g, _, turns)| (*g, turns.clone()))
    }

    /// Bring the kept transcript of `cfg` up to `generation` with the turns
    /// the links added since gave its scope query (`gained`): each it does not
    /// hold yet goes where [`Self::set_transcript`] would put it over the same
    /// turns (in timestamp order for `ORDER BY ?timestamp`, see
    /// [`TranscriptOrder`]; appended for a query without `ORDER BY`). A kept
    /// turn that is no longer `queueable` drops its text, as a fresh read
    /// would keep it. Without a kept transcript this is `set_transcript`.
    pub(crate) fn merge_transcript(
        &mut self,
        cfg: &AutoProcessorConfig,
        generation: u64,
        gained: Vec<PendingTurn>,
        queueable: impl Fn(&str, &str) -> bool,
    ) -> Arc<Vec<CachedTurn>> {
        let Some((_, query, kept)) = self
            .transcripts
            .remove(&cfg.processor_id)
            .filter(|(_, query, _)| *query == cfg.source_scope_query)
        else {
            return self.set_transcript(cfg, generation, gained, queueable);
        };
        let mut turns = Arc::try_unwrap(kept).unwrap_or_else(|shared| (*shared).clone());
        for turn in turns.iter_mut() {
            if let CachedTurn::Full(t) = turn {
                if !queueable(&t.id, &t.timestamp) {
                    *turn = CachedTurn::Consumed {
                        id: std::mem::take(&mut t.id),
                        timestamp: std::mem::take(&mut t.timestamp),
                    };
                }
            }
        }
        if !gained.is_empty() {
            let order = transcript_order(&cfg.source_scope_query);
            let mut known: HashSet<String> = turns.iter().map(|t| t.id().to_string()).collect();
            for t in gained {
                if known.insert(t.id.clone()) {
                    let turn = cached(t, &queueable);
                    // Where a fresh read, sorted the same way, puts it.
                    let at = match order {
                        Some(TranscriptOrder::Timestamp { descending }) => {
                            turns.partition_point(|k| {
                                transcript_cmp(k, &turn, descending) == std::cmp::Ordering::Less
                            })
                        }
                        _ => turns.len(),
                    };
                    turns.insert(at, turn);
                }
            }
        }
        let turns = Arc::new(turns);
        self.transcripts
            .insert(cfg.processor_id.clone(), (generation, query, turns.clone()));
        turns
    }

    /// Keep `turns`, with the text only of those `queueable` accepts, one per
    /// turn id, sorted as [`TranscriptOrder`] says for the scope query.
    pub(crate) fn set_transcript(
        &mut self,
        cfg: &AutoProcessorConfig,
        generation: u64,
        turns: Vec<PendingTurn>,
        queueable: impl Fn(&str, &str) -> bool,
    ) -> Arc<Vec<CachedTurn>> {
        let mut seen = HashSet::new();
        let mut turns: Vec<CachedTurn> = turns
            .into_iter()
            .filter(|t| seen.insert(t.id.clone()))
            .map(|t| cached(t, &queueable))
            .collect();
        if let Some(TranscriptOrder::Timestamp { descending }) =
            transcript_order(&cfg.source_scope_query)
        {
            turns.sort_by(|a, b| transcript_cmp(a, b, descending));
        }
        let turns = Arc::new(turns);
        self.transcripts.insert(
            cfg.processor_id.clone(),
            (generation, cfg.source_scope_query.clone(), turns.clone()),
        );
        turns
    }

    pub(crate) fn processed(
        &self,
        processor_id: &str,
        generation: u64,
    ) -> Option<Arc<Vec<ProcessedSource>>> {
        self.processed
            .get(processor_id)
            .filter(|(g, _)| *g == generation)
            .map(|(_, rows)| rows.clone())
    }

    pub(crate) fn set_processed(
        &mut self,
        processor_id: &str,
        generation: u64,
        rows: Vec<ProcessedSource>,
    ) -> Arc<Vec<ProcessedSource>> {
        let rows = Arc::new(rows);
        self.processed
            .insert(processor_id.to_string(), (generation, rows.clone()));
        rows
    }
}

/// [`TranscriptOrder::Timestamp`]: by timestamp, then by turn id.
fn transcript_cmp(a: &CachedTurn, b: &CachedTurn, descending: bool) -> std::cmp::Ordering {
    let by_time = a.timestamp().cmp(b.timestamp());
    let by_time = if descending {
        by_time.reverse()
    } else {
        by_time
    };
    by_time.then_with(|| a.id().cmp(b.id()))
}

/// `turn` as [`TickReads`] keeps it: with its text only when `queueable`.
fn cached(turn: PendingTurn, queueable: &impl Fn(&str, &str) -> bool) -> CachedTurn {
    if queueable(&turn.id, &turn.timestamp) {
        CachedTurn::Full(turn)
    } else {
        CachedTurn::Consumed {
            id: turn.id,
            timestamp: turn.timestamp,
        }
    }
}

impl WatcherState {
    pub fn new() -> Self {
        Self::default()
    }

    /// Note that `turn` was just observed under `processor_id`'s scope at
    /// `now_ms`. Duplicate ids inside the same pending window are ignored;
    /// this keeps the pending queue small when the source graph emits several
    /// `link-added` events for the same node (e.g. type + predicate + data
    /// links landing back-to-back).
    ///
    /// `last_touched_ms` (the debounce clock) advances **only for a genuinely
    /// new id**. This is what lets the polling watch loop actually settle: the
    /// loop re-gathers the *whole* transcript every tick and re-`record_item`s
    /// each turn, so if a duplicate re-emit bumped the clock, the debounce
    /// window would reset every tick and a batch would never drain. Debounce
    /// therefore means "quiet for `debounce_ms` since the last *new* item".
    /// The enqueue time used for `max_wait_ms` is stored with that new id, so
    /// the same re-gather does not restart a turn's wait.
    pub fn record_item(&mut self, processor_id: &str, turn: PendingTurn, now_ms: i64) {
        let entry = self
            .per_processor
            .entry(processor_id.to_string())
            .or_default();
        let id = QueuedId(turn.id.clone());
        if !entry.ids.contains(&id) {
            // An insert only ever adds one candidate for the oldest enqueue time, so
            // it takes a min, not a scan of the queue; full scans stay with removals.
            entry.first_touched_ms = if entry.enqueued_ms.is_empty() {
                now_ms
            } else {
                entry.first_touched_ms.min(now_ms)
            };
            entry.ids.insert(id);
            entry.items.push(turn);
            entry.enqueued_ms.push(now_ms);
            entry.last_touched_ms = now_ms;
        }
    }

    /// Drop queued turns of `processor_id` that `keep` rejects, and their ids.
    /// A turn queued at an earlier tick can since have been consumed by a
    /// completed run (here or on a peer) or have left the source window; the
    /// drain hands the queue over as it is, so the tick prunes it first.
    /// The max-wait clock then follows the oldest turn that remains, at that
    /// turn's original enqueue time.
    pub fn retain_pending(
        &mut self,
        processor_id: &str,
        mut keep: impl FnMut(&PendingTurn) -> bool,
    ) {
        let Some(entry) = self.per_processor.get_mut(processor_id) else {
            return;
        };
        let items = std::mem::take(&mut entry.items);
        let times = std::mem::take(&mut entry.enqueued_ms);
        for (turn, enqueued) in items.into_iter().zip(times) {
            if keep(&turn) {
                entry.items.push(turn);
                entry.enqueued_ms.push(enqueued);
            } else {
                entry.ids.remove(&QueuedId(turn.id.clone()));
            }
        }
        entry.note_oldest_enqueue();
    }

    /// Read-only view of a processor's pending state (tests + observability).
    pub fn pending_for(&self, processor_id: &str) -> Option<&ProcessorPending> {
        self.per_processor.get(processor_id)
    }

    /// Drain a ready batch, or `None` if the processor should keep waiting.
    ///
    /// Pending must be non-empty, and then either:
    /// * the oldest pending item has waited at least `max_wait_ms` (when
    ///   set). That deadline is [`ProcessorPending::first_touched_ms`], the
    ///   enqueue time of the oldest turn still queued. A new item moves
    ///   `last_touched_ms` and so resets the quiet window, and it does not
    ///   move this deadline. A partial drain or a prune moves the deadline
    ///   forward to the oldest turn that remains, so a stream that never
    ///   pauses for `debounce_ms` still drains once that turn's own wait has
    ///   elapsed; or
    /// * the quiet window has elapsed (`now - last_touched >= debounce_ms`)
    ///   and `items.len() >= batch_min`.
    ///
    /// On drain it takes up to `batch_max` ids (FIFO). Overflow stays queued,
    /// and its deadline is its own enqueue time: a turn already past
    /// `max_wait_ms` is ready on the next drain, and a younger one is not.
    /// Draining the queue empty leaves the clock; the next `record_item`
    /// starts it again.
    pub fn drain_ready_batch(
        &mut self,
        cfg: &AutoProcessorConfig,
        now_ms: i64,
    ) -> Option<Vec<PendingTurn>> {
        let entry = self.per_processor.get_mut(&cfg.processor_id)?;
        if entry.items.is_empty() {
            return None;
        }
        let wait_expired = cfg
            .max_wait_ms
            .is_some_and(|w| now_ms.saturating_sub(entry.first_touched_ms) >= w);
        // Checked before the quiet window: a new item resets `last_touched_ms`
        // and would otherwise postpone this deadline for as long as turns arrive.
        if !wait_expired {
            if now_ms.saturating_sub(entry.last_touched_ms) < cfg.debounce_ms {
                return None;
            }
            if entry.items.len() < cfg.batch_min.max(1) {
                return None;
            }
        }
        // `batch_max.max(1)`: defence-in-depth against a 0 cap (config loading
        // already rejects it) — a 0 would take nothing, drain nothing, and the
        // caller would run an empty pass every tick without the queue emptying.
        let take = entry.items.len().min(cfg.batch_max.max(1));
        let batch: Vec<PendingTurn> = entry.items.drain(..take).collect();
        drop(entry.enqueued_ms.drain(..take));
        for turn in &batch {
            entry.ids.remove(&QueuedId(turn.id.clone()));
        }
        entry.note_oldest_enqueue();
        Some(batch)
    }

    /// Record that this tick stood down for a batch's online elected author.
    /// Idempotent: only the *first* stand-down time is kept, so the stall clock
    /// measures continuous deferral, not the most recent tick.
    pub fn note_standdown(&mut self, batch_key: String, now_ms: i64) {
        self.standdown_since.entry(batch_key).or_insert(now_ms);
    }

    /// Whether a stood-down batch has now been deferred past `claim_ttl_ms` and
    /// should escalate past election straight to `try_claim`. `false` for a
    /// batch we have never stood down for.
    pub fn should_escalate(&self, batch_key: &str, now_ms: i64, claim_ttl_ms: i64) -> bool {
        self.standdown_since
            .get(batch_key)
            .is_some_and(|since| now_ms.saturating_sub(*since) >= claim_ttl_ms)
    }

    /// Clear a batch's stand-down record once it is processed (or a peer took
    /// it), so a later batch that happens to reuse the key starts a fresh clock.
    pub fn clear_standdown(&mut self, batch_key: &str) {
        self.standdown_since.remove(batch_key);
    }

    /// Hold `ids` back from re-enqueue for `ttl_ms`, because a peer holds the
    /// claim on them. Expired entries for this processor are pruned on the way
    /// in, so the map stays bounded by what is currently deferred rather than
    /// growing with every id ever backed off.
    pub fn defer_turns(&mut self, processor_id: &str, ids: &[String], now_ms: i64, ttl_ms: i64) {
        let entry = self.deferred.entry(processor_id.to_string()).or_default();
        entry.retain(|_, until| *until > now_ms);
        let until = now_ms.saturating_add(ttl_ms);
        for id in ids {
            entry.insert(id.clone(), until);
        }
    }

    /// Whether `id` is still inside a [`Self::defer_turns`] window.
    pub fn is_deferred(&self, processor_id: &str, id: &str, now_ms: i64) -> bool {
        self.deferred
            .get(processor_id)
            .and_then(|m| m.get(id))
            .is_some_and(|until| *until > now_ms)
    }

    /// The earliest deferral that is still running at `now_ms`, as the unix
    /// millis it ends: its turns may be queued again then, with no link
    /// change to wake the loop.
    pub fn next_deferral_end_ms(&self, now_ms: i64) -> Option<i64> {
        self.deferred
            .values()
            .flat_map(|m| m.values().copied())
            .filter(|until| *until > now_ms)
            .min()
    }

    /// Whether any processor has turns waiting to be batched, declared or
    /// not. Used only when the declared processors could not be loaded.
    pub fn has_pending(&self) -> bool {
        self.per_processor.values().any(|p| !p.items.is_empty())
    }

    /// Whether any of the declared `processor_ids` has turns waiting to be
    /// batched. While this holds and a model can run them, the watch loop
    /// polls at [`AUTO_PROCESSOR_TICK_MS`], so `debounce_ms` and `max_wait_ms`
    /// keep their resolution ([`TickOutcome`]). Scoped to declared processors because a removed
    /// processor's queue is never drained again and must not pin the loop at
    /// the base rate.
    pub fn has_pending_for<'a>(&self, processor_ids: impl IntoIterator<Item = &'a str>) -> bool {
        processor_ids.into_iter().any(|id| {
            self.per_processor
                .get(id)
                .is_some_and(|p| !p.items.is_empty())
        })
    }
}

/// Tick interval of an auto-processor watch loop while turns are pending (and
/// a model can run them, see [`TickOutcome::NoModel`]), so
/// `debounce_ms` and `max_wait_ms` keep their resolution. Also how long the
/// loop lets a burst of link writes settle before the tick they woke, and the
/// slice it sleeps in, so teardown is seen this promptly.
pub const AUTO_PROCESSOR_TICK_MS: u64 = 500;

/// Longest back-off between two store-reading ticks of an idle loop that link
/// writes keep waking (#1072). A write that adds no turn (a reaction, another
/// agent's output arriving, a peer syncing) still changes the store, so the
/// tick it wakes reads configs, transcripts and cursors again; without a floor
/// a store busy with such writes would be read every
/// [`AUTO_PROCESSOR_TICK_MS`]. See [`next_tick_delay_ms`].
pub const AUTO_PROCESSOR_IDLE_TICK_MAX_MS: u64 = 4_000;

/// The shortest time from one store-reading tick to the next write-woken one:
/// [`AUTO_PROCESSOR_TICK_MS`] after a tick that left turns pending
/// ([`TickOutcome::polls_at_base_rate`]), otherwise
/// double the previous value, capped at [`AUTO_PROCESSOR_IDLE_TICK_MAX_MS`].
/// It is measured from the last tick that read the store, so the first write
/// after a quiet spell is still picked up after [`AUTO_PROCESSOR_TICK_MS`].
pub fn next_tick_delay_ms(previous_ms: u64, had_pending: bool) -> u64 {
    if had_pending {
        return AUTO_PROCESSOR_TICK_MS;
    }
    previous_ms
        .saturating_mul(2)
        .clamp(AUTO_PROCESSOR_TICK_MS, AUTO_PROCESSOR_IDLE_TICK_MAX_MS)
}

/// What a tick of the watch loop found, which sets how soon the next runs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TickOutcome {
    /// No declared processor has a turn waiting.
    Idle,
    /// Turns are waiting to be batched or retried: poll at
    /// [`AUTO_PROCESSOR_TICK_MS`], so `debounce_ms` and `max_wait_ms` keep
    /// their resolution.
    Pending,
    /// Turns are waiting, but no pass could run them: the executor has no
    /// LLM ([`model_available`]). Nothing is drained, so the turns stay
    /// queued with their debounce clocks, and the loop backs off as if idle
    /// until a write, a model becoming available ([`model_readiness`]) or the
    /// idle fallback brings the next tick.
    NoModel,
}

impl TickOutcome {
    /// Whether the loop must tick again after [`AUTO_PROCESSOR_TICK_MS`]
    /// rather than back off.
    pub fn polls_at_base_rate(self) -> bool {
        self == TickOutcome::Pending
    }
}

/// Whether a pass could reach a model: every pass prompts the executor's
/// default LLM ([`run_one_pass`]), so with none set and spawned each would
/// claim its batch and then fail. Tests answer through [`test_hooks`]
/// (available unless a test says otherwise): the stand-in interpretation
/// needs no model.
pub async fn model_available() -> bool {
    #[cfg(test)]
    {
        test_hooks::model_available()
    }
    #[cfg(not(test))]
    {
        match crate::ai_service::AIService::global_instance().await {
            Ok(ai) => ai.default_llm_ready().await,
            Err(_) => false,
        }
    }
}

/// A receiver that changes when a model may have become available
/// ([`AIService::watch_llm_readiness`](crate::ai_service::AIService::watch_llm_readiness)),
/// so a loop waiting after [`TickOutcome::NoModel`] ticks again at once.
/// `None` before the AI service is up.
pub async fn model_readiness() -> Option<tokio::sync::watch::Receiver<u64>> {
    #[cfg(test)]
    {
        test_hooks::model_readiness()
    }
    #[cfg(not(test))]
    {
        crate::ai_service::AIService::global_instance()
            .await
            .ok()
            .map(|ai| ai.watch_llm_readiness())
    }
}

/// Longest an idle watch loop sleeps when no link changes. A link write wakes
/// it at once ([`wait_for_tick`]); a tick with no write since the last runs no
/// store query ([`TickReads`]), so this fallback only re-applies the
/// time-based filters (`source_window_ms`) to what the loop already read.
pub const AUTO_PROCESSOR_IDLE_FALLBACK_MS: u64 = 60_000;

/// How long an idle loop (no turn pending) waits for a link write before it
/// ticks anyway: [`AUTO_PROCESSOR_IDLE_FALLBACK_MS`], or less when a deferral
/// ends sooner, since its turns may be queued again without any write.
pub fn idle_wait_ms(watcher: &WatcherState, now_ms: i64) -> u64 {
    match watcher.next_deferral_end_ms(now_ms) {
        Some(until) => {
            (until.saturating_sub(now_ms).max(0) as u64).min(AUTO_PROCESSOR_IDLE_FALLBACK_MS)
        }
        None => AUTO_PROCESSOR_IDLE_FALLBACK_MS,
    }
}

/// How a [`wait_for_tick`] ended.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WaitEnd {
    Teardown,
    /// The store took a write.
    Write,
    /// A model may have become available ([`model_readiness`]).
    ModelReady,
    Elapsed,
}

/// Sleep up to `ms`, in slices of at most [`AUTO_PROCESSOR_TICK_MS`] so
/// `teardown` is seen promptly. With `writes`, return as soon as the store's
/// write generation moves past what the receiver has seen; with `model`, as
/// soon as the model readiness watch does.
pub async fn wait_for_tick(
    teardown: &AtomicBool,
    ms: u64,
    mut writes: Option<&mut tokio::sync::watch::Receiver<u64>>,
    mut model: Option<&mut tokio::sync::watch::Receiver<u64>>,
) -> WaitEnd {
    let deadline = crate::rt::time::TimerInstant::now() + std::time::Duration::from_millis(ms);
    loop {
        if teardown.load(Ordering::Acquire) {
            return WaitEnd::Teardown;
        }
        let now = crate::rt::time::TimerInstant::now();
        if now >= deadline {
            return WaitEnd::Elapsed;
        }
        let slice = (deadline - now).min(std::time::Duration::from_millis(AUTO_PROCESSOR_TICK_MS));
        let (mut writes_closed, mut model_closed) = (false, false);
        tokio::select! {
            changed = async { writes.as_deref_mut()?.changed().await.ok() }, if writes.is_some() => match changed {
                Some(()) => return WaitEnd::Write,
                // The store is gone; only the timer is left.
                None => writes_closed = true,
            },
            changed = async { model.as_deref_mut()?.changed().await.ok() }, if model.is_some() => match changed {
                Some(()) => return WaitEnd::ModelReady,
                None => model_closed = true,
            },
            _ = crate::rt::time::sleep(slice) => {}
        }
        if writes_closed {
            writes = None;
        }
        if model_closed {
            model = None;
        }
    }
}

/// Result of a single [`run_one_pass`] call.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PassOutcome {
    /// We won the claim and ran interpretation. `bases` are the URIs of
    /// instances created / updated / re-linked (same shape
    /// `run_interpretation` returns).
    Won { bases: Vec<String> },
    /// Another peer holds an active, unexpired claim on this batch — we did
    /// not touch the LLM and did not write anything. The winner's result will
    /// reach us via link sync.
    BackedOff { holder: String },
    /// Authorship fast-path stood us down before writing a claim: an *online*
    /// author of the batch precedes us in message order, so they are the
    /// elected processor for this pass. No claim was written; no contention was
    /// added to the shared graph. `winner` is that author's DID. `try_claim`
    /// (P-A) is still the real correctness guard — this only reduces contention
    /// when telepresence data is available.
    NotCandidate { winner: String },
    /// Authorship policy stood us down with *no* winner: none of the batch's
    /// authors are currently online (all participants dropped, or the item
    /// synced in late). Per the "only participants process" rule we neither
    /// claim nor process — we wait for an author to come back online. No claim
    /// was written. This is a benign, expected steady-state on a quiet
    /// neighbourhood; the next pass re-evaluates presence.
    AwaitingAuthor,
    /// The claim was ours, but at least one of `cfg.interpretation_classes`
    /// did not resolve via `load_shape` (partial-sync SDNA / config typo).
    /// We logged, skipped the LLM call and let the claim TTL-expire so a
    /// later pass — once the shape lands — can re-take it.
    ShapesMissing { missing: Vec<String> },
    /// Won the claim but the drained batch was empty. Nothing to interpret;
    /// no LLM round-trip.
    EmptyTranscript,
}

/// Outcome of authorship-ordered processor election (pure; see
/// [`elect_author`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AuthorElection {
    /// This agent is the elected processor — the first reachable author in
    /// message order is us. Proceed to `try_claim`.
    Me,
    /// Another online author precedes us in message order; stand down. They
    /// hold the local data and are present, so they should process.
    Other(String),
    /// No author of the batch is reachable (none online, self not among the
    /// authors). Under the "only participants process" policy nobody runs the
    /// pass this round; wait for an author to return.
    NoneOnline,
}

/// Pure authorship-ordered processor election.
///
/// Replaces the old lexical min-DID rule: the agent that runs the (expensive,
/// LLM) pass should be a *participant* — an author of the data in scope — not
/// merely whoever happens to have the smallest DID online. `authors` is the
/// batch's authors in **message order** (deduplicated, first-occurrence order
/// preserved by the caller). An author is *reachable* when it is either this
/// agent (`self_did`, always present since we are the one running) or a member
/// of `online_dids`.
///
/// The winner is the **first reachable author in message order** — mirroring
/// Flux, which walks from the first message's author onward until it finds a
/// present participant. Message order is a total order every peer computes
/// identically from the synced graph, so peers converge on the same winner
/// without a global sync clock; `try_claim` remains the guard for the residual
/// "who is online differs across peers" race.
///
/// Returns [`AuthorElection::NoneOnline`] when no author is reachable — the
/// strict "wait for a participant" branch (policy (b)).
pub fn elect_author(authors: &[String], online_dids: &[String], self_did: &str) -> AuthorElection {
    for author in authors {
        if author == self_did {
            return AuthorElection::Me;
        }
        if online_dids.iter().any(|d| d == author) {
            return AuthorElection::Other(author.clone());
        }
    }
    AuthorElection::NoneOnline
}

/// Pure filter: from a list of `(user_email, last_seen_seconds)` tuples, return
/// the emails of users online at `now_s` under the shared presence window.
///
/// Split from the live supervisor loop so the freshness policy is trivially
/// testable — no DB, no wall clock, no spawning. `last_seen == None` means
/// "never seen since server boot" and is treated as offline (a fresh managed
/// user who has not yet authenticated should not gate an LLM loop against
/// their DID). `last_seen > now_s` is capped to "just now" — a client with
/// a slightly-fast clock is still online, not future-perfect. The predicate is
/// [`crate::presence::is_online`], shared with `online_agents`.
pub fn select_online_managed_users<I>(users: I, now_s: i64) -> Vec<String>
where
    I: IntoIterator<Item = (String, Option<i64>)>,
{
    users
        .into_iter()
        .filter_map(|(email, last_seen)| is_online(last_seen, now_s).then_some(email))
        .collect()
}

/// Turn an [`AutoProcessorConfig::dedup_strategy_json`] blob into a live
/// [`DedupStrategy`]. Missing / unparseable / unknown-kind blobs fall back to
/// [`DedupStrategy::NormalizedString`] with a warn log, preserving the
/// runner-default behaviour of every existing caller.
///
/// Wire shape (matches what `write_processor` stores):
/// * `None` → default (`NormalizedString`).
/// * `{"kind":"normalized"}` → `NormalizedString`.
/// * `{"kind":"semantic","base_url":..., "model":..., "threshold":<f32>}`
///   → `Semantic { .. }`.
///
/// Hand-rolled rather than `serde` derive on the enum so this PR does not
/// add a serde dependency to the interpretation module — the dedup enum
/// itself keeps its current shape.
pub fn parse_dedup_strategy_json(blob: Option<&str>) -> DedupStrategy {
    let Some(json) = blob else {
        return DedupStrategy::default();
    };
    let value: serde_json::Value = match serde_json::from_str(json) {
        Ok(v) => v,
        Err(err) => {
            log::warn!(
                "parse_dedup_strategy_json: bad JSON `{json}`, falling back to default: {err}"
            );
            return DedupStrategy::default();
        }
    };
    match value.get("kind").and_then(|v| v.as_str()) {
        Some("normalized") => DedupStrategy::NormalizedString,
        Some("semantic") => {
            // Post-#883, semantic dedup embeds through AIService's own local
            // model — no external `base_url`. Only `model` (the registered
            // embedding-model name) + `threshold` are needed.
            let model = value
                .get("model")
                .and_then(|v| v.as_str())
                .map(str::to_string);
            let threshold = value
                .get("threshold")
                .and_then(|v| v.as_f64())
                .map(|f| f as f32);
            match (model, threshold) {
                (Some(model), Some(threshold)) => DedupStrategy::Semantic { model, threshold },
                _ => {
                    log::warn!(
                        "parse_dedup_strategy_json: semantic strategy missing required fields \
                         (model/threshold) in `{json}`; falling back to default"
                    );
                    DedupStrategy::default()
                }
            }
        }
        other => {
            log::warn!(
                "parse_dedup_strategy_json: unknown `kind` {:?} in `{json}`, falling back to \
                 default",
                other
            );
            DedupStrategy::default()
        }
    }
}

/// Run one processing pass for `cfg` against the id-set `item_ids`, following
/// the spec §4.3 coordination protocol. Standalone so callers can trigger it
/// from a test, a REPL, or the future event-driven watcher loop without
/// changing its guarantees.
///
/// Ordering:
/// 0. Authorship-ordered candidacy (fast-path, P-B2b3) — resolve the batch's
///    authors (in message order) and read
///    [`PerspectiveInstance::online_agents`], then [`elect_author`]: the first
///    *online* author in message order is the processor. If that is not us we
///    short-circuit with [`PassOutcome::NotCandidate`]; if no author is online
///    we short-circuit with [`PassOutcome::AwaitingAuthor`] and wait (the
///    "only participants process" rule). This never writes to the shared
///    graph, so it keeps contention (and claim links) off busy perspectives.
///    A missing/erroring telepresence adapter, or a batch with no resolvable
///    authors, is treated as "no candidacy signal" and falls through —
///    correctness still rests on step 1's claim.
/// 1. `try_claim` — reserve the batch in the shared graph. Loss = back off
///    silently; the winner's result reaches us via link sync.
/// 2. Resolve each `cfg.interpretation_classes` entry via [`load_shape`]. A
///    single miss returns [`PassOutcome::ShapesMissing`] and lets the claim
///    TTL-expire so a later pass — once the SDNA lands — can re-take it.
/// 3. Interpret the drained [`PendingTurn`] payload (no second SPARQL).
///    Empty `turns` = [`PassOutcome::EmptyTranscript`].
/// 4. [`run_interpretation_with_strategy`] with the deserialized dedup.
///
/// `settle_ms` is how long a local claim win waits for a same-round peer
/// claim to sync before the pass starts. `0` re-reads once and does not sleep.
///
/// The pass always uses the executor's default LLM (via `AIService`).
/// `AutoProcessorConfig` is a neighbourhood-shared record and must not carry
/// per-peer LLM overrides — each peer picks a model that matches its local
/// hardware in `AIService` config.
pub async fn run_one_pass(
    perspective: &mut PerspectiveInstance,
    cfg: &AutoProcessorConfig,
    turns: &[PendingTurn],
    now_ms: i64,
    context: &AgentContext,
    escalate_past_election: bool,
    settle_ms: u64,
) -> anyhow::Result<PassOutcome> {
    // Step signals (P-B2c): observable pass lifecycle for tests + the WS layer.
    // `me` (the acting agent's DID) is resolved up front so every signal is
    // tagged with which peer emitted it — the multi-user/executor observer uses
    // this to see who claimed vs backed off.
    let uuid = perspective.uuid.clone();
    let me = did_for_context(context)
        .map_err(|e| anyhow::anyhow!("run_one_pass: did_for_context: {e:#}"))?;
    let item_ids: Vec<String> = turns.iter().map(|t| t.id.clone()).collect();
    let batch_authors: Vec<String> = turns.iter().map(|t| t.speaker.clone()).collect();
    let pass_started = crate::rt::time::Instant::now();
    /*
       Derived once, up here, rather than at the claim below where it used to be.

       Every signal this pass emits carries it, including the ones emitted *before* a claim is
       attempted (`BatchReady`, `NotCandidate`, `AwaitingAuthor`, `BackedOff`). Computing it at
       the claim would have left exactly the stand-down signals — the ones a consumer most wants
       to attribute to a batch — as the only ones it could not join to a row.
    */
    let batch_key_hex = batch_key(&item_ids);
    macro_rules! signal {
        ($step:expr) => {
            emit(
                AutoProcessorEvent::new(&uuid, &cfg.processor_id, $step)
                    .with_agent_did(&me)
                    .with_items(&item_ids)
                    .with_batch_key(&batch_key_hex),
            )
            .await
        };
        ($step:expr, detail = $d:expr) => {
            emit(
                AutoProcessorEvent::new(&uuid, &cfg.processor_id, $step)
                    .with_agent_did(&me)
                    .with_items(&item_ids)
                    .with_batch_key(&batch_key_hex)
                    .with_detail($d),
            )
            .await
        };
        ($step:expr, bases = $b:expr) => {
            emit(
                AutoProcessorEvent::new(&uuid, &cfg.processor_id, $step)
                    .with_agent_did(&me)
                    .with_items(&item_ids)
                    .with_batch_key(&batch_key_hex)
                    .with_bases($b),
            )
            .await
        };
    }

    // 0. Authorship-ordered candidacy (fast-path, P-B2b3). Best-effort: a
    //    missing/erroring telepresence adapter or a batch with no resolvable
    //    authors falls through to `try_claim`, which is the real correctness
    //    guard. Otherwise it elects the first *online* author in message order
    //    and either proceeds (that is us), stands down for the winner, or waits
    //    when no author is online ("only participants process").
    //
    //    Stall-fallback: when `escalate_past_election` is set (the caller has
    //    seen this batch stand down past `claim_ttl_ms`), skip candidacy and go
    //    straight to the claim — the min-DID claim still prevents doubles among
    //    peers that escalate together. This is the liveness guard for an elected
    //    author that is online but never actually claims.
    if escalate_past_election {
        log::info!(
            "⚙️ auto_processor `{}`: escalating past election (elected author stalled > claim_ttl_ms); claiming anyway",
            cfg.processor_id
        );
    } else {
        match perspective.online_agents().await {
            Ok(agents) => {
                let online: Vec<String> = agents.into_iter().map(|a| a.did).collect();
                // Batch authors in message order, deduplicated (first occurrence
                // kept) — the participants `elect_author` walks.
                let mut authors: Vec<String> = Vec::new();
                for a in &batch_authors {
                    if !authors.contains(a) {
                        authors.push(a.clone());
                    }
                }
                if authors.is_empty() {
                    // No authorship signal — don't stall the pass; let the claim
                    // layer (min-DID) elect a processor instead.
                    log::debug!(
                        "auto_processor `{}`: no resolvable batch authors; proceeding to try_claim",
                        cfg.processor_id
                    );
                } else {
                    match elect_author(&authors, &online, &me) {
                        AuthorElection::Me => { /* elected — fall through to claim */ }
                        AuthorElection::Other(winner) => {
                            // Steady-state passive branch — debug per Nico's
                            // level policy (fires every tick while another
                            // peer is elected).
                            log::debug!(
                                "⚙️ auto_processor `{}`: standing down — online author `{winner}` precedes us in message order",
                                cfg.processor_id
                            );
                            signal!(AutoProcessorStep::NotCandidate, detail = winner.clone());
                            return Ok(PassOutcome::NotCandidate { winner });
                        }
                        AuthorElection::NoneOnline => {
                            log::debug!(
                                "⚙️ auto_processor `{}`: no batch author online — waiting for a participant to return before processing",
                                cfg.processor_id
                            );
                            signal!(AutoProcessorStep::AwaitingAuthor);
                            return Ok(PassOutcome::AwaitingAuthor);
                        }
                    }
                }
            }
            Err(e) => {
                // Expected on perspectives without a telepresence-capable
                // link-language. Correctness is unaffected — `try_claim` below is
                // the real guard.
                log::debug!(
                "auto_processor `{}`: online_agents unavailable ({e:#}); proceeding to try_claim",
                cfg.processor_id
            );
            }
        }
    }

    // 1. Reserve the batch.
    let claim = try_claim(
        perspective,
        &cfg.processor_id,
        &item_ids,
        cfg.claim_ttl_ms,
        now_ms,
        context,
    )
    .await?;
    if let ClaimOutcome::BackedOff { holder } = claim {
        // Steady-state passive branch — debug per Nico's level policy
        // (fires every tick while another peer holds the claim).
        log::debug!(
            "⚙️ auto_processor `{}`: backed off — holder `{holder}` has the claim",
            cfg.processor_id
        );
        signal!(AutoProcessorStep::BackedOff, detail = holder.clone());
        return Ok(PassOutcome::BackedOff { holder });
    }
    // Renew before the wait. A claim_ttl_ms shorter than the settle window
    // would otherwise expire while we poll, and the next read would not
    // see our own lease. The heartbeat then keeps it alive through the wait.
    let _lease = LeaseGuard::spawn(
        perspective.clone(),
        cfg.processor_id.clone(),
        batch_key_hex.clone(),
        me.clone(),
        cfg.claim_ttl_ms,
        context.clone(),
    );
    // One renewal now, not after the first heartbeat. The heartbeat skips its
    // first tick, and a TTL shorter than the settle wait would expire before
    // that tick.
    if let Err(e) = renew_claim(
        perspective,
        &cfg.processor_id,
        &batch_key_hex,
        &me,
        cfg.claim_ttl_ms,
        context,
    )
    .await
    {
        log::warn!(
            "⚙️ auto_processor `{}`: could not extend the claim before settling: {e:#}",
            cfg.processor_id
        );
        signal!(
            AutoProcessorStep::BackedOff,
            detail = "claim renewal failed".to_string()
        );
        return Ok(PassOutcome::BackedOff {
            holder: "claim renewal failed".to_string(),
        });
    }
    // The local read above cannot see a peer that claimed in this same sync
    // round. Wait for that claim, then apply the min-DID rule again, before
    // this pass spends an LLM call or emits `Processed`. Each read uses the
    // clock now, not the pass-start timestamp.
    let settled = settle_claim(
        perspective,
        &cfg.processor_id,
        &item_ids,
        context,
        settle_ms,
        super::claim::CLAIM_SETTLE_POLL_MS,
        || {
            crate::rt::time::SystemTime::now()
                .duration_since(crate::rt::time::UNIX_EPOCH)
                .unwrap_or_default()
                .as_millis() as i64
        },
    )
    .await?;
    if let ClaimOutcome::BackedOff { holder } = settled {
        log::debug!(
            "⚙️ auto_processor `{}`: backed off after claim settle — holder `{holder}`",
            cfg.processor_id
        );
        signal!(AutoProcessorStep::BackedOff, detail = holder.clone());
        return Ok(PassOutcome::BackedOff { holder });
    }
    // Signal-based Claimed (and the neighbourhood-state Claimed row below)
    // are DID- / perspective-scoped events with their own Abandoned /
    // Finished companions on every exit path, so they can fire here right
    // after `try_claim` succeeds. The lifecycle **info log** (`picked task`
    // ↔ `completed`) is deliberately deferred until after the no-op guards
    // (ShapesMissing / EmptyTranscript) so every emitted `picked task` has
    // a matching `✅ completed` or `❌ abandoned` companion — see the
    // one-to-one pairing note in rust-executor/LOGGING.md and CodeRabbit
    // review on PR #942 (round 2, watcher.rs claimed-pass lifecycle).
    signal!(AutoProcessorStep::Claimed);
    // Neighbourhood-state (Nico 2026-08-19): a small perspective-scoped
    // event so a UI can render "someone is auto-processing here". Distinct
    // from `AutoProcessorStep::Claimed` above (which is DID-scoped and
    // carries the batch payload) — this one is delivered to every reader
    // of the perspective, and carries only the claimant + batch key.
    emit_neighbourhood_state(AutoProcessorNeighbourhoodState::new(
        &uuid,
        &cfg.processor_id,
        &me,
        &batch_key_hex,
        NeighbourhoodPhase::Claimed,
    ))
    .await;

    // Touch last_seen immediately so the supervisor sees activity before the
    // first heartbeat fires — a managed user running a long pass must not look
    // offline while doing the most active work it ever does (fix for #1010).
    if let Some(did) = context.managed_did() {
        if let Err(e) = crate::db_backend::db_backend().update_agent_last_seen(did) {
            log::debug!("run_one_pass: initial update_agent_last_seen({did}) failed: {e:#}");
        }
    }

    // The lease heartbeat was started before the settle wait, so a TTL
    // shorter than that wait does not expire the claim we are still holding.

    // 2. Resolve shapes.
    let store = &*perspective.sparql_store;
    let mut shapes = Vec::with_capacity(cfg.interpretation_classes.len());
    let mut missing = Vec::new();
    for class in &cfg.interpretation_classes {
        match load_shape_from_store(store, class) {
            Ok(shape) => shapes.push(shape),
            Err(err) => {
                log::warn!(
                    "auto_processor `{}`: load_shape(`{class}`) failed: {err:#}",
                    cfg.processor_id
                );
                missing.push(class.clone());
            }
        }
    }
    if !missing.is_empty() {
        signal!(
            AutoProcessorStep::ShapesMissing,
            detail = missing.join(", ")
        );
        // Close the neighbourhood-state Claimed row: this pass claimed the
        // batch but is walking away without processing it. Without this,
        // an observer's UI would keep showing "in progress" for a batch
        // that will only clear when the claim TTL-expires.
        emit_neighbourhood_state(AutoProcessorNeighbourhoodState::new(
            &uuid,
            &cfg.processor_id,
            &me,
            &batch_key_hex,
            NeighbourhoodPhase::Abandoned,
        ))
        .await;
        return Ok(PassOutcome::ShapesMissing { missing });
    }

    // 3. Interpret the drained batch — no second SPARQL.
    signal!(AutoProcessorStep::GatheringTranscript);
    if turns.is_empty() {
        // Steady-state passive branch — debug per Nico's level policy.
        log::debug!(
            "⚙️ auto_processor `{}`: drained batch is empty; nothing to interpret",
            cfg.processor_id
        );
        signal!(AutoProcessorStep::EmptyTranscript);
        emit_neighbourhood_state(AutoProcessorNeighbourhoodState::new(
            &uuid,
            &cfg.processor_id,
            &me,
            &batch_key_hex,
            NeighbourhoodPhase::Abandoned,
        ))
        .await;
        return Ok(PassOutcome::EmptyTranscript);
    }

    // Past both no-op guards: from here on the pass is committed to a
    // real interpretation attempt, so emit the lifecycle `picked task`
    // info line. Every path out from here MUST emit a terminal companion:
    // `✅ … completed` on the happy path (below) or `❌ … abandoned` on
    // any fallible-op failure between here and the completion line
    // (wrapped via `abandon_on_err!` so `?` still bubbles the error up).
    log::info!(
        "⚙️ auto-processor picked task processor={} items={} perspective={}",
        cfg.processor_id,
        item_ids.len(),
        uuid
    );

    // Companion log for post-claim failures — pairs every `picked task`
    // with an `❌ abandoned` when a fallible operation returns Err.
    // Matches the AI/interpretation failure-companion pattern established
    // in the round-2 refactor.
    macro_rules! abandon_on_err {
        ($expr:expr) => {
            match $expr {
                Ok(v) => v,
                Err(e) => {
                    log::error!(
                        "❌ ⚙️ auto-processor task abandoned processor={} items={} perspective={} reason={:#}",
                        cfg.processor_id,
                        item_ids.len(),
                        uuid,
                        e
                    );
                    return Err(e.into());
                }
            }
        };
    }

    let transcript: Vec<TranscriptTurn> = turns.iter().map(|t| t.as_transcript()).collect();

    // Guard: abort before calling the LLM if the renewal heartbeat already
    // failed. Without renewal the claim would have expired and another peer may
    // have re-taken it; writing our output would produce duplicates (#1009).
    if !_lease.is_healthy() {
        let holder = String::from("(claim expired mid-pass)");
        log::warn!(
            "❌ ⚙️ auto-processor claim lost (renewal failed) before interpretation — \
             abandoning processor={} items={} perspective={}",
            cfg.processor_id,
            item_ids.len(),
            uuid
        );
        signal!(AutoProcessorStep::BackedOff, detail = holder.clone());
        emit_neighbourhood_state(AutoProcessorNeighbourhoodState::new(
            &uuid,
            &cfg.processor_id,
            &me,
            &batch_key_hex,
            NeighbourhoodPhase::Abandoned,
        ))
        .await;
        return Ok(PassOutcome::BackedOff { holder });
    }

    // 4. Interpret.
    signal!(AutoProcessorStep::RunningInterpretation);
    let dedup = parse_dedup_strategy_json(cfg.dedup_strategy_json.as_deref());
    // Spawn scope: the processor's configured `base_prefix`, or a per-processor
    // default when the config omits it (original behaviour).
    let base_prefix = cfg
        .base_prefix
        .clone()
        .unwrap_or_else(|| format!("ad4m://autoprocessor/{}/instance/", cfg.processor_id));

    let cursor = InterpretationRunCursor {
        processor: super::config::processor_node(&cfg.processor_id),
        sources: item_ids.clone(),
    };
    // Build the emit context once so both fork branches can share it.
    // `cfg.emit_debug_events == true` enables the mid-pass `LlmRequestSent`
    // / `LlmResponseReceived` events (dev PR #903) — for the classic path
    // via `run_interpretation_with_strategy_and_model`, for the harness
    // path we pass this into `run_with_tools` for per-tool-call events
    // in a follow-up commit on this branch (Nico 2026-08-25).
    let emit_ctx = cfg
        .emit_debug_events
        .then(|| super::events::InterpretationEmitContext {
            perspective_uuid: uuid.clone(),
            processor_id: cfg.processor_id.clone(),
            agent_did: me.clone(),
            item_ids: item_ids.clone(),
            batch_key: batch_key_hex.clone(),
        });
    // Fork: harness-dispatched pass when the operator opted in via
    // `AutoProcessorConfig.max_tool_calls > 0`; otherwise the classic
    // single-shot LLM+parse+plan pipeline. The two paths converge on the
    // same overlay-writing gate (`apply_with_overlay`), so downstream
    // provenance + processed signalling is identical.
    //
    // Both paths return `InterpretationOutcome`; the harness one carries
    // `debug: None` (multi-turn loop — no single prompt/response to
    // snapshot; per-tool-call events cover it instead).
    // Unit tests stand in for the LLM here; production always runs the engine.
    #[cfg(test)]
    let stubbed = abandon_on_err!(
        test_hooks::interpret(
            perspective,
            &shapes,
            &base_prefix,
            &cursor,
            &cfg.processor_id,
            &cfg.mint_scopes,
            context
        )
        .await
    );
    #[cfg(not(test))]
    let stubbed: Option<Vec<String>> = None;
    let (bases, debug) = match (stubbed, cfg.max_tool_calls) {
        (Some(bases), _) => (bases, None),
        (None, Some(n)) if n > 0 => {
            let outcome = abandon_on_err!(
                run_interpretation_with_harness_and_model(
                    perspective,
                    &shapes,
                    &transcript,
                    &base_prefix,
                    context,
                    None,
                    cfg.existing_scope.as_ref(),
                    Some(&cursor),
                    n,
                    // Auto-processor is an internal caller — no caller session
                    // to bill. Without one the pass's tools act as the
                    // perspective's owner, never as the operator
                    // (`interpretation::run::pass_mcp_context`).
                    None,
                    // `emit_debug_events` gates the same event stream the
                    // classic path uses; `None` when disabled means the
                    // per-tool-call events also stay silent.
                    emit_ctx.as_ref(),
                    // Dedup on drain: the auto-processor runs indefinitely, so
                    // re-proposed instances must collapse to updates (not
                    // unbounded duplicate creates). James Weir PR #911 review.
                    true,
                    // No per-pass credit gate on the auto-processor path:
                    // the watcher runs as an internal service (no user
                    // session to bill against) and each completion still
                    // fire-and-forgets bill_prompt_if_authed via AIService.
                    None,
                    // Flow targeting (Nico 2026-09-04): flow features run
                    // only on the flows this processor selected. An empty
                    // selection = flow-blind pass.
                    Some(&cfg.flows),
                    // The links go into the commit that writes the bases.
                    &cfg.mint_scopes,
                )
                .await
            );
            (outcome.bases, outcome.debug)
        }
        (None, _) => {
            let outcome = abandon_on_err!(
                run_interpretation_with_strategy_and_model_linked(
                    perspective,
                    &shapes,
                    &transcript,
                    &base_prefix,
                    context,
                    &dedup,
                    None,
                    // Existing-instance scope: constrains dedup to a subtree
                    // when the processor config specifies one, e.g. "existing
                    // Task instances that live under project X." `None` keeps
                    // the whole-perspective existing set — the pre-scope-config
                    // behaviour.
                    cfg.existing_scope.as_ref(),
                    Some(&cursor),
                    cfg.emit_debug_events,
                    emit_ctx.as_ref(),
                    // Same flow targeting as the harness branch above.
                    Some(&cfg.flows),
                    &cfg.mint_scopes,
                )
                .await
            );
            (outcome.bases, outcome.debug)
        }
    };

    // Second lease check, after the expensive part. The pre-LLM check above
    // catches a claim already lost when the pass started; this one catches the
    // case #1009 was actually filed for — renewal failing *during* a
    // multi-minute inference.
    //
    // KNOWN GAP, stated rather than papered over: by the time control reaches
    // here the interpretation has already written its bases — that write
    // happens inside `run_interpretation_*`, not out here. So this cannot
    // prevent the duplicate, only refuse to compound it (no
    // `Processed` event asserting a clean pass) and leave a
    // findable line in the log. Refusing the write itself needs a cancellation
    // check threaded into the interpretation engine; that is a larger change,
    // tracked on #1009 rather than bolted on here.
    if !_lease.is_healthy() {
        log::warn!(
            "❌ ⚙️ auto-processor claim renewal failed DURING interpretation — \
             processor={} items={} perspective={}: bases may already be written, \
             and another peer may have re-processed this batch. Not emitting \
             Processed. See #1009.",
            cfg.processor_id,
            item_ids.len(),
            uuid
        );
        let holder = String::from("(claim lost during interpretation)");
        signal!(AutoProcessorStep::BackedOff, detail = holder.clone());
        emit_neighbourhood_state(AutoProcessorNeighbourhoodState::new(
            &uuid,
            &cfg.processor_id,
            &me,
            &batch_key_hex,
            NeighbourhoodPhase::Abandoned,
        ))
        .await;
        return Ok(PassOutcome::BackedOff { holder });
    }
    // The mint-scope links (`cfg.mint_scopes`) were written in the commit
    // that wrote the bases, so every exit from here on leaves them in place.

    // A peer claim that synced during the pass. Refuse `Processed` so the
    // other executor's retirement is not counted twice.
    let now_confirm = crate::rt::time::SystemTime::now()
        .duration_since(crate::rt::time::UNIX_EPOCH)
        .unwrap_or_default()
        .as_millis() as i64;
    #[cfg(test)]
    test_hooks::confirm_error()?;
    if let ClaimOutcome::BackedOff { holder } = confirm_claim(
        perspective,
        &cfg.processor_id,
        &item_ids,
        now_confirm,
        context,
    )
    .await?
    {
        log::warn!(
            "❌ ⚙️ auto-processor lost the claim during the pass — holder `{holder}` \
             processor={} items={} perspective={}: fresh bases linked, not emitting Processed",
            cfg.processor_id,
            item_ids.len(),
            uuid
        );
        signal!(AutoProcessorStep::BackedOff, detail = holder.clone());
        emit_neighbourhood_state(AutoProcessorNeighbourhoodState::new(
            &uuid,
            &cfg.processor_id,
            &me,
            &batch_key_hex,
            NeighbourhoodPhase::Abandoned,
        ))
        .await;
        return Ok(PassOutcome::BackedOff { holder });
    }

    // Emit the `Processed` event. Carries the final `bases` list — the
    // LLM prompt + response now travel via the mid-pass `LlmRequestSent`
    // and `LlmResponseReceived` events (Nico 2026-08-20), so a subscribing
    // UI can render "waiting on LLM" between them instead of only seeing
    // one lump payload here at the end. `_debug` is intentionally not
    // attached to `Processed` any more — the persistent `InterpretationRun`
    // (`debug_prompt` / `debug_response`) is the post-hoc lookup channel.
    let _ = debug; // consumed by the interpretation engine → InterpretationRun
    let ev = AutoProcessorEvent::new(&uuid, &cfg.processor_id, AutoProcessorStep::Processed)
        .with_agent_did(&me)
        .with_items(&item_ids)
        .with_batch_key(&batch_key_hex)
        .with_bases(&bases);
    emit(ev).await;
    // Neighbourhood-state: pass complete on this executor. Consumers use
    // this to close out the `Claimed` row they showed for the same
    // `batch_key`.
    emit_neighbourhood_state(AutoProcessorNeighbourhoodState::new(
        &uuid,
        &cfg.processor_id,
        &me,
        &batch_key_hex,
        NeighbourhoodPhase::Finished,
    ))
    .await;

    log::info!(
        "✅ ⚙️ auto-processor task completed processor={} items={} bases={} latency={}ms",
        cfg.processor_id,
        item_ids.len(),
        bases.len(),
        pass_started.elapsed().as_millis()
    );
    Ok(PassOutcome::Won { bases })
}

/// Stand-ins for what a unit test cannot run inside [`run_one_pass`]: the LLM,
/// and a failing claim re-read after the interpretation.
#[cfg(test)]
pub(crate) mod test_hooks {
    use super::*;
    use crate::perspectives::interpretation::{
        apply_with_overlay, existing_instance_context, plan_interpretation_ops_with_context,
        InterpretationOp, ProposedInstance,
    };
    use crate::perspectives::model_query::types::{ModelShape, Scope};

    #[derive(Clone, Default)]
    pub(crate) struct PassHooks {
        /// Written in place of the LLM's answer, with the pass cursor.
        pub interpret: Option<Vec<ProposedInstance>>,
        /// Fail the claim re-read that follows the interpretation.
        pub fail_confirm: bool,
        /// A peer claim on the batch, written after the run is minted.
        pub peer_claim: Option<String>,
        /// The lease counts as lost from the start of the pass.
        pub lose_lease: bool,
        /// The lease counts as lost once the stand-in interpretation ran.
        pub lose_lease_in_interpretation: bool,
        /// Set by either of the two above; read by `LeaseGuard::is_healthy`.
        pub lease_lost: Arc<AtomicBool>,
        /// The executor has no model: [`model_available`] answers `false`.
        pub no_model: Arc<AtomicBool>,
        /// Stands in for the AI service's readiness watch
        /// ([`model_readiness`]).
        pub model_readiness: Option<Arc<tokio::sync::watch::Sender<u64>>>,
        /// How many times a tick asked [`model_available`].
        pub model_checks: Arc<std::sync::atomic::AtomicUsize>,
    }

    tokio::task_local! {
        pub(crate) static HOOKS: PassHooks;
    }

    fn hooks() -> PassHooks {
        HOOKS.try_with(|h| h.clone()).unwrap_or_default()
    }

    /// Plan the canned proposals and write them through `apply_with_overlay`,
    /// as the interpretation engine does: the bases, the `mint_scopes` links
    /// and the run with `cursor`. `None` when no stand-in is set.
    pub(super) async fn interpret(
        perspective: &mut PerspectiveInstance,
        shapes: &[ModelShape],
        base_prefix: &str,
        cursor: &InterpretationRunCursor,
        processor_id: &str,
        mint_scopes: &[Scope],
        context: &AgentContext,
    ) -> anyhow::Result<Option<Vec<String>>> {
        let hooks = hooks();
        let Some(proposals) = hooks.interpret else {
            return Ok(None);
        };
        let existing = existing_instance_context(perspective, shapes, None).await?;
        let ops = plan_interpretation_ops_with_context(shapes, &proposals, base_prefix, &existing);
        let task = crate::types::AITask {
            model_id: "stub".to_string(),
            system_prompt: "stub".to_string(),
            prompt_examples: Vec::new(),
            ..Default::default()
        };
        apply_with_overlay(
            perspective,
            shapes,
            ops.clone(),
            &task,
            uuid::Uuid::new_v4().to_string(),
            chrono::Utc::now().timestamp_millis().to_string(),
            context,
            Some(cursor),
            None,
            mint_scopes,
        )
        .await?;
        if hooks.lose_lease_in_interpretation {
            hooks.lease_lost.store(true, Ordering::Relaxed);
        }
        if let Some(peer) = hooks.peer_claim {
            let expires = chrono::Utc::now().timestamp_millis() + 60_000;
            super::super::claim::write_claim(
                perspective,
                processor_id,
                &batch_key(&cursor.sources),
                &peer,
                expires,
                context,
            )
            .await?;
        }
        Ok(Some(
            ops.iter()
                .filter_map(|op| match op {
                    InterpretationOp::Create { base, .. } => Some(base.clone()),
                    _ => None,
                })
                .collect(),
        ))
    }

    pub(super) fn model_available() -> bool {
        HOOKS
            .try_with(|h| {
                h.model_checks.fetch_add(1, Ordering::Relaxed);
                !h.no_model.load(Ordering::Relaxed)
            })
            .unwrap_or(true)
    }

    pub(super) fn model_readiness() -> Option<tokio::sync::watch::Receiver<u64>> {
        HOOKS
            .try_with(|h| h.model_readiness.as_ref().map(|tx| tx.subscribe()))
            .ok()
            .flatten()
    }

    pub(super) fn lease_lost() -> bool {
        HOOKS
            .try_with(|h| h.lose_lease || h.lease_lost.load(Ordering::Relaxed))
            .unwrap_or(false)
    }

    pub(super) fn confirm_error() -> anyhow::Result<()> {
        if hooks().fail_confirm {
            anyhow::bail!("injected claim re-read failure");
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::perspectives::auto_processor::claim::{batch_key, write_claim};
    use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
    use crate::perspectives::model_query::types::Scope;
    use crate::presence::MANAGED_USER_ONLINE_WINDOW_S;
    use crate::types::LinkStatus;

    fn cfg(id: &str, debounce_ms: i64, batch_max: usize) -> AutoProcessorConfig {
        AutoProcessorConfig {
            processor_id: id.into(),
            source_scope_query: format!(
                "SELECT ?speaker ?text WHERE {{ ?s <ns://{id}/turn> ?t . }}"
            ),
            interpretation_classes: vec!["ns://Task".into()],
            debounce_ms,
            batch_min: 1,
            batch_max,
            claim_ttl_ms: 60_000,
            ..Default::default()
        }
    }

    fn pt(id: &str) -> PendingTurn {
        PendingTurn {
            id: id.to_string(),
            speaker: "s".into(),
            text: id.to_string(),
            timestamp: "ts".into(),
        }
    }

    fn rec(w: &mut WatcherState, proc: &str, id: &str, now: i64) {
        w.record_item(proc, pt(id), now);
    }

    fn ids(turns: &[PendingTurn]) -> Vec<String> {
        turns.iter().map(|t| t.id.clone()).collect()
    }

    /// A queued turn that a run consumed while the processor waited (no
    /// model, or past a batch cap) is pruned before the drain, and its id can
    /// be queued again later.
    #[test]
    fn retain_pending_drops_turns_that_are_no_longer_queueable() {
        let mut w = WatcherState::new();
        rec(&mut w, "p", "a", 0);
        rec(&mut w, "p", "b", 0);
        rec(&mut w, "p", "c", 0);
        w.retain_pending("p", |t| t.id != "b");
        assert_eq!(ids(&w.pending_for("p").unwrap().items), vec!["a", "c"]);
        // The pruned id is free again: a fresh record queues it.
        rec(&mut w, "p", "b", 1);
        assert_eq!(ids(&w.pending_for("p").unwrap().items), vec!["a", "c", "b"]);
        // An unknown processor is a no-op.
        w.retain_pending("q", |_| false);
    }

    // ---- turn_id -----------------------------------------------------------

    /// `turn_id` is deterministic, injective across field boundaries (including
    /// timestamp), and short (16 hex chars). Identical bodies at different
    /// timestamps are distinct; the same (speaker, text, timestamp) collapses.
    #[test]
    fn turn_id_is_deterministic_and_field_injective() {
        assert_eq!(turn_id("alice", "hi", "t1"), turn_id("alice", "hi", "t1"));
        assert_ne!(turn_id("alice", "hi", "t1"), turn_id("alic", "ehi", "t1"));
        assert_ne!(turn_id("alice", "hi", "t1"), turn_id("bob", "hi", "t1"));
        assert_ne!(
            turn_id("alice", "yes", "t1"),
            turn_id("alice", "yes", "t2"),
            "identical content at different times is a new turn"
        );
        assert_eq!(turn_id("alice", "hi", "t1").len(), 16);
        assert!(turn_id("alice", "hi", "t1")
            .chars()
            .all(|c| c.is_ascii_hexdigit()));
    }

    // ---- elect_author ------------------------------------------------------

    /// The first author in message order is us and we are (definitionally)
    /// present → we are elected regardless of who else is online. This is the
    /// common single-participant / I-spoke-first case.
    #[test]
    fn elect_author_elects_self_when_first_author() {
        let authors = vec!["did:key:me".into(), "did:key:bob".into()];
        let online = vec!["did:key:bob".into()];
        assert_eq!(
            elect_author(&authors, &online, "did:key:me"),
            AuthorElection::Me
        );
    }

    /// The first author precedes us in message order AND is online → stand
    /// down for them; they hold the data and are present. Message order, not
    /// DID order, decides — `zzz-alice` wins over us even though her DID sorts
    /// last, because she authored the first message.
    #[test]
    fn elect_author_stands_down_for_earlier_online_author() {
        let authors = vec!["did:key:zzz-alice".into(), "did:key:me".into()];
        let online = vec!["did:key:zzz-alice".into()];
        assert_eq!(
            elect_author(&authors, &online, "did:key:me"),
            AuthorElection::Other("did:key:zzz-alice".into())
        );
    }

    /// The first author is offline; the second author is us → we skip past the
    /// absent participant and are elected. This is Nico's "everyone else
    /// offline, eventually I find my own message and process" case.
    #[test]
    fn elect_author_skips_offline_author_to_reach_self() {
        let authors = vec!["did:key:alice".into(), "did:key:me".into()];
        let online: Vec<String> = vec![]; // alice dropped
        assert_eq!(
            elect_author(&authors, &online, "did:key:me"),
            AuthorElection::Me
        );
    }

    /// No author of the batch is online and we are not among the authors (a
    /// non-participant watching a synced transcript) → nobody processes. The
    /// strict "only participants process" branch — policy (b).
    #[test]
    fn elect_author_waits_when_no_author_online() {
        let authors = vec!["did:key:alice".into(), "did:key:bob".into()];
        let online: Vec<String> = vec![];
        assert_eq!(
            elect_author(&authors, &online, "did:key:non-participant"),
            AuthorElection::NoneOnline
        );
    }

    /// Earliest-in-order online author wins even when a later author is also
    /// online — order is the tiebreak, so election is deterministic across
    /// peers without a global clock.
    #[test]
    fn elect_author_picks_earliest_in_order_among_multiple_online() {
        let authors = vec!["did:key:alice".into(), "did:key:bob".into()];
        let online = vec!["did:key:bob".into(), "did:key:alice".into()];
        assert_eq!(
            elect_author(&authors, &online, "did:key:me"),
            AuthorElection::Other("did:key:alice".into())
        );
    }

    // ---- select_online_managed_users ---------------------------------------

    /// The supervisor filters by wall-clock freshness — users seen within the
    /// window get a loop; users beyond it do not. Empty-last-seen is the
    /// never-yet-authenticated case and is excluded (we do not want to spawn
    /// an LLM loop against a DID that has never touched the server).
    #[test]
    fn selects_users_within_freshness_window() {
        let now = 1_000_000_i64;
        let window = MANAGED_USER_ONLINE_WINDOW_S;
        let online = select_online_managed_users(
            vec![
                ("alice@x".into(), Some(now - 10)),         // seen 10s ago
                ("bob@x".into(), Some(now - window)),       // exactly on the edge, still in
                ("carol@x".into(), Some(now - window - 1)), // just past — out
                ("dave@x".into(), Some(now - 5_000)),       // long stale — out
                ("eve@x".into(), None),                     // never seen — out
            ],
            now,
        );
        assert_eq!(online, vec!["alice@x", "bob@x"]);
    }

    /// A last-seen slightly in the future (client clock skew) still counts
    /// as online — the effective timestamp is clamped forward-into-now. Only
    /// a stale absolute time-since-window pushes a user out.
    #[test]
    fn future_last_seen_is_treated_as_online() {
        let now = 1_000_000_i64;
        let online = select_online_managed_users(
            vec![
                ("skewed@x".into(), Some(now + 60)), // 1 min in the future
                (
                    "stale@x".into(),
                    Some(now - MANAGED_USER_ONLINE_WINDOW_S - 100),
                ), // past the window — out
            ],
            now,
        );
        assert_eq!(online, vec!["skewed@x"]);
    }

    /// Empty input → empty output; the supervisor treats an empty user list
    /// as "no managed users online right now" and spawns no loops.
    #[test]
    fn empty_input_selects_no_users() {
        let selected = select_online_managed_users(Vec::<(String, Option<i64>)>::new(), 1_000_000);
        assert!(selected.is_empty());
    }

    // ---- WatcherState -------------------------------------------------------

    /// Write-woken idle ticks back off: the floor doubles up to the ceiling,
    /// and one tick that leaves turns pending drops it to the base rate.
    #[test]
    fn idle_floor_backs_off_and_resets_when_turns_are_pending() {
        let mut delay = AUTO_PROCESSOR_TICK_MS;
        let mut idle_delays = Vec::new();
        for _ in 0..6 {
            delay = next_tick_delay_ms(delay, false);
            idle_delays.push(delay);
        }
        assert_eq!(idle_delays, vec![1_000, 2_000, 4_000, 4_000, 4_000, 4_000]);
        assert_eq!(
            next_tick_delay_ms(AUTO_PROCESSOR_IDLE_TICK_MAX_MS, true),
            AUTO_PROCESSOR_TICK_MS
        );
        assert_eq!(next_tick_delay_ms(0, false), AUTO_PROCESSOR_TICK_MS);
        assert_eq!(
            next_tick_delay_ms(u64::MAX, false),
            AUTO_PROCESSOR_IDLE_TICK_MAX_MS
        );
    }

    /// An idle loop waits the long fallback for a link write, or less when a
    /// deferral ends first: a backed-off batch is retried at the claim's
    /// expiry whether or not a link changed.
    #[test]
    fn idle_wait_is_the_fallback_unless_a_deferral_ends_sooner() {
        let mut w = WatcherState::new();
        assert_eq!(idle_wait_ms(&w, 1_000), AUTO_PROCESSOR_IDLE_FALLBACK_MS);
        w.defer_turns("p", &["a".into()], 1_000, 20_000);
        assert_eq!(idle_wait_ms(&w, 1_000), 20_000);
        assert_eq!(idle_wait_ms(&w, 16_000), 5_000);
        assert_eq!(
            idle_wait_ms(&w, 21_000),
            AUTO_PROCESSOR_IDLE_FALLBACK_MS,
            "an ended deferral no longer shortens the wait"
        );
        w.defer_turns("p", &["b".into()], 21_000, 600_000);
        assert_eq!(idle_wait_ms(&w, 21_000), AUTO_PROCESSOR_IDLE_FALLBACK_MS);
    }

    /// `has_pending` is what keeps the loop at the base rate: true from the
    /// first recorded turn until the queue is drained.
    #[test]
    fn has_pending_follows_record_and_drain() {
        let mut w = WatcherState::new();
        assert!(!w.has_pending());
        rec(&mut w, "p", "a", 1_000);
        assert!(w.has_pending());
        let c = cfg("p", 100, 32);
        assert_eq!(w.drain_ready_batch(&c, 1_050), None, "debounce not settled");
        assert!(w.has_pending());
        assert!(w.drain_ready_batch(&c, 1_100).is_some());
        assert!(!w.has_pending());
    }

    /// A queue left behind by a processor that is no longer declared is never
    /// drained, so it must not count as pending for the declared ones.
    #[test]
    fn has_pending_for_ignores_undeclared_processors() {
        let mut w = WatcherState::new();
        rec(&mut w, "removed", "a", 1_000);
        assert!(w.has_pending());
        assert!(!w.has_pending_for(["kept"]));
        assert!(w.has_pending_for(["kept", "removed"]));
    }

    /// Nothing recorded → `drain_ready_batch` returns None regardless of the
    /// elapsed time. The watcher-loop caller should just keep waiting.
    #[test]
    fn drain_returns_none_when_nothing_pending() {
        let mut w = WatcherState::new();
        let c = cfg("p", 1_000, 32);
        assert_eq!(w.drain_ready_batch(&c, 10_000), None);
    }

    /// A backed-off batch is held back until the claim TTL elapses, then
    /// becomes eligible again (the crashed-claimant recovery path). Deferrals
    /// are per-processor and expired entries are pruned rather than retained.
    #[test]
    fn deferred_turns_expire_and_are_processor_scoped() {
        let mut w = WatcherState::new();
        let ids = vec!["i1".to_string(), "i2".to_string()];
        w.defer_turns("p", &ids, 1_000, 60_000);

        assert!(w.is_deferred("p", "i1", 1_000));
        assert!(w.is_deferred("p", "i2", 60_000));
        assert!(!w.is_deferred("p", "i3", 1_000), "only the given ids");
        assert!(!w.is_deferred("other", "i1", 1_000), "per-processor");
        assert!(
            !w.is_deferred("p", "i1", 61_000),
            "past now+ttl the batch is eligible again"
        );

        // A later deferral prunes the expired entries instead of accumulating.
        w.defer_turns("p", &["i9".to_string()], 61_000, 60_000);
        assert!(!w.is_deferred("p", "i1", 61_000));
        assert!(w.is_deferred("p", "i9", 61_000));
    }

    /// A deferred id is not re-enqueued while its window is open, but the
    /// debounce clock is untouched, so unrelated turns still batch normally.
    #[test]
    fn deferred_ids_are_skipped_by_the_caller_not_the_queue() {
        let mut w = WatcherState::new();
        w.defer_turns("p", &["i1".to_string()], 1_000, 60_000);
        // `record_item` itself is unconditional — the tick consults
        // `is_deferred` before recording, so a caller that ignores it still
        // works exactly as before.
        rec(&mut w, "p", "i2", 1_000);
        assert_eq!(w.pending_for("p").expect("pending").items.len(), 1);
    }

    /// Stall-fallback clock: a batch we never stood down for never escalates;
    /// once stood down, it escalates only after `claim_ttl_ms` has elapsed; and
    /// clearing it resets the clock.
    #[test]
    fn standdown_escalates_only_after_claim_ttl() {
        let mut w = WatcherState::new();
        let ttl = 60_000;
        // Never stood down → never escalate.
        assert!(!w.should_escalate("k", 1_000_000, ttl));

        // First stand-down at t=1_000_000. `note_standdown` is first-write-wins.
        w.note_standdown("k".into(), 1_000_000);
        w.note_standdown("k".into(), 1_030_000); // ignored — keeps the earliest
        assert!(!w.should_escalate("k", 1_030_000, ttl)); // 30s < 60s
        assert!(w.should_escalate("k", 1_060_000, ttl)); // exactly ttl → escalate
        assert!(w.should_escalate("k", 1_120_000, ttl)); // well past

        // A different batch is independent.
        assert!(!w.should_escalate("other", 2_000_000, ttl));

        // Clearing resets: a later reuse of the key starts a fresh clock.
        w.clear_standdown("k");
        assert!(!w.should_escalate("k", 1_120_000, ttl));
    }

    /// Items recorded but the debounce window has not elapsed yet → None.
    /// (`now - last_touched = 500ms < 1_000ms`.)
    #[test]
    fn drain_returns_none_while_debounce_not_elapsed() {
        let mut w = WatcherState::new();
        rec(&mut w, "p", "i1", 10_000);
        rec(&mut w, "p", "i2", 10_400);
        let c = cfg("p", 1_000, 32);
        assert_eq!(w.drain_ready_batch(&c, 10_900), None);
    }

    /// Duplicate ids in the pending window are collapsed to one entry. Guards
    /// against noisy `link-added` streams (type + predicate + data links per
    /// node) fanning the batch out with the same id.
    #[test]
    fn record_dedupes_repeated_ids() {
        let mut w = WatcherState::new();
        rec(&mut w, "p", "i1", 100);
        rec(&mut w, "p", "i1", 200);
        rec(&mut w, "p", "i2", 300);
        rec(&mut w, "p", "i1", 400);
        let pending = w.pending_for("p").expect("pending exists");
        assert_eq!(
            ids(&pending.items),
            vec!["i1".to_string(), "i2".to_string()]
        );
        // last_touched advances only on a genuinely NEW id: i1@100 then i2@300.
        // The duplicate i1 re-emits at 200 and 400 must NOT bump it — otherwise
        // the polling loop's every-tick re-gather would reset the debounce
        // window forever and no batch would ever drain. So it's 300, not 400.
        assert_eq!(pending.last_touched_ms, 300);
    }

    /// Debounce elapsed + pending non-empty → drain returns everything (below
    /// the cap) and empties the queue.
    #[test]
    fn drain_returns_all_pending_after_debounce() {
        let mut w = WatcherState::new();
        rec(&mut w, "p", "i1", 1_000);
        rec(&mut w, "p", "i2", 1_500);
        let c = cfg("p", 1_000, 32);
        let batch = w
            .drain_ready_batch(&c, 3_000)
            .expect("debounce elapsed → batch");
        assert_eq!(ids(&batch), vec!["i1".to_string(), "i2".to_string()]);
        assert!(
            w.pending_for("p").unwrap().items.is_empty(),
            "drain must empty the queue when everything fits"
        );
    }

    /// batch_max caps a single drain; the overflow stays for the next
    /// window in FIFO order.
    #[test]
    fn drain_caps_at_batch_max_leaving_overflow() {
        let mut w = WatcherState::new();
        for i in 0..5 {
            rec(&mut w, "p", &format!("i{i}"), 1_000 + i as i64);
        }
        let c = cfg("p", 100, 2);
        let batch = w.drain_ready_batch(&c, 5_000).expect("batch");
        assert_eq!(ids(&batch), vec!["i0".to_string(), "i1".to_string()]);
        assert_eq!(
            ids(&w.pending_for("p").unwrap().items),
            vec!["i2".to_string(), "i3".to_string(), "i4".to_string()],
            "overflow must be preserved in insertion order for the next window"
        );
    }

    /// `batch_min` holds a below-threshold batch even after the debounce has
    /// settled — the Flux "wait for N inputs" rule. Two items pending, min is
    /// 3, no `max_wait_ms` → keep waiting (None) and leave the queue intact.
    #[test]
    fn drain_holds_below_batch_min() {
        let mut w = WatcherState::new();
        rec(&mut w, "p", "i1", 1_000);
        rec(&mut w, "p", "i2", 1_100);
        let mut c = cfg("p", 100, 32);
        c.batch_min = 3;
        assert_eq!(
            w.drain_ready_batch(&c, 5_000),
            None,
            "below batch_min with no max_wait must keep waiting"
        );
        assert_eq!(
            w.pending_for("p").unwrap().items.len(),
            2,
            "held batch stays queued"
        );
    }

    /// Once `batch_min` items have accumulated (debounce settled), the batch
    /// drains normally.
    #[test]
    fn drain_fires_at_batch_min() {
        let mut w = WatcherState::new();
        rec(&mut w, "p", "i1", 1_000);
        rec(&mut w, "p", "i2", 1_100);
        rec(&mut w, "p", "i3", 1_200);
        let mut c = cfg("p", 100, 32);
        c.batch_min = 3;
        let batch = w.drain_ready_batch(&c, 5_000).expect("batch");
        assert_eq!(
            ids(&batch),
            vec!["i1".to_string(), "i2".to_string(), "i3".to_string()]
        );
    }

    /// `max_wait_ms` is the safety valve: a sub-`batch_min` batch drains once
    /// the oldest item has waited long enough, so it is never orphaned. Item
    /// first seen at t=1_000, max_wait=2_000 → still held at t=2_500 relative
    /// to... no: elapsed since first_touched (1_000) at now=3_500 is 2_500 ≥
    /// 2_000 → drains despite being below min.
    #[test]
    fn drain_flushes_below_min_after_max_wait() {
        let mut w = WatcherState::new();
        rec(&mut w, "p", "i1", 1_000);
        rec(&mut w, "p", "i2", 1_100);
        let mut c = cfg("p", 100, 32);
        c.batch_min = 5;
        c.max_wait_ms = Some(2_000);
        // Debounce settled (no arrival since 1_100) and 3_500-1_000=2_500 ≥
        // 2_000 max_wait → flush the partial batch.
        let batch = w.drain_ready_batch(&c, 3_500).expect("flush");
        assert_eq!(
            ids(&batch),
            vec!["i1".to_string(), "i2".to_string()],
            "max_wait must flush a sub-min batch rather than orphan it"
        );
    }

    /// `max_wait_ms` does not fire early: before the oldest item ages past the
    /// window, a sub-min batch is still held.
    #[test]
    fn drain_respects_max_wait_before_expiry() {
        let mut w = WatcherState::new();
        rec(&mut w, "p", "i1", 1_000);
        let mut c = cfg("p", 100, 32);
        c.batch_min = 5;
        c.max_wait_ms = Some(2_000);
        // 1_500-1_000 = 500 < 2_000 → still waiting (debounce already settled).
        assert_eq!(w.drain_ready_batch(&c, 1_500), None);
    }

    /// A lively stream resets the 15s pause on every new turn, so the quiet
    /// window never elapses. The oldest turn's `max_wait_ms` is a deadline,
    /// not another pause: it still reads the batch. `last_touched_ms` moves
    /// on each new id; `first_touched_ms` does not. A batch that then goes
    /// quiet is still read once the 15s pause elapses, and not before.
    #[test]
    fn drain_reads_at_max_wait_while_turns_keep_arriving() {
        let mut w = WatcherState::new();
        let mut c = cfg("p", 15_000, 32);
        c.max_wait_ms = Some(60_000);

        let mut seen = Vec::new();
        // t = 0, 5s, …, 55s. Each arrival resets the 15s pause, and the
        // oldest turn is still inside the 60s longest wait.
        for i in 0..=11 {
            let now = i * 5_000;
            let id = format!("t{i}");
            rec(&mut w, "p", &id, now);
            seen.push(id);
            assert_eq!(
                w.drain_ready_batch(&c, now),
                None,
                "no read at t={now}: the pause just reset and max_wait has not elapsed"
            );
        }
        assert_eq!(
            w.drain_ready_batch(&c, 59_999),
            None,
            "one millisecond before the longest wait, still no read"
        );

        // A turn lands as the oldest one reaches max_wait, so the pause has
        // had no quiet time at all.
        rec(&mut w, "p", "t12", 60_000);
        seen.push("t12".into());
        let batch = w
            .drain_ready_batch(&c, 60_000)
            .expect("the longest wait reads the batch although a turn just arrived");
        assert_eq!(ids(&batch), seen);

        // The queue drained empty, so the next turn arms a fresh deadline.
        // Nothing further arrives: the 15s pause still reads it, and not early.
        rec(&mut w, "p", "quiet", 70_000);
        assert_eq!(
            w.drain_ready_batch(&c, 84_999),
            None,
            "a quiet batch waits out the 15s pause"
        );
        let quiet = w
            .drain_ready_batch(&c, 85_000)
            .expect("a quiet batch is read after the 15s pause");
        assert_eq!(ids(&quiet), vec!["quiet".to_string()]);
    }

    /// A peer already read the older turns, so `retain_pending` drops them
    /// while a younger turn stays queued. The deadline moves to that turn's
    /// own enqueue time: it is not read on the expired deadline of the turns
    /// that left, and the wait does not start again from the prune.
    #[test]
    fn prune_keeps_the_younger_turns_own_wait() {
        let mut w = WatcherState::new();
        let mut c = cfg("p", 15_000, 32);
        c.batch_min = 5;
        c.max_wait_ms = Some(60_000);

        rec(&mut w, "p", "old-a", 0);
        rec(&mut w, "p", "old-b", 1_000);
        rec(&mut w, "p", "young", 50_000);
        w.retain_pending("p", |t| t.id == "young");
        assert_eq!(
            ids(&w.pending_for("p").unwrap().items),
            vec!["young".to_string()]
        );

        // The pruned turns' deadline (t = 0 + 60s) has passed. `young` has
        // waited 10s: under its 15s pause and under its own 60s.
        assert_eq!(
            w.drain_ready_batch(&c, 60_000),
            None,
            "a pruned deadline must not read the younger turn"
        );
        assert_eq!(
            w.drain_ready_batch(&c, 64_999),
            None,
            "still inside the younger turn's own pause"
        );
        // Pause elapsed (50_000 + 15_000). Under batch_min, and its own
        // max wait (110_000) has not, so the queue stays.
        assert_eq!(
            w.drain_ready_batch(&c, 65_000),
            None,
            "the pause alone does not read a queue under batch_min"
        );
        assert_eq!(
            w.drain_ready_batch(&c, 109_999),
            None,
            "one millisecond before the younger turn's own max wait"
        );
        let batch = w
            .drain_ready_batch(&c, 110_000)
            .expect("the younger turn is read at its own enqueue time plus max_wait");
        assert_eq!(ids(&batch), vec!["young".to_string()]);

        // batch_min 1: the same prune reads on the younger turn's own pause,
        // not before it and not on the pruned turns' deadline.
        let mut w = WatcherState::new();
        let mut c = cfg("p", 15_000, 32);
        c.max_wait_ms = Some(60_000);
        rec(&mut w, "p", "old", 0);
        rec(&mut w, "p", "young", 50_000);
        w.retain_pending("p", |t| t.id == "young");
        assert_eq!(
            w.drain_ready_batch(&c, 60_000),
            None,
            "the pruned deadline has passed but the younger pause has not"
        );
        assert_eq!(w.drain_ready_batch(&c, 64_999), None);
        let batch = w
            .drain_ready_batch(&c, 65_000)
            .expect("the younger turn is read when its own pause elapses");
        assert_eq!(ids(&batch), vec!["young".to_string()]);
    }

    /// `batch_max` drains only the oldest turn. The overflow keeps its own
    /// enqueue time as the deadline. debounce 15s, max wait 60s, batch_max 1:
    /// A at t = 0, B at t = 59s. Draining A at t = 60s must not read B at
    /// t = 60.5s (B has waited 1.5s). B is read at its own enqueue plus the
    /// max wait, not from the drain and not from A's enqueue.
    #[test]
    fn partial_drain_keeps_the_overflow_turns_own_wait() {
        let mut w = WatcherState::new();
        let mut c = cfg("p", 15_000, 1);
        c.batch_min = 5;
        c.max_wait_ms = Some(60_000);

        rec(&mut w, "p", "A", 0);
        rec(&mut w, "p", "B", 59_000);

        let batch = w
            .drain_ready_batch(&c, 60_000)
            .expect("A has waited max_wait");
        assert_eq!(ids(&batch), vec!["A".to_string()]);

        assert_eq!(
            w.drain_ready_batch(&c, 60_500),
            None,
            "B has waited 1.5s, not the pause and not its own max wait"
        );
        // B's pause elapsed (59_000 + 15_000). The queue is under batch_min
        // and B's own max wait (119_000) has not.
        assert_eq!(
            w.drain_ready_batch(&c, 74_000),
            None,
            "the pause alone does not read a queue under batch_min"
        );
        assert_eq!(
            w.drain_ready_batch(&c, 118_999),
            None,
            "one millisecond before B's own max wait"
        );
        let b = w
            .drain_ready_batch(&c, 119_000)
            .expect("B is read at its own enqueue time plus max_wait, not restarted at the drain");
        assert_eq!(ids(&b), vec!["B".to_string()]);
    }

    /// Overflow that has already waited its own `max_wait_ms` is read on the
    /// next drain, at once. A younger overflow turn is not: after the older
    /// overflow leaves, the deadline is the younger turn's enqueue time.
    #[test]
    fn partial_drain_reads_an_overflow_turn_already_past_its_own_wait() {
        let mut w = WatcherState::new();
        let mut c = cfg("p", 15_000, 1);
        c.batch_min = 5;
        c.max_wait_ms = Some(60_000);

        rec(&mut w, "p", "old", 0);
        rec(&mut w, "p", "also-old", 0);
        rec(&mut w, "p", "young", 59_000);

        let first = w
            .drain_ready_batch(&c, 60_000)
            .expect("the oldest turn is due");
        assert_eq!(ids(&first), vec!["old".to_string()]);

        let second = w
            .drain_ready_batch(&c, 60_000)
            .expect("an overflow turn enqueued at the same time is already past its own max wait");
        assert_eq!(ids(&second), vec!["also-old".to_string()]);

        assert_eq!(
            w.drain_ready_batch(&c, 60_000),
            None,
            "the younger overflow turn has waited 1s, not its own 60s"
        );
        assert_eq!(
            ids(&w.pending_for("p").unwrap().items),
            vec!["young".to_string()]
        );
    }

    /// Per-processor state is isolated: draining one processor's queue does
    /// not touch another's, and their debounce windows tick independently.
    #[test]
    fn per_processor_state_is_isolated() {
        let mut w = WatcherState::new();
        rec(&mut w, "a", "a-1", 1_000);
        rec(&mut w, "b", "b-1", 2_000);
        let ca = cfg("a", 100, 32);
        let cb = cfg("b", 100, 32);
        let batch_a = w.drain_ready_batch(&ca, 1_500).expect("a");
        assert_eq!(ids(&batch_a), vec!["a-1".to_string()]);
        assert!(
            w.pending_for("a").unwrap().items.is_empty(),
            "'a' drained, 'b' untouched"
        );
        assert_eq!(
            ids(&w.pending_for("b").unwrap().items),
            vec!["b-1".to_string()],
            "'b' state untouched by 'a' drain"
        );
        let batch_b = w.drain_ready_batch(&cb, 2_500).expect("b");
        assert_eq!(ids(&batch_b), vec!["b-1".to_string()]);
    }

    // ---- parse_dedup_strategy_json -----------------------------------------

    #[test]
    fn parse_dedup_none_returns_default() {
        assert!(matches!(
            parse_dedup_strategy_json(None),
            DedupStrategy::NormalizedString
        ));
    }

    #[test]
    fn parse_dedup_normalized_kind() {
        assert!(matches!(
            parse_dedup_strategy_json(Some(r#"{"kind":"normalized"}"#)),
            DedupStrategy::NormalizedString
        ));
    }

    #[test]
    fn parse_dedup_semantic_full_shape() {
        let strat = parse_dedup_strategy_json(Some(
            r#"{"kind":"semantic","model":"nomic","threshold":0.8}"#,
        ));
        match strat {
            DedupStrategy::Semantic { model, threshold } => {
                assert_eq!(model, "nomic");
                assert!((threshold - 0.8).abs() < 1e-4);
            }
            other => panic!("expected Semantic, got {other:?}"),
        }
    }

    /// `semantic` missing a required field → default. Silent behaviour would
    /// hide a config bug; the runner instead falls back and warn-logs.
    #[test]
    fn parse_dedup_semantic_incomplete_falls_back() {
        assert!(matches!(
            parse_dedup_strategy_json(Some(r#"{"kind":"semantic","base_url":"x"}"#)),
            DedupStrategy::NormalizedString
        ));
    }

    /// Unparseable JSON and unknown `kind` both fall back to the default.
    #[test]
    fn parse_dedup_bad_json_or_unknown_kind_falls_back() {
        assert!(matches!(
            parse_dedup_strategy_json(Some("not json at all")),
            DedupStrategy::NormalizedString
        ));
        assert!(matches!(
            parse_dedup_strategy_json(Some(r#"{"kind":"martian-vector-dedup"}"#)),
            DedupStrategy::NormalizedString
        ));
    }

    // ---- run_one_pass -------------------------------------------------------

    /// If another peer already holds an unexpired claim on the same batch,
    /// `run_one_pass` short-circuits with `BackedOff` before touching the
    /// LLM or attempting shape loads. Verified with a smaller-DID seed
    /// claim (`aaa:incumbent` sorts before any `did:key:...`).
    #[tokio::test]
    async fn run_one_pass_backs_off_when_batch_already_claimed() {
        let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
        let cfg = cfg("proc", 100, 32);
        let items = vec![pt("i1"), pt("i2")];
        let key = batch_key(&ids(&items));
        write_claim(&mut p, "proc", &key, "aaa:incumbent", 60_000, &ctx)
            .await
            .expect("seed incumbent");

        let outcome = run_one_pass(&mut p, &cfg, &items, 1_000, &ctx, false, 0)
            .await
            .expect("run_one_pass");
        assert!(
            matches!(&outcome, PassOutcome::BackedOff { holder } if holder == "aaa:incumbent"),
            "expected BackedOff{{holder: aaa:incumbent}}, got {outcome:?}"
        );
    }

    /// Won the claim but the configured class has no matching shape (none
    /// registered on the perspective) → the pass short-circuits with
    /// `ShapesMissing` before calling the interpretation engine. Proves
    /// the runner never invokes the LLM on a misconfigured pass.
    #[tokio::test]
    async fn run_one_pass_reports_missing_shapes_without_touching_llm() {
        let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
        let mut cfg = cfg("proc", 100, 32);
        cfg.interpretation_classes = vec!["ns://Unregistered".into()];
        let items = vec![pt("i1")];
        let outcome = run_one_pass(&mut p, &cfg, &items, 1_000, &ctx, false, 0)
            .await
            .expect("run_one_pass");
        match outcome {
            PassOutcome::ShapesMissing { missing } => {
                assert_eq!(missing, vec!["ns://Unregistered".to_string()]);
            }
            other => panic!("expected ShapesMissing, got {other:?}"),
        }
    }

    /// The claim re-read after the interpretation fails. The bases, the
    /// scope links and the cursor were written in one commit, so both scope
    /// links must still be there, and the pass must not report `Processed`.
    #[tokio::test]
    async fn run_one_pass_keeps_both_scope_links_when_the_claim_reread_fails() {
        use crate::perspectives::auto_processor::cursor::load_processed_source_ids;
        use crate::perspectives::interpretation_test_support::{proposal, TASK_SDNA};

        let (mut p, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        let mut cfg = cfg("proc", 100, 32);
        cfg.interpretation_classes = vec![shapes[0].target_class.clone()];
        cfg.mint_scopes = vec![
            Scope::Raw {
                id: "soa://project/42".into(),
                predicate: "soa://contains".into(),
            },
            Scope::Raw {
                id: "soa://inbox".into(),
                predicate: "soa://holds".into(),
            },
        ];
        let items = vec![pt("i1"), pt("i2")];
        let hooks = test_hooks::PassHooks {
            interpret: Some(vec![proposal(
                "Task",
                None,
                &[("title", serde_json::json!("Ship the parser"))],
            )]),
            fail_confirm: true,
            ..Default::default()
        };
        let now = chrono::Utc::now().timestamp_millis();
        let mut rx = super::super::events::subscribe().await;

        let result = test_hooks::HOOKS
            .scope(
                hooks,
                run_one_pass(&mut p, &cfg, &items, now, &ctx, false, 0),
            )
            .await;
        let err = result.expect_err("the injected re-read error must propagate");
        assert!(
            format!("{err:#}").contains("injected claim re-read failure"),
            "unexpected error: {err:#}"
        );

        let processed = load_processed_source_ids(&p, "proc", now, None)
            .await
            .expect("load cursor");
        assert!(
            processed.contains("i1") && processed.contains("i2"),
            "the interpretation committed the cursor before the re-read: {processed:?}"
        );

        let links = p
            .get_links(&crate::types::LinkQuery {
                source: Some("soa://project/42".into()),
                predicate: Some("soa://contains".into()),
                ..Default::default()
            })
            .await
            .expect("get_links");
        let base_prefix = "ad4m://autoprocessor/proc/instance/";
        assert_eq!(
            links.len(),
            1,
            "the fresh base must be linked under the first scope: {links:?}"
        );
        assert!(
            links[0].data.target.starts_with(base_prefix),
            "linked target is the minted base: {}",
            links[0].data.target
        );
        let second = p
            .get_links(&crate::types::LinkQuery {
                source: Some("soa://inbox".into()),
                predicate: Some("soa://holds".into()),
                ..Default::default()
            })
            .await
            .expect("get_links");
        assert_eq!(
            second.len(),
            1,
            "the fresh base must be linked under the second scope: {second:?}"
        );
        assert_eq!(second[0].data.target, links[0].data.target);

        // The pass has ended, so every event it emitted is already queued.
        let processed = super::super::events::next_event_matching(
            &mut rx,
            std::time::Duration::from_millis(100),
            |ev| ev.perspective_uuid == p.uuid && ev.step == AutoProcessorStep::Processed,
        )
        .await;
        assert!(
            processed.is_none(),
            "a failed re-read must not emit Processed"
        );
    }

    /// A peer claim with a smaller DID syncs during the pass. `confirm_claim`
    /// must back off before `Processed`: the fresh bases are linked, the
    /// pass returns `BackedOff`, and the neighbourhood-state `Claimed` row is
    /// closed with `Abandoned`, not `Finished`. Data, #1445.
    #[tokio::test]
    async fn run_one_pass_backs_off_at_confirm_when_a_smaller_claim_arrives() {
        use super::super::events::{
            subscribe_neighbourhood_state, AutoProcessorNeighbourhoodState,
        };
        use crate::perspectives::interpretation_test_support::{proposal, TASK_SDNA};

        let (mut p, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        let mut cfg = cfg("proc", 100, 32);
        cfg.interpretation_classes = vec![shapes[0].target_class.clone()];
        cfg.mint_scopes = vec![Scope::Raw {
            id: "soa://project/42".into(),
            predicate: "soa://contains".into(),
        }];
        let items = vec![pt("i1"), pt("i2")];
        let key = batch_key(&ids(&items));
        let hooks = test_hooks::PassHooks {
            interpret: Some(vec![proposal(
                "Task",
                None,
                &[("title", serde_json::json!("Ship the parser"))],
            )]),
            peer_claim: Some("aaa:peer".into()),
            ..Default::default()
        };
        let now = chrono::Utc::now().timestamp_millis();
        let mut rx = super::super::events::subscribe().await;
        let mut nh = subscribe_neighbourhood_state().await;

        let outcome = test_hooks::HOOKS
            .scope(
                hooks,
                run_one_pass(&mut p, &cfg, &items, now, &ctx, false, 0),
            )
            .await
            .expect("run_one_pass");
        assert!(
            matches!(&outcome, PassOutcome::BackedOff { holder } if holder == "aaa:peer"),
            "expected BackedOff{{holder: aaa:peer}}, got {outcome:?}"
        );

        let links = p
            .get_links(&crate::types::LinkQuery {
                source: Some("soa://project/42".into()),
                predicate: Some("soa://contains".into()),
                ..Default::default()
            })
            .await
            .expect("get_links");
        assert_eq!(links.len(), 1, "the fresh base must be linked: {links:?}");

        while let Ok(json) = rx.try_recv() {
            let ev: AutoProcessorEvent = serde_json::from_str(&json).expect("event json");
            assert!(
                !(ev.perspective_uuid == p.uuid && ev.step == AutoProcessorStep::Processed),
                "a pass that backed off at confirm must not emit Processed"
            );
        }
        let mut phases = Vec::new();
        while let Ok(json) = nh.try_recv() {
            let ev: AutoProcessorNeighbourhoodState =
                serde_json::from_str(&json).expect("state json");
            if ev.perspective_uuid == p.uuid && ev.batch_key == key {
                phases.push(ev.phase);
            }
        }
        assert_eq!(
            phases,
            vec![NeighbourhoodPhase::Claimed, NeighbourhoodPhase::Abandoned],
            "the Claimed row must be closed with Abandoned"
        );
    }

    /// Run a pass whose lease is lost at the point `hooks` says; return its
    /// outcome, whether it emitted `Processed`, the neighbourhood-state
    /// phases of its batch, and the links under its mint scope.
    async fn run_pass_with_lost_lease(
        hooks: test_hooks::PassHooks,
    ) -> (
        PassOutcome,
        bool,
        Vec<NeighbourhoodPhase>,
        Vec<crate::types::DecoratedLinkExpression>,
    ) {
        use super::super::events::{
            subscribe_neighbourhood_state, AutoProcessorNeighbourhoodState,
        };
        use crate::perspectives::interpretation_test_support::{proposal, TASK_SDNA};

        let (mut p, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        let mut cfg = cfg("proc", 100, 32);
        cfg.interpretation_classes = vec![shapes[0].target_class.clone()];
        cfg.mint_scopes = vec![Scope::Raw {
            id: "soa://project/42".into(),
            predicate: "soa://contains".into(),
        }];
        let items = vec![pt("i1"), pt("i2")];
        let key = batch_key(&ids(&items));
        let hooks = test_hooks::PassHooks {
            interpret: Some(vec![proposal(
                "Task",
                None,
                &[("title", serde_json::json!("Ship the parser"))],
            )]),
            ..hooks
        };
        let now = chrono::Utc::now().timestamp_millis();
        let mut rx = super::super::events::subscribe().await;
        let mut nh = subscribe_neighbourhood_state().await;

        let outcome = test_hooks::HOOKS
            .scope(
                hooks,
                run_one_pass(&mut p, &cfg, &items, now, &ctx, false, 0),
            )
            .await
            .expect("run_one_pass");

        let mut processed = false;
        while let Ok(json) = rx.try_recv() {
            let ev: AutoProcessorEvent = serde_json::from_str(&json).expect("event json");
            processed |= ev.perspective_uuid == p.uuid && ev.step == AutoProcessorStep::Processed;
        }
        let mut phases = Vec::new();
        while let Ok(json) = nh.try_recv() {
            let ev: AutoProcessorNeighbourhoodState =
                serde_json::from_str(&json).expect("state json");
            if ev.perspective_uuid == p.uuid && ev.batch_key == key {
                phases.push(ev.phase);
            }
        }
        let links = p
            .get_links(&crate::types::LinkQuery {
                source: Some("soa://project/42".into()),
                predicate: Some("soa://contains".into()),
                ..Default::default()
            })
            .await
            .expect("get_links");
        (outcome, processed, phases, links)
    }

    /// A lease lost before the interpretation: the pass backs off without
    /// interpreting, and the `Claimed` row is closed with `Abandoned`.
    #[tokio::test]
    async fn run_one_pass_abandons_when_the_lease_is_lost_before_interpretation() {
        let (outcome, processed, phases, links) = run_pass_with_lost_lease(test_hooks::PassHooks {
            lose_lease: true,
            ..Default::default()
        })
        .await;
        assert!(
            matches!(&outcome, PassOutcome::BackedOff { holder } if holder == "(claim expired mid-pass)"),
            "expected BackedOff before interpretation, got {outcome:?}"
        );
        assert!(!processed, "a lost lease must not emit Processed");
        assert!(links.is_empty(), "nothing was interpreted: {links:?}");
        assert_eq!(
            phases,
            vec![NeighbourhoodPhase::Claimed, NeighbourhoodPhase::Abandoned],
            "the Claimed row must be closed with Abandoned"
        );
    }

    /// A lease lost during the interpretation: the fresh bases are linked,
    /// the pass backs off, and the `Claimed` row is closed with `Abandoned`.
    #[tokio::test]
    async fn run_one_pass_abandons_when_the_lease_is_lost_during_interpretation() {
        let (outcome, processed, phases, links) = run_pass_with_lost_lease(test_hooks::PassHooks {
            lose_lease_in_interpretation: true,
            ..Default::default()
        })
        .await;
        assert!(
            matches!(&outcome, PassOutcome::BackedOff { holder } if holder == "(claim lost during interpretation)"),
            "expected BackedOff after interpretation, got {outcome:?}"
        );
        assert!(!processed, "a lost lease must not emit Processed");
        assert_eq!(links.len(), 1, "the fresh base must be linked: {links:?}");
        assert_eq!(
            phases,
            vec![NeighbourhoodPhase::Claimed, NeighbourhoodPhase::Abandoned],
            "the Claimed row must be closed with Abandoned"
        );
    }

    /// A smaller peer claim lands while the pass waits in `settle_claim`.
    /// The pass must back off before the interpretation runs: no cursor, no
    /// `Claimed`. Data, #1445.
    #[tokio::test]
    async fn run_one_pass_backs_off_in_settle_before_the_interpretation() {
        use crate::perspectives::auto_processor::claim::active_claimants;
        use crate::perspectives::auto_processor::cursor::load_processed_source_ids;
        use crate::perspectives::interpretation_test_support::{proposal, TASK_SDNA};

        let (mut p, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        let mut cfg = cfg("proc", 100, 32);
        cfg.interpretation_classes = vec![shapes[0].target_class.clone()];
        let items = vec![pt("i1"), pt("i2")];
        let key = batch_key(&ids(&items));
        let me = did_for_context(&ctx).expect("did");
        let hooks = test_hooks::PassHooks {
            interpret: Some(vec![proposal(
                "Task",
                None,
                &[("title", serde_json::json!("Ship the parser"))],
            )]),
            ..Default::default()
        };
        let now = chrono::Utc::now().timestamp_millis();
        let mut rx = super::super::events::subscribe().await;

        // Write the peer claim only once our own claim is in: `try_claim` has
        // then returned `Won`, and only the settle wait can see the peer.
        let mut peer = p.clone();
        let (ctx_w, key_w) = (ctx.clone(), key.clone());
        let writer = tokio::spawn(async move {
            let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
            loop {
                let t = chrono::Utc::now().timestamp_millis();
                if active_claimants(&peer, "proc", &key_w, t)
                    .await
                    .expect("read claims")
                    .contains(&me)
                {
                    break;
                }
                assert!(
                    std::time::Instant::now() < deadline,
                    "own claim never appeared"
                );
                tokio::time::sleep(std::time::Duration::from_millis(5)).await;
            }
            tokio::time::sleep(std::time::Duration::from_millis(50)).await;
            let expires = chrono::Utc::now().timestamp_millis() + 60_000;
            write_claim(&mut peer, "proc", &key_w, "aaa:peer", expires, &ctx_w)
                .await
                .expect("peer claim");
        });

        let outcome = test_hooks::HOOKS
            .scope(
                hooks,
                run_one_pass(&mut p, &cfg, &items, now, &ctx, false, 2_000),
            )
            .await
            .expect("run_one_pass");
        writer.await.expect("writer");
        assert!(
            matches!(&outcome, PassOutcome::BackedOff { holder } if holder == "aaa:peer"),
            "expected BackedOff{{holder: aaa:peer}}, got {outcome:?}"
        );

        let processed = load_processed_source_ids(&p, "proc", now, None)
            .await
            .expect("load cursor");
        assert!(
            processed.is_empty(),
            "the interpretation must not run after a settle back-off: {processed:?}"
        );
        while let Ok(json) = rx.try_recv() {
            let ev: AutoProcessorEvent = serde_json::from_str(&json).expect("event json");
            assert!(
                !(ev.perspective_uuid == p.uuid
                    && matches!(
                        ev.step,
                        AutoProcessorStep::Claimed | AutoProcessorStep::RunningInterpretation
                    )),
                "a settle back-off must stop before {:?}",
                ev.step
            );
        }
    }

    // ---- mint scopes --------------------------------------------------------

    /// The targets of `source --predicate--> *`, with each link's status.
    async fn scope_targets(
        p: &PerspectiveInstance,
        source: &str,
        predicate: &str,
    ) -> std::collections::BTreeSet<String> {
        let links = p
            .get_links(&crate::types::LinkQuery {
                source: Some(source.into()),
                predicate: Some(predicate.into()),
                ..Default::default()
            })
            .await
            .expect("get_links");
        for l in &links {
            assert_eq!(l.status, Some(LinkStatus::Shared), "a scope link must sync");
        }
        links.iter().map(|l| l.data.target.clone()).collect()
    }

    fn two_raw_scopes() -> Vec<Scope> {
        vec![
            Scope::Raw {
                id: "soa://project/42".into(),
                predicate: "soa://contains".into(),
            },
            Scope::Raw {
                id: "soa://inbox".into(),
                predicate: "soa://holds".into(),
            },
        ]
    }

    /// A pass with two `Raw` scopes links every fresh base under both.
    #[tokio::test]
    async fn a_pass_links_every_fresh_base_under_every_scope() {
        use crate::perspectives::interpretation_test_support::{proposal, TASK_SDNA};

        let (mut p, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        let mut cfg = cfg("proc", 100, 32);
        cfg.interpretation_classes = vec![shapes[0].target_class.clone()];
        cfg.mint_scopes = two_raw_scopes();
        let items = vec![pt("i1"), pt("i2")];
        let hooks = test_hooks::PassHooks {
            interpret: Some(vec![
                proposal(
                    "Task",
                    None,
                    &[("title", serde_json::json!("Ship the parser"))],
                ),
                proposal(
                    "Task",
                    None,
                    &[("title", serde_json::json!("Write the docs"))],
                ),
            ]),
            ..Default::default()
        };
        let now = chrono::Utc::now().timestamp_millis();

        let outcome = test_hooks::HOOKS
            .scope(
                hooks,
                run_one_pass(&mut p, &cfg, &items, now, &ctx, false, 0),
            )
            .await
            .expect("run_one_pass");
        let PassOutcome::Won { bases } = outcome else {
            panic!("expected Won, got {outcome:?}");
        };
        assert_eq!(bases.len(), 2, "two fresh bases: {bases:?}");
        let expected: std::collections::BTreeSet<String> = bases.into_iter().collect();
        assert_eq!(
            scope_targets(&p, "soa://project/42", "soa://contains").await,
            expected,
            "every fresh base is under the first scope"
        );
        assert_eq!(
            scope_targets(&p, "soa://inbox", "soa://holds").await,
            expected,
            "every fresh base is under the second scope"
        );
    }

    /// A pass that updates a base that already exists writes no scope link
    /// for it: the plan's `Create` ops are the fresh bases.
    #[tokio::test]
    async fn an_upsert_of_a_pre_existing_base_gets_no_scope_link() {
        use crate::perspectives::interpretation_test_support::{proposal, TASK_SDNA};

        let (mut p, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        let mut unscoped = cfg("proc", 100, 32);
        unscoped.interpretation_classes = vec![shapes[0].target_class.clone()];
        let now = chrono::Utc::now().timestamp_millis();
        let first = test_hooks::PassHooks {
            interpret: Some(vec![proposal(
                "Task",
                None,
                &[("title", serde_json::json!("Ship the parser"))],
            )]),
            ..Default::default()
        };
        let outcome = test_hooks::HOOKS
            .scope(
                first,
                run_one_pass(&mut p, &unscoped, &[pt("i1")], now, &ctx, false, 0),
            )
            .await
            .expect("first pass");
        let PassOutcome::Won { bases } = outcome else {
            panic!("expected Won, got {outcome:?}");
        };
        assert_eq!(bases.len(), 1, "the first pass created the base: {bases:?}");

        let mut scoped = unscoped.clone();
        scoped.mint_scopes = two_raw_scopes();
        let second = test_hooks::PassHooks {
            interpret: Some(vec![proposal(
                "Task",
                Some(&bases[0]),
                &[("title", serde_json::json!("Ship the parser, rewritten"))],
            )]),
            ..Default::default()
        };
        let outcome = test_hooks::HOOKS
            .scope(
                second,
                run_one_pass(&mut p, &scoped, &[pt("i2")], now, &ctx, false, 0),
            )
            .await
            .expect("second pass");
        let PassOutcome::Won { bases: touched } = outcome else {
            panic!("expected Won, got {outcome:?}");
        };
        assert!(touched.is_empty(), "an update creates no base: {touched:?}");
        assert!(
            scope_targets(&p, "soa://project/42", "soa://contains")
                .await
                .is_empty(),
            "the pre-existing base is not linked under the first scope"
        );
        assert!(
            scope_targets(&p, "soa://inbox", "soa://holds")
                .await
                .is_empty(),
            "the pre-existing base is not linked under the second scope"
        );
    }

    /// A scope that is not `Raw` is refused with its index, and the pass
    /// writes nothing: no base, no link of the `Raw` scope before it, no
    /// cursor.
    #[tokio::test]
    async fn a_non_raw_scope_is_refused_and_nothing_is_written() {
        use crate::perspectives::auto_processor::cursor::load_processed_source_ids;
        use crate::perspectives::interpretation_test_support::{proposal, TASK_SDNA};

        let (mut p, shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
        let mut cfg = cfg("proc", 100, 32);
        cfg.interpretation_classes = vec![shapes[0].target_class.clone()];
        cfg.mint_scopes = vec![
            Scope::Raw {
                id: "soa://project/42".into(),
                predicate: "soa://contains".into(),
            },
            Scope::Model {
                model: "Project".into(),
                id: "soa://project/43".into(),
                field: None,
            },
        ];
        let hooks = test_hooks::PassHooks {
            interpret: Some(vec![proposal(
                "Task",
                None,
                &[("title", serde_json::json!("Ship the parser"))],
            )]),
            ..Default::default()
        };
        let now = chrono::Utc::now().timestamp_millis();

        let err = test_hooks::HOOKS
            .scope(
                hooks,
                run_one_pass(&mut p, &cfg, &[pt("i1")], now, &ctx, false, 0),
            )
            .await
            .expect_err("a Model scope must fail the pass");
        let msg = format!("{err:#}");
        assert!(
            msg.contains("mintScopes[1] must be a `Raw` scope"),
            "the error names the index and the shape: {msg}"
        );
        assert!(
            scope_targets(&p, "soa://project/42", "soa://contains")
                .await
                .is_empty(),
            "no link is written when a scope is refused"
        );
        let processed = load_processed_source_ids(&p, "proc", now, None)
            .await
            .expect("load cursor");
        assert!(processed.is_empty(), "no cursor: {processed:?}");
    }

    // ---- liveness-touch: idle reap is preserved, active pass is kept --------

    /// The LeaseGuard heartbeat refreshes `last_seen` during a long pass, which
    /// keeps the user in the online window. Simulated here via
    /// `select_online_managed_users`: a user freshly touched at `now - 10s` is
    /// still online, while one untouched at `now - 700s` is reaped. This
    /// documents the invariant that idle-loop reaping is NOT disabled — only
    /// passes that actually refresh `last_seen` stay alive (#1010).
    #[test]
    fn liveness_touch_keeps_active_user_and_reaps_idle_user() {
        let now = 2_000_000_i64;
        // `active` had last_seen refreshed 10s ago (simulates lease heartbeat).
        // `idle` had last_seen 700s ago (no heartbeat — idle loop).
        let online = select_online_managed_users(
            vec![
                ("active@x".into(), Some(now - 10)), // heartbeat touched last_seen
                ("idle@x".into(), Some(now - 700)),  // no activity — should be reaped
            ],
            now,
        );
        assert_eq!(
            online,
            vec!["active@x"],
            "idle user must be reaped; active must remain"
        );
    }

    /// A merged transcript keeps each turn as a fresh read would: a kept
    /// turn that is no longer queueable (consumed since, or out of the
    /// window) drops its text, and the result equals `set_transcript` over
    /// the same turns.
    #[test]
    fn a_merged_transcript_drops_the_text_of_turns_no_longer_queueable() {
        let c = cfg("merge", 0, 32);
        let mut reads = TickReads::default();
        reads.set_transcript(&c, 1, vec![pt("a"), pt("b")], |_, _| true);

        // Since then "a" was consumed, and "c" was added.
        let queueable = |id: &str, _: &str| id != "a";
        let merged = reads.merge_transcript(&c, 2, vec![pt("c")], queueable);
        assert_eq!(
            merged[0],
            CachedTurn::Consumed {
                id: "a".into(),
                timestamp: "ts".into(),
            },
            "a turn no longer queueable keeps no text"
        );

        let mut fresh = TickReads::default();
        let read = fresh.set_transcript(&c, 2, vec![pt("a"), pt("b"), pt("c")], queueable);
        assert_eq!(*merged, *read, "the merge holds what a fresh read holds");
        assert_eq!(reads.transcript(&c), Some((2, merged)));
    }
}
