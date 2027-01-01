//! Each mount's lifecycle in this perspective: whether it is active, and
//! its generation. The mount entries in force are the persisted intent
//! (`mount_entry`); this is the in-memory state every apply checks.
//! `mount`, `unmount` and `reconcile_mounts` move a mount between phases,
//! and every move takes a new generation. An inactive slot keeps a note of
//! why it is not active (waiting, pending the user's approval, refused).
//!
//! Each mount has one apply lock (its `MountSlot` mutex). Every write of
//! the mount — a snapshot, a pushed delta, a call's delta, the shape
//! install, the unmount — runs under it, and checks the generation it
//! started with before writing: a result fetched before an unmount finds
//! the generation moved on and is dropped, so the unmount wins. The lock
//! is never held across a call into a language: a run fetches from the
//! language first and takes the lock only to apply (a language whose
//! signal delivery waited on the lock would otherwise deadlock).
//!
//! Order: everything a mounted language reports carries a sequence number
//! (`next_mount_seq`) taken where its order is known — a pushed delta as
//! the language emits it, a call's delta as the call returns, a snapshot
//! and the shapes it installs before they are asked for. A delta applies
//! to a record only when it is newer than what the record last got
//! (`seen`) and than the last applied snapshot; a snapshot skips a record a newer delta wrote and is dropped
//! whole when a newer snapshot was applied. So an older delta never
//! regresses a record, and a snapshot read before a delta never sweeps the
//! delta's record. (Syncs never write shapes: only the member who mounts
//! does, with a new entry.)

use std::collections::{HashMap, HashSet};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};

use tokio::sync::{Mutex as AsyncMutex, Notify, OwnedMutexGuard};

tokio::task_local! {
    static MOUNT_APPLY: ();
}

/// True on the task that is applying a mount's own mirror write. That task
/// manages digests itself. Another task's removal is recorded even while
/// this task holds the apply lock.
pub(crate) fn mount_apply_owns_this_task() -> bool {
    MOUNT_APPLY.try_with(|_| ()).is_ok()
}

/// Run `fut` as the mount's own mirror write.
pub(crate) async fn within_mount_apply<F: std::future::Future>(fut: F) -> F::Output {
    MOUNT_APPLY.scope((), fut).await
}

use crate::languages::mount_types::{MountDelta, MountState};

/// The order of everything mounted languages report (see the module doc).
/// One counter for all languages; only the order matters.
static MOUNT_SEQ: AtomicU64 = AtomicU64::new(1);

/// The next sequence number for a delta or snapshot.
pub(crate) fn next_mount_seq() -> u64 {
    MOUNT_SEQ.fetch_add(1, Ordering::SeqCst)
}

/// Where a mount is in its lifecycle.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum MountPhase {
    /// Not mounted (never, or unmounted, or a mount link a restore has not
    /// picked up yet).
    Inactive,
    /// `mount` is fetching and installing; nothing else applies.
    Mounting,
    /// Mounted: syncs and deltas apply.
    Active,
}

/// One mount's state, behind its apply lock.
#[derive(Debug)]
pub(crate) struct MountSlot {
    pub(crate) phase: MountPhase,
    pub(crate) generation: u64,
    /// Entry authorising activation; None only during a local mount's preparation.
    pub(crate) entry_revision: Option<String>,
    pub(crate) observed_shapes_version: Option<String>,
    /// Sequence of the sync that recorded `observed_shapes_version`. An
    /// older sync does not overwrite a newer observation, even when the
    /// newer sync failed before its snapshot was applied.
    observed_seq: u64,
    /// The sequence number of the last applied snapshot.
    last_snapshot: u64,
    /// Per record address, the sequence number of the delta that last
    /// wrote it, kept only while newer than `last_snapshot`.
    seen: HashMap<String, u64>,
    /// Why an inactive mount is not active, and the hash of the entry the
    /// note is about (a new entry clears a refusal).
    pub(crate) note: Option<(MountState, String)>,
    /// Deltas that arrived while the mount was `Mounting`, with their
    /// sequence numbers (review finding 5); applied after the first
    /// snapshot. At most [`MAX_QUEUED_DELTAS`]; on overflow the queue is
    /// dropped and one sync runs after activation.
    pub(crate) queued: Vec<(MountDelta, u64)>,
    pub(crate) queue_overflowed: bool,
    /// Per record address, a digest of the links it last wrote (review
    /// finding 1): a resync rewrites only records whose digest changed and
    /// sweeps only addresses that left the snapshot, so an unchanged
    /// snapshot reads and writes nothing.
    pub(crate) digests: HashMap<String, u64>,
    /// Addresses that have marked links but no digest that matches them.
    /// The incremental sweep still removes them when they leave the snapshot.
    pub(crate) partial: HashSet<String>,
    /// Whether this generation has swept the ledger. A fresh slot, and a
    /// generation `enter` starts, has not. Set only after that sweep's
    /// removal commits, so a failed sweep is retried even after this
    /// snapshot has stored a digest.
    pub(crate) ledger_swept: bool,
    /// First observed time for records that omit a timestamp; stable across resyncs.
    pub(crate) fallback_times: HashMap<String, String>,
}

/// How many deltas a `Mounting` slot keeps (review finding 5).
pub(crate) const MAX_QUEUED_DELTAS: usize = 256;

impl MountSlot {
    /// Whether a run that started at `generation` may still apply.
    pub(crate) fn is_current(&self, generation: u64) -> bool {
        self.phase == MountPhase::Active && self.generation == generation
    }

    /// Whether a delta taken at `seq` is newer than what `address` holds.
    pub(crate) fn delta_applies(&self, address: &str, seq: u64) -> bool {
        seq > self.last_snapshot && self.seen.get(address).is_none_or(|s| seq > *s)
    }

    /// Record that a delta taken at `seq` wrote `address`.
    pub(crate) fn delta_applied(&mut self, address: &str, seq: u64) {
        self.seen.insert(address.to_string(), seq);
    }

    /// Whether a sync taken at `seq` is older than a snapshot already
    /// applied: it writes nothing.
    pub(crate) fn snapshot_is_stale(&self, seq: u64) -> bool {
        seq < self.last_snapshot
    }

    /// Whether a delta newer than a snapshot taken at `seq` wrote `address`:
    /// the snapshot leaves it alone.
    pub(crate) fn newer_than_snapshot(&self, address: &str, seq: u64) -> bool {
        self.seen.get(address).is_some_and(|s| *s > seq)
    }

    /// Keep a delta that arrived while `Mounting` (see `queued`).
    pub(crate) fn queue_delta(&mut self, delta: &MountDelta, seq: u64) {
        if self.queue_overflowed {
            return;
        }
        if self.queued.len() >= MAX_QUEUED_DELTAS {
            self.queued.clear();
            self.queue_overflowed = true;
            return;
        }
        self.queued.push((delta.clone(), seq));
    }

    /// Record that a snapshot taken at `seq` was applied.
    pub(crate) fn snapshot_applied(&mut self, seq: u64) {
        self.last_snapshot = seq;
        self.seen.retain(|_, s| *s > seq);
    }

    /// Record the shapes version `seq` read, unless a newer sync already did.
    pub(crate) fn note_observed_shapes(&mut self, seq: u64, version: &str) {
        if seq >= self.observed_seq {
            self.observed_shapes_version = Some(version.to_string());
            self.observed_seq = seq;
        }
    }

    /// `complete` stores `digest`. Anything else drops the previous digest:
    /// a later snapshot of the old record must not treat it as current.
    /// A partial write stays in `partial` while marked links remain.
    pub(crate) fn remember_record(
        &mut self,
        address: &str,
        digest: u64,
        complete: bool,
        marked_left: bool,
    ) {
        if complete {
            self.partial.remove(address);
            self.digests.insert(address.to_string(), digest);
        } else if marked_left {
            self.digests.remove(address);
            self.partial.insert(address.to_string());
        } else {
            self.digests.remove(address);
            self.partial.remove(address);
        }
    }

    pub(crate) fn forget_record(&mut self, address: &str) {
        self.digests.remove(address);
        self.partial.remove(address);
    }
}

/// Every mount slot of one perspective (`PerspectiveInstance::mount_lifecycles`).
#[derive(Debug, Default)]
pub(crate) struct MountLifecycles {
    slots: Mutex<HashMap<String, Arc<AsyncMutex<MountSlot>>>>,
    generations: AtomicU64,
    /// Serializes a join's check + owner mutation with reserving a first mount.
    /// Taken before any slot lock; never held across a language call.
    pub(crate) membership: Arc<AsyncMutex<()>>,
    /// Held from a mount's class ownership check through its shape
    /// install (`install_mount_shapes`). Taken under a slot's lock, never
    /// the other way round.
    install: AsyncMutex<()>,
    /// Wakes the resync loop for a reconcile: a remote diff brought a mount
    /// entry (`touches_mount`), or a local change wants its peers' state.
    pub(crate) reconcile: Arc<Notify>,
    /// Record addresses whose marked links were removed outside the mount
    /// apply. Consumed before the next digest comparison. Not the apply lock:
    /// a removal can land while that lock is held for a different record.
    pending_drops: Mutex<HashMap<String, HashSet<String>>>,
}

impl MountLifecycles {
    /// Remember that a marked link of `lang://address` was removed outside
    /// the mount's own apply. Idempotent.
    pub(crate) fn note_digest_drop(&self, lang: &str, address: &str) {
        self.pending_drops
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .entry(lang.to_string())
            .or_default()
            .insert(address.to_string());
    }

    /// Take the addresses removed outside the apply since the last call.
    pub(crate) fn take_digest_drops(&self, lang: &str) -> HashSet<String> {
        self.pending_drops
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .remove(lang)
            .unwrap_or_default()
    }

    /// `lang`'s slot when one already exists. Does not create a slot: a
    /// removal outside the mount must not invent lifecycle state.
    pub(crate) fn existing(&self, lang: &str) -> Option<Arc<AsyncMutex<MountSlot>>> {
        self.slots.lock().unwrap().get(lang).cloned()
    }

    /// Take `lang`'s apply lock (a new slot starts `Inactive`).
    pub(crate) async fn lock(&self, lang: &str) -> OwnedMutexGuard<MountSlot> {
        let slot = self
            .slots
            .lock()
            .unwrap()
            .entry(lang.to_string())
            .or_insert_with(|| {
                Arc::new(AsyncMutex::new(MountSlot {
                    phase: MountPhase::Inactive,
                    generation: 0,
                    entry_revision: None,
                    observed_shapes_version: None,
                    observed_seq: 0,
                    last_snapshot: 0,
                    seen: HashMap::new(),
                    note: None,
                    queued: Vec::new(),
                    queue_overflowed: false,
                    digests: HashMap::new(),
                    partial: HashSet::new(),
                    ledger_swept: false,
                    fallback_times: HashMap::new(),
                }))
            })
            .clone();
        slot.lock_owned().await
    }

    /// Local mount work that has not retired, including a mirror awaiting cleanup.
    /// The caller holds `membership`, so no activation can start during this check.
    pub(crate) async fn has_live_slots(&self) -> bool {
        let slots: Vec<_> = self.slots.lock().unwrap().values().cloned().collect();
        for slot in slots {
            if slot.lock().await.phase != MountPhase::Inactive {
                return true;
            }
        }
        false
    }

    /// Every language that has a slot, with its phase.
    pub(crate) async fn phases(&self) -> Vec<(String, MountPhase)> {
        let slots: Vec<_> = self
            .slots
            .lock()
            .unwrap()
            .iter()
            .map(|(lang, slot)| (lang.clone(), slot.clone()))
            .collect();
        let mut phases = Vec::with_capacity(slots.len());
        for (lang, slot) in slots {
            phases.push((lang, slot.lock().await.phase.clone()));
        }
        phases
    }

    /// The perspective's shape install lock (see `install`).
    pub(crate) async fn install_lock(&self) -> tokio::sync::MutexGuard<'_, ()> {
        self.install.lock().await
    }

    /// Move `slot` to `phase` under a new generation; returns it.
    pub(crate) fn enter(&self, slot: &mut MountSlot, phase: MountPhase) -> u64 {
        slot.phase = phase;
        slot.entry_revision = None;
        slot.note = None;
        slot.queued.clear();
        slot.queue_overflowed = false;
        slot.digests.clear();
        slot.partial.clear();
        slot.ledger_swept = false;
        slot.fallback_times.clear();
        slot.last_snapshot = 0;
        slot.seen.clear();
        slot.generation = self.generations.fetch_add(1, Ordering::SeqCst) + 1;
        slot.generation
    }

    /// The generation of `lang`'s mount when it is active.
    pub(crate) async fn active_generation(&self, lang: &str) -> Option<u64> {
        let slot = self.lock(lang).await;
        (slot.phase == MountPhase::Active).then_some(slot.generation)
    }

    /// `lang`'s apply lock if its mount is still the one a run started
    /// with at `generation`; `None` when it was unmounted (or remounted)
    /// since.
    pub(crate) async fn lock_current(
        &self,
        lang: &str,
        generation: u64,
    ) -> Option<OwnedMutexGuard<MountSlot>> {
        let slot = self.lock(lang).await;
        slot.is_current(generation).then_some(slot)
    }
}
