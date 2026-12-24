//! Mounted languages (mount design 2026-11-27). A mount is a neighbourhood
//! SDNA change: one shared, signed entry `ad4m://dna -[ad4m://mount]->
//! literal:json:{purpose, language, shapesVersion, classes}`, written in
//! the same diff as the language's shapes by the member who mounts
//! (`install_mount_shapes`). Every node computes the mounts in force from
//! the entries (`mount_entry::mounts_in_force`) and `reconcile_mounts`
//! makes its local state follow: it activates each language in force
//! (install under the trust rule, read the snapshot as this perspective's
//! owner, mirror the records as `Local` links), and deactivates every
//! language that is no longer in force (mirror links removed, retried each
//! tick until none is left). Reconcile runs at start, after a local mount or
//! unmount, when a remote diff brings an entry (`touches_mount`), and on
//! every resync tick.
//!
//! `sync_mount` re-reads the snapshot and diffs it against the store,
//! reading the changed records' existing links in one batched query
//! (non-IRI source IDs use individual index reads);
//! `apply_mount_delta` applies the same expansion to one delta (`call`
//! writes and language-emitted changes). Only the member who mounts writes
//! shapes: a node whose language reports another shapes version than the
//! entry keeps the neighbourhood's shapes and reports `shapesBehind`.
//!
//! Ownership: the mount owns the `Local` links it wrote under `<lang>://`
//! (`mount_links`: marked in the store's ledger). No sync or delta touches
//! anyone else's link there, and a peer cannot write into the mirror
//! (remote diffs never touch `Local` links).

use serde_json::Value;
use std::collections::{BTreeMap, HashSet};

use anyhow::anyhow;
use anyhow::Error as AnyError;

use super::mount_classes::ClaimedClasses;
use super::mount_entry::{
    languages_in_force, mounts_in_force, EntryLink, PurposeInForce, MOUNT_ENTRY_PREDICATE,
    MOUNT_ENTRY_SOURCE,
};
use super::mount_gates::{pause, MountPoint};
use super::mount_lifecycle::{MountPhase, MountSlot};
use super::mount_links::MountWritten;
use super::PerspectiveInstance;
use crate::agent::AgentContext;
use crate::languages::mount_types::{
    MountDelta, MountEntry, MountInfo, MountState, MountSyncReport, SkippedRecord,
};
use crate::perspectives::model_query::utils::literal_target;
use crate::perspectives::sparql_store::{is_link_metadata, SparqlStore};
use crate::types::{DecoratedLinkExpression, Link, LinkExpression, LinkQuery};

// The mount engine's drive side — language reads, mirror activation, the
// resync loop — is native-only (the web executor has no language runtime).
// The pure read and apply machinery above stays compiled for wasm32: the
// mount RPC methods answer for real there.
#[cfg(not(target_arch = "wasm32"))]
use std::collections::BTreeSet;
#[cfg(not(target_arch = "wasm32"))]
use std::sync::atomic::{AtomicU64, Ordering};
#[cfg(not(target_arch = "wasm32"))]
use std::time::Duration;

#[cfg(not(target_arch = "wasm32"))]
use super::mount_classes::parse_mount_shapes;
#[cfg(not(target_arch = "wasm32"))]
use super::mount_entry::SharedMount;
#[cfg(not(target_arch = "wasm32"))]
use super::mount_lifecycle::next_mount_seq;
#[cfg(not(target_arch = "wasm32"))]
use crate::languages::mount_types::MountShapes;
#[cfg(not(target_arch = "wasm32"))]
use crate::languages::LanguageController;
#[cfg(not(target_arch = "wasm32"))]
use crate::perspectives::sparql_store::EvalStop;
#[cfg(not(target_arch = "wasm32"))]
use crate::perspectives::{register_mount, unregister_mount};
#[cfg(not(target_arch = "wasm32"))]
use crate::types::LinkMutations;

#[cfg(test)]
#[path = "mount_batch_tests.rs"]
mod batch_tests;

/// The interval between resync passes over a perspective's mounts
/// (design §1.5: 15 s), in milliseconds. An `AtomicU64` so a test can
/// shorten it through `set_mount_resync_interval_for_test`.
#[cfg(not(target_arch = "wasm32"))]
static MOUNT_RESYNC_INTERVAL_MS: AtomicU64 = AtomicU64::new(15_000);

/// How long `mount_resync_loop` sleeps between passes.
#[cfg(not(target_arch = "wasm32"))]
fn mount_resync_interval() -> Duration {
    Duration::from_millis(MOUNT_RESYNC_INTERVAL_MS.load(Ordering::Relaxed))
}

/// Test helper: set the resync interval. Tests run serially; a test that
/// shortens it must set it back.
#[cfg(test)]
pub(crate) fn set_mount_resync_interval_for_test(interval: Duration) {
    MOUNT_RESYNC_INTERVAL_MS.store(interval.as_millis() as u64, Ordering::Relaxed);
}

/// Test probe: how many times the engine read mirror links from the store
/// (review finding 1: an unchanged resync reads none).
#[cfg(test)]
pub(crate) static MIRROR_READS: AtomicU64 = AtomicU64::new(0);

/// A digest of a record's wanted links, independent of their order.
fn digest_of(record: &StagedRecord) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut keys: Vec<(&str, &str, &str)> = record
        .links
        .iter()
        .map(|l| {
            (
                l.source.as_str(),
                l.predicate.as_deref().unwrap_or(""),
                l.target.as_str(),
            )
        })
        .collect();
    keys.sort_unstable();
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    keys.hash(&mut hasher);
    record.author.hash(&mut hasher);
    record.timestamp.hash(&mut hasher);
    hasher.finish()
}

/// One snapshot or delta record, expanded into the links it wants under
/// `source` and not written yet.
struct StagedRecord {
    address: String,
    source: String,
    links: Vec<Link>,
    /// The record's provenance as the language gave it (design §6.3).
    author: Option<String>,
    timestamp: Option<String>,
}

impl StagedRecord {
    fn resolve_provenance(&mut self, lang: &str, slot: &mut MountSlot) {
        if self.author.as_deref().is_none_or(str::is_empty) {
            self.author = Some(lang.to_string());
        }
        if self.timestamp.as_deref().is_none_or(str::is_empty) {
            self.timestamp = Some(
                slot.fallback_times
                    .entry(self.address.clone())
                    .or_insert_with(|| {
                        chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true)
                    })
                    .clone(),
            );
        }
    }
}

/// Moves a mount left `Mounting` back to `Inactive`, and removes what it
/// wrote, when the `mount` future is dropped before it finishes (a caller
/// gave up on it). `mount` disarms it once `mount_as` returns.
#[cfg(not(target_arch = "wasm32"))]
struct AbandonedMount {
    perspective: Option<PerspectiveInstance>,
    lang_address: String,
    generation: u64,
}

#[cfg(not(target_arch = "wasm32"))]
impl Drop for AbandonedMount {
    fn drop(&mut self) {
        let Some(mut perspective) = self.perspective.take() else {
            return;
        };
        let lang_address = std::mem::take(&mut self.lang_address);
        let generation = self.generation;
        if let Ok(runtime) = tokio::runtime::Handle::try_current() {
            runtime.spawn(async move {
                perspective.abandon_mount(&lang_address, generation).await;
            });
        }
    }
}

impl PerspectiveInstance {
    /// `perspective.mount` for `caller`: refused unless `caller` is the perspective's single
    /// owner (`mount_owner`), the agent the mount reads its language as.
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn mount_by(
        &mut self,
        lang_address: &str,
        caller: &AgentContext,
    ) -> Result<(), AnyError> {
        self.mount_purpose_by(lang_address, None, caller).await
    }

    /// `perspective.mount` with a purpose (`None`: the language's name).
    /// Hook H1 (`authorise_mount_change`) decides whether `caller` may
    /// write the entry; the caller must
    /// also be the perspective's single owner (`mount_owner`).
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn mount_purpose_by(
        &mut self,
        lang_address: &str,
        purpose: Option<&str>,
        caller: &AgentContext,
    ) -> Result<(), AnyError> {
        let purpose = match purpose {
            Some(p) => p.to_string(),
            None => default_purpose(lang_address).await,
        };
        self.authorise_mount_change(caller, &SharedMount::empty(purpose.clone()))
            .await?;
        let owner = self.mount_owner().await?;
        if &owner != caller {
            return Err(anyhow!(
                "only the owner of perspective {} may mount {lang_address} in it",
                self.uuid
            ));
        }
        self.mount_purpose(lang_address, &purpose).await
    }

    /// Mount a language as this perspective's single owner, in the purpose that
    /// already holds it or else its default purpose ([`Self::mount_purpose`]).
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn mount(&mut self, lang_address: &str) -> Result<(), AnyError> {
        let purpose = match self.purpose_of(lang_address).await? {
            Some(purpose) => purpose,
            None => default_purpose(lang_address).await,
        };
        self.mount_purpose(lang_address, &purpose).await
    }

    /// [`Self::mount`] in `purpose`: read the language as this
    /// perspective's owner, refuse a language that does not answer or whose
    /// classes are not free (`check_class_ownership`), write the shapes and
    /// the entry in one diff, then mirror the snapshot it read. While it
    /// runs the mount is `Mounting`: no sync or delta applies, and an
    /// `unmount` meanwhile wins. A dropped `mount` future is cleaned up like
    /// a failed mount (`AbandonedMount`).
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) async fn mount_purpose(
        &mut self,
        lang_address: &str,
        purpose: &str,
    ) -> Result<(), AnyError> {
        let generation = {
            let _membership = self.mount_membership_lock().await;
            self.mount_owner().await?;
            let mut slot = self.mount_lifecycles.lock(lang_address).await;
            match slot.phase {
                MountPhase::Active => None,
                MountPhase::Mounting => {
                    return Err(anyhow!("{lang_address} is already being mounted"))
                }
                MountPhase::Inactive => {
                    Some(self.mount_lifecycles.enter(&mut slot, MountPhase::Mounting))
                }
            }
        };
        if generation.is_some() {
            // Deltas reach a `Mounting` slot and queue (review finding 5).
            register_mount(lang_address, &self.uuid);
        }
        let Some(generation) = generation else {
            return match self.purpose_of(lang_address).await? {
                Some(p) if p == purpose => self.adopt_shapes(lang_address, purpose).await,
                Some(p) => Err(anyhow!(
                    "{lang_address} is mounted in purpose {p}; unmount it first"
                )),
                None => Err(anyhow!("{lang_address} is being unmounted")),
            };
        };
        let mut abandoned = AbandonedMount {
            perspective: Some(self.clone()),
            lang_address: lang_address.to_string(),
            generation,
        };
        let result = self.mount_as(lang_address, purpose, generation).await;
        abandoned.perspective = None;
        if result.is_err() {
            let mut slot = self.mount_lifecycles.lock(lang_address).await;
            if slot.generation == generation && slot.phase == MountPhase::Mounting {
                self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
            }
            if slot.phase != MountPhase::Active {
                unregister_mount(lang_address, &self.uuid);
            }
        } else {
            // The same path as on every peer (design §2.5 step 6): a language
            // this entry replaced in its purpose is deactivated.
            self.reconcile_mounts().await;
        }
        result
    }

    /// A `mount` at `generation` was dropped before it finished: if it is
    /// still `Mounting`, make it `Inactive` and remove what it wrote under
    /// `<lang>://`, as a failed mount does.
    #[cfg(not(target_arch = "wasm32"))]
    async fn abandon_mount(&mut self, lang_address: &str, generation: u64) {
        let mut slot = self.mount_lifecycles.lock(lang_address).await;
        if slot.generation != generation || slot.phase != MountPhase::Mounting {
            return;
        }
        self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
        unregister_mount(lang_address, &self.uuid);
        if let Err(e) = self.remove_written_under(lang_address).await {
            log::warn!(
                "perspective {}: cleaning up the abandoned mount of {lang_address} failed: {e}",
                self.uuid
            );
        }
    }

    /// Mounting an active language again: when it reports another shapes
    /// version than the entry in force, write its shapes and a new entry in
    /// the same purpose (one diff). This is how a member adopts a new
    /// version; a sync never writes shapes.
    #[cfg(not(target_arch = "wasm32"))]
    async fn adopt_shapes(&mut self, lang_address: &str, purpose: &str) -> Result<(), AnyError> {
        let owner = self.mount_owner().await?;
        // The entry this adoption is about, taken before the language read.
        // A replacement or an unmount that lands during the read must not
        // be written over.
        let revision = self
            .purposes_in_force()
            .await?
            .get(purpose)
            .and_then(|p| p.entry.as_ref())
            .map(|e| e.hash.clone());
        let Some(revision) = revision else {
            return Err(anyhow!(
                "{lang_address} is no longer mounted in purpose {purpose}"
            ));
        };
        // Taken before the read, same as a sync, so an older read cannot
        // overwrite a newer observation.
        let seq = next_mount_seq();
        let shapes = {
            let (l, o) = (lang_address.to_string(), owner.clone());
            LanguageController::global_instance()
                .read_mount(lang_address, move || {
                    let (l, o) = (l.clone(), o.clone());
                    async move {
                        LanguageController::global_instance()
                            .mount_shapes(&l, &o)
                            .await
                    }
                })
                .await?
        };
        self.note_shapes_behind(lang_address, seq, &shapes.version)
            .await;
        let in_force = self.purposes_in_force().await?;
        let current = in_force.get(purpose).and_then(|p| p.entry.as_ref());
        if current.map(|e| e.hash.as_str()) != Some(revision.as_str()) {
            return Err(anyhow!(
                "cannot adopt shapes for {lang_address}: the mount entry changed"
            ));
        }
        if current.and_then(|e| e.entry.shapes_version.as_deref()) == Some(shapes.version.as_str())
        {
            return Ok(());
        }
        self.install_mount_shapes(lang_address, purpose, &shapes, &owner, Some(&revision))
            .await
            .map(|_| ())
    }

    /// `mount`'s work for the mount `generation` names (design §2.5).
    #[cfg(not(target_arch = "wasm32"))]
    async fn mount_as(
        &mut self,
        lang_address: &str,
        purpose: &str,
        generation: u64,
    ) -> Result<(), AnyError> {
        let seq = next_mount_seq();
        let owner = self.mount_owner().await?;
        // Only preparation is retried: never replay local writes or user actions.
        let (shapes, snapshot) = read_language(lang_address, &owner).await?;
        pause(lang_address, MountPoint::InitialSnapshotFetched).await;

        let mut slot = self.mount_lifecycles.lock(lang_address).await;
        if slot.generation != generation {
            return Err(anyhow!(
                "{lang_address} was unmounted while it was being mounted"
            ));
        }
        slot.note_observed_shapes(seq, &shapes.version);
        // From here the mount is in force: the entry is written.
        let entry = self
            .install_mount_shapes(lang_address, purpose, &shapes, &owner, None)
            .await?;
        slot.entry_revision = Some(entry.hash.clone());
        match self
            .write_first_snapshot(lang_address, &mut slot, &snapshot.entries, seq)
            .await
        {
            Ok(needs_sync) => {
                if !self.mount_entry_is_current(&entry).await? {
                    self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
                    unregister_mount(lang_address, &self.uuid);
                    self.remove_written_under(lang_address).await?;
                    return Err(anyhow!("mount entry changed during activation"));
                }
                drop(slot);
                if needs_sync {
                    self.sync_mount(lang_address).await?;
                }
                Ok(())
            }
            Err(e) => {
                // The entry stands; reconcile retries the mirror each tick.
                self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
                unregister_mount(lang_address, &self.uuid);
                slot.note = Some((
                    MountState::Waiting {
                        reason: format!("writing the mirror failed: {e}"),
                    },
                    String::new(),
                ));
                Err(e)
            }
        }
    }

    /// Mirror the first snapshot of a mount, apply the deltas that arrived
    /// while it was `Mounting` and are newer than the snapshot (review
    /// finding 5), and make it `Active`. On failure what it wrote is removed
    /// again. Returns whether a sync should follow (the delta queue
    /// overflowed).
    #[cfg(not(target_arch = "wasm32"))]
    async fn write_first_snapshot(
        &mut self,
        lang_address: &str,
        slot: &mut MountSlot,
        entries: &[MountEntry],
        seq: u64,
    ) -> Result<bool, AnyError> {
        let written = async {
            let own = self.mount_own_classes(lang_address).await?;
            let (records, skipped) = self.stage_records(lang_address, &own, entries);
            // The mount's own removals must not invalidate the digests this
            // snapshot stores. A caller that already set the task local nests.
            super::mount_lifecycle::within_mount_apply(self.write_snapshot(
                lang_address,
                slot,
                records,
                skipped,
                seq,
            ))
            .await?;
            Ok::<(), AnyError>(())
        }
        .await;
        if let Err(e) = written {
            if let Err(cleanup) = self.remove_written_under(lang_address).await {
                log::warn!(
                    "perspective {}: cleaning up the failed mount of {lang_address} failed: {cleanup}",
                    self.uuid
                );
            }
            return Err(e);
        }
        let mut queued = std::mem::take(&mut slot.queued);
        queued.sort_by_key(|(_, seq)| *seq);
        let overflowed = std::mem::replace(&mut slot.queue_overflowed, false);
        for (delta, delta_seq) in queued {
            if let Err(e) = super::mount_lifecycle::within_mount_apply(self.apply_delta_in(
                lang_address,
                slot,
                &delta,
                delta_seq,
            ))
            .await
            {
                log::warn!(
                    "perspective {}: a delta queued while {lang_address} mounted failed: {e}",
                    self.uuid
                );
            }
        }
        slot.phase = MountPhase::Active;
        slot.note = None;
        register_mount(lang_address, &self.uuid);
        Ok(overflowed)
    }

    /// Remove `doomed` mirror links of `lang_address` from the owner's private
    /// store (admitted or not), and nothing from the shared store. Returns how
    /// many were removed.
    async fn remove_mirror_links(
        &mut self,
        lang_address: &str,
        doomed: Vec<LinkExpression>,
    ) -> Result<usize, AnyError> {
        #[cfg(test)]
        if super::mount_gates::gates::removal_fails() {
            return Err(anyhow!("injected mount link removal failure"));
        }
        let (_, removed) = self
            .replace_mount_record(lang_address, doomed, Vec::new(), None, None)
            .await?;
        for link in &removed {
            self.forget_mirror_digest(&link.data.source);
        }
        Ok(removed.len())
    }

    /// Remove every link the mount wrote under `<lang>://`, read through the
    /// ledger mark.
    #[cfg(not(target_arch = "wasm32"))]
    async fn remove_written_under(&mut self, lang_address: &str) -> Result<(), AnyError> {
        let doomed: Vec<LinkExpression> = self
            .owned_links(lang_address)
            .await?
            .into_iter()
            .map(LinkExpression::from)
            .collect();
        #[cfg(test)]
        if super::mount_gates::gates::cleanup_fails(lang_address) {
            return Err(anyhow!("injected mirror cleanup failure"));
        }
        if !doomed.is_empty() {
            // The mirror lives in the owner's private store, unadmitted. The mount writer removes
            // it there alone: a shared link with the same identity is not the mount's.
            super::mount_lifecycle::within_mount_apply(
                self.remove_mirror_links(lang_address, doomed),
            )
            .await?;
        }
        Ok(())
    }

    /// Unmount `lang` as this perspective's owner: see
    /// [`Self::unmount_purpose_by`]. With no entry in force, retries local
    /// mirror cleanup under the same owner check.
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn unmount(&mut self, lang_address: &str) -> Result<(), AnyError> {
        let owner = self.mount_owner().await?;
        self.unmount_by(lang_address, &owner).await
    }

    /// `perspective.unmount` of a language for `caller`.
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn unmount_by(
        &mut self,
        lang_address: &str,
        caller: &AgentContext,
    ) -> Result<(), AnyError> {
        let in_force = self.purposes_in_force().await?;
        let Some(held) = in_force
            .values()
            .find(|p| p.language() == Some(lang_address))
        else {
            // Cleanup can still remove private mirror data after intent is gone.
            self.authorise_mount_change(caller, &SharedMount::empty(lang_address))
                .await?;
            self.deactivate(lang_address).await?;
            return Ok(());
        };
        let purpose = held.purpose.clone();
        let hash = held
            .entry
            .as_ref()
            .map(|e| e.hash.clone())
            .ok_or_else(|| anyhow!("{lang_address} has no mount entry"))?;
        self.unmount_purpose_if(&purpose, caller, Some(hash.as_str()))
            .await
    }

    /// Empty `purpose` (design §4.3): one diff with an entry `{purpose,
    /// language: null}` and the removal of the shape links of the classes
    /// the purpose held, signed by `caller` (hook H1 decides). Then this
    /// node deactivates the language at once; every other node does when its
    /// reconcile reads the entry. The cleanup is retried each tick until no
    /// mirror link of the language is left, and the language is never
    /// activated again while no entry names it (finding 3).
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn unmount_purpose_by(
        &mut self,
        purpose: &str,
        caller: &AgentContext,
    ) -> Result<(), AnyError> {
        self.unmount_purpose_if(purpose, caller, None).await
    }

    /// [`Self::unmount_purpose_by`]. `expected`, when set, is the entry hash
    /// `unmount` of a language resolved: if that entry no longer owns the
    /// purpose, nothing is written.
    #[cfg(not(target_arch = "wasm32"))]
    async fn unmount_purpose_if(
        &mut self,
        purpose: &str,
        caller: &AgentContext,
        expected: Option<&str>,
    ) -> Result<(), AnyError> {
        let entry = SharedMount::empty(purpose);
        self.authorise_mount_change(caller, &entry).await?;
        let in_force = self.purposes_in_force().await?;
        let held = in_force.get(purpose);
        // The log rule takes the newest entry, and counts one dated up to
        // `future_slack` ahead. An empty entry signed now would lose to
        // such an entry, yet its diff would remove the purpose's shapes
        // (final review P2-1): refuse before writing anything.
        if let Some(dated) = held.and_then(|p| p.entry.as_ref()).map(|e| e.timestamp) {
            if dated > chrono::Utc::now() {
                return Err(anyhow!(
                    "cannot unmount purpose {purpose}: the entry in force is dated in the future \
                     ({dated}); retry after {dated}"
                ));
            }
            // Entries are signed in whole milliseconds, and a tie goes to
            // the greater hash: wait until the empty entry is dated after
            // an entry signed in this same millisecond. Not while holding
            // the shape lock.
            let after = dated + chrono::Duration::milliseconds(1);
            if let Ok(wait) = (after - chrono::Utc::now()).to_std() {
                tokio::time::sleep(wait).await;
            }
        }
        #[cfg(test)]
        pause(purpose, MountPoint::UnmountWriting).await;
        let sdna = self.sdna_change_mutex.clone();
        let sdna_changing = sdna.lock().await;
        let in_force = self.purposes_in_force().await?;
        let held = in_force.get(purpose);
        if let Some(expected) = expected {
            if held.and_then(|p| p.entry.as_ref()).map(|e| e.hash.as_str()) != Some(expected) {
                return Err(anyhow!(
                    "cannot unmount {purpose}: the entry that was in force no longer owns it"
                ));
            }
        }
        if let Some(dated) = held.and_then(|p| p.entry.as_ref()).map(|e| e.timestamp) {
            if dated > chrono::Utc::now() {
                return Err(anyhow!(
                    "cannot unmount purpose {purpose}: the entry in force is dated in the future \
                     ({dated}); retry after {dated}"
                ));
            }
        }
        let language = held.and_then(|p| p.language().map(str::to_string));
        let classes: Vec<String> = held.map(|p| p.classes().to_vec()).unwrap_or_default();
        let extra = LinkMutations {
            additions: vec![entry.to_link()?.into()],
            removals: Vec::new(),
        };
        self.register_shapes_holding_sdna_lock(Vec::new(), extra, &classes, caller)
            .await?;
        drop(sdna_changing);
        // Check that the empty entry won: an entry dated up to
        // `future_slack` ahead can arrive between the read above and the
        // write. Then the shapes are already gone; the error says so.
        if let Some(still) = self
            .purposes_in_force()
            .await?
            .get(purpose)
            .and_then(|p| p.language().map(str::to_string))
        {
            return Err(anyhow!(
                "unmount of purpose {purpose} did not take effect: a newer entry keeps \
                 {still} in force, but the shapes of its classes were removed; register \
                 them again"
            ));
        }
        if let Some(lang) = language {
            self.deactivate_if_obsolete(&lang).await?;
        }
        Ok(())
    }

    /// Re-read the snapshot and diff every record against the store.
    /// Addresses the snapshot no longer lists are removed. Refused for a
    /// language this perspective has not activated. The language is asked
    /// first; the result is applied under the mount's apply lock only if the
    /// mount is still the one the sync started on. Shapes are never written
    /// here: only the member who mounts writes shapes, so a language that
    /// now reports another shapes version than the entry in force is logged
    /// and keeps the neighbourhood's shapes.
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn sync_mount(&mut self, lang_address: &str) -> Result<MountSyncReport, AnyError> {
        let Some(generation) = self.active_mount_generation(lang_address).await else {
            return Err(anyhow!(
                "language {lang_address} is not mounted in perspective {}",
                self.uuid
            ));
        };
        let seq = next_mount_seq();
        let owner = self.mount_owner().await?;
        let (shapes, snapshot) = read_language(lang_address, &owner).await?;
        pause(lang_address, MountPoint::SnapshotFetched).await;

        let Some(mut slot) = self
            .mount_lifecycles
            .lock_current(lang_address, generation)
            .await
        else {
            return Err(anyhow!(
                "language {lang_address} was unmounted while it synced"
            ));
        };
        if slot.snapshot_is_stale(seq) {
            return Ok(MountSyncReport::default());
        }
        // A stale sync returned above and left the observation alone. A
        // newer sync records the version it read even if the snapshot write
        // then fails. An older sync does not overwrite that.
        slot.note_observed_shapes(seq, &shapes.version);
        let observed = slot.observed_shapes_version.clone().unwrap_or_default();
        self.log_shapes_behind(lang_address, &observed).await;
        let own = self.mount_own_classes(lang_address).await?;
        let (records, skipped) = self.stage_records(lang_address, &own, &snapshot.entries);
        super::mount_lifecycle::within_mount_apply(self.write_snapshot(
            lang_address,
            &mut slot,
            records,
            skipped,
            seq,
        ))
        .await
    }

    /// Log once per sync when `lang`'s language reports a shapes version
    /// the entry in force does not name (design §2.4: `shapesBehind`; a
    /// member adopts the new version with a new entry).
    #[cfg(not(target_arch = "wasm32"))]
    async fn note_shapes_behind(&self, lang_address: &str, seq: u64, version: &str) {
        let observed = {
            let mut slot = self.mount_lifecycles.lock(lang_address).await;
            slot.note_observed_shapes(seq, version);
            slot.observed_shapes_version.clone().unwrap_or_default()
        };
        self.log_shapes_behind(lang_address, &observed).await;
    }

    /// Log when `version` is not the one the entry in force names. Does not
    /// take the apply lock: `sync_mount` already holds it.
    #[cfg(not(target_arch = "wasm32"))]
    async fn log_shapes_behind(&self, lang_address: &str, version: &str) {
        let in_force = match self.purposes_in_force().await {
            Ok(in_force) => in_force,
            Err(_) => return,
        };
        let Some(entry) = in_force
            .values()
            .find(|p| p.language() == Some(lang_address))
            .and_then(|p| p.entry.as_ref())
        else {
            return;
        };
        if let Some(expected) = &entry.entry.shapes_version {
            if expected != version {
                log::info!(
                    "perspective {}: {lang_address} reports shapes version {version}, the \
                     neighbourhood's entry names {expected}; keeping the neighbourhood's shapes",
                    self.uuid
                );
            }
        }
    }

    /// Expand `entries` into the records they want, before any is written.
    /// An entry that does not expand is skipped and reported (review
    /// finding 2), not a reason to fail the others: an entry's `class` must
    /// be one of `own`, the classes its purpose holds (`mount_own_classes`),
    /// so a language writes no flag or property links for another app's
    /// class or a core one; and its data must expand.
    fn stage_records(
        &self,
        lang_address: &str,
        own: &ClaimedClasses,
        entries: &[MountEntry],
    ) -> (Vec<StagedRecord>, Vec<SkippedRecord>) {
        let mut staged = Vec::with_capacity(entries.len());
        let mut skipped = Vec::new();
        for entry in entries {
            let skip = |reason: String| SkippedRecord {
                address: entry.address.clone(),
                class: entry.r#class.clone(),
                reason,
            };
            if entry.address.is_empty() {
                skipped.push(skip("record address is empty".to_string()));
                continue;
            }
            if own.is_ambiguous(&entry.r#class) {
                skipped.push(skip(format!(
                    "class {} matches more than one class; name it by its IRI",
                    entry.r#class
                )));
                continue;
            }
            let Some(class_iri) = own.get(&entry.r#class) else {
                skipped.push(skip(format!(
                    "class {} is not a class {lang_address} installed",
                    entry.r#class
                )));
                continue;
            };
            let source = format!("{lang_address}://{}", entry.address);
            match self.expand_entry(class_iri, entry, &source) {
                Ok(links) => staged.push(StagedRecord {
                    address: entry.address.clone(),
                    source,
                    links,
                    author: entry.author.clone(),
                    timestamp: entry.timestamp.clone(),
                }),
                Err(e) => skipped.push(skip(e.to_string())),
            }
        }
        for s in &skipped {
            log::warn!(
                "perspective {}: mounted record {} of {lang_address} skipped: {}",
                self.uuid,
                s.address,
                s.reason
            );
        }
        (staged, skipped)
    }

    /// Write a snapshot taken at `seq` (its `records` staged), under the
    /// mount's apply lock (`slot`). A record whose links have the digest it
    /// last wrote is left alone with no store read; the others share one
    /// batched link read (non-IRI source IDs use individual index reads)
    /// and are diffed in snapshot order (`write_record`).
    /// An address that left the snapshot is swept. The first successful sweep
    /// of a generation reads every marked link; a failed removal is retried
    /// on the next snapshot, even if this one stored a digest. Later snapshots
    /// sweep only the addresses the slot knows (review finding 1). A snapshot
    /// older than the last one applied writes
    /// nothing, and a record a delta newer than this snapshot wrote keeps the
    /// delta's state: the snapshot may have been read before the change.
    #[cfg(not(target_arch = "wasm32"))]
    async fn write_snapshot(
        &mut self,
        lang_address: &str,
        slot: &mut MountSlot,
        records: Vec<StagedRecord>,
        skipped: Vec<SkippedRecord>,
        seq: u64,
    ) -> Result<MountSyncReport, AnyError> {
        if slot.snapshot_is_stale(seq) {
            return Ok(MountSyncReport::default());
        }
        let mut report = MountSyncReport::default();
        // A skipped record keeps its last mirrored version: the sweep below
        // leaves it alone. An empty address is not a record to keep.
        let mut wanted: HashSet<String> = skipped
            .iter()
            .filter(|record| !record.address.is_empty())
            .map(|record| record.address.clone())
            .collect();
        report.skipped = skipped;
        // Captured before this snapshot stores a digest. Judging the sweep
        // from the map afterwards would skip records the language deleted
        // while this slot had not yet swept.
        let sweep_ledger = !slot.ledger_swept;
        // The ledger is read at most once per snapshot, and only when a
        // record changed; `write_record` adds what it writes.
        for address in self.mount_lifecycles.take_digest_drops(lang_address) {
            slot.digests.remove(&address);
            slot.partial.insert(address);
        }
        let mut written: Option<MountWritten> = None;
        let mut changed = Vec::new();
        // Track the digests this pass will write without advancing the slot
        // before those writes succeed. Repeated addresses must still apply
        // in order, including a later entry restoring the original digest.
        let mut staged_digests = BTreeMap::new();
        for mut record in records {
            wanted.insert(record.address.clone());
            if slot.newer_than_snapshot(&record.address, seq) {
                continue;
            }
            record.resolve_provenance(lang_address, slot);
            let digest = digest_of(&record);
            if staged_digests
                .get(&record.address)
                .or_else(|| slot.digests.get(&record.address))
                == Some(&digest)
            {
                continue;
            }
            staged_digests.insert(record.address.clone(), digest);
            changed.push((record, digest));
        }
        let sources: Vec<_> = changed.iter().map(|(r, _)| r.source.clone()).collect();
        #[cfg(test)]
        if !sources.is_empty() {
            MIRROR_READS.fetch_add(1, Ordering::SeqCst);
        }
        let mut current_by_source = self
            .mirror_view()?
            .sparql_store
            .query_links_by_sources(&EvalStop::none(), &sources)?;
        for (record, digest) in changed {
            let address = record.address.clone();
            let ledger = match written.as_mut() {
                Some(w) => w,
                None => written.insert(self.mount_written(lang_address)?),
            };
            let current = current_by_source.entry(record.source.clone()).or_default();
            let (r, complete) = self
                .write_record(lang_address, ledger, record, current)
                .await?;
            slot.remember_record(&address, digest, complete, !current.is_empty());
            report.added += r.added;
            report.removed += r.removed;
        }

        let prefix = format!("{lang_address}://");
        let keep =
            |address: &str| wanted.contains(address) || slot.newer_than_snapshot(address, seq);
        // Addresses whose marked links were removed. Their digests go only
        // after that removal commits, so a failed removal is retried.
        let mut swept = Vec::new();
        // A skipped record this sweep keeps has no digest. Remember it after
        // the removal commits, so a later snapshot that omits it can sweep it.
        let mut retained_without_digest = HashSet::new();
        let doomed: Vec<LinkExpression> = if sweep_ledger {
            let mut doomed = Vec::new();
            for link in self.owned_links(lang_address).await? {
                match link.data.source.strip_prefix(&prefix) {
                    Some(address)
                        if wanted.contains(address) || slot.newer_than_snapshot(address, seq) =>
                    {
                        if !slot.digests.contains_key(address) {
                            retained_without_digest.insert(address.to_string());
                        }
                    }
                    _ => doomed.push(LinkExpression::from(link)),
                }
            }
            doomed
        } else {
            let mut gone: Vec<String> = slot
                .digests
                .keys()
                .chain(slot.partial.iter())
                .filter(|address| !keep(address))
                .cloned()
                .collect();
            gone.sort();
            gone.dedup();
            let mut doomed = Vec::new();
            for address in &gone {
                let ledger = match written.as_mut() {
                    Some(w) => w,
                    None => written.insert(self.mount_written(lang_address)?),
                };
                #[cfg(test)]
                MIRROR_READS.fetch_add(1, Ordering::SeqCst);
                let marked: Vec<LinkExpression> = self
                    .mirror_view()?
                    .get_links(&LinkQuery {
                        source: Some(format!("{prefix}{address}")),
                        ..Default::default()
                    })
                    .await?
                    .into_iter()
                    .filter(|l| ledger.contains(l))
                    .map(LinkExpression::from)
                    .collect();
                // Nothing left to restore: the address can leave the slot.
                if marked.is_empty() {
                    slot.forget_record(address);
                    continue;
                }
                doomed.extend(marked);
                swept.push(address.clone());
            }
            doomed
        };
        if !doomed.is_empty() {
            report.removed += self.remove_mirror_links(lang_address, doomed).await?;
        }
        for address in swept {
            slot.forget_record(&address);
        }
        // A failed `remove_links` returned above, so the next snapshot
        // sweeps the ledger again and these addresses are not remembered yet.
        if sweep_ledger {
            for address in retained_without_digest {
                if !slot.digests.contains_key(&address) {
                    slot.partial.insert(address);
                }
            }
        }
        slot.ledger_swept = true;
        slot.snapshot_applied(seq);
        Ok(report)
    }

    /// The agent a mount of this perspective reads its language as, and the only one
    /// it mirrors for: its single owner, a managed user or the main agent (no owner, or the
    /// main agent's DID). Mount storage belongs to the perspective, so a perspective with several
    /// owners refuses mounts, syncs and deltas: another owner would read the mirror of this
    /// one's snapshot.
    pub(crate) async fn mount_owner(&self) -> Result<AgentContext, AnyError> {
        self.single_mount_owner()
    }

    pub(super) fn mirror_view(&self) -> Result<Self, AnyError> {
        let did = crate::agent::did_for_context(&self.single_mount_owner()?)?;
        Ok(self.viewed_as(Some(&did)).with_unadmitted())
    }

    fn single_mount_owner(&self) -> Result<AgentContext, AnyError> {
        let owners = self.persisted.load().get_owners();
        let mut agents: Vec<AgentContext> = Vec::new();
        for owner in owners {
            let agent = owner_context_of(Some(owner));
            if !agents.contains(&agent) {
                agents.push(agent);
            }
        }
        match agents.len() {
            0 => Ok(AgentContext::main_agent()),
            1 => Ok(agents.remove(0)),
            n => Err(anyhow!(
                "perspective {} has {n} owners; a mount needs a single owner because mount \
                 storage belongs to the perspective",
                self.uuid
            )),
        }
    }

    /// Serialize joining with reserving a first mount, without holding `persisted`
    /// across awaits or a mount's apply lock across a language call.
    pub(crate) async fn mount_membership_lock(&self) -> tokio::sync::OwnedMutexGuard<()> {
        self.mount_lifecycles.membership.clone().lock_owned().await
    }

    /// Local mount work or mirror data, independent of which entry is in force.
    /// Called under `mount_membership_lock`, so no activation can start between
    /// checking the slots and ledger. Cleanup can leave marks after a slot goes inactive.
    pub(crate) async fn has_local_mount_presence(&self) -> Result<bool, AnyError> {
        if self.mount_lifecycles.has_live_slots().await {
            return Ok(true);
        }
        // A perspective with several owners can hold no mount (a mount needs a single
        // owner), so it has no owner's mirror to look at.
        let Ok(mirror) = self.mirror_view() else {
            return Ok(false);
        };
        Ok(!mirror.sparql_store.mounted_languages()?.is_empty())
    }

    /// Whether `agent` is this perspective's single owner ([`Self::mount_owner`]).
    pub(crate) async fn is_owned_as(&self, agent: &AgentContext) -> bool {
        self.mount_owner().await.ok().as_ref() == Some(agent)
    }

    /// The generation of `lang`'s mount while it is active: a delta or call
    /// result takes it before it goes to the language (or as it arrives)
    /// and hands it to `apply_mount_delta`.
    pub(crate) async fn active_mount_generation(&self, lang_address: &str) -> Option<u64> {
        self.mount_lifecycles.active_generation(lang_address).await
    }

    /// Apply one delta (`changed` records re-expanded, `removed` addresses
    /// swept) — the same per-address diff `sync_mount` runs — under the
    /// mount's apply lock. A delta for a mount that is no longer the one
    /// at `generation` (unmounted since) is dropped, and so is each record
    /// of it that something newer than `seq` already wrote.
    pub async fn apply_mount_delta(
        &mut self,
        lang_address: &str,
        delta: &MountDelta,
        generation: u64,
        seq: u64,
    ) -> Result<MountSyncReport, AnyError> {
        self.mount_owner().await?;
        pause(lang_address, MountPoint::DeltaReceived).await;
        let Some(mut slot) = self
            .mount_lifecycles
            .lock_current(lang_address, generation)
            .await
        else {
            log::debug!(
                "perspective {}: {lang_address} is no longer mounted; delta dropped",
                self.uuid
            );
            return Ok(MountSyncReport::default());
        };
        super::mount_lifecycle::within_mount_apply(self.apply_delta_in(
            lang_address,
            &mut slot,
            delta,
            seq,
        ))
        .await
    }

    /// Queue a pushed delta during mounting, or apply it if activation finished
    /// while routing waited for the slot. Decide and write under the same lock.
    pub(crate) async fn queue_or_apply_mount_delta(
        &mut self,
        lang_address: &str,
        delta: &MountDelta,
        seq: u64,
    ) -> Result<MountSyncReport, AnyError> {
        pause(lang_address, MountPoint::DeltaQueue).await;
        let mut slot = self.mount_lifecycles.lock(lang_address).await;
        match slot.phase {
            MountPhase::Mounting => slot.queue_delta(delta, seq),
            MountPhase::Active => {
                return super::mount_lifecycle::within_mount_apply(self.apply_delta_in(
                    lang_address,
                    &mut slot,
                    delta,
                    seq,
                ))
                .await;
            }
            MountPhase::Inactive => {}
        }
        Ok(MountSyncReport::default())
    }

    /// [`Self::apply_mount_delta`]'s work, under the apply lock `slot`.
    /// `removed` runs before `changed`, as a diff's removals run before its
    /// additions (`SparqlStore::apply_diff`): an address that is removed and
    /// written again in one delta keeps the record the change reports.
    async fn apply_delta_in(
        &mut self,
        lang_address: &str,
        slot: &mut MountSlot,
        delta: &MountDelta,
        seq: u64,
    ) -> Result<MountSyncReport, AnyError> {
        let mut report = MountSyncReport::default();
        for address in self.mount_lifecycles.take_digest_drops(lang_address) {
            slot.digests.remove(&address);
            slot.partial.insert(address);
        }
        let own = self.mount_own_classes(lang_address).await?;
        let mut written = self.mount_written(lang_address)?;
        let (records, skipped) = self.stage_records(lang_address, &own, &delta.changed);
        report.skipped = skipped;
        // One seq names the whole delta, so freshness is judged once per
        // address against the state before it: the delta's own write must
        // not make a later record of the same address look old.
        let applies: HashSet<String> = delta
            .removed
            .iter()
            .chain(delta.changed.iter().map(|entry| &entry.address))
            .filter(|address| slot.delta_applies(address, seq))
            .cloned()
            .collect();
        for address in &delta.removed {
            if !applies.contains(address) {
                continue;
            }
            #[cfg(test)]
            MIRROR_READS.fetch_add(1, Ordering::SeqCst);
            let doomed: Vec<LinkExpression> = self
                .mirror_view()?
                .get_links(&LinkQuery {
                    source: Some(format!("{lang_address}://{address}")),
                    ..Default::default()
                })
                .await?
                .into_iter()
                .filter(|l| written.contains(l))
                .map(LinkExpression::from)
                .collect();
            if !doomed.is_empty() {
                report.removed += self.remove_mirror_links(lang_address, doomed).await?;
            }
            // A failed removal leaves the sequence unapplied and the digest
            // in place, so the next sync removes the address again.
            slot.delta_applied(address, seq);
            slot.forget_record(address);
        }
        for mut record in records {
            if !applies.contains(&record.address) {
                continue;
            }
            let address = record.address.clone();
            record.resolve_provenance(lang_address, slot);
            let digest = digest_of(&record);
            // Deltas still read per record: a later changed entry can name
            // the same source, and must see the preceding write.
            #[cfg(test)]
            MIRROR_READS.fetch_add(1, Ordering::SeqCst);
            let mut current = self
                .mirror_view()?
                .get_links(&LinkQuery {
                    source: Some(record.source.clone()),
                    ..Default::default()
                })
                .await?;
            let (r, complete) = self
                .write_record(lang_address, &mut written, record, &mut current)
                .await?;
            slot.delta_applied(&address, seq);
            slot.remember_record(&address, digest, complete, !current.is_empty());
            report.added += r.added;
            report.removed += r.removed;
        }
        Ok(report)
    }

    /// Make this node follow the mount entries in force (design §4.1): each
    /// language a purpose in force names is activated, unless its slot is
    /// active already or a note says why not (pending the user's approval:
    /// until its author is trusted; refused: until a new entry). Each
    /// language that is active here or owns mirror links, and that no
    /// purpose in force names, is deactivated and its mirror removed. Never
    /// fails; what does not work is logged, noted on the slot and retried on
    /// the next run.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) async fn reconcile_mounts(&mut self) {
        let in_force = match self.purposes_in_force().await {
            Ok(in_force) => in_force,
            Err(e) => {
                log::warn!(
                    "perspective {}: reading the mount entries failed: {e}",
                    self.uuid
                );
                return;
            }
        };
        let mut desired: BTreeMap<String, EntryLink> = BTreeMap::new();
        for purpose in in_force.values() {
            if let (Some(lang), Some(entry)) = (purpose.language(), &purpose.entry) {
                desired.insert(lang.to_string(), entry.clone());
            }
        }
        let mut owning: BTreeSet<String> = self
            .mount_lifecycles
            .phases()
            .await
            .into_iter()
            .map(|(lang, _)| lang)
            .collect();
        match self
            .mirror_view()
            .and_then(|v| v.sparql_store.mounted_languages())
        {
            Ok(langs) => owning.extend(langs),
            Err(e) => log::warn!(
                "perspective {}: reading the mount ledger failed: {e}",
                self.uuid
            ),
        }
        for lang in owning {
            pause(&lang, MountPoint::BeforeRetirement).await;
            if let Err(e) = self.deactivate_if_obsolete(&lang).await {
                log::warn!(
                    "perspective {}: removing the mirror of {lang} failed (retried next tick): {e}",
                    self.uuid
                );
            }
        }
        // Retire obsolete mirrors before a replacement's language read can wait.
        for (lang, entry) in &desired {
            if self.is_teardown.load(Ordering::Acquire) {
                return;
            }
            self.activate(lang, entry).await;
        }
    }

    /// Activate `lang` for `entry` if its slot is inactive and no note holds
    /// it back. A failure moves the slot back to inactive with a note.
    #[cfg(not(target_arch = "wasm32"))]
    async fn activate(&mut self, lang_address: &str, entry: &EntryLink) {
        let generation = {
            let _membership = self.mount_membership_lock().await;
            let mut slot = self.mount_lifecycles.lock(lang_address).await;
            if slot.phase != MountPhase::Inactive
                || !self.mount_entry_is_current(entry).await.unwrap_or(false)
            {
                return;
            }
            match &slot.note {
                Some((MountState::PendingApproval { author, .. }, _))
                    if !author_is_trusted(author) =>
                {
                    return
                }
                Some((MountState::Refused { .. }, hash)) if *hash == entry.hash => return,
                _ => {}
            }
            let generation = self.mount_lifecycles.enter(&mut slot, MountPhase::Mounting);
            slot.entry_revision = Some(entry.hash.clone());
            generation
        };
        register_mount(lang_address, &self.uuid);
        // A dropped reconcile leaves the slot `Mounting` unless this runs.
        // Disarm before the error path so Drop does not clean up twice.
        let mut abandoned = AbandonedMount {
            perspective: Some(self.clone()),
            lang_address: lang_address.to_string(),
            generation,
        };
        let outcome = self.activate_as(lang_address, entry, generation).await;
        abandoned.perspective = None;
        if let Err(state) = outcome {
            log::info!(
                "perspective {}: mount of {lang_address} is not active: {state:?}",
                self.uuid
            );
            let mut slot = self.mount_lifecycles.lock(lang_address).await;
            if slot.generation == generation && slot.phase == MountPhase::Mounting {
                self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
                slot.note = Some((state, entry.hash.clone()));
            }
            if slot.phase != MountPhase::Active {
                unregister_mount(lang_address, &self.uuid);
            }
        }
    }

    /// `activate`'s work for the slot `generation` names: install the
    /// language under the trust rule (an untrusted author waits for the
    /// user's answer to the install prompt, `PendingApproval`), read it as
    /// this perspective's owner, check that the shapes the entry lists have
    /// arrived, and mirror the snapshot.
    #[cfg(not(target_arch = "wasm32"))]
    async fn activate_as(
        &mut self,
        lang_address: &str,
        entry: &EntryLink,
        generation: u64,
    ) -> Result<(), MountState> {
        let waiting = |reason: String| MountState::Waiting { reason };
        let controller = LanguageController::global_instance();
        if !controller.is_language_loaded(lang_address).await {
            // The install path joining a neighbourhood uses: a trusted
            // author, or a template of a trusted source, installs with no
            // prompt; anything else publishes the "agent is untrusted"
            // exception the UI turns into the install prompt. A bundle
            // left on disk by a failed load is retried; a load that is
            // still running is joined, not started again.
            match controller.load_language_for_mount(lang_address).await {
                Ok(()) => {}
                Err(crate::languages::mount_init::MountInstallWait::StillLoading) => {
                    return Err(waiting("the language is still loading".to_string()));
                }
                Err(crate::languages::mount_init::MountInstallWait::Failed(message)) => {
                    return Err(match untrusted_author(&message) {
                        Some(author) => MountState::PendingApproval {
                            language: lang_address.to_string(),
                            author,
                        },
                        None => waiting(format!("installing the language failed: {message}")),
                    });
                }
            }
        }
        let owner = self
            .mount_owner()
            .await
            .map_err(|e| waiting(e.to_string()))?;
        let seq = next_mount_seq();
        let (shapes, snapshot) = read_language(lang_address, &owner)
            .await
            .map_err(|e| waiting(format!("reading the language failed: {e}")))?;
        pause(lang_address, MountPoint::SnapshotFetched).await;
        if entry.entry.shapes_version.as_deref() != Some(shapes.version.as_str()) {
            log::info!(
                "perspective {}: {lang_address} reports shapes version {}, the entry names {:?}; \
                 keeping the neighbourhood's shapes",
                self.uuid,
                shapes.version,
                entry.entry.shapes_version
            );
        }
        for class in &entry.entry.classes {
            if self.get_shape(class).is_err() {
                return Err(waiting(format!(
                    "the shapes of {class} have not arrived yet"
                )));
            }
        }
        let mut slot = self.mount_lifecycles.lock(lang_address).await;
        if slot.generation != generation {
            // Unmounted meanwhile: that wins.
            return Ok(());
        }
        slot.note_observed_shapes(seq, &shapes.version);
        if !self
            .mount_entry_is_current(entry)
            .await
            .map_err(|e| waiting(e.to_string()))?
        {
            return Err(waiting("mount entry changed during activation".into()));
        }
        let needs_sync = self
            .write_first_snapshot(lang_address, &mut slot, &snapshot.entries, seq)
            .await
            .map_err(|e| waiting(format!("writing the mirror failed: {e}")))?;
        // Mirror writes await event delivery; intent may change during those awaits too.
        if !self
            .mount_entry_is_current(entry)
            .await
            .map_err(|e| waiting(e.to_string()))?
        {
            self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
            unregister_mount(lang_address, &self.uuid);
            self.remove_written_under(lang_address)
                .await
                .map_err(|e| waiting(e.to_string()))?;
            return Ok(());
        }
        drop(slot);
        if needs_sync {
            if let Err(e) = self.sync_mount(lang_address).await {
                log::warn!(
                    "perspective {}: sync after activating {lang_address} failed: {e}",
                    self.uuid
                );
            }
        }
        Ok(())
    }

    /// Deactivate `lang` here: a new generation (whatever is in flight
    /// writes nothing), no more pushed deltas, and every mirror link it wrote
    /// removed. An unmount wins over a mount in progress.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) async fn deactivate(&mut self, lang_address: &str) -> Result<(), AnyError> {
        let mut slot = self.mount_lifecycles.lock(lang_address).await;
        self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
        unregister_mount(lang_address, &self.uuid);
        self.remove_written_under(lang_address).await
    }

    /// Re-check intent under the apply lock before cleanup. Only unpublished local
    /// preparation has no entry revision and is left for its own lifecycle to finish.
    #[cfg(not(target_arch = "wasm32"))]
    async fn deactivate_if_obsolete(&mut self, lang_address: &str) -> Result<(), AnyError> {
        let mut slot = self.mount_lifecycles.lock(lang_address).await;
        if (slot.phase == MountPhase::Mounting && slot.entry_revision.is_none())
            || self.purpose_of(lang_address).await?.is_some()
        {
            return Ok(());
        }
        self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
        unregister_mount(lang_address, &self.uuid);
        self.remove_written_under(lang_address).await
    }

    /// Revision check against the single decision point, never a second log rule.
    #[cfg(not(target_arch = "wasm32"))]
    async fn mount_entry_is_current(&self, entry: &EntryLink) -> Result<bool, AnyError> {
        Ok(self
            .purposes_in_force()
            .await?
            .get(&entry.entry.purpose)
            .and_then(|p| p.entry.as_ref())
            .is_some_and(|current| current.hash == entry.hash))
    }

    /// Ask the resync loop for a reconcile now (a remote diff brought a
    /// mount entry).
    pub(crate) fn wake_mount_reconcile(&self) {
        self.mount_lifecycles.reconcile.notify_one();
    }

    /// Remember that a marked link of `source` (`lang://address`) was removed
    /// outside the mount's own apply. The next snapshot or delta consumes
    /// that before it compares digests. The apply lock is not consulted:
    /// a removal of one record can land while the lock is held for another.
    /// The mount's own apply does not call this for its own writes.
    pub(super) fn forget_mirror_digest(&self, source: &str) {
        if super::mount_lifecycle::mount_apply_owns_this_task() {
            return;
        }
        let Some((lang, address)) = source.split_once("://") else {
            return;
        };
        // `lang://` is a stored source, so an empty address still counts.
        if lang.is_empty() || self.mount_lifecycles.existing(lang).is_none() {
            return;
        }
        self.mount_lifecycles.note_digest_drop(lang, address);
    }

    /// The languages of every purpose in force, sorted, each once.
    pub async fn mounts(&self) -> Result<Vec<String>, AnyError> {
        Ok(languages_in_force(&self.purposes_in_force().await?)
            .into_iter()
            .collect())
    }

    /// Startup: make this node follow the entries in force
    /// (`reconcile_mounts`). A language that is still loading is retried on
    /// the next tick. Never fails.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) async fn restore_mounts(&mut self) {
        self.reconcile_mounts().await;
    }

    /// The web executor's `restore_mounts`: no mount engine runs there, so
    /// there is nothing to restore.
    #[cfg(target_arch = "wasm32")]
    pub(crate) async fn restore_mounts(&mut self) {}

    /// Every `mount_resync_interval()` (design §1.5: pushed deltas are best
    /// effort, the timer catches what a signal missed), or sooner when a
    /// remote diff brought a mount entry: reconcile the mounts with the
    /// entries in force, then re-run the snapshot of every active mount.
    /// A wake runs the reconcile and does not postpone a snapshot that is
    /// already due.
    /// Joined into `start_background_tasks`; exits on `is_teardown` like the
    /// other perspective loops. A failed sync logs one warning and the loop
    /// continues.
    #[cfg(not(target_arch = "wasm32"))]
    pub(super) async fn mount_resync_loop(&self) {
        let uuid = self.uuid.clone();
        log::debug!("Starting mount resync loop for perspective {}", uuid);
        let wake = self.mount_lifecycles.reconcile.clone();
        // A wake reconciles at once and does not move this deadline.
        let mut snapshot_due = tokio::time::Instant::now() + mount_resync_interval();

        while !self.is_teardown.load(Ordering::Acquire) {
            // Sleep in slices so teardown is observed promptly even at the
            // 15 s interval; a reconcile request ends the sleep early.
            let mut woken = false;
            loop {
                if self.is_teardown.load(Ordering::Acquire) {
                    log::debug!("Mount resync loop ended for perspective {}", uuid);
                    return;
                }
                let now = tokio::time::Instant::now();
                if now >= snapshot_due {
                    break;
                }
                let step = std::cmp::min(
                    Duration::from_secs(1),
                    snapshot_due.saturating_duration_since(now),
                );
                if tokio::time::timeout(step, wake.notified()).await.is_ok() {
                    woken = true;
                    break;
                }
            }
            if self.is_teardown.load(Ordering::Acquire) {
                break;
            }

            let mut p = self.clone();
            p.reconcile_mounts().await;
            let now = tokio::time::Instant::now();
            if woken && now < snapshot_due {
                continue;
            }
            snapshot_due = now + mount_resync_interval();
            // In the order of the purposes in force: deterministic.
            let in_force = match self.mounts().await {
                Ok(langs) => langs,
                Err(e) => {
                    log::warn!("mount resync for perspective {uuid}: reading mounts failed: {e}");
                    continue;
                }
            };
            for lang in in_force {
                if self.active_mount_generation(&lang).await.is_none() {
                    continue;
                }
                if let Err(e) = p.sync_mount(&lang).await {
                    log::warn!("resync of mount {lang} for perspective {uuid} failed: {e}");
                }
                if self.is_teardown.load(Ordering::Acquire) {
                    break;
                }
            }
        }

        log::debug!("Mount resync loop ended for perspective {}", uuid);
    }

    /// The web executor's `mount_resync_loop`: no language runtime runs
    /// there, so there is nothing to reconcile or resync. Returns at once;
    /// `start_background_tasks` joins it.
    #[cfg(target_arch = "wasm32")]
    pub(super) async fn mount_resync_loop(&self) {}

    /// Write `shapes` and the entry that mounts `lang_address` in `purpose`
    /// in one diff (design §2.4): each class is named after the last
    /// segment of its target class, the links are Shared and signed by
    /// `context`, the agent that mounts. Classes the purpose's previous entry
    /// listed and this one does not lose their shapes in the same diff.
    /// Before that, `check_class_ownership` must find every class free or
    /// held by `purpose`. The check and the write hold the perspective's
    /// install lock and its `sdna_change_mutex`, so no other mount or
    /// `register_shapes` lands in between.
    #[cfg(not(target_arch = "wasm32"))]
    async fn install_mount_shapes(
        &mut self,
        lang_address: &str,
        purpose: &str,
        shapes: &MountShapes,
        context: &AgentContext,
        expected_revision: Option<&str>,
    ) -> Result<EntryLink, AnyError> {
        let parsed = parse_mount_shapes(lang_address, shapes)?;
        let classes: Vec<String> = parsed.iter().map(|s| s.target_class.clone()).collect();
        let entry = SharedMount::mount(
            purpose,
            lang_address,
            Some(shapes.version.clone()),
            classes.clone(),
        );
        #[cfg(test)]
        pause(lang_address, MountPoint::BeforeShapeInstall).await;
        let lifecycles = self.mount_lifecycles.clone();
        let _installing = lifecycles.install_lock().await;
        let sdna = self.sdna_change_mutex.clone();
        let sdna_changing = sdna.lock().await;
        let in_force = self.purposes_in_force().await?;
        let current = in_force.get(purpose).and_then(|p| p.entry.as_ref());
        // An entry dated inside `future_slack` is already in force. Writing
        // shapes for a replacement that loses to it would remove the shapes
        // the neighbourhood still uses.
        if let Some(dated) = current.map(|e| e.timestamp) {
            if dated > chrono::Utc::now() {
                return Err(anyhow!(
                    "cannot mount {lang_address} in purpose {purpose}: the entry in force is dated \
                     in the future ({dated}); retry after {dated}"
                ));
            }
        }
        if let Some(expected) = expected_revision {
            if current.map(|e| e.hash.as_str()) != Some(expected) {
                return Err(anyhow!(
                    "cannot install shapes for {lang_address}: the mount entry in purpose {purpose} changed"
                ));
            }
        }
        self.check_class_ownership(lang_address, purpose, &parsed, &in_force)
            .await?;
        pause(lang_address, MountPoint::OwnershipChecked).await;
        let dropped: Vec<String> = in_force
            .get(purpose)
            .map(|p| {
                p.classes()
                    .iter()
                    .filter(|c| !classes.contains(c))
                    .cloned()
                    .collect()
            })
            .unwrap_or_default();
        let extra = LinkMutations {
            additions: vec![entry.to_link()?.into()],
            removals: Vec::new(),
        };
        self.register_shapes_holding_sdna_lock(parsed, extra, &dropped, context)
            .await?;
        drop(sdna_changing);
        self.purposes_in_force()
            .await?
            .get(purpose)
            .and_then(|p| p.entry.clone())
            .filter(|current| current.entry == entry)
            .ok_or_else(|| anyhow!("mount entry is no longer in force"))
    }

    /// Every record link the mount wrote under `<lang>://`, read through the
    /// ledger mark (review finding 1: no scan of the perspective's links).
    #[cfg(not(target_arch = "wasm32"))]
    async fn owned_links(
        &self,
        lang_address: &str,
    ) -> Result<Vec<DecoratedLinkExpression>, AnyError> {
        #[cfg(test)]
        MIRROR_READS.fetch_add(1, Ordering::SeqCst);
        let prefix = format!("{lang_address}://");
        Ok(self
            .mirror_view()?
            .sparql_store
            .mount_marked_links(lang_address)?
            .into_iter()
            .filter(|l| {
                l.status == Some(crate::types::LinkStatus::Local)
                    && l.data.source.starts_with(&prefix)
            })
            .collect())
    }

    /// Diff one record against its read: current = the links the mount
    /// wrote with exactly this source, wanted = the expansion. `current −
    /// wanted` is removed, `wanted − current` added; equal links stay
    /// untouched (no subscription noise). Anyone else's link under the
    /// source is neither adopted nor removed. `written` is the mount's
    /// ledger, read once by the caller; the links this writes join it.
    /// Update `current` so another snapshot entry for this source sees the
    /// result of this write without another store read.
    async fn write_record(
        &mut self,
        lang_address: &str,
        written: &mut MountWritten,
        record: StagedRecord,
        current: &mut Vec<DecoratedLinkExpression>,
    ) -> Result<(MountSyncReport, bool), AnyError> {
        let StagedRecord {
            links: wanted,
            author,
            timestamp,
            ..
        } = record;
        let wanted_set: HashSet<(Option<String>, String)> = wanted
            .iter()
            .map(|l| (l.predicate.clone(), l.target.clone()))
            .collect();

        current.retain(|l| written.contains(l));
        // Keep the oldest copy, breaking ties independently of the reader's
        // row order so snapshots and deltas retain the same provenance.
        current.sort_by_cached_key(|l| {
            (
                chrono::DateTime::parse_from_rfc3339(&l.timestamp).unwrap_or_default(),
                l.author.clone(),
                SparqlStore::reifier_of(&LinkExpression::from(l.clone())),
            )
        });
        pause(lang_address, MountPoint::EntryRead).await;

        // A wanted link already in the store stays; `claimed` also dedupes
        // surplus identical links so a doubled link loses its copy.
        let mut claimed = HashSet::new();
        let mut doomed = Vec::new();
        let mut kept = Vec::new();
        for link in current.iter() {
            let key = (link.data.predicate.clone(), link.data.target.clone());
            if wanted_set.contains(&key)
                && author.as_deref() == Some(link.author.as_str())
                && timestamp.as_deref() == Some(link.timestamp.as_str())
                && claimed.insert(key)
            {
                kept.push(link.clone());
                continue;
            }
            doomed.push(LinkExpression::from(link.clone()));
        }

        let mut additions = Vec::new();
        let mut added = HashSet::new();
        for link in wanted {
            let key = (link.predicate.clone(), link.target.clone());
            if !claimed.contains(&key) && added.insert(key) {
                additions.push(link);
            }
        }

        let mut report = MountSyncReport::default();
        let asked = additions.len();
        let (added, removed) = if doomed.is_empty() && additions.is_empty() {
            (Vec::new(), Vec::new())
        } else {
            self.replace_mount_record(
                lang_address,
                doomed,
                additions,
                author.as_deref(),
                timestamp.as_deref(),
            )
            .await?
        };
        report.removed += removed.len();
        report.added += added.len();
        written.extend(&added);
        let complete = added.len() == asked;
        *current = kept;
        current.extend(
            added
                .into_iter()
                .map(|l| DecoratedLinkExpression::from((l, crate::types::LinkStatus::Local))),
        );
        // A link left in place because its reifier already belonged to
        // someone else is not this record's digest: the next sync tries again.
        Ok((report, complete))
    }

    /// Expand one snapshot/delta record into the links it wants under
    /// `source` (design §2.3): every shape flag property writes its
    /// `has_value` link (the `rdf://type` flag is what a model query calls
    /// an instance); every other property reads `data[name]` — missing or
    /// null writes nothing, a collection array writes one link per element,
    /// and a scalar (an array or object included) is one literal. A string
    /// that is an absolute IRI writes that IRI, anything else lands at its
    /// deterministic `literal:` IRI. A predicate in the store's metadata
    /// vocabulary fails the record before any link is returned.
    /// `class_iri` is the IRI of the class the purpose claims; a bare
    /// name could match another app's class (final review P2-2).
    fn expand_entry(
        &self,
        class_iri: &str,
        entry: &MountEntry,
        source: &str,
    ) -> Result<Vec<Link>, AnyError> {
        let shape = self.get_shape(class_iri)?;
        let mut links = Vec::new();
        let mut resolve_logged = false;
        {
            let mut push = |predicate: &str, target: String| -> Result<(), AnyError> {
                if is_link_metadata(predicate) {
                    return Err(anyhow!(
                        "property uses the store's metadata predicate {predicate}"
                    ));
                }
                links.push(Link {
                    source: source.to_string(),
                    predicate: Some(predicate.to_string()),
                    target,
                });
                Ok(())
            };
            for prop in &shape.properties {
                if prop.is_flag {
                    if let Some(target) = &prop.initial_value {
                        push(&prop.predicate, target.clone())?;
                    }
                    continue;
                }
                // `resolve_language` mints provenance expressions for links an
                // app writes; a mount mirrors the language's values and writes
                // the deterministic literal — log once per expansion.
                if prop.resolve_language.is_some() && !resolve_logged {
                    log::warn!(
                        "mounted shape {} uses resolve_language on some properties; \
                     mounts ignore it and store deterministic literals",
                        entry.r#class
                    );
                    resolve_logged = true;
                }
                let Some(value) = entry.data.get(&prop.name) else {
                    continue;
                };
                if !prop.is_collection {
                    if value.is_null() {
                        continue;
                    }
                    push(&prop.predicate, literal_target(value)?)?;
                    continue;
                }
                let values: &[Value] = match value {
                    Value::Array(items) => items,
                    _ => std::slice::from_ref(value),
                };
                let mut targets = Vec::with_capacity(values.len());
                let mut seen_targets = HashSet::new();
                for item in values {
                    if item.is_null() {
                        continue;
                    }
                    let target = literal_target(item)?;
                    if seen_targets.insert(target.clone()) {
                        targets.push(target.clone());
                    }
                    push(&prop.predicate, target)?;
                }
                // An array is a sequence, but hydration restores only an order it
                // can read back: a collection the shape declares ordered is
                // reordered from `ad4m://collection_order` entries on the parent.
                // The mount is the sole writer under this source, so it restates
                // the whole linked list and lets the per-address diff drop the
                // stale half (single-writer needs none of the additive-only care
                // `apply_collection_ordering` takes for concurrent peers). The
                // `now_ms` pids embed is fixed at 0 so an unchanged array
                // expands to byte-identical entries and diffs to nothing.
                if let (Value::Array(_), Some(strategy_name)) = (value, &prop.ordering) {
                    match crate::perspectives::ordering::create_strategy(strategy_name) {
                        Ok(strategy) => {
                            for ordering_entry in strategy.generate_full(
                                &targets,
                                &prop.predicate,
                                entry.author.as_deref().unwrap_or(source),
                                0,
                            ) {
                                match crate::perspectives::ordering::encode_ordering_entry(
                                    &ordering_entry,
                                ) {
                                    Ok(target) => push(
                                        crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE,
                                        target,
                                    )?,
                                    Err(e) => {
                                        log::warn!("mount: could not encode ordering entry: {e}")
                                    }
                                }
                            }
                        }
                        Err(e) => log::warn!(
                            "mounted shape {} declares ordering '{strategy_name}': {e}",
                            entry.r#class
                        ),
                    }
                }
            }
        }
        Ok(links)
    }
}

impl PerspectiveInstance {
    /// Every mount entry in the store that counts (hook H2).
    pub(crate) async fn mount_entries(&self) -> Result<Vec<EntryLink>, AnyError> {
        let links = self
            .get_links(&LinkQuery {
                source: Some(MOUNT_ENTRY_SOURCE.to_string()),
                predicate: Some(MOUNT_ENTRY_PREDICATE.to_string()),
                ..Default::default()
            })
            .await?;
        Ok(links
            .iter()
            .filter(|l| self.entry_counts(l))
            .filter_map(EntryLink::from_link)
            .collect())
    }

    /// The mounts in force, by purpose (the log rule, `mount_entry`).
    pub(crate) async fn purposes_in_force(
        &self,
    ) -> Result<BTreeMap<String, PurposeInForce>, AnyError> {
        Ok(mounts_in_force(
            self.mount_entries().await?,
            chrono::Utc::now(),
        ))
    }

    /// The purpose in force that mounts `lang`, if any.
    pub(crate) async fn purpose_of(&self, lang_address: &str) -> Result<Option<String>, AnyError> {
        Ok(self
            .purposes_in_force()
            .await?
            .into_values()
            .find(|p| p.language() == Some(lang_address))
            .map(|p| p.purpose))
    }

    /// `perspective.mounts`: every purpose in force with a language, and
    /// every entry the log rule refused, with where it is on this node.
    pub async fn mount_list(&self) -> Result<Vec<MountInfo>, AnyError> {
        let mut list = Vec::new();
        for purpose in self.purposes_in_force().await?.into_values() {
            if let Some(e) = &purpose.entry {
                if let Some(language) = &e.entry.language {
                    let phase = self.mount_state(language).await;
                    list.push(MountInfo {
                        purpose: purpose.purpose.clone(),
                        language: language.clone(),
                        shapes_version: e.entry.shapes_version.clone(),
                        shapes_behind: self
                            .mount_shapes_behind(language, e.entry.shapes_version.as_deref())
                            .await,
                        classes: e.entry.classes.clone(),
                        phase,
                        author: e.author.clone(),
                        timestamp: e.timestamp.to_rfc3339(),
                    });
                }
            }
            for (refused, why) in &purpose.refused {
                let Some(language) = &refused.entry.language else {
                    continue;
                };
                list.push(MountInfo {
                    purpose: purpose.purpose.clone(),
                    language: language.clone(),
                    shapes_version: refused.entry.shapes_version.clone(),
                    shapes_behind: self
                        .mount_shapes_behind(language, refused.entry.shapes_version.as_deref())
                        .await,
                    classes: refused.entry.classes.clone(),
                    phase: MountState::Refused {
                        reason: why.to_string(),
                    },
                    author: refused.author.clone(),
                    timestamp: refused.timestamp.to_rfc3339(),
                });
            }
        }
        Ok(list)
    }

    async fn mount_shapes_behind(&self, lang: &str, expected: Option<&str>) -> bool {
        self.mount_lifecycles
            .lock(lang)
            .await
            .observed_shapes_version
            .as_deref()
            .is_some_and(|observed| expected != Some(observed))
    }

    /// Where `lang`'s mount is on this node.
    async fn mount_state(&self, lang_address: &str) -> MountState {
        let slot = self.mount_lifecycles.lock(lang_address).await;
        match slot.phase {
            MountPhase::Active => MountState::Active,
            MountPhase::Mounting => MountState::Mounting,
            MountPhase::Inactive => match &slot.note {
                Some((state, _)) => state.clone(),
                None => MountState::Waiting {
                    reason: "not active on this node yet".to_string(),
                },
            },
        }
    }
}

/// Read `mountShapes()` and `mountSnapshot()` of `lang` as `owner`, bounded
/// and single-flight per language (`LanguageController::read_mount`).
#[cfg(not(target_arch = "wasm32"))]
async fn read_language(
    lang_address: &str,
    owner: &AgentContext,
) -> Result<(MountShapes, crate::languages::mount_types::MountSnapshot), AnyError> {
    let (l, o) = (lang_address.to_string(), owner.clone());
    LanguageController::global_instance()
        .read_mount(lang_address, move || {
            let (l, o) = (l.clone(), o.clone());
            async move {
                let controller = LanguageController::global_instance();
                let shapes = controller.mount_shapes(&l, &o).await?;
                let snapshot = controller.mount_snapshot(&l, &o).await?;
                Ok((shapes, snapshot))
            }
        })
        .await
}

/// The purpose a mount takes when the caller names none: the language's
/// name, or its address when it has no readable name. The name is read
/// from the language language, so the read is bounded (2 s).
#[cfg(not(target_arch = "wasm32"))]
pub(crate) async fn default_purpose(lang_address: &str) -> String {
    let addresses = [lang_address.to_string()];
    let metas = tokio::time::timeout(
        Duration::from_secs(2),
        LanguageController::global_instance().language_metas(&addresses),
    )
    .await
    .unwrap_or_default();
    metas
        .into_iter()
        .map(|m| m.name)
        .find(|name| !name.trim().is_empty())
        .unwrap_or_else(|| lang_address.to_string())
}

/// The agent one owner DID mounts as ([`PerspectiveInstance::mount_owner`]).
pub(crate) fn owner_context_of(owner: Option<String>) -> AgentContext {
    let main_did = crate::agent::did_for_context(&AgentContext::main_agent()).ok();
    match owner {
        Some(did) if Some(&did) != main_did.as_ref() => AgentContext::managed(did),
        _ => AgentContext::main_agent(),
    }
}

/// Whether `author` may install a language here with no prompt.
#[cfg(not(target_arch = "wasm32"))]
fn author_is_trusted(author: &str) -> bool {
    if crate::agent::did() == author {
        return true;
    }
    // The guard drops here: `trusted_agents` takes the runtime lock itself.
    let has_runtime = crate::runtime_service::RuntimeService::global_instance()
        .lock()
        .is_ok_and(|runtime| runtime.is_some());
    let trusted = if has_runtime {
        crate::runtime_service::RuntimeService::trusted_agents()
    } else {
        // Without a runtime (tests), the stored list alone.
        crate::db_backend::db_backend()
            .get_all_trusted_agents()
            .unwrap_or_default()
    };
    trusted.iter().any(|a| a == author)
}

/// The author named by `language_by_ref`'s refusal of an untrusted,
/// untemplated language, if `message` is that refusal.
#[cfg(not(target_arch = "wasm32"))]
pub(super) fn untrusted_author(message: &str) -> Option<String> {
    let rest = message.split("not created by trusted agent: ").nth(1)?;
    let author = rest.split(" and is not templated").next()?.trim();
    (!author.is_empty()).then(|| author.to_string())
}

#[cfg(test)]
impl PerspectiveInstance {
    /// Test support for interaction commands (final review P1-1): put in force, as a
    /// remote member's signed entry, a purpose per language a call source of
    /// `shape_json` names (not "this"), claiming the shape's target class.
    /// Nothing is read or mirrored: the shape stays as registered.
    pub(crate) async fn hold_interaction_purposes(&self, shape_json: &str) {
        let shape: Value = serde_json::from_str(shape_json).unwrap();
        let target = shape["target_class"].as_str().unwrap().to_string();
        let mut actions: Vec<&Value> = Vec::new();
        for key in ["constructor_actions", "destructor_actions"] {
            actions.extend(shape[key].as_array().into_iter().flatten());
        }
        for property in shape["properties"].as_array().into_iter().flatten() {
            for key in ["setter", "adder", "remover"] {
                actions.extend(property[key].as_array().into_iter().flatten());
            }
        }
        let languages: BTreeSet<String> = actions
            .into_iter()
            .filter(|a| a["action"] == "interact")
            .filter_map(|a| a["source"].as_str())
            .filter(|s| *s != "this")
            .filter_map(|s| LanguageController::parse_expr_url(s).ok().map(|(l, _)| l))
            .collect();
        for lang in languages {
            self.hold_purpose(&format!("calls-{lang}"), &lang, vec![target.clone()])
                .await;
        }
    }

    /// Test support: put in force, as a remote member's signed entry,
    /// `purpose` holding `lang` and claiming `classes`.
    pub(crate) async fn hold_purpose(&self, purpose: &str, lang: &str, classes: Vec<String>) {
        self.hold_purpose_at(
            purpose,
            lang,
            classes,
            chrono::Utc::now() - chrono::Duration::seconds(1),
        )
        .await
    }

    /// [`Self::hold_purpose`] with an entry dated `at`.
    pub(crate) async fn hold_purpose_at(
        &self,
        purpose: &str,
        lang: &str,
        classes: Vec<String>,
        at: chrono::DateTime<chrono::Utc>,
    ) {
        use super::mount_entry::SharedMount;
        use crate::agent::signatures::TestSigner;
        use crate::types::LinkStatus;
        // Claims add up: a later entry of the purpose keeps the classes an
        // earlier one claimed.
        let mut claimed: Vec<String> = self
            .purposes_in_force()
            .await
            .unwrap()
            .get(purpose)
            .map(|p| p.classes().to_vec())
            .unwrap_or_default();
        for class in classes {
            if !claimed.contains(&class) {
                claimed.push(class);
            }
        }
        let entry = SharedMount::mount(purpose, lang, None, claimed)
            .to_link()
            .unwrap();
        let mut link = LinkExpression::from(TestSigner::generate().sign_at(entry, at));
        link.status = Some(LinkStatus::Shared);
        assert!(link.compute_proof_valid());
        self.persist_remote_diff(crate::types::PerspectiveDiff::from_additions(vec![link]))
            .unwrap();
    }
}
