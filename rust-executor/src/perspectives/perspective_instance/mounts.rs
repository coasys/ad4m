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

use super::expected_links::ExpectedLinks;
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
use super::mount_gates::mount_message;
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

// Mount and unmount: the verbs and the first mirror write.
#[cfg(not(target_arch = "wasm32"))]
#[path = "mount_ops.rs"]
mod ops;
// Snapshots, deltas and record expansion: the mirror's write machinery.
#[path = "mount_sync.rs"]
mod sync;
// Reconciliation: making this node follow the mount entries in force.
#[path = "mount_reconcile.rs"]
mod reconcile;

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

/// Test probe: how many resync passes `mount_resync_loop` has completed, so
/// a test can wait for a pass instead of sleeping one interval's worth.
#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) static RESYNC_PASSES: AtomicU64 = AtomicU64::new(0);

/// The wall clock the mount log rule reads: `mounts_in_force`'s `now`, the
/// dated-in-the-future checks and the same-millisecond wait, so no two of
/// them disagree about which millisecond it is. A test can freeze it
/// (`gates::freeze_mount_clock`); the wait's sleep stays real.
pub(crate) fn mount_now() -> chrono::DateTime<chrono::Utc> {
    #[cfg(test)]
    if let Some(fixed) = super::mount_gates::gates::mount_now_override() {
        return fixed;
    }
    chrono::Utc::now()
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
}

impl PerspectiveInstance {
    /// Every mount entry in the store that counts (hook H2).
    pub(crate) async fn mount_entries(&self) -> Result<Vec<EntryLink>, AnyError> {
        Ok(self.mount_log().await?.0)
    }

    /// The mount log as one read: the entries that count and, beside them,
    /// the stored entry links as an [`ExpectedLinks`] — for a commit that
    /// must go in only where this log still stands (`persist_link_diff_if`).
    pub(crate) async fn mount_log(&self) -> Result<(Vec<EntryLink>, ExpectedLinks), AnyError> {
        let links = self
            .get_links(&LinkQuery {
                source: Some(MOUNT_ENTRY_SOURCE.to_string()),
                predicate: Some(MOUNT_ENTRY_PREDICATE.to_string()),
                ..Default::default()
            })
            .await?;
        let expected = ExpectedLinks::of_read(MOUNT_ENTRY_SOURCE, MOUNT_ENTRY_PREDICATE, &links);
        let entries = links
            .iter()
            .filter(|l| self.entry_counts(l))
            .filter_map(EntryLink::from_link)
            .collect();
        Ok((entries, expected))
    }

    /// The mounts in force, by purpose (the log rule, `mount_entry`).
    pub(crate) async fn purposes_in_force(
        &self,
    ) -> Result<BTreeMap<String, PurposeInForce>, AnyError> {
        Ok(mounts_in_force(self.mount_entries().await?, mount_now()))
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
