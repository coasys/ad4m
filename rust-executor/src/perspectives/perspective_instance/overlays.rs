//! Per-owner overlay stores attached to a base perspective.
//!
//! An overlay is only a `SparqlStore` plus its SQLite ownership record. It has
//! no `PerspectiveInstance`, handle, link language, tasks or event loop. The
//! base instance supplies owner-scoped read views and receives overlay writes.

use super::{ChangedPredicates, DecoratedLinkExpression, PerspectiveInstance};
use crate::agent::{did_for_context, AgentContext};
use crate::db::PerspectiveOverlay;
use crate::events::Topic;
use crate::helpers::can_access_perspective_with_did;
use crate::perspectives::sparql_store::SparqlStore;
use crate::types::{DecoratedPerspectiveDiff, LinkExpression, PerspectiveDiff, PerspectiveHandle};
use anyhow::{anyhow, Error as AnyError};
use sha2::{Digest, Sha256};
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, RwLock};

/// The open overlay stores of one base perspective, keyed by owner DID.
/// Clones share the registry, as clones of their `PerspectiveInstance` do.
#[derive(Clone, Default)]
pub(super) struct OverlayStores {
    stores: Arc<RwLock<HashMap<String, Arc<SparqlStore>>>>,
    /// Runtime counters stay per owner too: a scoped status never includes
    /// another owner's writes, while executor metrics can sum the whole map.
    metrics: Arc<RwLock<HashMap<String, Arc<crate::metrics::PerspectiveCounters>>>>,
    /// Derived abstract-class state must persist between scoped views: its
    /// generation is what tells a live subscription that shapes changed.
    abstract_caches:
        Arc<RwLock<HashMap<String, Arc<RwLock<super::abstract_classes::AbstractCache>>>>>,
    /// Successful moves retire the source immediately, before the handle owner
    /// changes. Otherwise that interval could authorize a fresh old-DID store.
    moved_owners: Arc<RwLock<HashMap<String, String>>>,
}

fn owner_digest(owner_did: &str) -> String {
    hex::encode(Sha256::digest(owner_did.as_bytes()))
}

fn owner_path(perspective_uuid: &str, owner_did: &str) -> Option<PathBuf> {
    let digest = owner_digest(owner_did);
    crate::perspectives::get_app_data_path().map(|base| {
        PathBuf::from(base)
            .join("perspectives")
            .join(perspective_uuid)
            .join("overlays")
            .join(digest)
    })
}

/// A DID-addressed access check normally means a managed agent. An unowned
/// perspective is the main agent's exception: its explicitly resolved DID must
/// receive the same access as `AgentContext::main_agent()`, not be treated as a
/// managed DID that owns nothing.
fn owner_may_access_overlay(
    owner_did: &str,
    main_did: Option<&str>,
    handle: &PerspectiveHandle,
) -> bool {
    (main_did == Some(owner_did) && handle.is_unowned())
        || can_access_perspective_with_did(Some(owner_did), handle)
}

fn may_access_overlay(owner_did: &str, handle: &PerspectiveHandle) -> bool {
    let main_did = did_for_context(&AgentContext::main_agent()).ok();
    owner_may_access_overlay(owner_did, main_did.as_deref(), handle)
}

/// Make a persistent copy of an open store, install that copy at its new owner
/// path, and open it there. The live RocksDB directory is never renamed. The
/// target has no registry entry, so an existing target is an orphan left by an
/// interrupted earlier move (or an ensure that never published its record) and
/// is replaced by this complete checkpoint.
#[cfg(not(target_arch = "wasm32"))]
fn checkpoint_open_new_store(
    old_store: &SparqlStore,
    old_path: &Path,
    new_path: &Path,
) -> Result<Arc<SparqlStore>, AnyError> {
    let file_name = |path: &Path| {
        path.file_name()
            .and_then(|name| name.to_str())
            .unwrap_or("overlay")
            .to_string()
    };
    let staging = old_path
        .parent()
        .ok_or_else(|| anyhow!("Overlay path {:?} has no parent", old_path))?
        .join(format!(
            ".rekey-{}-to-{}",
            file_name(old_path),
            file_name(new_path)
        ));
    if staging.exists() {
        std::fs::remove_dir_all(&staging)?;
    }
    std::fs::create_dir_all(&staging)?;

    let moved = (|| {
        old_store.backup(&staging.join("sparql_store"))?;
        if new_path.exists() {
            std::fs::remove_dir_all(new_path)?;
        }
        std::fs::rename(&staging, new_path)?;
        let path = new_path
            .to_str()
            .ok_or_else(|| anyhow!("Overlay path {:?} is not UTF-8", new_path))?;
        Ok(Arc::new(SparqlStore::new_overlay(Some(path))?))
    })();
    if moved.is_err() && staging.exists() {
        let _ = std::fs::remove_dir_all(&staging);
    }
    moved
}

// Keep the marker outside the directory being erased. Until it is gone
// neither boot nor a same-process rejoin may open the old store.
fn finish_delete(uuid: &str, path: &std::path::Path) -> Result<(), AnyError> {
    let marker = path.with_extension("deleting");
    if marker.try_exists()? {
        let owner = std::fs::read_to_string(&marker)?;
        if owner_path(uuid, &owner).as_deref() != Some(path) {
            return Err(anyhow!("Invalid overlay deletion marker"));
        }
        crate::db_backend::db_backend().remove_perspective_overlay(uuid, &owner)?;
        if path.try_exists()? {
            std::fs::remove_dir_all(path)?;
        }
        std::fs::remove_file(marker)?;
    }
    Ok(())
}

impl OverlayStores {
    /// Open every record of `perspective_uuid`. A missing database is no
    /// overlay registry yet; a store a record cannot open is fatal, like the
    /// base store, so the record cannot silently expose base-only reads.
    pub(super) fn load(perspective_uuid: &str) -> Self {
        let perspectives_dir = crate::perspectives::get_app_data_path()
            .map(PathBuf::from)
            .map(|data_path| data_path.join("perspectives"));
        #[cfg(not(target_arch = "wasm32"))]
        if let Some(perspectives_dir) = &perspectives_dir {
            crate::perspective_snapshot::restore_overlay_records(
                perspectives_dir,
                perspective_uuid,
            )
            .unwrap_or_else(|error| {
                panic!("Failed to restore the overlay registry of {perspective_uuid}: {error}")
            });
        }
        if let Some(root) = &perspectives_dir {
            let dir = root.join(perspective_uuid).join("overlays");
            if dir.try_exists().unwrap() {
                for entry in std::fs::read_dir(dir).unwrap() {
                    let path = entry.unwrap().path();
                    if path.extension().is_some_and(|x| x == "deleting") {
                        finish_delete(perspective_uuid, &path.with_extension(""))
                            .expect("retry overlay deletion");
                    }
                }
            }
        }
        let records = crate::db_backend::db_backend()
            .get_perspective_overlays(perspective_uuid)
            .or_else(|error| {
                // No open database means no overlay registry can exist yet
                // (tests and code that runs before the database opens).
                if crate::db_backend::is_db_not_open(&error) {
                    Ok(Vec::new())
                } else {
                    Err(error)
                }
            })
            .unwrap_or_else(|error| {
                // Continuing with an empty registry would silently expose
                // base-only reads while all of the owner's overlay is hidden.
                panic!("Failed to load overlays of {perspective_uuid}: {error}")
            });
        for record in &records {
            if let Some(path) = owner_path(perspective_uuid, &record.owner_did) {
                let current = path.join("sparql_store/CURRENT");
                if !current.is_file() {
                    panic!(
                        "Missing or incomplete overlay checkpoint of {perspective_uuid} for {}: {} not found",
                        record.owner_did,
                        current.display()
                    );
                }
            }
        }
        let stores = records
            .into_iter()
            .map(|record| {
                let path = owner_path(perspective_uuid, &record.owner_did);
                let store = SparqlStore::new_overlay(path.as_deref().and_then(|p| p.to_str()))
                    .unwrap_or_else(|error| {
                        panic!(
                            "Failed to open overlay of {perspective_uuid} for {}: {error}",
                            record.owner_did
                        )
                    });
                (record.owner_did, Arc::new(store))
            })
            .collect::<HashMap<_, _>>();
        let metrics = stores
            .keys()
            .map(|owner| (owner.clone(), Arc::new(Default::default())))
            .collect();
        let abstract_caches = stores
            .keys()
            .map(|owner| (owner.clone(), Arc::new(RwLock::new(Default::default()))))
            .collect();
        #[cfg(not(target_arch = "wasm32"))]
        if let Some(perspectives_dir) = &perspectives_dir {
            crate::perspective_snapshot::consume_overlay_registry(
                perspectives_dir,
                perspective_uuid,
            )
            .unwrap_or_else(|error| {
                panic!("Failed to consume the overlay registry of {perspective_uuid}: {error}")
            });
        }
        Self {
            stores: Arc::new(RwLock::new(stores)),
            metrics: Arc::new(RwLock::new(metrics)),
            abstract_caches: Arc::new(RwLock::new(abstract_caches)),
            moved_owners: Arc::new(RwLock::new(HashMap::new())),
        }
    }

    /// The base shapes changed: every owner's derived abstract state is stale.
    pub(super) fn forget_derived_shapes(&self) {
        for cache in self.abstract_caches.read().unwrap().values() {
            cache.write().unwrap().forget();
        }
    }

    fn get(&self, owner_did: &str) -> Option<Arc<SparqlStore>> {
        self.stores.read().unwrap().get(owner_did).cloned()
    }

    fn get_scoped_parts(
        &self,
        owner_did: &str,
    ) -> Option<(
        Arc<SparqlStore>,
        Arc<crate::metrics::PerspectiveCounters>,
        Arc<RwLock<super::abstract_classes::AbstractCache>>,
    )> {
        let stores = self.stores.read().unwrap();
        let store = stores.get(owner_did)?.clone();
        // Removal takes the registry lock before the counters locks, so holding
        // the read side here keeps the scope's three parts present together.
        let metrics = self.metrics.read().unwrap().get(owner_did)?.clone();
        let abstract_cache = self.abstract_caches.read().unwrap().get(owner_did)?.clone();
        Some((store, metrics, abstract_cache))
    }

    fn write_metrics(&self, owner_did: &str) -> Arc<crate::metrics::PerspectiveCounters> {
        self.metrics
            .read()
            .unwrap()
            .get(owner_did)
            .cloned()
            .expect("every open overlay has its own counters")
    }

    fn link_write_totals(&self) -> (u64, u64) {
        self.metrics
            .read()
            .unwrap()
            .values()
            .fold((0, 0), |(added, removed), counters| {
                (
                    added + counters.links_added.load(Ordering::Relaxed),
                    removed + counters.links_removed.load(Ordering::Relaxed),
                )
            })
    }

    /// Revalidate a store chosen before signer I/O under the persistence lock.
    /// A rekey or owner departure in between must not write the detached store.
    fn current_for_write(
        &self,
        owner_did: &str,
        prepared: &Arc<SparqlStore>,
    ) -> Result<Arc<SparqlStore>, AnyError> {
        let current = self.get(owner_did).ok_or_else(|| {
            anyhow!("Overlay of {owner_did} was removed while the write was prepared")
        })?;
        if !Arc::ptr_eq(&current, prepared) {
            return Err(anyhow!(
                "Overlay of {owner_did} moved while the write was prepared; retry as its current owner"
            ));
        }
        Ok(current)
    }

    fn check_not_moved(&self, owner_did: &str) -> Result<(), AnyError> {
        if let Some(new_owner) = self.moved_owners.read().unwrap().get(owner_did) {
            return Err(anyhow!(
                "Overlay ownership moved from {owner_did} to {new_owner}; the retired DID cannot create or write a store"
            ));
        }
        Ok(())
    }

    fn ensure(
        &self,
        perspective_uuid: &str,
        owner_did: &str,
        torn_down: &AtomicBool,
    ) -> Result<Arc<SparqlStore>, AnyError> {
        self.check_not_moved(owner_did)?;
        if torn_down.load(Ordering::Acquire) {
            return Err(anyhow!(
                "Perspective {perspective_uuid} is being removed; cannot open an overlay"
            ));
        }
        if let Some(store) = self.get(owner_did) {
            return Ok(store);
        }
        // Hold the write lock through open + record + publish. Two callers
        // must never open the same RocksDB directory or race the registry.
        // Teardown sets its flag before removing the stores, so the second
        // check under this lock prevents a create from landing after removal.
        let mut stores = self
            .stores
            .write()
            .map_err(|_| anyhow!("Overlay registry lock poisoned"))?;
        self.check_not_moved(owner_did)?;
        if torn_down.load(Ordering::Acquire) {
            return Err(anyhow!(
                "Perspective {perspective_uuid} is being removed; cannot open an overlay"
            ));
        }
        if let Some(store) = stores.get(owner_did) {
            return Ok(store.clone());
        }
        let path = owner_path(perspective_uuid, owner_did);
        if let Some(path) = &path {
            finish_delete(perspective_uuid, path)?;
            if path.try_exists()? {
                return Err(anyhow!(
                    "Refusing to reuse an unregistered overlay directory"
                ));
            }
        }
        let store = Arc::new(
            SparqlStore::new_overlay(path.as_deref().and_then(|p| p.to_str())).map_err(
                |error| {
                    if let Some(path) = &path {
                        if let Err(cleanup) = std::fs::remove_dir_all(path) {
                            if cleanup.kind() != std::io::ErrorKind::NotFound {
                                return anyhow!(
                                    "Overlay open failed: {error}; cleanup failed: {cleanup}"
                                );
                            }
                        }
                    }
                    error
                },
            )?,
        );
        if let Err(error) =
            crate::db_backend::db_backend().put_perspective_overlay(&PerspectiveOverlay {
                perspective_uuid: perspective_uuid.to_string(),
                owner_did: owner_did.to_string(),
            })
        {
            // The registry lock excludes other creators and the path was
            // absent above. Close RocksDB before undoing this failed open.
            drop(store);
            if let Some(path) = path {
                std::fs::remove_dir_all(path).map_err(|cleanup| {
                    anyhow!("Overlay registration failed: {error}; cleanup failed: {cleanup}")
                })?;
            }
            return Err(error.into());
        }
        self.metrics
            .write()
            .map_err(|_| anyhow!("Overlay counters lock poisoned"))?
            .entry(owner_did.to_string())
            .or_default();
        self.abstract_caches
            .write()
            .map_err(|_| anyhow!("Overlay abstract-cache lock poisoned"))?
            .entry(owner_did.to_string())
            .or_default();
        stores.insert(owner_did.to_string(), store.clone());
        Ok(store)
    }

    fn remove(&self, perspective_uuid: &str, owner_did: &str) -> Result<(), AnyError> {
        // The SQLite row and files are authoritative even when no store is open
        // in this instance (for example, after an earlier partial removal).
        // Keep the registry locked until both are gone so ensure cannot reopen
        // the path midway through deletion.
        let mut stores = self
            .stores
            .write()
            .map_err(|_| anyhow!("Overlay registry lock poisoned"))?;
        drop(stores.remove(owner_did));
        self.metrics
            .write()
            .map_err(|_| anyhow!("Overlay counters lock poisoned"))?
            .remove(owner_did);
        self.abstract_caches
            .write()
            .map_err(|_| anyhow!("Overlay abstract-cache lock poisoned"))?
            .remove(owner_did);
        if let Some(path) = owner_path(perspective_uuid, owner_did) {
            if path.try_exists()? {
                let tmp = path.with_extension("pending");
                std::fs::write(&tmp, owner_did)?;
                std::fs::rename(tmp, path.with_extension("deleting"))?;
                return finish_delete(perspective_uuid, &path);
            }
        }
        crate::db_backend::db_backend().remove_perspective_overlay(perspective_uuid, owner_did)?;
        Ok(())
    }

    /// Move one owner's registry entry and store to another DID. A move with no
    /// source is already complete. Existing source and destination overlays are
    /// never merged or overwritten: that collision is an error and leaves both
    /// intact. The source record stays until a complete checkpoint is open at
    /// the destination and the registry transaction can commit, so a failure or
    /// process stop before the handle update is retryable from the retired DID.
    fn move_owner(
        &self,
        perspective_uuid: &str,
        old_owner_did: &str,
        new_owner_did: &str,
    ) -> Result<(), AnyError> {
        if old_owner_did == new_owner_did {
            return Ok(());
        }
        let mut stores = self
            .stores
            .write()
            .map_err(|_| anyhow!("Overlay registry lock poisoned"))?;
        let records = crate::db_backend::db_backend().get_perspective_overlays(perspective_uuid)?;
        let old_record = records
            .iter()
            .any(|record| record.owner_did == old_owner_did);
        let new_record = records
            .iter()
            .any(|record| record.owner_did == new_owner_did);
        let old_open = stores.contains_key(old_owner_did);
        let new_open = stores.contains_key(new_owner_did);
        let new_exists = new_record || new_open;
        let old_path = owner_path(perspective_uuid, old_owner_did);
        let new_path = owner_path(perspective_uuid, new_owner_did);

        // Once the destination record exists, a source directory without a
        // source record is just the cleanup left by an interrupted committed
        // move. Otherwise an untracked source directory is still data to move.
        let old_exists = old_record
            || old_open
            || (!new_exists && old_path.as_ref().is_some_and(|path| path.exists()));
        if !old_exists {
            self.moved_owners
                .write()
                .map_err(|_| anyhow!("Overlay moved-owner lock poisoned"))?
                .insert(old_owner_did.to_string(), new_owner_did.to_string());
            return Ok(());
        }
        if new_exists {
            return Err(anyhow!(
                "Both {old_owner_did} and {new_owner_did} have overlays of {perspective_uuid}; refusing to merge or overwrite them"
            ));
        }
        if old_path.is_some() && old_path == new_path {
            return Err(anyhow!(
                "The old and new overlay paths of {perspective_uuid} are the same"
            ));
        }

        let old_store = match stores.get(old_owner_did) {
            Some(store) => store.clone(),
            None => Arc::new(SparqlStore::new_overlay(
                old_path.as_deref().and_then(|path| path.to_str()),
            )?),
        };

        #[cfg(not(target_arch = "wasm32"))]
        let new_store = if let (Some(old_path), Some(new_path)) = (&old_path, &new_path) {
            checkpoint_open_new_store(&old_store, old_path, new_path)?
        } else {
            old_store.clone()
        };
        #[cfg(target_arch = "wasm32")]
        let new_store = {
            if old_path.is_some() {
                return Err(anyhow!(
                    "Persistent overlays are unavailable in the web executor"
                ));
            }
            old_store.clone()
        };

        // The new store is closed again on this error. The old map entry and
        // registry row stay in force; the now-untracked destination checkpoint
        // is replaced by the retry above.
        crate::db_backend::db_backend().move_perspective_overlay(
            perspective_uuid,
            old_owner_did,
            new_owner_did,
        )?;
        drop(stores.remove(old_owner_did));
        let mut all_metrics = self
            .metrics
            .write()
            .map_err(|_| anyhow!("Overlay counters lock poisoned"))?;
        let metrics = all_metrics.remove(old_owner_did).unwrap_or_default();
        all_metrics.insert(new_owner_did.to_string(), metrics);
        drop(all_metrics);
        let mut abstract_caches = self
            .abstract_caches
            .write()
            .map_err(|_| anyhow!("Overlay abstract-cache lock poisoned"))?;
        let abstract_cache = abstract_caches.remove(old_owner_did).unwrap_or_default();
        abstract_caches.insert(new_owner_did.to_string(), abstract_cache);
        drop(abstract_caches);
        stores.insert(new_owner_did.to_string(), new_store);
        drop(old_store);

        #[cfg(not(target_arch = "wasm32"))]
        if let Some(old_path) = old_path {
            if old_path.exists() {
                if let Err(error) = std::fs::remove_dir_all(&old_path) {
                    // The committed destination is complete. Leaving the old
                    // directory is safe and a later retry treats it as cleanup.
                    log::warn!(
                        "Could not remove retired overlay directory {:?} of {}, for {}: {}",
                        old_path,
                        perspective_uuid,
                        old_owner_did,
                        error
                    );
                }
            }
        }
        self.moved_owners
            .write()
            .map_err(|_| anyhow!("Overlay moved-owner lock poisoned"))?
            .insert(old_owner_did.to_string(), new_owner_did.to_string());
        Ok(())
    }

    fn checkpoint_stores(&self, base_uuid: &str) -> (Vec<(String, Arc<SparqlStore>)>, Vec<String>) {
        let stores = self.stores.read().unwrap();
        let mut checkpoints: Vec<_> = stores
            .iter()
            .map(|(owner, store)| {
                (
                    format!("{base_uuid}/overlays/{}", owner_digest(owner)),
                    store.clone(),
                )
            })
            .collect();
        checkpoints.sort_by(|(left, _), (right, _)| left.cmp(right));
        let mut owners = stores.keys().cloned().collect::<Vec<_>>();
        owners.sort();
        (checkpoints, owners)
    }

    fn owners(&self) -> Vec<String> {
        self.stores.read().unwrap().keys().cloned().collect()
    }

    fn clear(&self) {
        self.stores.write().unwrap().clear();
        self.metrics.write().unwrap().clear();
        self.abstract_caches.write().unwrap().clear();
    }
}

impl PerspectiveInstance {
    fn check_overlay_access(&self, owner_did: &str) -> Result<(), AnyError> {
        if !may_access_overlay(owner_did, &self.persisted.snapshot()) {
            return Err(anyhow!(
                "Agent {owner_did} does not own perspective {}",
                self.uuid
            ));
        }
        Ok(())
    }

    /// Get or create `owner_did`'s independent overlay of this perspective.
    /// Callers write to this store directly, never through a union read view.
    pub(crate) fn ensure_overlay(&self, owner_did: &str) -> Result<Arc<SparqlStore>, AnyError> {
        // Authorization and creation share the removal/rekey barrier. A call
        // admitted before departure cannot create a fresh store afterward.
        let _persist = self
            .persist_lock
            .lock()
            .map_err(|_| anyhow!("Perspective persist lock poisoned"))?;
        self.check_overlay_access(owner_did)?;
        self.overlays
            .ensure(&self.uuid, owner_did, &self.is_teardown)
    }

    /// Re-key this owner's independent store before changing the perspective
    /// handle, so reconciliation cannot mistake the retired owner for removal.
    pub(crate) async fn lock_overlay_revision(&self) -> tokio::sync::MutexGuard<'_, ()> {
        self.overlay_revision_lock.lock().await
    }

    pub(crate) async fn move_overlay_owner_locked(
        &self,
        old_owner_did: &str,
        new_owner_did: &str,
    ) -> Result<(), AnyError> {
        if self.is_teardown.load(Ordering::Acquire) {
            return Err(anyhow!(
                "Perspective {} is being removed; cannot move an overlay",
                self.uuid
            ));
        }
        // Checkpoint against a quiescent store: supplied overlay writes take
        // this same lock around `apply_diff`, so the copy cannot miss a write
        // that lands between the checkpoint and the owner-map exchange.
        let _persist = self
            .persist_lock
            .lock()
            .map_err(|_| anyhow!("Perspective persist lock poisoned"))?;
        self.overlays
            .move_owner(&self.uuid, old_owner_did, new_owner_did)?;
        drop(_persist);

        // A diff written just before the checkpoint still owes its subscriber
        // update after the owner move. Carry it to the DID whose scoped view
        // now includes that store, merging with any destination changes.
        let mut pending = self.overlay_changed_predicates.lock().await;
        if let Some(old) = pending.remove(old_owner_did) {
            let changes = match pending.remove(new_owner_did) {
                Some(new) => super::merge_changed_predicates(&new, Some(&old)),
                None => old,
            };
            pending.insert(new_owner_did.to_string(), changes);
        }
        drop(pending);
        let mut subscriptions = self.subscribed_queries.lock().await;
        for query in subscriptions.values_mut() {
            if query.subscriber.as_deref() == Some(old_owner_did) {
                query.subscriber = Some(new_owner_did.to_string());
            }
        }
        Ok(())
    }

    /// The base store plus `owner`'s overlay, or base alone when none exists.
    /// `None` means the main agent, as it does on a live subscription.
    pub(crate) fn scoped_view(&self, owner: Option<&str>) -> Self {
        let Some(owner_did) = owner
            .map(str::to_string)
            .or_else(|| did_for_context(&AgentContext::main_agent()).ok())
        else {
            return self.clone();
        };
        let Some((overlay, overlay_metrics, abstract_cache)) =
            self.overlays.get_scoped_parts(&owner_did)
        else {
            return self.clone();
        };
        let mut scoped = self.clone();
        scoped.sparql_store = Arc::new(self.sparql_store.with_overlay(overlay, &owner_did));
        scoped.overlay_metrics = Some(overlay_metrics);
        // Shape resolution and verdict memos can contain facts from an
        // overlay. Never share those caches with the base or another owner.
        scoped.shape_cache = abstract_cache.read().unwrap().owner_shapes.clone();
        scoped.abstract_cache = abstract_cache;
        scoped.receipt_verdict_memo = Arc::new(Default::default());
        scoped
    }

    pub(crate) fn has_overlay(&self, owner_did: &str) -> bool {
        self.overlays.get(owner_did).is_some()
    }

    pub(crate) fn overlay_link_write_totals(&self) -> (u64, u64) {
        self.overlays.link_write_totals()
    }

    /// Open overlays for a snapshot, keyed by their path relative to the
    /// archive's `perspectives/` directory. Empty or missing maps stay empty:
    /// taking a snapshot never creates an overlay or opens one that is closed.
    pub(crate) fn overlay_checkpoint_stores(
        &self,
    ) -> (Vec<(String, Arc<SparqlStore>)>, Vec<String>) {
        self.overlays.checkpoint_stores(&self.uuid)
    }

    /// Apply supplied signed links to `owner_did`'s overlay in one store
    /// transaction. No part is committed to a link language. Only this
    /// owner's link events and live queries are woken.
    pub(crate) async fn apply_overlay_diff(
        &self,
        owner_did: &str,
        diff: PerspectiveDiff,
        own: bool,
    ) -> Result<DecoratedPerspectiveDiff, AnyError> {
        if diff
            .additions
            .iter()
            .chain(diff.removals.iter())
            .any(|link| link.status.is_none())
        {
            return Err(anyhow!("Overlay writes require an explicit link status"));
        }
        let decorated = |link: &LinkExpression| {
            DecoratedLinkExpression::from((
                link.clone(),
                link.status.clone().expect("checked above"),
            ))
        };
        let mut decorated_diff = DecoratedPerspectiveDiff {
            additions: diff.additions.iter().map(decorated).collect(),
            removals: Vec::new(),
        };
        let overlay = self.ensure_overlay(owner_did)?;
        let signers = crate::identity::prepare_link_signers(&diff.additions).await;
        let _revision = self.overlay_revision_lock.lock().await;
        {
            // Overlay stores use the same signer preparation and write barrier
            // as the base store. Neither this lock nor the signer hold crosses
            // subscription bookkeeping or event publication.
            let _persist = self
                .persist_lock
                .lock()
                .map_err(|_| anyhow!("Perspective persist lock poisoned"))?;
            self.check_overlay_access(owner_did)?;
            let overlay = self.overlays.current_for_write(owner_did, &overlay)?;
            let touches = super::touches_shape(
                diff.removals
                    .iter()
                    .chain(diff.additions.iter())
                    .map(|link| &link.data),
            );
            let (added, removed) =
                overlay.apply_diff_reporting(&diff.removals, &diff.additions, own, |link| {
                    decorated_diff.removals.push(decorated(link))
                })?;
            if touches {
                self.scoped_view(Some(owner_did)).clear_shape_cache();
            }
            crate::metrics::record_link_writes(
                &self.overlays.write_metrics(owner_did),
                added,
                removed,
            );
            // Read only the overlay, not the base-plus-overlay union: a base
            // link with the same identity must not supply this write's verdict.
            let mut overlay_reader = self.clone();
            overlay_reader.sparql_store = overlay.clone();
            decorated_diff.additions = overlay_reader.stored_judgements(decorated_diff.additions);
        }
        drop(signers);

        self.request_notification_check();
        self.record_changed_predicates_overlay(owner_did, &decorated_diff)
            .await;
        self.publish_overlay_diff(owner_did, &decorated_diff);
        Ok(decorated_diff)
    }

    fn publish_overlay_diff(&self, owner_did: &str, diff: &DecoratedPerspectiveDiff) {
        // Publish under the base uuid, but only to the overlay owner. This is
        // deliberately not pubsub_publish_diff: shared commit, Prolog facts,
        // flow bookkeeping and co-owner audiences belong to base writes.
        let recipients = super::super::event_recipients(&self.persisted.snapshot())
            .into_iter()
            .filter(|owner| owner == owner_did)
            .collect::<Vec<_>>();
        if recipients.is_empty() {
            return;
        }
        for (topic, links) in [
            (Topic::LinkAdded, &diff.additions),
            (Topic::LinkRemoved, &diff.removals),
        ] {
            for link in links {
                super::super::publish_to_owners(
                    topic,
                    vec![owner_did.to_string()],
                    crate::types::PerspectiveLinkEvent {
                        perspective_uuid: self.uuid.clone(),
                        link: link.clone(),
                    },
                );
            }
        }
    }

    async fn record_changed_predicates_overlay(
        &self,
        owner_did: &str,
        diff: &DecoratedPerspectiveDiff,
    ) {
        let writes = super::subscription_triggers::writes_of(
            diff.additions.iter().chain(diff.removals.iter()),
        );
        let mut changed = self.overlay_changed_predicates.lock().await;
        let entry = changed
            .entry(owner_did.to_string())
            .or_insert_with(|| match writes {
                Some(_) => ChangedPredicates::NoneRecorded,
                None => ChangedPredicates::CheckAll,
            });
        match (writes, &mut *entry) {
            (None, _) => *entry = ChangedPredicates::CheckAll,
            (Some(_), ChangedPredicates::CheckAll) => {}
            (Some(writes), ChangedPredicates::NoneRecorded) => {
                *entry = ChangedPredicates::Specific(writes)
            }
            (Some(writes), ChangedPredicates::Specific(existing)) => existing.extend(writes),
        }
        self.trigger_subscription_check
            .store(true, Ordering::Release);
    }

    /// Remove the overlay of an owner no longer in `handle`, on every handle
    /// update (including a future owner-leave path).
    pub(crate) fn reconcile_overlay_owners(
        &self,
        previous: &PerspectiveHandle,
        handle: &PerspectiveHandle,
    ) {
        // Caller holds persist_lock through atomic handle publication.
        let main_did = did_for_context(&AgentContext::main_agent()).ok();
        for owner in self.overlays.owners() {
            // A rekey interrupted before handle publication leaves an inaccessible destination.
            // Delete only on an actual revocation, never on an unrelated rename.
            if owner_may_access_overlay(&owner, main_did.as_deref(), previous)
                && !owner_may_access_overlay(&owner, main_did.as_deref(), handle)
            {
                if let Err(error) = self.overlays.remove(&self.uuid, &owner) {
                    log::warn!(
                        "Could not remove overlay of {owner} from {}: {error}",
                        self.uuid
                    );
                }
            }
        }
    }

    /// Remove every attached store's record and files. Base removal already
    /// deletes the whole perspective directory; this drops open handles first.
    pub(crate) async fn remove_overlays(&self) {
        let _persist = self
            .persist_lock
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        for owner in self.overlays.owners() {
            if let Err(error) = self.overlays.remove(&self.uuid, &owner) {
                log::warn!(
                    "Could not remove overlay of {owner} from {}: {error}",
                    self.uuid
                );
            }
        }
        self.overlays.clear();
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
pub(super) use tests::TestDataPath;

#[cfg(all(test, not(target_arch = "wasm32")))]
mod tests {
    use super::*;
    use crate::agent::signatures::TestSigner;
    use crate::db::Ad4mDb;
    use crate::perspectives::sparql_store::EvalStop;
    use crate::types::{Link, LinkStatus};

    pub(crate) struct TestDataPath {
        _dir: tempfile::TempDir,
        previous: Option<String>,
    }

    impl TestDataPath {
        pub(crate) fn new() -> Self {
            let dir = tempfile::tempdir().unwrap();
            let previous = crate::perspectives::get_app_data_path();
            crate::perspectives::set_app_data_path(dir.path().to_string_lossy().into_owned());
            Ad4mDb::init_global_instance(":memory:").unwrap();
            Self {
                _dir: dir,
                previous,
            }
        }

        pub(crate) fn path(&self) -> &Path {
            self._dir.path()
        }
    }

    impl Drop for TestDataPath {
        fn drop(&mut self) {
            *crate::perspectives::APP_DATA_PATH.write().unwrap() = self.previous.take();
        }
    }

    fn link(source: &str) -> LinkExpression {
        let signed = TestSigner::generate().sign(
            Link {
                source: source.to_string(),
                predicate: Some("ad4m://test/predicate".to_string()),
                target: "literal:string:overlay-data".to_string(),
            }
            .normalize(),
        );
        LinkExpression {
            author: signed.author,
            timestamp: signed.timestamp,
            data: signed.data,
            proof: signed.proof,
            status: Some(LinkStatus::Shared),
        }
    }

    fn sources(store: &SparqlStore) -> Vec<String> {
        let mut sources: Vec<String> = store
            .get_all_links(&EvalStop::none())
            .unwrap()
            .into_iter()
            .map(|link| link.data.source)
            .collect();
        sources.sort();
        sources
    }

    #[test]
    fn the_resolved_main_did_has_an_overlay_on_an_unowned_perspective() {
        let unowned = PerspectiveHandle::new_from_name("unowned".into());
        assert!(owner_may_access_overlay(
            "did:key:main",
            Some("did:key:main"),
            &unowned
        ));
        assert!(!owner_may_access_overlay(
            "did:key:managed",
            Some("did:key:main"),
            &unowned
        ));

        let owned = PerspectiveHandle::new_with_owner("owned".into(), "did:key:main".into());
        assert!(owner_may_access_overlay(
            "did:key:main",
            Some("did:key:main"),
            &owned
        ));
        assert!(!owner_may_access_overlay(
            "did:key:managed",
            Some("did:key:main"),
            &owned
        ));
    }

    #[test]
    fn checkpoint_ids_name_open_overlays_without_creating_one() {
        let _data = TestDataPath::new();
        let stores = OverlayStores::default();
        assert!(stores.checkpoint_stores("base").0.is_empty());
        assert!(crate::db_backend::db_backend()
            .get_perspective_overlays("base")
            .unwrap()
            .is_empty());

        let store = stores
            .ensure("base", "did:key:snapshot", &AtomicBool::new(false))
            .unwrap();
        let (attached, owners) = stores.checkpoint_stores("base");
        assert_eq!(attached.len(), 1);
        assert_eq!(owners, vec!["did:key:snapshot".to_string()]);
        assert_eq!(
            attached[0].0,
            format!("base/overlays/{}", owner_digest("did:key:snapshot"))
        );
        assert!(Arc::ptr_eq(&store, &attached[0].1));
    }

    #[test]
    fn a_snapshot_registry_restores_records_before_the_store_opens() {
        let _data = TestDataPath::new();
        let owner = "did:key:restored";
        let path = owner_path("base", owner).unwrap();
        let store = SparqlStore::new_overlay(Some(path.to_str().unwrap())).unwrap();
        store.add_link(&link("ad4m://source/restored")).unwrap();
        drop(store);

        let perspectives_dir = crate::perspectives::get_app_data_path()
            .map(PathBuf::from)
            .unwrap()
            .join("perspectives");
        crate::perspective_snapshot::write_overlay_registry(
            &perspectives_dir,
            "base",
            &[owner.to_string()],
        )
        .unwrap();
        assert!(crate::db_backend::db_backend()
            .get_perspective_overlays("base")
            .unwrap()
            .is_empty());

        let restored = OverlayStores::load("base");
        assert_eq!(
            sources(&restored.get(owner).unwrap()),
            vec!["ad4m://source/restored".to_string()]
        );
        assert!(!perspectives_dir
            .join("base/overlays/registry.json")
            .exists());
        restored.remove("base", owner).unwrap();
        assert!(OverlayStores::load("base").get(owner).is_none());
    }

    #[test]
    fn an_incomplete_snapshot_keeps_its_registry_and_fails_instead_of_opening_empty() {
        let _data = TestDataPath::new();
        let owner = "did:key:missing-checkpoint";
        let perspectives_dir = crate::perspectives::get_app_data_path()
            .map(PathBuf::from)
            .unwrap()
            .join("perspectives");
        crate::perspective_snapshot::write_overlay_registry(
            &perspectives_dir,
            "base",
            &[owner.to_string()],
        )
        .unwrap();

        let missing = std::panic::catch_unwind(|| OverlayStores::load("base"));
        assert!(missing.is_err());
        assert!(perspectives_dir
            .join("base/overlays/registry.json")
            .exists());
        assert!(!perspectives_dir
            .join("base/overlays")
            .join(owner_digest(owner))
            .join("sparql_store/CURRENT")
            .exists());
    }

    #[test]
    fn teardown_refuses_to_create_an_overlay() {
        let _data = TestDataPath::new();
        let stores = OverlayStores::default();
        let torn_down = AtomicBool::new(false);
        let old = stores.ensure("base", "did:key:old", &torn_down).unwrap();
        torn_down.store(true, Ordering::Release);

        let error = stores
            .ensure("base", "did:key:new", &torn_down)
            .err()
            .expect("teardown must reject a new overlay");
        assert!(error.to_string().contains("being removed"), "{error}");
        assert!(!owner_path("base", "did:key:new").unwrap().exists());
        let records = crate::db_backend::db_backend()
            .get_perspective_overlays("base")
            .unwrap();
        assert_eq!(records.len(), 1);
        assert_eq!(records[0].owner_did, "did:key:old");
        drop(old);
    }

    #[test]
    fn remove_deletes_a_closed_stores_record_and_files() {
        let _data = TestDataPath::new();
        let owner = "did:key:closed";
        crate::db_backend::db_backend()
            .put_perspective_overlay(&PerspectiveOverlay {
                perspective_uuid: "base".into(),
                owner_did: owner.into(),
            })
            .unwrap();
        let path = owner_path("base", owner).unwrap();
        std::fs::create_dir_all(path.join("sparql_store")).unwrap();
        std::fs::write(path.join("sparql_store/sentinel"), b"overlay data").unwrap();
        let stores = OverlayStores::default();
        assert!(stores.get(owner).is_none());

        stores.remove("base", owner).unwrap();

        assert!(!path.exists());
        assert!(crate::db_backend::db_backend()
            .get_perspective_overlays("base")
            .unwrap()
            .is_empty());
    }

    #[test]
    fn rekey_moves_a_checkpoint_with_its_registry_and_retries_an_orphan() {
        let _data = TestDataPath::new();
        let old = "did:key:old";
        let new = "did:key:new";
        let stores = OverlayStores::default();
        let torn_down = AtomicBool::new(false);
        let old_store = stores.ensure("base", old, &torn_down).unwrap();
        old_store.add_link(&link("ad4m://source/kept")).unwrap();
        let old_path = owner_path("base", old).unwrap();
        let new_path = owner_path("base", new).unwrap();

        // This is the filesystem state of a stop after installing the
        // checkpoint but before moving its SQLite record. No destination store
        // is open or registered; the old store remains authoritative.
        let orphan = checkpoint_open_new_store(&old_store, &old_path, &new_path).unwrap();
        assert_eq!(sources(&orphan), vec!["ad4m://source/kept".to_string()]);
        drop(orphan);
        drop(old_store);

        stores.move_owner("base", old, new).unwrap();
        // Repeating an already committed move changes nothing.
        stores.move_owner("base", old, new).unwrap();

        assert!(!old_path.exists(), "the retired live directory is gone");
        let records = crate::db_backend::db_backend()
            .get_perspective_overlays("base")
            .unwrap();
        assert_eq!(records.len(), 1);
        assert_eq!(records[0].owner_did, new);
        let moved = stores.get(new).unwrap();
        assert!(stores.get(old).is_none());
        assert_eq!(sources(&moved), vec!["ad4m://source/kept".to_string()]);
        drop(moved);
        drop(stores);

        // Startup reads only the new registry and reopens the moved data.
        let reopened = OverlayStores::load("base");
        let moved = reopened.get(new).unwrap();
        assert!(reopened.get(old).is_none());
        assert_eq!(sources(&moved), vec!["ad4m://source/kept".to_string()]);
    }

    #[test]
    fn a_prepared_write_cannot_commit_to_a_moved_store() {
        let _data = TestDataPath::new();
        let stores = OverlayStores::default();
        let torn_down = AtomicBool::new(false);
        let prepared = stores.ensure("base", "did:key:old", &torn_down).unwrap();
        stores
            .move_owner("base", "did:key:old", "did:key:new")
            .unwrap();

        let error = stores
            .current_for_write("did:key:old", &prepared)
            .err()
            .expect("a removed overlay must reject its prepared write");
        assert!(error.to_string().contains("was removed"), "{error}");
        let moved = stores.get("did:key:new").unwrap();
        let current = Arc::new(SparqlStore::new_overlay(None).unwrap());
        drop(
            stores
                .stores
                .write()
                .unwrap()
                .insert("did:key:new".to_string(), current.clone()),
        );
        let error = stores
            .current_for_write("did:key:new", &moved)
            .err()
            .expect("a replaced overlay must reject its stale write");
        assert!(error.to_string().contains("retry"), "{error}");
        assert!(stores.current_for_write("did:key:new", &current).is_ok());
    }

    #[test]
    fn rekey_collision_preserves_both_registries_and_both_stores() {
        let _data = TestDataPath::new();
        let old = "did:key:old";
        let new = "did:key:new";
        let stores = OverlayStores::default();
        let torn_down = AtomicBool::new(false);
        let old_store = stores.ensure("base", old, &torn_down).unwrap();
        old_store.add_link(&link("ad4m://source/old")).unwrap();
        let new_store = stores.ensure("base", new, &torn_down).unwrap();
        new_store.add_link(&link("ad4m://source/new")).unwrap();

        let error = stores.move_owner("base", old, new).unwrap_err();
        assert!(error.to_string().contains("refusing to merge"), "{error}");

        let records = crate::db_backend::db_backend()
            .get_perspective_overlays("base")
            .unwrap();
        assert_eq!(records.len(), 2);
        assert_eq!(sources(&old_store), vec!["ad4m://source/old"]);
        assert_eq!(sources(&new_store), vec!["ad4m://source/new"]);
        assert!(owner_path("base", old).unwrap().exists());
        assert!(owner_path("base", new).unwrap().exists());
    }

    #[test]
    fn interrupted_removal_does_not_resurrect_links() {
        let _data = TestDataPath::new();
        let owner = "did:key:gone";
        let stores = OverlayStores::default();
        stores
            .ensure("base", owner, &AtomicBool::new(false))
            .unwrap()
            .add_link(&link("ad4m://old"))
            .unwrap();
        drop(stores);
        let path = owner_path("base", owner).unwrap();
        std::fs::write(path.with_extension("deleting"), owner).unwrap();
        crate::db_backend::db_backend()
            .remove_perspective_overlay("base", owner)
            .unwrap();
        let restarted = OverlayStores::load("base");
        assert!(!path.exists());
        assert!(sources(
            &restarted
                .ensure("base", owner, &AtomicBool::new(false))
                .unwrap()
        )
        .is_empty());
    }
}
