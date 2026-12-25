//! Private stores: where a `Local` link lives.
//!
//! A perspective has one **shared store**, which holds `Shared` links only and is the only store
//! the link language, a background pass and an executor-level read ever see. Each agent that
//! stores a `Local` link here gets a **private store** of its own, beside it:
//!
//! ```text
//! {perspective dir}/sparql_store/                     the shared store
//! {perspective dir}/private/{agent-key}/sparql_store/ one private store per agent
//! {perspective dir}/private/{agent-key}/agent         the agent's DID
//! ```
//!
//! `agent-key` is a hash of the DID that is safe in a file name. A private store opens on the
//! agent's first `Local` write, or at start-up when its directory exists. An agent with none
//! reads the shared store alone.
//!
//! **Where a write goes** is decided by the link's status, in one place per write entry point
//! of [`SparqlStore`]: `Shared` to the shared store, `Local` to the store of the agent that
//! stores it, whoever signed it (`SparqlStore::local_owner`). A file import loads each store
//! with a bulk loader of its own ([`PrivateLoads`]).
//! **A read** of a caller runs on [`overlay::Overlay`](super::overlay::Overlay), the shared
//! store together with the private store of the caller. No private store is ever in the dataset
//! of another agent, so no query text, filter or forgotten guard can show a `Local` link to
//! someone else.
//!
//! **Derived graphs.** A private store keeps its own `rdf:type` and current-value graphs
//! ([`type_index`](super::type_index)): classes for the subjects it holds a flag or
//! required-property link of, current values also for those it holds a single-valued property
//! link of. It computes them from its links and the shared links of the same subject, so a
//! class whose instance has properties in both stores still classifies. A write of the shared store recomputes the
//! subjects it touched in every private store (`refresh_private_derived`).

use super::SparqlStore;
use anyhow::{anyhow, Error};
use oxigraph::model::Quad;
use sha2::{Digest, Sha256};
use std::collections::{hash_map::Entry, BTreeMap, BTreeSet, HashMap};
use std::path::{Path, PathBuf};
use std::sync::mpsc::{sync_channel, SyncSender};
use std::sync::RwLock;
use std::thread::{Scope, ScopedJoinHandle};

/// The directory of a perspective's private stores, under its data directory.
pub(super) const PRIVATE_DIR: &str = "private";
/// The file in an agent's private directory that names its DID.
const AGENT_FILE: &str = "agent";

/// A file-name-safe key of an agent DID: the first 128 bits of its SHA-256, in hex.
pub fn agent_key(did: &str) -> String {
    let digest = Sha256::digest(did.as_bytes());
    digest[..16].iter().map(|b| format!("{b:02x}")).collect()
}

/// Name the agent a private directory belongs to.
pub(super) fn write_agent_file(agent_dir: &Path, did: &str) -> Result<(), Error> {
    let path = agent_dir.join(AGENT_FILE);
    if std::fs::read_to_string(&path).as_deref().ok() == Some(did) {
        return Ok(());
    }
    let tmp = agent_dir.join("agent.tmp");
    std::fs::write(&tmp, did)?;
    std::fs::rename(tmp, path)
        .map_err(|e| anyhow!("Failed to write the agent file in {:?}: {}", agent_dir, e))
}

/// The private stores of one perspective, by agent DID. Shared by every clone of the shared
/// store.
pub(super) struct PrivateStores {
    /// The perspective's data directory; `None` for an in-memory store.
    dir: Option<PathBuf>,
    closed: std::sync::atomic::AtomicBool,
    stores: RwLock<Registry>,
}

#[derive(Default)]
struct Registry {
    open: BTreeMap<String, SparqlStore>,
    // A caller can have picked its owner before the move but not opened the store yet.
    retired: BTreeSet<String>,
    // A busy source keeps its destination reserved between re-key and recovery.
    pending: BTreeSet<String>,
}

impl PrivateStores {
    pub(super) fn new(dir: Option<&Path>) -> Self {
        PrivateStores {
            dir: dir.map(Path::to_path_buf),
            closed: Default::default(),
            stores: Default::default(),
        }
    }

    /// The private store of `did`, if it has one open.
    pub(super) fn get(&self, did: &str) -> Option<SparqlStore> {
        self.stores
            .read()
            .unwrap_or_else(|e| e.into_inner())
            .open
            .get(did)
            .cloned()
    }

    /// Every open private store.
    pub(super) fn all(&self) -> Vec<SparqlStore> {
        self.open_stores().into_iter().map(|(_, s)| s).collect()
    }

    /// Every open private store with the DID of its agent.
    pub(super) fn open_stores(&self) -> Vec<(String, SparqlStore)> {
        self.stores
            .read()
            .unwrap_or_else(|e| e.into_inner())
            .open
            .iter()
            .map(|(did, store)| (did.clone(), store.clone()))
            .collect()
    }

    /// Every agent that has a private store, open or on disk.
    pub(super) fn agents(&self) -> Vec<String> {
        let mut agents: Vec<String> = self.open_stores().into_iter().map(|(d, _)| d).collect();
        agents.extend(self.on_disk().into_iter().map(|(did, _)| did));
        agents.sort();
        agents.dedup();
        agents
    }

    /// The private store of `did`, opened by `open` with the directory it belongs in when it is
    /// not open yet.
    pub(super) fn get_or_open(
        &self,
        did: &str,
        open: impl FnOnce(Option<&Path>) -> Result<SparqlStore, Error>,
    ) -> Result<SparqlStore, Error> {
        if let Some(store) = self.get(did) {
            return Ok(store);
        }
        let mut stores = self.stores.write().unwrap_or_else(|e| e.into_inner());
        if self.closed.load(std::sync::atomic::Ordering::Relaxed) {
            return Err(anyhow!("private registry closed"));
        }
        if stores.retired.contains(did) {
            return Err(anyhow!("private store owner retired; refresh the caller"));
        }
        if let Some(store) = stores.open.get(did) {
            return Ok(store.clone());
        }
        #[cfg(not(target_arch = "wasm32"))]
        if stores.pending.contains(did) || crate::identity::rekey::destination_reserved(did) {
            return Err(anyhow!("private store move pending; retry after re-key"));
        }
        let agent_dir = match &self.dir {
            Some(dir) => {
                let agent_dir = dir.join(PRIVATE_DIR).join(agent_key(did));
                std::fs::create_dir_all(&agent_dir)
                    .map_err(|e| anyhow!("Failed to create {:?}: {}", agent_dir, e))?;
                write_agent_file(&agent_dir, did)?;
                Some(agent_dir)
            }
            None => None,
        };
        let store = open(agent_dir.as_deref())?;
        stores.open.insert(did.to_string(), store.clone());
        Ok(store)
    }

    /// The agents that have a private directory on disk, as `(did, directory)`.
    pub(super) fn on_disk(&self) -> Vec<(String, PathBuf)> {
        let Some(dir) = &self.dir else {
            return Vec::new();
        };
        let Ok(entries) = std::fs::read_dir(dir.join(PRIVATE_DIR)) else {
            return Vec::new();
        };
        entries
            .filter_map(|entry| {
                let path = entry.ok()?.path();
                if let Ok(did) = std::fs::read_to_string(path.join(AGENT_FILE)) {
                    if !did.is_empty()
                        && Some(agent_key(&did).as_str())
                            == path.file_name().and_then(|n| n.to_str())
                    {
                        return Some((did, path));
                    }
                }
                if std::fs::read_dir(&path).map_or(true, |mut it| it.next().is_some()) {
                    log::error!("Missing or damaged private agent marker at {:?}", path);
                }
                None
            })
            .collect()
    }

    /// Put an opened store in the registry (start-up).
    pub(super) fn insert(&self, did: &str, store: SparqlStore) {
        self.stores
            .write()
            .unwrap_or_else(|e| e.into_inner())
            .open
            .insert(did.to_string(), store);
    }

    pub(super) fn close(&self) -> Result<(), Error> {
        let mut stores = self.stores.write().unwrap_or_else(|e| e.into_inner());
        self.closed
            .store(true, std::sync::atomic::Ordering::Relaxed);
        stores.open.clear();
        if let Some(dir) = &self.dir {
            let root = dir.join(PRIVATE_DIR);
            if root.try_exists()? {
                std::fs::remove_dir_all(root)?;
            }
        }
        Ok(())
    }
}

/// The bulk loads of a file import into private stores: one for each agent that owns a `Local`
/// link of the file. Each runs on a thread of its own, because a bulk loader borrows its store
/// and the import learns the owners only as it reads the file. A load holds its store's writer
/// lock and writes nothing before [`Self::commit`]; a drop abandons it.
pub(super) struct PrivateLoads<'scope, 'env> {
    scope: &'scope Scope<'scope, 'env>,
    shared: &'env SparqlStore,
    loads: HashMap<String, PrivateLoad<'scope>>,
}

struct PrivateLoad<'scope> {
    steps: SyncSender<LoadStep>,
    thread: ScopedJoinHandle<'scope, Result<(), Error>>,
}

enum LoadStep {
    Quads(Vec<Quad>),
    Commit,
}

impl PrivateLoad<'_> {
    /// End the load and give its result. Without a [`LoadStep::Commit`] before, it writes
    /// nothing.
    fn finish(self) -> Result<(), Error> {
        drop(self.steps);
        self.thread
            .join()
            .map_err(|_| anyhow!("Perspective import: a private store's load panicked"))?
    }
}

impl<'scope, 'env> PrivateLoads<'scope, 'env> {
    pub(super) fn new(scope: &'scope Scope<'scope, 'env>, shared: &'env SparqlStore) -> Self {
        PrivateLoads {
            scope,
            shared,
            loads: HashMap::new(),
        }
    }

    /// Add `quads` to the load of `owner`'s private store, opening the store and its load for
    /// the first of them.
    pub(super) fn load(&mut self, owner: String, quads: Vec<Quad>) -> Result<(), Error> {
        let load = match self.loads.entry(owner) {
            Entry::Occupied(held) => held.into_mut(),
            Entry::Vacant(slot) => {
                let store = self.shared.private_for_write(slot.key())?;
                let (steps, taken) = sync_channel(4);
                let thread = self.scope.spawn(move || {
                    let _writer = store
                        .writer
                        .lock()
                        .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
                    // The loader writes no derived state: without the record, the import's
                    // rebuild covers this store.
                    store.forget_built_from()?;
                    let mut loader = store.store.bulk_loader();
                    for step in taken {
                        match step {
                            LoadStep::Quads(quads) => {
                                loader.load_quads(quads)?;
                            }
                            LoadStep::Commit => {
                                store.invalidate_types();
                                store
                                    .rebuild_after_import
                                    .store(true, std::sync::atomic::Ordering::Relaxed);
                                loader.commit()?;
                                store.widen_table_cache();
                                return Ok(());
                            }
                        }
                    }
                    Ok(())
                });
                slot.insert(PrivateLoad { steps, thread })
            }
        };
        if load.steps.send(LoadStep::Quads(quads)).is_ok() {
            return Ok(());
        }
        Err(self.failure())
    }

    /// The error of a load that stopped taking quads.
    fn failure(&mut self) -> Error {
        self.loads
            .drain()
            .find_map(|(_, load)| load.finish().err())
            .unwrap_or_else(|| anyhow!("Perspective import: a private store's load stopped"))
    }

    /// Commit every load.
    pub(super) fn commit(self) -> Result<(), Error> {
        for load in self.loads.into_values() {
            // A load that already failed takes no step; `finish` gives its error.
            let _ = load.steps.send(LoadStep::Commit);
            load.finish()?;
        }
        Ok(())
    }
}

impl SparqlStore {
    /// Reserve the destination exclusively and publish only a complete checkpoint.
    pub(crate) fn move_private(&self, old: &str, new: &str) -> Result<(), Error> {
        let mut stores = self
            .private
            .stores
            .write()
            .unwrap_or_else(|e| e.into_inner());
        if !stores.open.contains_key(old) {
            stores.retired.insert(old.into());
            return Ok(());
        }
        if stores.open.contains_key(new) || stores.retired.contains(new) {
            return Err(anyhow!("destination private store exists or is retired"));
        }
        stores.pending.insert(new.into());
        let source = stores
            .open
            .get_mut(old)
            .expect("checked under registry lock");
        let (target, retired): (_, Option<PathBuf>) = match &self.private.dir {
            // A store on disk moves by a checkpoint. The web executor has no disk: its in-memory
            // store moves as it is.
            #[cfg(not(target_arch = "wasm32"))]
            Some(root) => {
                // Every SparqlStore clone (including a pending bulk load) holds the
                // writer Arc, even before locking it. A mutex guard alone would let a
                // queued writer commit to the old database after the checkpoint.
                // Exclude existing handles without waiting under the registry lock;
                // that lock prevents any new handles until the swap is complete.
                if std::sync::Arc::get_mut(&mut source.writer).is_none() {
                    return Err(anyhow!(
                        "private store busy; retry the move after handles close"
                    ));
                }
                let parent = root.join(PRIVATE_DIR);
                let dir = parent.join(agent_key(new));
                std::fs::create_dir(&dir)?;
                let copy = (|| -> Result<_, Error> {
                    source.backup(&dir.join("sparql_store"))?;
                    let opened = Self::open(
                        Some(&dir.to_string_lossy()),
                        Some(self.as_peer()),
                        super::MAX_TOTAL_WAL_BYTES,
                    )?;
                    *opened.type_rules.write().unwrap_or_else(|e| e.into_inner()) =
                        self.type_rules();
                    write_agent_file(&dir, new)?;
                    Ok(opened)
                })();
                if copy.is_err() {
                    let _ = std::fs::remove_dir_all(&dir);
                }
                (copy?, Some(parent.join(agent_key(old))))
            }
            _ => (source.clone(), None),
        };
        stores.pending.remove(new);
        stores.open.insert(new.into(), target);
        stores.open.remove(old);
        stores.retired.insert(old.into());
        if let Some(dir) = retired {
            std::fs::remove_dir_all(dir)?;
        }
        Ok(())
    }
}

#[test]
fn rekey_preserves_private_data_and_refuses_collision() {
    let dir = tempfile::tempdir().unwrap();
    let s = SparqlStore::new(dir.path().to_str()).unwrap();
    s.private_for_write("old")
        .unwrap()
        .store
        .update("INSERT DATA { <urn:s> <urn:p> <urn:o> }")
        .unwrap();
    s.private_for_write("taken").unwrap();
    assert!(s.move_private("old", "taken").is_err());
    s.move_private("old", "new").unwrap();
    drop(s);
    let s = SparqlStore::new(dir.path().to_str()).unwrap();
    assert!(s.private.get("old").is_none());
    assert!(s.private.get("taken").unwrap().store.is_empty().unwrap());
    assert!(!s.private.get("new").unwrap().store.is_empty().unwrap());
}

#[test]
fn registry_skips_broken_store_and_stays_closed() {
    let d = tempfile::tempdir().unwrap();
    let s = SparqlStore::new(d.path().to_str()).unwrap();
    s.private_for_write("ok").unwrap();
    drop(s);
    let bad = d.path().join(PRIVATE_DIR).join(agent_key("bad"));
    std::fs::create_dir_all(&bad).unwrap();
    write_agent_file(&bad, "wrong").unwrap();
    write_agent_file(&bad, "bad").unwrap();
    assert!(!bad.join("agent.tmp").exists());
    std::fs::write(bad.join("sparql_store"), "broken").unwrap();
    let s = SparqlStore::new(d.path().to_str()).unwrap();
    assert!(s.private.get("ok").is_some());
    assert!(s.private.get("bad").is_none());
    s.discard_private_stores().unwrap();
    assert!(s.private_for_write("ok").is_err());
    assert!(!bad.exists());
}
