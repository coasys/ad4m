// AI: not in the web executor (wasm32).
#[cfg(not(target_arch = "wasm32"))]
pub(crate) mod agent_session;
#[cfg(target_arch = "wasm32")]
#[path = "../web/stubs/agent_session.rs"]
pub(crate) mod agent_session;
#[cfg(test)]
#[cfg(not(target_arch = "wasm32"))]
mod agent_session_tests;
pub mod auto_processor;
pub(crate) mod content_address;
pub(crate) mod fallback_sync;
pub(crate) mod flow_classes;
pub(crate) mod flow_context;
pub(crate) mod flow_evaluator;
#[cfg(test)]
mod flow_evaluator_e2e;
pub(crate) mod flow_instance;
#[cfg(test)]
mod flow_instance_e2e;
pub(crate) mod flow_semantic_check;
pub(crate) mod flow_spawn;
pub(crate) mod hardwired_class;
pub(crate) mod hosted_status;
pub(crate) mod ingest;
pub mod instances;
#[cfg(not(target_arch = "wasm32"))]
pub mod interpretation;
#[cfg(target_arch = "wasm32")]
#[path = "../web/stubs/interpretation.rs"]
pub mod interpretation;
#[cfg(test)]
#[cfg(not(target_arch = "wasm32"))]
mod interpretation_e2e;
#[cfg(test)]
#[cfg(not(target_arch = "wasm32"))]
mod interpretation_harness_e2e;
pub(crate) mod signal_queue;
// `pub(crate)` so test modules outside `perspectives` (e.g. the MCP flow
// tools, which read flow state through the same loaders) can seed a real
// `PerspectiveInstance` instead of duplicating the setup. Still `#[cfg(test)]`,
// so it never reaches a release build.
#[cfg(test)]
mod ingest_proof_tests;
#[cfg(test)]
#[cfg(not(target_arch = "wasm32"))]
pub(crate) mod interpretation_test_support;
pub mod memory_diagnostics;
pub mod migration;
pub mod model_query;
pub(crate) mod monotonic;
pub mod ordering;
pub mod perspective_instance;
#[cfg(test)]
mod read_back_round_trip_tests;
pub mod scope_index;
pub mod sdna;
pub mod shacl_parser;
pub mod sparql_store;
pub mod subject_classes_of;
pub mod utils;
pub(crate) mod write_log;
use crate::types::{
    LinkStatus, NeighbourhoodSignalFilter, PerspectiveEvent, PerspectiveExpression,
    PerspectiveHandle, PerspectiveRemovedEvent, PerspectiveState,
};
use lazy_static::lazy_static;
use perspective_instance::PerspectiveInstance;
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::sync::atomic::Ordering;
use std::sync::RwLock;

use crate::events::{Audience, Event, Topic};
use crate::pubsub::get_global_pubsub_sync;
use crate::types::{LinkExpression, PerspectiveDiff};

lazy_static! {
    static ref PERSPECTIVES: RwLock<HashMap<String, RwLock<PerspectiveInstance>>> =
        RwLock::new(HashMap::new());
    static ref APP_DATA_PATH: RwLock<Option<String>> = RwLock::new(None);
    /// Cache mapping link_language address → PerspectiveHandle for fast signal routing
    static ref LINK_LANG_TO_PERSPECTIVE_HANDLE: RwLock<HashMap<String, PerspectiveHandle>> =
        RwLock::new(HashMap::new());
    /// The telepresence signals that wait for a signer's key log, queued per sender
    static ref WAITING_SIGNALS: std::sync::Arc<signal_queue::SignalQueues> = signal_queue::SignalQueues::new();
}

#[cfg(test)]
type RoutingCacheWriteHook = std::sync::Arc<dyn Fn() + Send + Sync>;

#[cfg(test)]
tokio::task_local! {
    /// Test seam: `register_link_language_perspective` runs this right before
    /// it writes the routing cache, so a test can run a concurrent handle
    /// change at exactly that point. Set per task, so only the task under test
    /// runs it.
    static BEFORE_ROUTING_CACHE_WRITE: RoutingCacheWriteHook;
}

/// Test seam: [`sweep_link_metadata`] fails for the perspectives named here,
/// so a test can see what startup does when the sweep fails.
#[cfg(test)]
static FAIL_METADATA_SWEEP: std::sync::Mutex<Vec<String>> = std::sync::Mutex::new(Vec::new());

/// Remove the links in the store's metadata vocabulary that `p`'s store holds
/// (see [`sparql_store::SparqlStore::purge_link_metadata_links`]).
fn sweep_link_metadata(p: &PerspectiveInstance) -> Result<usize, anyhow::Error> {
    #[cfg(test)]
    if FAIL_METADATA_SWEEP.lock().unwrap().contains(&p.uuid) {
        return Err(anyhow::anyhow!("induced metadata-vocabulary sweep failure"));
    }
    p.sparql_store.purge_link_metadata_links()
}

/// Set the application data path for perspective storage
///
/// This must be called before creating perspectives to enable file-based storage.
/// Each perspective will create its own SPARQL (Oxigraph) store in memory.
///
/// # Arguments
/// * `path` - The base application data directory path
pub fn set_app_data_path(path: String) {
    let mut data_path = APP_DATA_PATH.write().unwrap();
    *data_path = Some(path);
}

/// Get the configured application data path
///
/// # Returns
/// * `Some(String)` - The configured app data path if set
/// * `None` - No app data path configured (will use in-memory storage)
pub(crate) fn get_app_data_path() -> Option<String> {
    APP_DATA_PATH.read().unwrap().clone()
}

#[derive(Serialize, Deserialize, Debug)]
pub struct SerializedPerspective {
    #[serde(flatten)]
    pub handle: PerspectiveHandle,
    #[serde(default)]
    pub private_links: std::collections::BTreeMap<String, Vec<LinkExpression>>,
    pub links: Vec<LinkExpression>,
}

/// Set once the start-up has opened every shared perspective in the database (`open_at_start`).
static OPENED: std::sync::LazyLock<tokio::sync::watch::Sender<bool>> =
    std::sync::LazyLock::new(|| tokio::sync::watch::channel(false).0);

/// The uuids of the perspectives the start-up (`initialize_from_db`) could not open. They stay in
/// the database; nothing that deletes a perspective's files may count them as handled.
pub static FAILED_TO_OPEN: std::sync::LazyLock<
    std::sync::Mutex<std::collections::HashSet<String>>,
> = std::sync::LazyLock::new(Default::default);

/// Records that perspective `uuid` did not open (or, with `opened`, that it does now).
pub(crate) fn note_open(uuid: &str, opened: bool) {
    let mut failed = FAILED_TO_OPEN.lock().unwrap_or_else(|e| e.into_inner());
    if opened {
        failed.remove(uuid);
    } else {
        failed.insert(uuid.to_string());
    }
}

/// Whether the start-up could not open perspective `uuid`.
pub fn failed_to_open(uuid: &str) -> bool {
    FAILED_TO_OPEN
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .contains(uuid)
}

/// Opens every shared perspective in the database at start-up (private ones open on the first
/// ask, see [`get_perspective`]) and marks them opened once all the
/// tasks have ended, whether each opened or not (see [`opened`]). A perspective that did not
/// open is listed by [`failed_to_open`].
pub fn open_at_start() {
    let tasks = initialize_from_db();
    crate::rt::spawn(async move {
        for task in tasks {
            let _ = task.await;
        }
        set_opened(true);
    });
}

/// Sets whether the start-up has opened the perspectives (`opened` waits for it). A test that
/// has no start-up sets it by hand.
pub(crate) fn set_opened(opened: bool) {
    OPENED.send_replace(opened);
}

/// Waits until the start-up has opened the shared perspectives in the database (`open_at_start`).
pub async fn opened() {
    let mut opened = OPENED.subscribe();
    let _ = opened.wait_for(|opened| *opened).await;
}

/// Whether the start-up opens `handle` itself: a shared perspective (a neighbourhood or a link
/// language) must run its sync tasks. A private one stays closed until something asks for it
/// ([`get_perspective`]): an open store costs memory, a closed one only disk.
pub fn opens_at_start(handle: &PerspectiveHandle) -> bool {
    handle.neighbourhood.is_some() || handle.shared_url.is_some()
}

/// Open the shared perspectives in the database, each in its own task. Returns the
/// tasks, so a test can wait for them. Private perspectives stay closed.
pub fn initialize_from_db() -> Vec<crate::rt::JoinHandle<()>> {
    let mut tasks = Vec::new();
    let handles = crate::db_backend::db_backend()
        .get_all_perspectives()
        .expect("Couldn't get perspectives from db");

    for handle in handles.into_iter().filter(opens_at_start) {
        if PERSPECTIVES.read().unwrap().contains_key(&handle.uuid) {
            log::debug!("Perspective {} already initialized, skipping", handle.uuid);
            continue;
        }
        tasks.push(crate::rt::spawn(async move {
            open_perspective(handle, false);
        }));
    }
    tasks
}

/// Per-uuid locks that serialize the opens of one perspective: two opens of one store would
/// both try to take its directory's lock.
static OPEN_LOCKS: std::sync::LazyLock<
    std::sync::Mutex<HashMap<String, std::sync::Arc<std::sync::Mutex<()>>>>,
> = std::sync::LazyLock::new(Default::default);

/// The uuids [`remove_perspective`] is deleting: a lazy open must not bring one back from its
/// row while the delete runs.
static REMOVING: std::sync::LazyLock<std::sync::Mutex<std::collections::HashSet<String>>> =
    std::sync::LazyLock::new(Default::default);

fn open_lock(uuid: &str) -> std::sync::Arc<std::sync::Mutex<()>> {
    OPEN_LOCKS
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .entry(uuid.to_string())
        .or_default()
        .clone()
}

/// Open the perspective `handle` describes: its store, the migrations and the sweep of the
/// start-up, then register it and start its background tasks. Returns the registered instance:
/// the one a concurrent open made when there is one, so two opens make one instance. `None`
/// when the perspective cannot open (its metadata-vocabulary sweep failed): it is then listed
/// by [`failed_to_open`]. `lazy`: opened because something asked for it after the start-up,
/// so its links are judged again against the key logs that changed while it was closed.
fn open_perspective(handle: PerspectiveHandle, lazy: bool) -> Option<PerspectiveInstance> {
    let lock = open_lock(&handle.uuid);
    let _opening = lock.lock().unwrap_or_else(|e| e.into_inner());
    if let Some(open) = find_open_perspective(&handle.uuid) {
        return Some(open);
    }
    // Failed until inserted: a panic below ends the task before any later mark, and
    // `open_at_start` opens the barrier whatever the tasks did.
    note_open(&handle.uuid, false);
    let p = PerspectiveInstance::new(handle.clone(), None);

    // Run literal:// → literal: URI migration (idempotent)
    match migration::migrate_links_from_rusqlite_to_sparql(&handle.uuid, &p.sparql_store) {
        Ok(result) if result.migrated > 0 => {
            log::info!(
                "🔄 Migration for {}: {} migrated, {} literal conversions",
                handle.uuid,
                result.migrated,
                result.literal_conversions
            );
        }
        Ok(_) => {} // Already migrated or nothing to migrate
        Err(e) => log::warn!("Migration check for {}: {}", handle.uuid, e),
    }

    // A store written before it refused links in its metadata
    // vocabulary may hold some (#1564): remove them. A perspective
    // whose store could not be swept does not open, so nothing reads
    // provenance from it; the next open tries again.
    match sweep_link_metadata(&p) {
        Ok(0) => {}
        Ok(removed) => log::warn!(
            "Removed {} link(s) in the metadata vocabulary from perspective {}",
            removed,
            handle.uuid
        ),
        Err(e) => {
            log::error!(
                "Not opening perspective {}: its metadata-vocabulary sweep failed: {}",
                handle.uuid,
                e
            );
            return None;
        }
    }

    // Links stored before verdicts keep their validity as a verdict (idempotent).
    match p.sparql_store.migrate_link_verdicts() {
        Ok(0) => {}
        Ok(n) => log::info!("Gave {n} stored links of {} a verdict", handle.uuid),
        Err(e) => log::warn!("Verdict migration for {}: {}", handle.uuid, e),
    }

    // No named-graph → reifier migration. The named-graph storage model
    // never shipped: `git tag --contains` on the commit that replaced it
    // (`7aeeb8982`) is empty, and the last release tag carrying
    // `perspectives/` has no `sparql_store.rs` at all. Carrying a
    // migration for a format nobody holds meant carrying a third
    // `proofValid` read path, and with it the "never evaluated" verdict
    // it decoded (#1046).

    // No literal-encoding migration on open. A scalar rides the API as a
    // `literal:*` wire target and is stored as a native typed RDF literal
    // by the write path (`target_to_storage_term`, applied uniformly to
    // every link — model properties, raw `addLink`, and SHACLFlow
    // bookkeeping alike); reads render it back to the same wire form
    // (`storage_term_to_target_string`). Fresh writes therefore land in
    // the indexed shape by construction, so there is nothing to migrate.
    // A store-sweep migration would sit below this wire-format boundary
    // and could not tell a model property value from a SHACLFlow
    // bookkeeping link — see the git history of this file for the removed
    // v3/v4 sweeps. If real pre-typed-literal stores ever need upgrading,
    // reintroduce a migration keyed on SHACL property shapes, never a
    // blanket rewrite.

    {
        let mut perspectives = PERSPECTIVES.write().unwrap();
        perspectives.insert(handle.uuid.clone(), RwLock::new(p.clone()));
    }
    note_open(&handle.uuid, true);

    crate::rt::spawn(p.clone().start_background_tasks());
    if lazy {
        let again = p.clone();
        crate::rt::spawn(async move {
            for scope in [Recheck::Logged, Recheck::CantCheck] {
                if let Err(e) = again.recheck_links(&scope).await {
                    log::warn!("identity: re-check of links of {} failed: {e}", again.uuid);
                }
            }
        });
    }
    Some(p)
}

/// Opens the stored perspective `uuid` when there is one and it is not open.
fn open_stored_perspective(uuid: &str) -> Option<PerspectiveInstance> {
    if REMOVING
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .contains(uuid)
    {
        return None;
    }
    let handle = match crate::db_backend::db_backend().get_perspective(uuid) {
        Ok(handle) => handle?,
        Err(e) => {
            log::warn!("Could not read perspective {uuid} from the db: {e}");
            return None;
        }
    };
    open_perspective(handle, true)
}

/// The handle of perspective `uuid`, open or not; opens nothing.
pub fn find_handle(uuid: &str) -> Option<PerspectiveHandle> {
    match find_open_perspective(uuid) {
        Some(open) => Some(open.persisted.snapshot()),
        None => crate::db_backend::db_backend()
            .get_perspective(uuid)
            .ok()
            .flatten(),
    }
}

/// The handle of every perspective the executor holds, open or not: the stored handles, with an
/// open perspective's own (the live one is the newer). Opens nothing.
pub fn all_handles() -> Vec<PerspectiveHandle> {
    let mut handles = crate::db_backend::db_backend()
        .get_all_perspectives()
        .unwrap_or_else(|e| {
            log::error!("Could not list perspectives from the db: {e}");
            Vec::new()
        });
    let open: HashMap<String, PerspectiveHandle> = all_perspectives()
        .into_iter()
        .map(|p| (p.uuid.clone(), p.persisted.snapshot()))
        .collect();
    for handle in &mut handles {
        if let Some(live) = open.get(&handle.uuid) {
            *handle = live.clone();
        }
    }
    // An open perspective whose row is not (yet) in the db still counts.
    for (uuid, live) in open {
        if !handles.iter().any(|h| h.uuid == uuid) {
            handles.push(live);
        }
    }
    handles
}

/// Whether the start-up has finished opening its perspectives.
pub(crate) fn is_opened() -> bool {
    *OPENED.borrow()
}

/// Runs `f` while perspective `uuid` is closed and cannot open (the open lock is held), for a
/// copy of its files. `None` when it is open.
pub(crate) fn while_closed<R>(uuid: &str, f: impl FnOnce() -> R) -> Option<R> {
    let lock = open_lock(uuid);
    let _held = lock.lock().unwrap_or_else(|e| e.into_inner());
    if find_open_perspective(uuid).is_some() {
        return None;
    }
    Some(f())
}

pub async fn add_perspective(
    handle: PerspectiveHandle,
    created_from_join: Option<bool>,
) -> Result<(), String> {
    // Under the open lock from the row to the registration: a lazy open that found the row
    // before the instance is registered would make a second instance on the same store.
    let p = {
        let lock = open_lock(&handle.uuid);
        let _opening = lock.lock().unwrap_or_else(|e| e.into_inner());
        if PERSPECTIVES.read().unwrap().contains_key(&handle.uuid) {
            return Err(format!(
                "Perspective with uuid {} already exists",
                &handle.uuid
            ));
        }

        crate::db_backend::db_backend()
            .add_perspective(&handle)
            .map_err(|e| e.to_string())?;

        // Sync perspective metadata to shared DB for cross-executor rehydration.
        // Store the creating executor's DID so other executors can fetch links
        // from the correct path (links are keyed by DID + perspective UUID).
        let config = crate::config::get_global_config();
        if config.db_backend.as_deref() == Some("shared") {
            let backend = crate::db_backend::db_backend();
            let creator_did = crate::agent::did();
            let meta = serde_json::json!({
                "uuid": &handle.uuid,
                "name": &handle.name,
                "owners": &handle.owners,
                "state": format!("{:?}", handle.state),
                "creator_did": &creator_did,
            });
            if let Err(e) = backend.upsert("shared:platform", "perspectives", &handle.uuid, meta) {
                log::warn!("Failed to sync perspective metadata to shared DB: {}", e);
            }
        }

        let p = PerspectiveInstance::new(handle.clone(), created_from_join);
        PERSPECTIVES
            .write()
            .unwrap()
            .insert(handle.uuid.clone(), RwLock::new(p.clone()));
        p
    };
    crate::rt::spawn(p.start_background_tasks());

    publish_list_event(
        Topic::PerspectiveAdded,
        event_recipients(&handle),
        PerspectiveEvent {
            perspective_uuid: handle.uuid.clone(),
            perspective: handle.clone(),
        },
    );
    Ok(())
}

/// The DIDs that receive a perspective's events: its owners, or the main agent for an
/// unowned perspective (the rule of `helpers::can_access_perspective`). Read from the
/// handle when the event is published. Empty while the main agent has no DID.
pub(crate) fn event_recipients(handle: &PerspectiveHandle) -> Vec<String> {
    match handle.owners.as_ref().filter(|owners| !owners.is_empty()) {
        Some(owners) => owners.clone(),
        None => crate::agent::did_for_context(&crate::agent::AgentContext::main_agent())
            .ok()
            .into_iter()
            .collect(),
    }
}

/// Publishes one `topic` event with `payload` to the sessions of every DID in `owners` (a
/// perspective's [`event_recipients`]): one event per audience, not one per owner.
pub(crate) fn publish_to_owners(topic: Topic, owners: Vec<String>, payload: impl Serialize) {
    get_global_pubsub_sync().publish_event(Event::new(topic, Audience::Dids(owners), payload));
}

/// Publishes a perspective list event (`perspective-added`, `-updated`, `-removed`) to the
/// owners and to the operator: `perspective.all` lists every perspective to the operator, so
/// the operator must hear every change to that list. Link and state events use
/// [`publish_to_owners`].
fn publish_list_event(topic: Topic, owners: Vec<String>, payload: impl Serialize) {
    get_global_pubsub_sync().publish_event(Event::new(
        topic,
        Audience::DidsAndOperator(owners),
        payload,
    ));
}

/// End every live query the RPC connection `connection_id` opened.
pub async fn dispose_connection_subscriptions(connection_id: &str) {
    for perspective in all_perspectives() {
        perspective
            .dispose_connection_subscriptions(connection_id)
            .await;
    }
}

/// Which stored links a re-check judges again.
#[derive(Clone, Debug)]
pub enum Recheck {
    /// The links these `did:key` DIDs signed (their key's verdict changed).
    Signers(std::collections::BTreeSet<String>),
    /// The links stored as `cantCheck`.
    CantCheck,
    /// The links stored with a person: every link whose verdict came from its signer's key log,
    /// whether or not the key map holds that log now. After the re-check's receiver lagged,
    /// since a lost change may belong to a log the map's bound dropped.
    Logged,
}

/// Judges the links of `scope` again in every perspective, from the key map, and rewrites
/// those whose verdict or person changed. `false` when a perspective's re-check failed (a
/// store error): the caller runs the scope again later, since nothing else revisits a valid
/// link whose signer's verdict changed.
pub async fn recheck_links(scope: &Recheck) -> bool {
    let mut all = true;
    for perspective in all_perspectives() {
        match perspective.recheck_links(scope).await {
            Ok(0) => {}
            Ok(changed) => log::info!(
                "identity: {changed} links of perspective {} have a new verdict",
                perspective.persisted.load().uuid
            ),
            Err(e) => {
                all = false;
                log::warn!("identity: re-check of links failed: {e}")
            }
        }
    }
    all
}

/// The open perspectives. A private perspective nothing has asked for is not among them; use
/// [`all_handles`] for every perspective's handle, or [`get_perspective`] for one that may be closed.
pub fn all_perspectives() -> Vec<PerspectiveInstance> {
    PERSPECTIVES
        .read()
        .expect("Couldn't get read lock on PERSPECTIVES")
        .values()
        .map(|lock| {
            lock.read()
                .expect("Couldn't get read lock on PerspectiveInstance")
                .clone()
        })
        .collect()
}

/// Register a fully-constructed PerspectiveInstance in the global map.
/// Used by the rehydration path (shared backend → local) to avoid exposing the PERSPECTIVES static.
pub(crate) fn register_perspective(uuid: String, instance: PerspectiveInstance) {
    let mut perspectives = PERSPECTIVES.write().unwrap();
    perspectives.insert(uuid, RwLock::new(instance));
}

/// Remove an instance from the global map without touching the persistence
/// backend. Test-only: lets fixtures that used `register_perspective` leave
/// global state clean for tests that assert on it.
#[cfg(test)]
pub(crate) fn unregister_perspective(uuid: &str) {
    PERSPECTIVES.write().unwrap().remove(uuid);
}

/// The open perspective `uuid`, or `None` when it is not open. Opens nothing; use it where a
/// closed perspective needs no instance (a count, a delete of its row).
pub fn find_open_perspective(uuid: &str) -> Option<PerspectiveInstance> {
    PERSPECTIVES
        .read()
        .expect("Couldn't get read lock on PERSPECTIVES")
        .get(uuid)
        .map(|lock| {
            lock.read()
                .expect("Couldn't get read lock on PerspectiveInstance")
                .clone()
        })
}

/// The perspective `uuid`. A stored private perspective is closed until now: the first ask
/// opens it (blocking while its store opens). `None` when the database holds no such
/// perspective or it cannot open ([`failed_to_open`]).
pub fn get_perspective(uuid: &str) -> Option<PerspectiveInstance> {
    find_open_perspective(uuid).or_else(|| open_stored_perspective(uuid))
}

/// Applies `change` to a perspective's handle under the instance's lock, then
/// persists and announces the result. It is the only way to change a handle: a
/// change that wrote back a whole copy overwrote a concurrent one (users joining
/// one neighbourhood at once lost owners; a join wrote back over the state the
/// link language's install had just set).
pub async fn update_perspective_with(
    uuid: &str,
    change: impl FnOnce(&mut PerspectiveHandle),
) -> Result<PerspectiveHandle, String> {
    // A stored perspective that is closed changes in its row alone: a change of owners or
    // name does not need a store, so it does not open one.
    let mut change = Some(change);
    let closed = while_closed(uuid, || {
        let mut handle = find_handle(uuid)?;
        (change.take()?)(&mut handle);
        Some(
            crate::db_backend::db_backend()
                .update_perspective(&handle)
                .map(|_| handle)
                .map_err(|e| e.to_string()),
        )
    });
    let (instance, change) = match closed {
        Some(None) => return Err(format!("Perspective with uuid {} not found", uuid)),
        Some(Some(stored)) => {
            let handle = stored?;
            publish_list_event(
                Topic::PerspectiveUpdated,
                event_recipients(&handle),
                PerspectiveEvent {
                    perspective_uuid: handle.uuid.clone(),
                    perspective: handle.clone(),
                },
            );
            return Ok(handle);
        }
        None => (
            get_perspective(uuid)
                .ok_or_else(|| format!("Perspective with uuid {} not found", uuid))?,
            change.take().expect("the change runs once"),
        ),
    };
    let mut language_changed = false;
    let result = instance
        .persisted
        .update(|persisted| {
            let link_language = |h: &PerspectiveHandle| {
                h.neighbourhood
                    .as_ref()
                    .map(|nh| nh.data.link_language.clone())
            };
            let before = link_language(persisted);
            change(persisted);
            language_changed = link_language(persisted) != before;
            crate::db_backend::db_backend()
                .update_perspective(persisted)
                .map_err(|e| e.to_string())?;
            // Keep the DB and routing cache writes serialized with handle writes.
            // A removed perspective's change must not put its entry back after
            // `remove_perspective` cleared it.
            let torn_down = instance.is_teardown.load(Ordering::Acquire);
            if let (Some(nh), false) = (&persisted.neighbourhood, torn_down) {
                register_link_language_perspective(
                    nh.data.link_language.clone(),
                    persisted.clone(),
                );
            }
            Ok::<_, String>(persisted.clone())
        })
        .await;
    // Wake only after the new snapshot is visible, including on a DB error:
    // historically the in-memory change survives a failed DB write.
    if language_changed {
        instance.link_language_changed();
    }
    let handle = result?;

    publish_list_event(
        Topic::PerspectiveUpdated,
        event_recipients(&handle),
        PerspectiveEvent {
            perspective_uuid: handle.uuid.clone(),
            perspective: handle.clone(),
        },
    );
    Ok(handle)
}

/// Marks a uuid as being removed until dropped (see [`REMOVING`]).
struct RemovingGuard<'a>(&'a str);

impl<'a> RemovingGuard<'a> {
    fn new(uuid: &'a str) -> Self {
        REMOVING
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .insert(uuid.to_string());
        RemovingGuard(uuid)
    }
}

impl Drop for RemovingGuard<'_> {
    fn drop(&mut self) {
        REMOVING
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .remove(self.0);
    }
}

/// Deletes the folder of perspective `uuid`: its shared SPARQL (Oxigraph/RocksDB) store and
/// the private stores beside it.
fn remove_store_dir(uuid: &str) {
    if let Some(db_path) = perspective_dir(uuid) {
        if db_path.exists() {
            if let Err(e) = std::fs::remove_dir_all(&db_path) {
                log::warn!(
                    "Failed to remove SPARQL store directory for perspective {}: {}",
                    uuid,
                    e
                );
            } else {
                log::debug!("Cleaned up SPARQL store directory for perspective {}", uuid);
            }
        }
    }
}

pub async fn remove_perspective(uuid: &str) -> Option<PerspectiveInstance> {
    let _removing = RemovingGuard::new(uuid);
    let take_open = || {
        PERSPECTIVES
            .write()
            .unwrap()
            .remove(uuid)
            .and_then(|instance_lock| instance_lock.into_inner().ok())
    };
    let mut removed_instance = take_open();
    if removed_instance.is_none() {
        // Closed, or being opened: wait out an open, which registers its instance first.
        let lock = open_lock(uuid);
        let _opening = lock.lock().unwrap_or_else(|e| e.into_inner());
        removed_instance = take_open();
        if removed_instance.is_none() {
            // A closed perspective has no instance to tear down: delete its row and its
            // folder, which holds the shared store and the private stores.
            if let Some(handle) = find_handle(uuid) {
                if let Err(e) = crate::db_backend::db_backend().remove_perspective(uuid) {
                    log::error!("Error removing perspective from db: {}", e);
                }
                remove_store_dir(uuid);
                publish_list_event(
                    Topic::PerspectiveRemoved,
                    event_recipients(&handle),
                    PerspectiveRemovedEvent {
                        perspective_uuid: uuid.to_string(),
                        uuid: uuid.to_string(),
                    },
                );
            }
            return None;
        }
    }

    // Torn down BEFORE the rows are deleted. A flow pass still running holds
    // a clone of this instance, and every flow-bookkeeping write checks the
    // flag under the DB lock this delete takes (`FlowReplicaState::record_pass`).
    // So such a write either lands before the delete and is removed with
    // the rest, or sees the flag and writes nothing. Deleting first let it
    // write after the delete, leaving rows for a perspective that is gone.
    if let Some(ref instance) = removed_instance {
        instance.teardown_background_tasks().await;
    }

    if let Err(e) = crate::db_backend::db_backend().remove_perspective(uuid) {
        log::error!("Error removing perspective from db: {}", e);
    }

    if let Some(ref instance) = removed_instance {
        // Drop any link-language -> perspective cache entries that
        // pointed at this uuid. Without this, the cache keeps a
        // stale PerspectiveHandle forever; the slow-path fallback
        // self-heals for the async lookup but the fast path
        // in handle_telepresence_signal_from_link_language uses the
        // cached handle DIRECTLY without verifying get_perspective
        // still returns Some, so signals would keep flowing for a
        // removed perspective until the cache entry was overwritten.
        // Taken as a handle write, so a change already writing finishes (and
        // registers its entry) first; later ones see the teardown flag.
        instance
            .persisted
            .update(|handle| {
                if let Some(nh) = &handle.neighbourhood {
                    let mut cache = LINK_LANG_TO_PERSPECTIVE_HANDLE.write().unwrap();
                    cache.remove(&nh.data.link_language);
                }
            })
            .await;

        // Close the private stores of the agents' Local links before their directories go.
        if let Err(e) = instance.sparql_store.discard_private_stores() {
            log::warn!(
                "Failed to remove the private stores of perspective {}: {}",
                uuid,
                e
            );
        }

        // Clean up the per-perspective SPARQL (Oxigraph/RocksDB) directory
        remove_store_dir(uuid);

        let recipients = event_recipients(&instance.persisted.snapshot());
        publish_list_event(
            Topic::PerspectiveRemoved,
            recipients,
            PerspectiveRemovedEvent {
                perspective_uuid: uuid.to_string(),
                uuid: uuid.to_string(),
            },
        );
    }

    removed_instance
}

/// The folder of perspective `uuid`'s files (its SPARQL store) under the data folder, when a
/// data folder is set.
pub(crate) fn perspective_dir(uuid: &str) -> Option<std::path::PathBuf> {
    get_app_data_path().map(|data_path| {
        std::path::Path::new(&data_path)
            .join("perspectives")
            .join(uuid)
    })
}

/// Whether agent `did` has a private store in the folder of perspective `uuid`, open or not.
/// Opens nothing.
pub(crate) fn has_private_store(uuid: &str, did: &str) -> bool {
    perspective_dir(uuid).is_some_and(|dir| sparql_store::private::agent_dir(&dir, did).exists())
}

pub fn handle_perspective_diff_from_link_language(diff: PerspectiveDiff, language_address: String) {
    crate::languages::language_runtime_handle::spawn_host_task(
        handle_perspective_diff_from_link_language_impl(diff, language_address),
    );
}

/// Register a mapping from link_language address to PerspectiveHandle for fast signal routing
pub fn register_link_language_perspective(language_address: String, handle: PerspectiveHandle) {
    #[cfg(test)]
    if let Ok(hook) = BEFORE_ROUTING_CACHE_WRITE.try_with(|hook| hook.clone()) {
        hook();
    }
    LINK_LANG_TO_PERSPECTIVE_HANDLE
        .write()
        .unwrap()
        .insert(language_address, handle);
}

/// Look up PerspectiveHandle by link language address from cache
pub(crate) fn cached_perspective_handle(language_address: &str) -> Option<PerspectiveHandle> {
    LINK_LANG_TO_PERSPECTIVE_HANDLE
        .read()
        .unwrap()
        .get(language_address)
        .cloned()
}

async fn perspective_by_link_language(language_address: String) -> Option<PerspectiveInstance> {
    // Fast path: check cache first
    if let Some(handle) = cached_perspective_handle(&language_address) {
        if let Some(perspective) = get_perspective(&handle.uuid) {
            return Some(perspective);
        }
    }

    // Slow path: iterate all perspectives (and populate cache)
    let perspectives = PERSPECTIVES
        .read()
        .unwrap()
        .values()
        .map(|lock| lock.read().unwrap().clone())
        .collect::<Vec<_>>();
    for perspective in perspectives.into_iter() {
        let matches = perspective
            .persisted
            .update(|handle| {
                if perspective.is_teardown.load(Ordering::Acquire) {
                    return false;
                }
                if let Some(nh) = &handle.neighbourhood {
                    if nh.data.link_language == language_address {
                        // Serialize cache fills with handle updates, so an old copy cannot win.
                        register_link_language_perspective(
                            language_address.clone(),
                            handle.clone(),
                        );
                        return true;
                    }
                }
                false
            })
            .await;
        if matches {
            return Some(perspective);
        }
    }
    None
}

pub async fn handle_perspective_diff_from_link_language_impl(
    diff: PerspectiveDiff,
    language_address: String,
) {
    if let Some(perspective) = perspective_by_link_language(language_address.clone()).await {
        if let Err(e) = perspective.diff_from_link_language(diff).await {
            log::error!(
                "Failed to persist diff from link language ({}): {:?}",
                language_address,
                e
            );
        }
    } else {
        log::warn!(
            "DIFF-FROM-LINK-LANG [{}]: No perspective found for this link language!",
            language_address
        );
    }
}

pub fn handle_sync_state_changed_from_link_language(
    state: PerspectiveState,
    language_address: String,
) {
    crate::languages::language_runtime_handle::spawn_host_task(
        handle_sync_state_changed_from_link_language_impl(state, language_address),
    );
}

pub async fn handle_sync_state_changed_from_link_language_impl(
    state: PerspectiveState,
    language_address: String,
) {
    if let Some(perspective) = perspective_by_link_language(language_address.clone()).await {
        match perspective.update_perspective_state(state).await {
            Ok(_) => (),
            Err(e) => log::error!("Error updating perspective state from link language: {}", e),
        }
    }
}

pub fn handle_telepresence_signal_from_link_language(
    signal: PerspectiveExpression,
    language_address: String,
    recipient_did: Option<String>,
) {
    handle_telepresence_signal_on(
        &WAITING_SIGNALS,
        signal,
        language_address,
        recipient_did,
        |signers: Vec<signal_queue::Signer>| async move {
            crate::identity::prepare_signers(&signers).await
        },
    );
}

/// [`handle_telepresence_signal_from_link_language`] on `queues`, reading key logs with `read`.
/// Returns the task that delivers a forged signal whose perspective is not cached, so a test can
/// wait for it.
fn handle_telepresence_signal_on<R, RF>(
    queues: &std::sync::Arc<signal_queue::SignalQueues>,
    mut signal: PerspectiveExpression,
    language_address: String,
    recipient_did: Option<String>,
    read: R,
) -> Option<crate::rt::JoinHandle<()>>
where
    R: Fn(Vec<signal_queue::Signer>) -> RF + Send + 'static,
    RF: std::future::Future<Output = crate::identity::cache::PendingHold> + Send + 'static,
{
    // The queue key is the signal's author, which the language names: a signal whose own
    // signature fails must never join the queue of the person it names (64 forged signals
    // would push out that person's real ones). It is `invalid` whatever any key log says, so
    // it is judged here, with no log read, and delivered at once outside every queue; the
    // mesh drops an invalid signal. Only the envelope is checked: a link with a failing
    // signature inside a validly signed envelope is the author's own signal, so it takes
    // the author's queue, not another person's.
    if !signal.signature_holds() {
        signal.verify_signatures();
        return match cached_perspective_handle(&language_address) {
            Some(handle) => {
                publish_telepresence_signal(handle, signal, recipient_did);
                None
            }
            None => Some(crate::rt::spawn(
                handle_telepresence_signal_from_link_language_impl(
                    signal,
                    language_address,
                    recipient_did,
                ),
            )),
        };
    }
    let sender = signal_queue::SenderKey::new(&language_address, &signal.author);
    // Fast path: if we have a cached PerspectiveHandle and the sender has no signal waiting
    // for a key log, verify on the key map and publish directly to PubSub without going through
    // the expensive perspective_by_link_language async lookup. Uses synchronous publish to avoid
    // Tokio task scheduling contention that can delay spawned tasks by seconds when the
    // executor is busy with Deno operations.
    if !queues.is_waiting(&sender) {
        if let Some(handle) = cached_perspective_handle(&language_address) {
            signal.verify_signatures();
            if !signal.awaits_signer_logs() {
                publish_telepresence_signal(handle, signal, recipient_did);
                return None;
            }
        }
    }
    // Slow path: a signer whose log this executor has not read (a person on another executor),
    // a sender with signals already waiting, or a perspective to look up. One queue per sender
    // keeps their order, one task reads the log (`signal_queue`). Not `spawn_host_task`: a
    // signal must not wait behind the language's diff ingests.
    queues.enqueue(
        sender,
        signal,
        recipient_did,
        read,
        move |signal, recipient_did| {
            handle_telepresence_signal_from_link_language_impl(
                signal,
                language_address.clone(),
                recipient_did,
            )
        },
    );
    None
}

/// The `signal` event that carries `signal` on `handle` to the sessions of `recipient`. The
/// payload names the recipient.
pub(crate) fn signal_event(
    handle: PerspectiveHandle,
    signal: PerspectiveExpression,
    recipient: String,
) -> Event {
    let audience = Audience::Dids(vec![recipient.clone()]);
    let payload = NeighbourhoodSignalFilter {
        perspective_uuid: handle.uuid.clone(),
        perspective: handle,
        signal,
        recipient: Some(recipient),
    };
    Event::new(Topic::NeighbourhoodSignal, audience, payload)
}

/// Publishes a telepresence signal from the link language: to `recipient_did`, or else once
/// to each of the perspective's [`event_recipients`] (its owners, or the main agent for an
/// unowned perspective), each copy naming that DID as `recipient`. Never to every session.
/// A `recipient_did` that is not one of those recipients gets nothing: a link language or a
/// peer may not address a local DID that does not own the perspective.
pub(crate) fn publish_telepresence_signal(
    handle: PerspectiveHandle,
    signal: PerspectiveExpression,
    recipient_did: Option<String>,
) {
    // A signal from a member this executor does not host ends an "every
    // member local" verdict, so the next broadcast reaches that member.
    // Only a verified author counts: the language names the author, and a
    // sighting holds the policy at mesh until the executor restarts.
    if let (Some(url), Some(true)) = (&handle.shared_url, signal.proof.valid) {
        crate::sfu::config_store::saw_member(url, &signal.author);
    }
    let audience = event_recipients(&handle);
    let recipients = match recipient_did {
        Some(recipient) if audience.contains(&recipient) => vec![recipient],
        Some(recipient) => {
            log::debug!(
                "Dropping telepresence signal for {} on perspective {}: not one of its recipients",
                recipient,
                handle.uuid
            );
            return;
        }
        None => audience,
    };
    let pubsub = get_global_pubsub_sync();
    for recipient in recipients {
        pubsub.publish_event(signal_event(handle.clone(), signal.clone(), recipient));
    }
}

/// Publishes `signal`, already judged (`verify_signatures`), on the perspective of the link
/// language `language_address`.
pub async fn handle_telepresence_signal_from_link_language_impl(
    signal: PerspectiveExpression,
    language_address: String,
    recipient_did: Option<String>,
) {
    if let Some(perspective) = perspective_by_link_language(language_address).await {
        perspective
            .telepresence_signal_from_link_language(signal, recipient_did)
            .await;
    }
}

pub async fn export_perspective(uuid: &str) -> Result<SerializedPerspective, String> {
    let perspective =
        get_perspective(uuid).ok_or_else(|| format!("Perspective not found: {}", uuid))?;
    let handle = perspective.persisted.snapshot();

    // Read each physical partition independently, even for identical reifiers.
    let read = |store: &sparql_store::SparqlStore| -> Result<Vec<LinkExpression>, String> {
        Ok(store
            .with_unadmitted()
            .get_all_links(&crate::perspectives::sparql_store::EvalStop::none())
            .map_err(|e| e.to_string())?
            .into_iter()
            .map(Into::into)
            .collect())
    };
    let links = read(&perspective.sparql_store.shared_only())?;
    let mut private_links = std::collections::BTreeMap::new();
    for did in perspective.sparql_store.private_agents() {
        let private = perspective
            .sparql_store
            .view_private_of(&did)
            .ok_or("Private store unavailable for export")?;
        private_links.insert(did, read(&private)?);
    }
    Ok(SerializedPerspective {
        handle: handle.clone(),
        links,
        private_links,
    })
}

pub async fn import_perspective(
    instance: SerializedPerspective,
) -> Result<PerspectiveHandle, String> {
    if instance
        .links
        .iter()
        .any(|l| l.status != Some(LinkStatus::Shared))
        || instance.private_links.iter().any(|(did, links)| {
            !crate::identity::is_local_agent(did)
                || links.iter().any(|l| l.status != Some(LinkStatus::Local))
        })
    {
        return Err("Local links require an explicit owner partition and matching status".into());
    }
    // First check if perspective exists
    let existing = get_perspective(&instance.handle.uuid);

    if existing.is_none() {
        // Create new perspective only if it doesn't exist
        add_perspective(instance.handle.clone(), None)
            .await
            .map_err(|e| format!("Failed to create perspective: {}", e))?;
    }

    // Add all links directly to SPARQL store to preserve original authorship
    let perspective = get_perspective(&instance.handle.uuid)
        .ok_or_else(|| "Perspective not found after creation".to_string())?;

    for (owner, mut additions) in std::iter::once((None, instance.links)).chain(
        instance
            .private_links
            .into_iter()
            .map(|(did, v)| (Some(did), v)),
    ) {
        additions
            .retain(|l| !sparql_store::is_link_metadata(l.data.predicate.as_deref().unwrap_or("")));
        if !additions.is_empty() {
            perspective
                .viewed_as(owner.as_deref())
                .persist_link_diff(
                    &crate::types::PerspectiveDiff {
                        additions,
                        removals: vec![],
                    },
                    false,
                )
                .await
                .map_err(|e| e.to_string())?;
        }
    }
    Ok(instance.handle)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::db::Ad4mDb;
    use crate::types::{ExpressionProof, Link, LinkQuery};
    use chrono::Utc;

    fn setup() {
        crate::test_utils::setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();
        crate::agent::AgentService::init_global_test_instance();
    }

    async fn find_perspective_by_uuid(
        all_perspectives: &Vec<PerspectiveInstance>,
        uuid: &String,
    ) -> Option<PerspectiveInstance> {
        for p in all_perspectives {
            if p.uuid == *uuid {
                return Some(p.clone());
            }
        }

        None
    }

    #[tokio::test]
    async fn test_perspective_persistence_roundtrip() {
        setup();
        let left_open: Vec<_> = all_perspectives()
            .iter()
            .map(|p| (p.uuid.clone(), p.persisted.snapshot().name))
            .collect();
        assert!(
            left_open.is_empty(),
            "left open by an earlier test: {left_open:?}"
        );

        let handle1 = PerspectiveHandle::new_from_name("Test Perspective 1".to_string());
        let handle2 = PerspectiveHandle::new_from_name("Test Perspective 2".to_string());

        add_perspective(handle1.clone(), None)
            .await
            .expect("Failed to add perspective");
        add_perspective(handle2.clone(), None)
            .await
            .expect("Failed to add perspective");
        // Test the get_all_perspectives function
        let perspectives = all_perspectives();

        // Assert expected results
        assert_eq!(perspectives.len(), 2);

        assert!(find_perspective_by_uuid(&perspectives, &handle1.uuid)
            .await
            .is_some());
        assert!(find_perspective_by_uuid(&perspectives, &handle2.uuid)
            .await
            .is_some());

        let p1 = find_perspective_by_uuid(&perspectives, &handle1.uuid)
            .await
            .expect("Failed to find perspective by uuid");
        assert_eq!(
            p1.persisted.load().name,
            Some("Test Perspective 1".to_string())
        );

        update_perspective_with(&handle1.uuid, |h| {
            h.name = Some("Test Perspective 1 Updated".to_string())
        })
        .await
        .expect("Failed to update perspective");

        let p1_updated = get_perspective(&handle1.uuid).unwrap();
        assert_eq!(
            p1_updated.persisted.load().name,
            Some("Test Perspective 1 Updated".to_string())
        );

        let perspectives = all_perspectives();
        assert_eq!(perspectives.len(), 2);
        let p1_updated_from_all = find_perspective_by_uuid(&perspectives, &handle1.uuid)
            .await
            .expect("Failed to find perspective by uuid");
        assert_eq!(
            p1_updated_from_all.persisted.load().name,
            Some("Test Perspective 1 Updated".to_string())
        );

        // Clean up test perspectives
        remove_perspective(handle1.uuid.as_str()).await;
        let perspectives = all_perspectives();
        assert_eq!(perspectives.len(), 1);
        assert!(find_perspective_by_uuid(&perspectives, &handle2.uuid)
            .await
            .is_some());
    }

    #[tokio::test]
    async fn test_perspective_import_export() {
        setup();

        // Create a test perspective with some links
        let handle = PerspectiveHandle::new_from_name("Test Import/Export".to_string());
        add_perspective(handle.clone(), None)
            .await
            .expect("Failed to add perspective");
        let owner =
            crate::agent::did_for_context(&crate::agent::AgentContext::main_agent()).unwrap();
        let bob = crate::agent::signatures::TestSigner::generate();
        Ad4mDb::with_global_instance(|db| {
            db.add_user(&bob.did, Some("bob-restore@test"), Some("pw"))
        })
        .unwrap();
        let mut perspective = get_perspective(&handle.uuid)
            .unwrap()
            .viewed_as(Some(&owner));
        // Add some test links to the perspective
        let test_link = LinkExpression {
            author: bob.did.clone(),
            timestamp: Utc::now().to_rfc3339(),
            data: Link {
                source: "test://source".to_string(),
                predicate: Some("test://predicate".to_string()),
                target: "test://target".to_string(),
            },
            proof: ExpressionProof {
                key: "test-key".to_string(),
                signature: "test-signature".to_string(),
                anchor: None,
            },
            status: Some(LinkStatus::Local),
        };
        println!("test_link: {:?}", test_link);

        perspective
            .add_link_expression(test_link.clone(), LinkStatus::Local, None)
            .await
            .expect("Failed to add link");

        println!("test_link added");

        // Export the perspective
        let exported = export_perspective(&handle.uuid)
            .await
            .expect("Failed to export perspective");

        println!("exported: {:?}", exported);
        // Verify exported data
        assert_eq!(exported.handle.uuid, handle.uuid);
        assert!(exported.links.is_empty());
        assert_eq!(
            exported.private_links.values().next().unwrap()[0].author,
            test_link.author
        );
        assert!(import_perspective(SerializedPerspective {
            handle: handle.clone(),
            links: vec![test_link.clone()],
            private_links: Default::default()
        })
        .await
        .is_err());
        // Remove original perspective
        remove_perspective(&handle.uuid).await;
        assert!(get_perspective(&handle.uuid).is_none());

        // Import the perspective back
        let imported_handle = import_perspective(exported)
            .await
            .expect("Failed to import perspective");

        // Verify imported perspective
        assert_eq!(imported_handle.uuid, handle.uuid);

        // Verify imported links
        let imported_perspective =
            get_perspective(&handle.uuid).expect("Failed to get imported perspective");

        assert!(imported_perspective
            .viewed_as(Some(&bob.did))
            .with_unadmitted()
            .get_links(&LinkQuery::default())
            .await
            .unwrap()
            .is_empty());
        let imported_links = imported_perspective
            .viewed_as(Some(&owner))
            // The fixture's proof is not a real signature, so the store keeps the link
            // out of the admitted default graph.
            .with_unadmitted()
            .get_links(&LinkQuery::default())
            .await
            .expect("Failed to get imported links");

        assert_eq!(imported_links.len(), 1);
        assert_eq!(imported_links[0].author, test_link.author);
        assert_eq!(imported_links[0].data.source, test_link.data.source);
        assert_eq!(imported_links[0].proof.signature, test_link.proof.signature);

        remove_perspective(&handle.uuid).await;
    }

    #[tokio::test]
    async fn an_import_skips_a_link_in_the_store_metadata_vocabulary() {
        setup();
        let handle = PerspectiveHandle::new_from_name("Import with metadata".to_string());
        let link = |predicate: &str| LinkExpression {
            author: "did:test:author".to_string(),
            timestamp: Utc::now().to_rfc3339(),
            data: Link {
                source: "test://source".to_string(),
                predicate: Some(predicate.to_string()),
                target: "test://target".to_string(),
            },
            proof: ExpressionProof {
                key: "test-key".to_string(),
                signature: "test-signature".to_string(),
                anchor: None,
            },
            status: Some(LinkStatus::Local),
        };
        let metadata = "ad4m://system/status";
        assert!(sparql_store::is_link_metadata(metadata));

        import_perspective(SerializedPerspective {
            handle: handle.clone(),
            links: vec![],
            private_links: [(
                crate::agent::did_for_context(&crate::agent::AgentContext::main_agent()).unwrap(),
                vec![link("test://predicate"), link(metadata)],
            )]
            .into(),
        })
        .await
        .expect("the metadata link is skipped, not a failure");

        // The `Local` links are in the private store of the main agent, their owner.
        let owner =
            crate::agent::did_for_context(&crate::agent::AgentContext::main_agent()).unwrap();
        let links = get_perspective(&handle.uuid)
            .unwrap()
            .sparql_store
            .view_for(&owner)
            .get_all_links(&sparql_store::EvalStop::none())
            .unwrap();
        assert_eq!(links.len(), 1);
        assert_eq!(links[0].data.predicate.as_deref(), Some("test://predicate"));
        remove_perspective(&handle.uuid).await;
    }

    /// A flow pass that is still running when its perspective is removed
    /// must not leave bookkeeping rows behind (Marvin, #1425). The removal
    /// tears the perspective down before it can delete anything, so a pass
    /// that writes after the delete sees the flag and writes nothing.
    ///
    /// The DB lock is held on another thread so the removal stops at its
    /// delete; the flag must already be set by then. Before the fix the
    /// removal waited on that lock first, with the perspective still live.
    ///
    /// The removal runs on its own thread and runtime, and this thread
    /// polls with a blocking sleep, so the perspective's background tasks
    /// (spawned on this runtime) cannot interleave with the window.
    #[tokio::test]
    async fn removal_tears_down_before_it_deletes_flow_rows() {
        use crate::perspectives::flow_instance::replica_state::FlowReplicaState;
        use std::sync::atomic::Ordering;
        use std::sync::mpsc;
        use std::time::{Duration, Instant};

        setup();
        let handle = PerspectiveHandle::new_from_name("teardown order".to_string());
        add_perspective(handle.clone(), None)
            .await
            .expect("add perspective");
        // What a running pass holds: a clone sharing the teardown flag.
        let in_flight = get_perspective(&handle.uuid).expect("perspective");

        let (locked_tx, locked_rx) = mpsc::channel();
        let (release_tx, release_rx) = mpsc::channel::<()>();
        let holder = std::thread::spawn(move || {
            let db = Ad4mDb::global_instance();
            let _guard = db.lock().expect("db lock");
            locked_tx.send(()).expect("signal locked");
            // Returns on release or when the test drops the sender.
            let _ = release_rx.recv();
        });
        locked_rx.recv().expect("holder took the lock");

        let uuid = handle.uuid.clone();
        let removal = std::thread::spawn(move || {
            tokio::runtime::Builder::new_current_thread()
                .enable_all()
                .build()
                .expect("runtime")
                .block_on(remove_perspective(&uuid))
                .is_some()
        });
        let deadline = Instant::now() + Duration::from_secs(5);
        while !in_flight.is_teardown.load(Ordering::Acquire) && Instant::now() < deadline {
            std::thread::sleep(Duration::from_millis(10));
        }
        let torn_down_before_delete = in_flight.is_teardown.load(Ordering::Acquire);
        drop(release_tx);
        holder.join().expect("holder thread");
        assert!(
            removal.join().expect("removal thread"),
            "the perspective was removed"
        );
        assert!(
            torn_down_before_delete,
            "the removal must tear the perspective down before it deletes its rows"
        );

        // The in-flight pass now records, after the delete.
        let recorded = FlowReplicaState::record_pass(
            &handle.uuid,
            "did:key:alice",
            "ad4m://flow/instance/1",
            Some("open"),
            &["ad4m://flow/proposal/1".to_string()],
            &in_flight.is_teardown,
        )
        .expect("record_pass");
        assert_eq!(recorded, None, "nothing is written");
        assert!(
            FlowReplicaState::states(&handle.uuid, "did:key:alice", None)
                .expect("states")
                .is_empty(),
            "no row outlives the perspective"
        );
        assert!(!FlowReplicaState::is_fired(
            &handle.uuid,
            "did:key:alice",
            "ad4m://flow/proposal/1"
        )
        .expect("is_fired"));
    }

    /// A neighbourhood perspective on `link_language`, owned by `owners`.
    /// Registered without background tasks: the link language's install would
    /// write the routing cache too.
    fn neighbourhood_perspective(
        link_language: &str,
        owners: Option<Vec<String>>,
    ) -> PerspectiveInstance {
        let mut handle = PerspectiveHandle::new_from_name(link_language.to_string());
        handle.owners = owners;
        handle.neighbourhood = Some(crate::types::DecoratedNeighbourhoodExpression {
            data: crate::types::domain::Neighbourhood {
                link_language: link_language.to_string(),
                ..Default::default()
            },
            ..Default::default()
        });
        crate::db_backend::db_backend()
            .add_perspective(&handle)
            .unwrap();
        register_perspective(
            handle.uuid.clone(),
            PerspectiveInstance::new(handle.clone(), None),
        );
        get_perspective(&handle.uuid).unwrap()
    }

    /// A hook for the task under test, plus a second task that adds the owner
    /// `did:test:b` through `update_perspective_with` once the hook starts it.
    /// The hook runs where the task under test writes the routing cache. If
    /// that task no longer holds the handle lock there, the hook waits until
    /// the second change has finished, cache write included, so the first
    /// task's cache write comes last. If it still holds the lock, the second
    /// change waits for that lock and the hook returns at once.
    fn add_b_at_the_cache_write(
        instance: &PerspectiveInstance,
    ) -> (RoutingCacheWriteHook, tokio::task::JoinHandle<()>) {
        use std::sync::Arc;
        use tokio::sync::Notify;

        let start_b = Arc::new(Notify::new());
        let b_done = Arc::new(Notify::new());
        let b = tokio::spawn({
            let (uuid, start_b, b_done) = (instance.uuid.clone(), start_b.clone(), b_done.clone());
            async move {
                start_b.notified().await;
                update_perspective_with(&uuid, |h| h.add_owner("did:test:b"))
                    .await
                    .unwrap();
                b_done.notify_one();
            }
        });
        let instance = instance.clone();
        let hook: RoutingCacheWriteHook = Arc::new(move || {
            let lock_released = instance.persisted.try_hold_writer().is_some();
            start_b.notify_one();
            if lock_released {
                let b_done = b_done.clone();
                tokio::task::block_in_place(|| {
                    tokio::runtime::Handle::current().block_on(b_done.notified())
                });
            }
        });
        (hook, b)
    }

    /// The owners in the routing cache for `link_language`; removes the cache
    /// entry and the perspective so later tests start clean.
    fn cached_owners_and_clean_up(link_language: &str, uuid: &str) -> Vec<String> {
        let cached = cached_perspective_handle(link_language);
        LINK_LANG_TO_PERSPECTIVE_HANDLE
            .write()
            .unwrap()
            .remove(link_language);
        unregister_perspective(uuid);
        cached.and_then(|h| h.owners).unwrap_or_default()
    }

    /// Two concurrent changes to a neighbourhood's handle: the routing cache
    /// must end with both. A's cache write coming after B's would put back A's
    /// older copy, and B would get no broadcast signals.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn concurrent_handle_changes_keep_every_owner_in_the_routing_cache() {
        setup();
        let link_language = "routing-cache-concurrent-changes";
        let instance = neighbourhood_perspective(link_language, None);
        let (hook, b) = add_b_at_the_cache_write(&instance);

        BEFORE_ROUTING_CACHE_WRITE
            .scope(
                hook,
                update_perspective_with(&instance.uuid, |h| h.add_owner("did:test:a")),
            )
            .await
            .unwrap();
        b.await.unwrap();

        let owners = cached_owners_and_clean_up(link_language, &instance.uuid);
        assert!(owners.contains(&"did:test:a".to_string()), "{owners:?}");
        assert!(
            owners.contains(&"did:test:b".to_string()),
            "the routing cache lost B: {owners:?}"
        );
    }

    /// A signal lookup that fills the routing cache on a miss, while a handle
    /// change adds an owner: the lookup's copy must not replace the newer one.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_routing_cache_miss_does_not_overwrite_a_concurrent_owner() {
        setup();
        let link_language = "routing-cache-miss-during-change";
        let instance =
            neighbourhood_perspective(link_language, Some(vec!["did:test:a".to_string()]));
        let (hook, b) = add_b_at_the_cache_write(&instance);

        let found = BEFORE_ROUTING_CACHE_WRITE
            .scope(
                hook,
                perspective_by_link_language(link_language.to_string()),
            )
            .await;
        b.await.unwrap();

        let owners = cached_owners_and_clean_up(link_language, &instance.uuid);
        assert_eq!(found.map(|p| p.uuid), Some(instance.uuid.clone()));
        assert!(
            owners.contains(&"did:test:b".to_string()),
            "the routing cache lost B: {owners:?}"
        );
    }

    /// A change still writing when the perspective is removed must not leave
    /// the removed handle in the routing cache: the signal fast path uses the
    /// cached handle without checking the perspective still exists.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn removing_a_perspective_during_a_change_leaves_no_routing_cache_entry() {
        setup();
        let link_language = "routing-cache-remove-during-change";
        let instance = neighbourhood_perspective(link_language, None);
        let uuid = instance.uuid.clone();

        let writer = instance.persisted.hold_writer().await;
        let change = tokio::spawn({
            let uuid = uuid.clone();
            async move { update_perspective_with(&uuid, |h| h.add_owner("did:test:b")).await }
        });
        // The change has found the instance and waits for the handle's writer lock.
        let queued = |n| {
            tokio::time::timeout(
                std::time::Duration::from_secs(10),
                instance.persisted.writers_queued(n),
            )
        };
        queued(1)
            .await
            .expect("the change never queued for the writer lock");
        let removal = tokio::spawn({
            let uuid = uuid.clone();
            async move { remove_perspective(&uuid).await }
        });
        // The removal's cache cleanup waits behind it, so the two overlap.
        queued(2)
            .await
            .expect("the removal never queued for the writer lock");
        drop(writer);
        change.await.unwrap().unwrap();
        assert!(removal.await.unwrap().is_some());

        let cached = cached_perspective_handle(link_language);
        LINK_LANG_TO_PERSPECTIVE_HANDLE
            .write()
            .unwrap()
            .remove(link_language);
        assert!(
            cached.is_none(),
            "the routing cache kept the removed perspective"
        );
    }

    // Migration tests have been moved to src/perspectives/migration.rs

    // Additional tests for other functions can be added here
}
