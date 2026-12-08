//! Where the web executor's SQLite database lives (phase A2). [`open_storage`] chooses once
//! per Worker, before `boot`:
//!
//! 1. [`Backend::Opfs`]: the OPFS SAHPool VFS (`opfs-sahpool`). Needs a dedicated Worker
//!    (`createSyncAccessHandle`). A commit is on disk when it returns (~2 ms each, so hot
//!    write paths batch in one transaction: `Ad4mDb::add_many_links`). The pool's held
//!    access handles make one Worker its only owner.
//! 2. [`Backend::FileStore`]: an in-memory database whose snapshot is the file
//!    [`SNAPSHOT_PATH`] of the page's file store (phase A1, `rt::fs`), restored before boot
//!    and written back a second after a change and on [`flush`]. Node hosts (a directory
//!    store), and browsers without OPFS sync handles (the A1 store is IndexedDB), land here.
//! 3. [`Backend::Memory`]: `:memory:`, gone with the Worker.
//!
//! No IndexedDB VFS (`relaxed-idb`): it has no single-owner guard (two tabs write one
//! database), commits reach IndexedDB later with no barrier, and the crate drops commit
//! errors. The file-store rung covers those browsers with a real `flush`.
//!
//! **Owner record.** The first persistent choice is written to [`OWNER_PATH`] in the file
//! store, and later boots reopen that backend instead of choosing afresh: a database in the
//! file store is not hidden once OPFS appears, and one in OPFS is not replaced by an empty
//! snapshot or an empty `memory` database where OPFS is missing or held: [`open_storage`]
//! fails with the reason, and the boot ends.
//! A snapshot without a record (older builds) counts as `file-store`. No migration yet.
//!
//! The installed VFS is SQLite's default, so `Ad4mDb`'s unchanged `Connection::open` and
//! everything kept in that database (settings, AI endpoints with their API keys,
//! perspectives' handles, pending diffs, and since A3 their link rows) use it. The
//! KelCache opens its own `SqliteChainStore` on [`DB_FILE`] under OPFS and on
//! `":memory:"` elsewhere: its log copy is a rebuildable cache, so only the
//! OPFS database file keeps it across a reload. **The whole database is
//! unencrypted at rest**, `ai_endpoints.api_key` included, in
//! OPFS or the file store alike: anyone with the origin's storage reads it. Perspectives'
//! Oxigraph stores are in memory, rebuilt at boot from the link rows (A3).
//!
//! One Worker owns an SAHPool directory: a second Worker's install fails on the held handles.
//! It retries for [`OPFS_HELD_WAIT`] — the previous owner's handles go when its Worker ends —
//! and then [`open_storage`] fails: never a second copy beside the OPFS one, and never a fresh
//! `memory` database that would serve (and lose) writes while the real one is held. Multi-tab
//! is A4 (a leader tab runs the Worker).

use std::cell::{Cell, RefCell};

use rusqlite::Connection;
use sqlite_wasm_rs::WasmOsCallback;
use sqlite_wasm_vfs::sahpool;
use wasm_bindgen::JsValue;

/// The database's file name inside the OPFS pool.
pub const DB_FILE: &str = "/ad4m_db.sqlite";
/// The database snapshot's path in the file store ([`Backend::FileStore`]).
pub const SNAPSHOT_PATH: &str = "/ad4m-web/ad4m_db.sqlite";
/// Which backend owns the database (`opfs` or `file-store`), in the file store.
pub const OWNER_PATH: &str = "/ad4m-web/db-backend";
/// The OPFS directory when the page names none ([`set_directory`]): the executor's own, not
/// the VFS crate's default, so another SQLite user of the same origin does not share it.
const DEFAULT_DIRECTORY: &str = "ad4m-executor-db";
/// How long [`open_storage`] retries an OPFS pool whose handles another Worker holds.
pub const OPFS_HELD_WAIT: std::time::Duration = std::time::Duration::from_secs(10);
/// The pause between those retries.
const OPFS_HELD_RETRY: std::time::Duration = std::time::Duration::from_millis(250);
/// How long after a change [`Backend::FileStore`] writes its snapshot.
const SNAPSHOT_DELAY_MS: u64 = 1000;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Backend {
    Opfs,
    FileStore,
    Memory,
}

impl Backend {
    /// The name the page sees (`storage.status`).
    pub fn name(self) -> &'static str {
        match self {
            Backend::Opfs => "opfs",
            Backend::FileStore => "file-store",
            Backend::Memory => "memory",
        }
    }

    /// Whether the database outlives the Worker.
    pub fn persistent(self) -> bool {
        self != Backend::Memory
    }
}

/// Names the OPFS directory of this executor's database: browser-worker.ts derives it from the
/// executor's name (`identity.ts`), so two executors with different names on one origin get
/// two databases. Before [`open_storage`]; afterwards it would name a pool nobody opens.
pub fn set_directory(directory: String) -> Result<(), String> {
    if directory.is_empty() || directory.contains(['/', '\\']) {
        return Err(format!(
            "database directory {directory:?}: empty or has a path separator"
        ));
    }
    if opened().is_some() {
        return Err("database directory: storage is already open".to_string());
    }
    DIRECTORY.with(|slot| *slot.borrow_mut() = Some(directory));
    Ok(())
}

/// The OPFS directory [`install_opfs`] opens.
pub fn directory() -> String {
    DIRECTORY
        .with(|slot| slot.borrow().clone())
        .unwrap_or_else(|| DEFAULT_DIRECTORY.to_string())
}

/// What [`open_storage`] chose, and why it passed over each backend before it.
#[derive(Clone, Debug)]
pub struct Opened {
    pub backend: Backend,
    pub skipped: Vec<(Backend, String)>,
}

thread_local! {
    static OPENED: RefCell<Option<Opened>> = const { RefCell::new(None) };
    static DIRECTORY: RefCell<Option<String>> = const { RefCell::new(None) };
    /// `total_changes` at the last snapshot that reached the store ([`Backend::FileStore`]).
    static SNAPSHOT_AT: Cell<Option<u64>> = const { Cell::new(None) };
}

/// The chosen backend, once [`open_storage`] ran.
pub fn backend() -> Option<Backend> {
    OPENED.with(|opened| opened.borrow().as_ref().map(|o| o.backend))
}

/// What [`open_storage`] chose, with the reasons, once it ran.
pub fn opened() -> Option<Opened> {
    OPENED.with(|opened| opened.borrow().clone())
}

/// Chooses the database's backend (module docs) and installs its VFS. Once per Worker:
/// a later call returns the first choice. Call after `rt::fs::restore` (the owner record and
/// the snapshot are in the store) and before `boot`. Fails only when the OPFS pool stays held
/// by another Worker for [`OPFS_HELD_WAIT`]: the caller's boot ends with that reason. Otherwise
/// the last rung is memory. `persist: false` (a page that asked for no storage) chooses memory
/// at once.
pub async fn open_storage(persist: bool) -> Result<Opened, String> {
    if let Some(opened) = opened() {
        return Ok(opened);
    }
    let mut skipped = Vec::new();
    let backend = choose(persist, &mut skipped).await?;
    if backend.persistent() && crate::rt::fs::is_persistent() {
        if let Err(e) = crate::rt::fs::write(OWNER_PATH, backend.name()) {
            log::warn!("database storage: owner record: {e}");
        }
    }
    for (rung, reason) in &skipped {
        log::info!("database storage: not {}: {reason}", rung.name());
    }
    log::info!("database storage: {}", backend.name());
    let opened = Opened { backend, skipped };
    OPENED.with(|slot| *slot.borrow_mut() = Some(opened.clone()));
    Ok(opened)
}

async fn choose(persist: bool, skipped: &mut Vec<(Backend, String)>) -> Result<Backend, String> {
    if !persist {
        return Ok(Backend::Memory);
    }
    let store = crate::rt::fs::is_persistent();
    match recorded_owner() {
        Some(Backend::Opfs) => {
            return match install_opfs_waiting(OPFS_HELD_WAIT).await {
                Ok(()) => Ok(Backend::Opfs),
                Err((reason, true)) => Err(held_error(&reason)),
                // The owner's database lives in OPFS and this Worker cannot reach OPFS: fail
                // like the held case. Never an empty memory database served in its place, and
                // never a file-store snapshot beside it.
                Err((reason, false)) => Err(unavailable_error(&reason)),
            };
        }
        Some(Backend::FileStore) if store => {
            skipped.push((
                Backend::Opfs,
                "skipped: the database is recorded in the file store".to_string(),
            ));
            return Ok(Backend::FileStore);
        }
        _ => {}
    }
    match install_opfs_waiting(OPFS_HELD_WAIT).await {
        Ok(()) => Ok(Backend::Opfs),
        // OPFS sync handles exist but the pool did not install: another Worker (tab) holds it.
        // Never a second copy beside it, and never a fresh memory database in its place.
        Err((reason, true)) => Err(held_error(&reason)),
        Err((reason, false)) => {
            skipped.push((Backend::Opfs, reason));
            if !store {
                skipped.push((Backend::FileStore, "no file store attached".to_string()));
                return Ok(Backend::Memory);
            }
            Ok(Backend::FileStore)
        }
    }
}

/// [`install_opfs`], retried while the pool is held (`opfs_present`), for at most `wait`: the
/// previous owner's handles go when its Worker ends. A failure without OPFS answers at once.
async fn install_opfs_waiting(wait: std::time::Duration) -> Result<(), (String, bool)> {
    let deadline = crate::rt::time::Instant::now() + wait;
    loop {
        match install_opfs().await {
            Err((_, true)) if crate::rt::time::Instant::now() < deadline => {
                crate::rt::time::sleep(OPFS_HELD_RETRY).await;
            }
            result => return result,
        }
    }
}

fn held_error(reason: &str) -> String {
    format!(
        "the OPFS database is held by another Worker after {} s ({reason}): \
         not opening a second copy or an empty in-memory one",
        OPFS_HELD_WAIT.as_secs()
    )
}

fn unavailable_error(reason: &str) -> String {
    format!(
        "the database is recorded in OPFS, but OPFS is not available here ({reason}): \
         not opening an empty in-memory one in its place"
    )
}

/// The backend recorded in [`OWNER_PATH`]; a snapshot without a record is `file-store`.
fn recorded_owner() -> Option<Backend> {
    if !crate::rt::fs::is_persistent() {
        return None;
    }
    match crate::rt::fs::read_to_string(OWNER_PATH).ok().as_deref() {
        Some("opfs") => Some(Backend::Opfs),
        Some("file-store") => Some(Backend::FileStore),
        _ if crate::rt::fs::exists(SNAPSHOT_PATH).unwrap_or(false) => Some(Backend::FileStore),
        _ => None,
    }
}

/// Opens the global `Ad4mDb` on the chosen backend (`:memory:` before [`open_storage`]).
/// `boot` calls it.
pub(crate) fn open_database() -> Result<(), String> {
    let backend = backend().unwrap_or(Backend::Memory);
    match backend {
        Backend::Opfs => {
            crate::db::Ad4mDb::init_global_instance(DB_FILE).map_err(|e| e.to_string())
        }
        Backend::Memory => {
            crate::db::Ad4mDb::init_global_instance(":memory:").map_err(|e| e.to_string())
        }
        Backend::FileStore => {
            let mut conn = Connection::open_in_memory().map_err(|e| e.to_string())?;
            if crate::rt::fs::exists(SNAPSHOT_PATH).unwrap_or(false) {
                let bytes = read_file(SNAPSHOT_PATH)?;
                let len = bytes.len();
                conn.deserialize_read_exact(rusqlite::MAIN_DB, &bytes[..], len, false)
                    .map_err(|e| format!("database snapshot {SNAPSHOT_PATH}: {e}"))?;
            }
            crate::db::Ad4mDb::init_global_instance_with(conn).map_err(|e| e.to_string())?;
            // The schema the open created or migrated is a change too: the loop's first
            // pass writes it.
            wasm_bindgen_futures::spawn_local(snapshot_loop());
            Ok(())
        }
    }
}

/// Writes the database's pending changes where they persist, and fails if they did not.
/// [`Backend::FileStore`]: writes the snapshot and waits until the file store settled it
/// (its own put only), reporting a failed put; other files' puts are `rt::fs::flush`'s.
/// [`Backend::Opfs`]: a commit is durable when it returns; nothing is pending. Memory: nothing
/// to do. Also fails, once, with a link row write that failed since the last flush.
pub async fn flush() -> Result<(), String> {
    // A link row SQLite did not take (phase A3, `perspectives::link_rows`): latched there,
    // reported here once, after the snapshot of what it did take. Taken only after the
    // snapshot: a failed snapshot returns its own error and leaves the row error latched for
    // the next flush, so neither is lost.
    if backend() == Some(Backend::FileStore) {
        snapshot().await?;
    }
    crate::perspectives::link_rows::take_error().map_or(Ok(()), Err)
}

async fn install_opfs() -> Result<(), (String, bool)> {
    if !has_sync_access_handles() {
        return Err((
            "no OPFS sync access handles (not a dedicated Worker, or no OPFS)".to_string(),
            false,
        ));
    }
    let cfg = sahpool::OpfsSAHPoolCfgBuilder::new()
        .directory(&directory())
        .build();
    sahpool::install::<WasmOsCallback>(&cfg, true)
        .await
        .map(|_| ())
        .map_err(|e| (format!("SAHPool install: {e:?}"), true))
}

/// Whether `createSyncAccessHandle` exists: a dedicated Worker with OPFS.
fn has_sync_access_handles() -> bool {
    global_has(&["navigator", "storage", "getDirectory"])
        && global_has(&[
            "FileSystemFileHandle",
            "prototype",
            "createSyncAccessHandle",
        ])
}

fn global_has(path: &[&str]) -> bool {
    let mut value: JsValue = js_sys::global().into();
    for key in path {
        match js_sys::Reflect::get(&value, &JsValue::from_str(key)) {
            Ok(next) if !next.is_undefined() && !next.is_null() => value = next,
            _ => return false,
        }
    }
    true
}

fn read_file(path: &str) -> Result<Vec<u8>, String> {
    crate::web::fs::read(path).map_err(|e| format!("{path}: {e}"))
}

/// Writes the snapshot when the database changed since the last one that reached the
/// store, and waits for the store. Marks it written only after the put settled, so a failed
/// snapshot is written again by the next call.
async fn snapshot() -> Result<(), String> {
    let (changes, image) = {
        let db = crate::db::Ad4mDb::global_instance();
        let db = db
            .lock()
            .map_err(|_| "the database lock is poisoned".to_string())?;
        let Some(db) = db.as_ref() else {
            return Ok(());
        };
        let conn = db.connection();
        let changes = conn.total_changes();
        if SNAPSHOT_AT.with(|at| at.get()) == Some(changes) {
            return Ok(());
        }
        let image = conn
            .serialize(rusqlite::MAIN_DB)
            .map_err(|e| format!("database snapshot: {e}"))?;
        (changes, image.to_vec())
    };
    // Waits for this put only: another file's failed put stays latched for `rt::fs::flush`
    // (the loop below only logs, so draining the latch here would lose it).
    crate::web::fs::write_and_wait(SNAPSHOT_PATH, &image).await?;
    SNAPSHOT_AT.with(|at| at.set(Some(changes)));
    Ok(())
}

async fn snapshot_loop() {
    loop {
        if let Err(e) = snapshot().await {
            log::warn!("database snapshot: {e}");
        }
        crate::rt::time::sleep(crate::rt::time::Duration::from_millis(SNAPSHOT_DELAY_MS)).await;
    }
}
