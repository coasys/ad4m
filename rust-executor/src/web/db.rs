//! Where the web executor's SQLite database lives (phase A2). [`open_storage`] chooses once
//! per Worker, before `boot`, the first backend that works, in this order:
//!
//! 1. [`Backend::Opfs`]: the OPFS SAHPool VFS (`opfs-sahpool`). Needs a dedicated Worker
//!    (`createSyncAccessHandle`). A commit is on disk when it returns (~2 ms each, so hot
//!    write paths batch in one transaction: `Ad4mDb::add_many_links`).
//! 2. [`Backend::IndexedDb`]: the `relaxed-idb` VFS, preloaded before the database opens.
//!    Commits reach IndexedDB asynchronously: a tab killed within ~100 ms of a write can lose
//!    that write.
//! 3. [`Backend::FileStore`]: an in-memory database whose snapshot is the file
//!    [`SNAPSHOT_PATH`] of the page's file store (phase A1, `rt::fs`), restored before boot
//!    and written back a second after a change and on [`flush`]. Node hosts (a directory
//!    store) land here.
//! 4. [`Backend::Memory`]: `:memory:`, gone with the Worker.
//!
//! The installed VFS is SQLite's default, so `Ad4mDb`'s unchanged `Connection::open` and
//! everything kept in that database (settings, API keys, the KelCache, perspectives' handles,
//! pending diffs) use it. Perspectives' link stores are Oxigraph in memory until A3.
//!
//! One Worker owns an SAHPool directory: a second tab's install fails on the held handles.
//! Then the choice is `memory`, never IndexedDB beside the OPFS copy (two diverging
//! databases). Multi-tab is A4 (a leader tab runs the Worker).

use std::cell::{Cell, RefCell};

use rusqlite::Connection;
use sqlite_wasm_rs::WasmOsCallback;
use sqlite_wasm_vfs::{relaxed_idb, sahpool};
use wasm_bindgen::JsValue;

/// The database's file name inside the VFS (OPFS pool, IndexedDB) or the file store.
pub const DB_FILE: &str = "/ad4m_db.sqlite";
/// The database snapshot's path in the file store ([`Backend::FileStore`]).
pub const SNAPSHOT_PATH: &str = "/ad4m-web/ad4m_db.sqlite";
/// The OPFS directory and the IndexedDB database name: the executor's own, not the VFS
/// crate's defaults, so another SQLite user of the same origin does not share them.
const STORE_NAME: &str = "ad4m-executor-db";
/// How long after a change [`Backend::FileStore`] writes its snapshot.
const SNAPSHOT_DELAY_MS: u64 = 1000;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Backend {
    Opfs,
    IndexedDb,
    FileStore,
    Memory,
}

impl Backend {
    /// The name the page sees (`storage.status`).
    pub fn name(self) -> &'static str {
        match self {
            Backend::Opfs => "opfs",
            Backend::IndexedDb => "indexeddb",
            Backend::FileStore => "file-store",
            Backend::Memory => "memory",
        }
    }

    /// Whether the database outlives the Worker.
    pub fn persistent(self) -> bool {
        self != Backend::Memory
    }
}

/// What [`open_storage`] chose, and why it passed over each backend before it.
#[derive(Clone, Debug)]
pub struct Opened {
    pub backend: Backend,
    pub skipped: Vec<(Backend, String)>,
}

thread_local! {
    static OPENED: RefCell<Option<Opened>> = const { RefCell::new(None) };
    /// `total_changes` at the last snapshot ([`Backend::FileStore`]).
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
/// a later call returns the first choice. Call after `rt::fs::restore` (the file-store
/// rung needs the store attached) and before `boot`. Never fails: the last rung is memory.
/// `persist: false` (a page that asked for no storage) chooses memory at once.
pub async fn open_storage(persist: bool) -> Opened {
    if let Some(opened) = opened() {
        return opened;
    }
    let mut skipped = Vec::new();
    let backend = 'choose: {
        if !persist {
            break 'choose Backend::Memory;
        }
        match install_opfs().await {
            Ok(()) => break 'choose Backend::Opfs,
            Err((reason, opfs_present)) => {
                skipped.push((Backend::Opfs, reason));
                if opfs_present {
                    // OPFS sync handles exist but the pool did not install: another Worker
                    // (tab) holds it. Never open a second, IndexedDB copy beside it.
                    skipped.push((
                        Backend::IndexedDb,
                        "skipped: the OPFS database exists but is held (another tab?)"
                            .to_string(),
                    ));
                    skipped.push((
                        Backend::FileStore,
                        "skipped: the OPFS database exists but is held".to_string(),
                    ));
                    break 'choose Backend::Memory;
                }
            }
        }
        match install_indexeddb().await {
            Ok(()) => break 'choose Backend::IndexedDb,
            Err(reason) => skipped.push((Backend::IndexedDb, reason)),
        }
        if crate::rt::fs::is_persistent() {
            break 'choose Backend::FileStore;
        }
        skipped.push((Backend::FileStore, "no file store attached".to_string()));
        Backend::Memory
    };
    for (rung, reason) in &skipped {
        log::info!("database storage: not {}: {reason}", rung.name());
    }
    log::info!("database storage: {}", backend.name());
    let opened = Opened { backend, skipped };
    OPENED.with(|slot| *slot.borrow_mut() = Some(opened.clone()));
    opened
}

/// Opens the global `Ad4mDb` on the chosen backend (`:memory:` before [`open_storage`]).
/// `boot` calls it.
pub(crate) fn open_database() -> Result<(), String> {
    let backend = backend().unwrap_or(Backend::Memory);
    match backend {
        Backend::Opfs | Backend::IndexedDb => {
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
            // The schema the open created or migrated is a change too.
            snapshot()?;
            wasm_bindgen_futures::spawn_local(snapshot_loop());
            Ok(())
        }
    }
}

/// Writes the database's pending changes where they persist: the snapshot for
/// [`Backend::FileStore`] (into `rt::fs`; `rt::fs::flush` then waits for the store). The
/// other backends commit by themselves; nothing to do.
pub async fn flush() -> Result<(), String> {
    if backend() == Some(Backend::FileStore) {
        snapshot()?;
    }
    Ok(())
}

async fn install_opfs() -> Result<(), (String, bool)> {
    if !has_sync_access_handles() {
        return Err((
            "no OPFS sync access handles (not a dedicated Worker, or no OPFS)".to_string(),
            false,
        ));
    }
    let cfg = sahpool::OpfsSAHPoolCfgBuilder::new()
        .directory(STORE_NAME)
        .build();
    sahpool::install::<WasmOsCallback>(&cfg, true)
        .await
        .map(|_| ())
        .map_err(|e| (format!("SAHPool install: {e:?}"), true))
}

async fn install_indexeddb() -> Result<(), String> {
    if !global_has(&["indexedDB"]) {
        return Err("no IndexedDB".to_string());
    }
    // Preload::All (the default): the database is in memory before `Connection::open`,
    // because the VFS's reads are synchronous and IndexedDB's are not.
    let cfg = relaxed_idb::RelaxedIdbCfgBuilder::new()
        .vfs_name(STORE_NAME)
        .build();
    relaxed_idb::install::<WasmOsCallback>(&cfg, true)
        .await
        .map(|_| ())
        .map_err(|e| format!("relaxed-idb install: {e:?}"))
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

/// Writes the snapshot when the database changed since the last one.
fn snapshot() -> Result<(), String> {
    let db = crate::db::Ad4mDb::global_instance();
    let db = db.lock().map_err(|_| "the database lock is poisoned".to_string())?;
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
    crate::rt::fs::write(SNAPSHOT_PATH, &*image).map_err(|e| e.to_string())?;
    SNAPSHOT_AT.with(|at| at.set(Some(changes)));
    Ok(())
}

async fn snapshot_loop() {
    loop {
        crate::rt::time::sleep(crate::rt::time::Duration::from_millis(SNAPSHOT_DELAY_MS)).await;
        if let Err(e) = snapshot() {
            log::warn!("database snapshot: {e}");
        }
    }
}
