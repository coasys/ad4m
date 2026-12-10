//! `crate::rt::fs` on wasm32: files in memory, keyed by path, written through to a file store
//! the page gives (IndexedDB in a browser, `web-executor/js/file-store.ts`).
//!
//! The same signatures as the `std::fs` functions native re-exports. A Worker has one thread,
//! so the map is a thread-local; there are no directories (`create_dir_all` does nothing, and
//! a file needs no parent to exist).
//!
//! Persistence (phase A1): [`restore`] runs once, before boot. It loads every file of the
//! store into the map and attaches the store. From then on every [`write`] starts the store's
//! `put` synchronously, so the store sees writes in call order (IndexedDB runs read-write
//! transactions on one object store in the order they were created). Reads never wait on the
//! store: the map is the truth while the Worker lives. Only unsettled puts are counted; a
//! settled one is forgotten, and the first failure is latched. [`flush`] is a barrier: it
//! waits until no put is unsettled (every concurrent flush waits on the same barrier), then
//! reports the latched failure, once. Without a store (Node tests, a page that gives none)
//! the map is all there is, and a reload loses it.
//!
//! What is stored is the bytes the executor wrote: the agent file's keystore is already
//! encrypted with the agent's passphrase (the wallet), and nothing in it opens without
//! `agent.unlock`. Profiles are public data.

use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::io;
use std::path::{Path, PathBuf};

use wasm_bindgen::{JsCast, JsValue};
use wasm_bindgen_futures::JsFuture;

thread_local! {
    static FILES: RefCell<HashMap<PathBuf, Vec<u8>>> = RefCell::new(HashMap::new());
    /// The page's store, once `restore` attached it.
    static STORE: RefCell<Option<js_sys::Object>> = const { RefCell::new(None) };
    /// How many puts are started and not yet settled.
    static UNSETTLED: Cell<usize> = const { Cell::new(0) };
    /// The first put that failed since the last flush reported one.
    static FIRST_ERROR: RefCell<Option<String>> = const { RefCell::new(None) };
    /// The flushes waiting for `UNSETTLED` to reach 0: their promises' resolve functions.
    static WAITERS: RefCell<Vec<js_sys::Function>> = const { RefCell::new(Vec::new()) };
}

/// Whether a file is stored at `path`.
pub fn exists<P: AsRef<Path>>(path: P) -> io::Result<bool> {
    Ok(FILES.with(|files| files.borrow().contains_key(path.as_ref())))
}

/// The file at `path` as UTF-8; `NotFound` when there is none, `InvalidData` when it is not
/// UTF-8.
pub fn read_to_string<P: AsRef<Path>>(path: P) -> io::Result<String> {
    let bytes = FILES
        .with(|files| files.borrow().get(path.as_ref()).cloned())
        .ok_or_else(|| {
            io::Error::new(
                io::ErrorKind::NotFound,
                format!("{}: no such file", path.as_ref().display()),
            )
        })?;
    String::from_utf8(bytes).map_err(|e| io::Error::new(io::ErrorKind::InvalidData, e))
}

/// The file at `path` as bytes; `NotFound` when there is none.
pub fn read<P: AsRef<Path>>(path: P) -> io::Result<Vec<u8>> {
    FILES
        .with(|files| files.borrow().get(path.as_ref()).cloned())
        .ok_or_else(|| {
            io::Error::new(
                io::ErrorKind::NotFound,
                format!("{}: no such file", path.as_ref().display()),
            )
        })
}

/// Stores `contents` at `path`, replacing what was there. One step: no reader sees half a file.
/// With a store attached, also starts its `put`; a failed put is reported by [`flush`] (and
/// logged), not here: the map already has the file.
pub fn write<P: AsRef<Path>, C: AsRef<[u8]>>(path: P, contents: C) -> io::Result<()> {
    FILES.with(|files| {
        files
            .borrow_mut()
            .insert(path.as_ref().to_path_buf(), contents.as_ref().to_vec())
    });
    put(path.as_ref(), contents.as_ref(), true);
    Ok(())
}

/// Stores `contents` at `path` like [`write`], then waits until the store settled this put
/// only, and fails with its error. Other puts are not waited for, and their failures stay
/// latched for [`flush`]; this put's failure is reported here, not latched (the caller owns
/// it; it is still logged). `Ok` once the map has the file when no store is attached.
pub async fn write_and_wait<P: AsRef<Path>, C: AsRef<[u8]>>(
    path: P,
    contents: C,
) -> Result<(), String> {
    FILES.with(|files| {
        files
            .borrow_mut()
            .insert(path.as_ref().to_path_buf(), contents.as_ref().to_vec())
    });
    let Some(settled) = put(path.as_ref(), contents.as_ref(), false) else {
        return Ok(());
    };
    // Resolves with the error text, or undefined; never rejects.
    let outcome = JsFuture::from(settled).await.unwrap_or(JsValue::UNDEFINED);
    outcome.as_string().map_or(Ok(()), Err)
}

/// Nothing to do: there are no directories.
pub fn create_dir_all<P: AsRef<Path>>(_path: P) -> io::Result<()> {
    Ok(())
}

/// Whether a store is attached: writes outlive the Worker.
pub fn is_persistent() -> bool {
    STORE.with(|store| store.borrow().is_some())
}

/// Loads every file of `store` into the map and attaches it; returns how many files it loaded.
/// `store` is a JS object with `load(): Promise<Array<[string, Uint8Array]>>` and
/// `put(path: string, bytes: Uint8Array): Promise<void>`. A file already in the map with the
/// same path is replaced by the store's; a file only in the map is written to the store.
///
/// Once per Worker. Fails, and attaches nothing, on a second call, a `load` that rejects, or
/// an entry that is not `[string, Uint8Array]`.
pub async fn restore(store: js_sys::Object) -> Result<usize, String> {
    if is_persistent() {
        return Err("rt::fs: a file store is already attached".to_string());
    }
    let load = method(&store, "load")?;
    let promise = load
        .call0(&store)
        .map_err(|e| format!("file store load: {}", js_text(&e)))?;
    let entries = JsFuture::from(js_sys::Promise::resolve(&promise))
        .await
        .map_err(|e| format!("file store load: {}", js_text(&e)))?;
    let entries: js_sys::Array = entries
        .dyn_into()
        .map_err(|_| "file store load: not an array".to_string())?;
    let mut loaded = Vec::with_capacity(entries.length() as usize);
    for entry in entries.iter() {
        let pair: js_sys::Array = entry
            .dyn_into()
            .map_err(|_| "file store entry: not a [path, bytes] pair".to_string())?;
        let path = pair
            .get(0)
            .as_string()
            .ok_or_else(|| "file store entry: the path is not a string".to_string())?;
        let bytes: js_sys::Uint8Array = pair
            .get(1)
            .dyn_into()
            .map_err(|_| format!("file store entry {path}: the bytes are not a Uint8Array"))?;
        loaded.push((PathBuf::from(path), bytes.to_vec()));
    }
    // `put` is checked before anything changes, so a store without it attaches nothing.
    method(&store, "put")?;
    if is_persistent() {
        return Err("rt::fs: a file store is already attached".to_string());
    }
    let count = loaded.len();
    let only_in_map: Vec<(PathBuf, Vec<u8>)> = FILES.with(|files| {
        let mut files = files.borrow_mut();
        let only_in_map = files
            .iter()
            .filter(|(path, _)| !loaded.iter().any(|(p, _)| p == *path))
            .map(|(path, bytes)| (path.clone(), bytes.clone()))
            .collect();
        files.extend(loaded);
        only_in_map
    });
    STORE.with(|slot| *slot.borrow_mut() = Some(store));
    for (path, bytes) in only_in_map {
        put(&path, &bytes, true);
    }
    Ok(count)
}

/// Waits until no put is unsettled: every put started before the call, and any started while
/// it waits. Concurrent flushes wait on the same barrier. Fails with the first failed put's
/// path and error since the last failed flush (each failure is reported once, to one flush).
/// `Ok` at once without a store.
pub async fn flush() -> Result<(), String> {
    if UNSETTLED.with(Cell::get) > 0 {
        let barrier = js_sys::Promise::new(&mut |resolve, _reject| {
            WAITERS.with(|waiters| waiters.borrow_mut().push(resolve))
        });
        // The barrier only resolves.
        let _ = JsFuture::from(barrier).await;
    }
    FIRST_ERROR
        .with(|error| error.borrow_mut().take())
        .map_or(Ok(()), Err)
}

/// How many puts are started and not yet settled (tests).
pub fn unsettled_puts() -> usize {
    UNSETTLED.with(Cell::get)
}

/// Starts the store's put of `contents` at `path`; `None` without a store. Returns a promise
/// that resolves once the put settled: with the error text when it failed, else undefined.
/// `latch`: a failure is also latched for [`flush`]; without it, only the returned promise
/// carries it.
fn put(path: &Path, contents: &[u8], latch: bool) -> Option<js_sys::Promise> {
    let store = STORE.with(|store| store.borrow().clone())?;
    let started = method(&store, "put").and_then(|put| {
        put.call2(
            &store,
            &JsValue::from_str(&path.to_string_lossy()),
            &js_sys::Uint8Array::from(contents),
        )
        .map_err(|e| js_text(&e))
    });
    let promise = match started {
        Ok(value) => js_sys::Promise::resolve(&value),
        Err(e) => js_sys::Promise::reject(&JsValue::from_str(&e)),
    };
    let display = path.display().to_string();
    UNSETTLED.with(|n| n.set(n.get() + 1));
    let mut done: Option<js_sys::Function> = None;
    let settled = js_sys::Promise::new(&mut |resolve, _reject| done = Some(resolve));
    // Settles the put: logs and latches a failure (so a write nobody flushes is not silent,
    // and the rejection is never unhandled), then opens the barrier when it was the last.
    wasm_bindgen_futures::spawn_local(async move {
        let mut outcome = JsValue::UNDEFINED;
        if let Err(e) = JsFuture::from(promise).await {
            let message = format!("file store put {display}: {}", js_text(&e));
            log::error!("rt::fs: could not persist: {message}");
            outcome = JsValue::from_str(&message);
            if latch {
                FIRST_ERROR.with(|error| {
                    error.borrow_mut().get_or_insert(message);
                });
            }
        }
        if let Some(done) = done {
            let _ = done.call1(&JsValue::UNDEFINED, &outcome);
        }
        let left = UNSETTLED.with(|n| {
            n.set(n.get() - 1);
            n.get()
        });
        if left == 0 {
            for resolve in WAITERS.with(|waiters| std::mem::take(&mut *waiters.borrow_mut())) {
                let _ = resolve.call0(&JsValue::UNDEFINED);
            }
        }
    });
    Some(settled)
}

fn method(store: &js_sys::Object, name: &str) -> Result<js_sys::Function, String> {
    js_sys::Reflect::get(store, &JsValue::from_str(name))
        .ok()
        .and_then(|f| f.dyn_into::<js_sys::Function>().ok())
        .ok_or_else(|| format!("file store: no {name} method"))
}

fn js_text(value: &JsValue) -> String {
    value
        .dyn_ref::<js_sys::Error>()
        .map(|e| String::from(e.message()))
        .or_else(|| value.as_string())
        .unwrap_or_else(|| format!("{value:?}"))
}
