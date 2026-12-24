//! The web executor: `ad4m-executor` built for wasm32, behind wasm-bindgen exports: `boot`,
//! `connect` (one RPC connection, the Worker's `WorkerSocket`), `dispatch` (one frame, for
//! the calls the status panel makes before a socket opens), `on_panic`. A build with the
//! `test-hooks` feature (`build.sh node test`) adds `panic_for_test`; a release build has no
//! test-only export.
//! The core's side is `rust_executor::web::boot`; this crate only turns it into JS calls and
//! sends the core's log to the console. Empty on native.
#![cfg(target_arch = "wasm32")]

use rust_executor::web::boot;
use wasm_bindgen::prelude::*;

#[wasm_bindgen]
extern "C" {
    #[wasm_bindgen(js_namespace = console, js_name = log)]
    fn console_log(line: &str);
    #[wasm_bindgen(js_namespace = console, js_name = warn)]
    fn console_warn(line: &str);
    #[wasm_bindgen(js_namespace = console, js_name = error)]
    fn console_error(line: &str);
}

/// The core's `log` records on the console: errors and warnings always, the rest up to the
/// level `boot` sets (`AD4M_WEB_LOG` is not read: a Worker has no environment).
struct ConsoleLogger;

impl log::Log for ConsoleLogger {
    fn enabled(&self, metadata: &log::Metadata) -> bool {
        metadata.level() <= log::max_level()
    }

    fn log(&self, record: &log::Record) {
        if !self.enabled(record.metadata()) {
            return;
        }
        let line = format!(
            "[ad4m {} {}] {}",
            record.level(),
            record.target(),
            record.args()
        );
        match record.level() {
            log::Level::Error => console_error(&line),
            log::Level::Warn => console_warn(&line),
            _ => console_log(&line),
        }
    }

    fn flush(&self) {}
}

static LOGGER: ConsoleLogger = ConsoleLogger;

/// Starts the core in memory. `config_json`: `{}` or `{"languageLanguageOnly": bool}`.
/// `log_level` (`"error"`, `"warn"`, `"info"`, `"debug"`, `"trace"`, `"off"`; default
/// `"warn"`) sets how much of the core's log reaches the console. Throws a string when the
/// core does not start.
#[wasm_bindgen]
pub fn boot(config_json: &str, log_level: Option<String>) -> Result<(), JsValue> {
    std::panic::set_hook(Box::new(panic_hook));
    let level = match log_level.as_deref() {
        None => log::LevelFilter::Warn,
        Some(name) => name
            .parse()
            .map_err(|_| JsValue::from_str(&format!("unknown log level {name:?}")))?,
    };
    let _ = log::set_logger(&LOGGER);
    log::set_max_level(level);
    boot::boot(config_json).map_err(|e| JsValue::from_str(&e))
}

/// Loads the page's file store into the core's files and writes every later file through to
/// it (phase A1). Call once, before `boot`. `store`: `{ load(): Promise<Array<[string,
/// Uint8Array]>>, put(path, bytes): Promise<void> }` (`js/file-store.ts`). Resolves to the
/// number of files loaded; rejects with a string when the store cannot be read or one is
/// already attached.
#[wasm_bindgen]
pub fn restore_files(store: js_sys::Object) -> js_sys::Promise {
    wasm_bindgen_futures::future_to_promise(async move {
        rust_executor::rt::fs::restore(store)
            .await
            .map(|count| JsValue::from_f64(count as f64))
            .map_err(|e| JsValue::from_str(&e))
    })
}

/// Waits for every file write started so far to reach the store. Rejects with the first failed
/// write's path and error. Resolves at once without a store.
#[wasm_bindgen]
pub fn flush_files() -> js_sys::Promise {
    wasm_bindgen_futures::future_to_promise(async move {
        rust_executor::rt::fs::flush()
            .await
            .map(|()| JsValue::UNDEFINED)
            .map_err(|e| JsValue::from_str(&e))
    })
}

/// Names the OPFS directory this executor's database lives in (`identity.ts` derives it from
/// the executor's name, as it derives the Web Lock and the IndexedDB file store). Call before
/// `open_storage`; without it the directory is `ad4m-executor-db`.
#[wasm_bindgen]
pub fn set_database_directory(directory: String) -> Result<(), JsValue> {
    rust_executor::web::db::set_directory(directory).map_err(|e| JsValue::from_str(&e))
}

/// Chooses where the database lives (phase A2: OPFS, a snapshot in the file store,
/// memory, or the backend recorded by an earlier boot; `rust_executor::web::db`) and installs it. Call once, after `restore_files`
/// (when there is a store) and before `boot`. Resolves to the choice as JSON (see
/// `storage_status`). Rejects only when the OPFS database stays held by another Worker
/// (`db::OPFS_HELD_WAIT`): the boot then fails with that reason instead of serving an empty
/// in-memory database. `persist: false` (the page asked for no storage) chooses memory.
#[wasm_bindgen]
pub fn open_storage(persist: bool) -> js_sys::Promise {
    wasm_bindgen_futures::future_to_promise(async move {
        rust_executor::web::db::open_storage(persist)
            .await
            .map_err(|e| JsValue::from_str(&e))?;
        Ok(JsValue::from_str(&storage_status()))
    })
}

/// The database's backend as JSON: `{"backend": "opfs"|"file-store"|"memory",
/// "persistent": bool, "skipped": [{"backend", "reason"}]}`. `memory` before `open_storage`.
#[wasm_bindgen]
pub fn storage_status() -> String {
    use rust_executor::web::db::{Backend, Opened};
    let opened = rust_executor::web::db::opened().unwrap_or(Opened {
        backend: Backend::Memory,
        skipped: vec![],
    });
    serde_json::json!({
        "backend": opened.backend.name(),
        "persistent": opened.backend.persistent(),
        "skipped": opened.skipped.iter()
            .map(|(b, reason)| serde_json::json!({ "backend": b.name(), "reason": reason }))
            .collect::<Vec<_>>(),
    })
    .to_string()
}

/// Writes the database's pending changes where they persist (the file-store snapshot), then
/// waits for the file store as `flush_files`.
#[wasm_bindgen]
pub fn flush_database() -> js_sys::Promise {
    wasm_bindgen_futures::future_to_promise(async move {
        rust_executor::web::db::flush()
            .await
            .map_err(|e| JsValue::from_str(&e))?;
        rust_executor::rt::fs::flush()
            .await
            .map(|()| JsValue::UNDEFINED)
            .map_err(|e| JsValue::from_str(&e))
    })
}

/// Whether a file store is attached (the core's files outlive the Worker).
#[wasm_bindgen]
pub fn files_persistent() -> bool {
    rust_executor::rt::fs::is_persistent()
}

/// What the stored agent file says — `{"initialized": bool, "did": string|null}`
/// — for Connect's unlock prompt: answerable while `boot` still runs (the file
/// store is restored before it), where `agent.status` waits the boot out.
#[wasm_bindgen]
pub fn agent_peek() -> String {
    rust_executor::web::status::agent_peek()
}

/// The executor's side of Connect's "ADAM status" panel as one JSON object:
/// `{"version", "commit", "languages": [{address, name, state, error}]}`.
/// Answered at any time, booted or not.
#[wasm_bindgen]
pub fn executor_status() -> String {
    rust_executor::web::status::executor_status()
}

/// One request frame (`{"id", "type", "params"}`, a JSON string) in; resolves to its reply
/// frame (`{"id", "result"}` or `{"id", "error"}`, a JSON string). Never rejects.
#[wasm_bindgen]
pub fn dispatch(frame_json: String) -> js_sys::Promise {
    wasm_bindgen_futures::future_to_promise(async move {
        Ok(JsValue::from_str(&boot::dispatch(frame_json).await))
    })
}

/// One RPC connection: what a `WorkerSocket` holds in the Worker.
#[wasm_bindgen]
pub struct Connection {
    socket: rust_executor::web::session::Socket,
}

#[wasm_bindgen]
impl Connection {
    /// One client frame (a JSON string), as the socket's `send`. `false` once the connection
    /// has ended.
    pub fn send(&self, frame: String) -> bool {
        self.socket.send(frame)
    }

    /// Ends the connection, as a closed socket.
    pub fn close(&self) {
        self.socket.close();
    }

    #[wasm_bindgen(getter, js_name = connectionId)]
    pub fn connection_id(&self) -> String {
        self.socket.connection_id().to_string()
    }
}

/// Opens a connection for `token` (the socket URL's `?token=`; empty for the operator). Every
/// frame the core sends on it (replies, `pong`, the events its `events.watch` asks for) goes
/// to `on_frame(text)`; `on_closed(sessionEnded)` runs once when the connection has ended; `sessionEnded` is true
/// when its token expired or was revoked (the socket then closes 1008, as native does). Throws
/// `{code, reason}`, the close the socket gets, before `boot` and for a token that opens no
/// session.
#[wasm_bindgen]
pub fn connect(
    token: String,
    on_frame: js_sys::Function,
    on_closed: js_sys::Function,
) -> Result<Connection, JsValue> {
    let socket = rust_executor::web::session::connect(
        &token,
        move |frame| {
            if let Err(e) = on_frame.call1(&JsValue::NULL, &JsValue::from_str(&frame)) {
                log::warn!("on_frame threw: {e:?}");
            }
        },
        move |session_ended| {
            let _ = on_closed.call1(&JsValue::NULL, &JsValue::from_bool(session_ended));
        },
    )
    .map_err(|refused| {
        let error = js_sys::Object::new();
        let _ = js_sys::Reflect::set(&error, &"code".into(), &refused.code.into());
        let _ = js_sys::Reflect::set(&error, &"reason".into(), &refused.reason.into());
        JsValue::from(error)
    })?;
    Ok(Connection { socket })
}

/// Registers the page's language host: `call(language, export, argsJson)` must
/// resolve to a JSON string with the export's result (`"null"` for none) or
/// reject with the call's error. The core's language calls go through it from
/// then on; the owner task serves them one at a time, in send order. Throws on
/// a second registration.
#[wasm_bindgen]
pub fn register_language_host(call: js_sys::Function) -> Result<(), JsValue> {
    rust_executor::language_host::register_language_host(call).map_err(|e| JsValue::from_str(&e))
}

/// Registers the page's language loader: `load(address, source, settingsJson)`
/// must import `source`, register the module's exports under `address`, run
/// `init` and resolve, or reject with the load's error. Install-by-address
/// calls it only for a bundle that already verified — the address's hash
/// and, for a user-named address, the meta's proof and author. Throws on a
/// second registration.
#[wasm_bindgen]
pub fn register_language_loader(call: js_sys::Function) -> Result<(), JsValue> {
    rust_executor::language_host::register_language_loader(call).map_err(|e| JsValue::from_str(&e))
}

/// Registers the page's boot-progress sink: `call(progressJson)` runs once
/// per emitted update — the worker posts it to the host (Connect's boot
/// view, follower tabs) while the same update goes to `boot-progress`
/// watchers on the RPC sockets.
#[wasm_bindgen]
pub fn register_boot_progress(call: js_sys::Function) -> Result<(), JsValue> {
    rust_executor::language_host::install::register_progress_sink(call)
        .map_err(|e| JsValue::from_str(&e))
}

/// Registers one language: `exports` are its flat export names
/// (`expressionGet`, `perspectiveCommit`, ...); an unknown name throws. The
/// synchronous host function a language callback may call mid-call; the JS
/// host (`js/language-host.ts`) calls it from `register`, passing the
/// module's own `name` when it declares one.
#[wasm_bindgen(js_name = registerLanguage)]
pub fn register_language(
    address: &str,
    exports: Vec<String>,
    name: Option<String>,
) -> Result<(), JsValue> {
    rust_executor::language_host::register_language_exports_named(address, exports, name)
        .map_err(|e| JsValue::from_str(&e))
}

/// Whether `address` is a registered language. Synchronous, so a language
/// callback may re-enter it while its own call is in flight.
#[wasm_bindgen(js_name = isLanguageRegistered)]
pub fn is_language_registered(address: &str) -> bool {
    rust_executor::language_host::is_registered(address)
}

thread_local! {
    static PANIC_LISTENER: std::cell::RefCell<Option<js_sys::Function>> =
        const { std::cell::RefCell::new(None) };
}

/// Calls `callback(message)` when the core panics, just before the module aborts (a panic on
/// wasm32 aborts: the JS caller then gets a `RuntimeError: unreachable`, and the instance is
/// done). The Worker uses the message as the reason it closes its sockets with. The panic
/// still goes to the console.
#[wasm_bindgen]
pub fn on_panic(callback: js_sys::Function) {
    PANIC_LISTENER.with(|listener| *listener.borrow_mut() = Some(callback));
}

fn panic_hook(info: &std::panic::PanicHookInfo<'_>) {
    console_error_panic_hook::hook(info);
    let message = match info.payload().downcast_ref::<&str>() {
        Some(text) => text.to_string(),
        None => match info.payload().downcast_ref::<String>() {
            Some(text) => text.clone(),
            None => info.to_string(),
        },
    };
    PANIC_LISTENER.with(|listener| {
        if let Ok(listener) = listener.try_borrow() {
            if let Some(callback) = listener.as_ref() {
                let _ = callback.call1(&JsValue::NULL, &JsValue::from_str(&message));
            }
        }
    });
}

/// Panics with `message` in a task on the event loop, as a fault in the core would. Only in a
/// `test-hooks` build, for the test that a panic kills the Worker
/// (`tests/web-executor/worker-death.test.mjs`).
#[cfg(feature = "test-hooks")]
#[wasm_bindgen]
pub fn panic_for_test(message: String) {
    wasm_bindgen_futures::spawn_local(async move { panic!("{message}") });
}

// ── `ad4m:host` host functions and the local-language surface ──
//
// `js/ad4m-host-shim.mjs` is the `ad4m:host` module a local language bundle
// links against; its functions delegate to these exports. They are
// synchronous because a language calls them in any state of its own calls —
// mid-`perspectiveCommit` under `share_links_mutex` included — and they never
// wait on the language's own queue (no re-entry: rust_executor/web/languages
// mod.rs). The emit exports are fire-and-forget: each hands its event to the
// perspectives registry and answers before the handler's task runs.

/// `ad4m:host`'s `agentDid`: the main agent's DID. Throws before `agent.generate`.
#[wasm_bindgen]
pub fn host_agent_did() -> Result<String, JsValue> {
    rust_executor::language_host::host_agent_did().map_err(|e| JsValue::from_str(&e))
}

/// `ad4m:host`'s `agentSigningKeyId`: the DID with the key-id fragment.
#[wasm_bindgen]
pub fn host_agent_signing_key_id() -> Result<String, JsValue> {
    rust_executor::language_host::host_agent_signing_key_id().map_err(|e| JsValue::from_str(&e))
}

/// `ad4m:host`'s `agentSignStringHex`: ed25519 over SHA-256 of the message, hex.
#[wasm_bindgen]
pub fn host_agent_sign_string_hex(payload: String) -> Result<String, JsValue> {
    rust_executor::language_host::host_agent_sign_string_hex(payload)
        .map_err(|e| JsValue::from_str(&e))
}

/// `ad4m:host`'s `agentSign`: a raw ed25519 signature over the payload
/// bytes, as the `agent_sign` op answers it on native.
#[wasm_bindgen]
pub fn host_agent_sign(payload: Vec<u8>) -> Result<Vec<u8>, JsValue> {
    rust_executor::language_host::host_agent_sign(&payload).map_err(|e| JsValue::from_str(&e))
}

/// `ad4m:host`'s `agentOpenSealed`: `sealed_json` is the serialized
/// `SealedBox`; the answer is the opened bytes as hex.
#[wasm_bindgen]
pub fn host_agent_open_sealed(sealed_json: String) -> Result<String, JsValue> {
    rust_executor::language_host::host_agent_open_sealed(sealed_json)
        .map_err(|e| JsValue::from_str(&e))
}

/// `ad4m:host`'s `agentCreateSignedExpression`: `data_json` is the
/// expression's data as JSON; the answer is the `Expression` the main agent
/// signed, serialized — the store languages sign their metas and
/// neighbourhoods through it.
#[wasm_bindgen]
pub fn host_agent_create_signed_expression(data_json: String) -> Result<String, JsValue> {
    rust_executor::language_host::host_agent_create_signed_expression(data_json)
        .map_err(|e| JsValue::from_str(&e))
}

/// `ad4m:host`'s `hash`: the CIDv1 (`Qm…`) of `data`.
#[wasm_bindgen]
pub fn host_hash(data: String) -> String {
    rust_executor::language_host::host_hash(data)
}

/// `emitPerspectiveDiff`: a link language's received diff, routed by its
/// address to the attached perspectives. Answers without the ingest's result.
#[wasm_bindgen]
pub fn language_emit_perspective_diff(language: String, diff_json: String) -> Result<(), JsValue> {
    rust_executor::language_host::language_emit_perspective_diff(language, diff_json)
        .map_err(|e| JsValue::from_str(&e))
}

/// `emitSyncStateChange`: the link language's read of the room's sync state.
#[wasm_bindgen]
pub fn language_emit_sync_state(language: String, state: String) -> Result<(), JsValue> {
    rust_executor::language_host::language_emit_sync_state(language, state)
        .map_err(|e| JsValue::from_str(&e))
}

/// `emitTelepresenceSignal`: `recipient_did` names the one agent, or is absent
/// for a broadcast to every owner.
#[wasm_bindgen]
pub fn language_emit_telepresence_signal(
    language: String,
    payload_json: String,
    recipient_did: Option<String>,
) -> Result<(), JsValue> {
    rust_executor::language_host::language_emit_telepresence_signal(
        language,
        payload_json,
        recipient_did,
    )
    .map_err(|e| JsValue::from_str(&e))
}

/// Drops a language's registration: `isLanguageRegistered` answers `false`,
/// its call queue ends, a later registration starts fresh.
#[wasm_bindgen(js_name = unregisterLanguage)]
pub fn unregister_language(address: String) {
    rust_executor::language_host::unregister_language(&address);
}

/// Feeds one utterance of PCM Float32 little-endian samples to the open transcription
/// streams named in `stream_ids_json` (a JSON array of strings).
///
/// This is what `POST /api/v1/ai/transcription/feed` is on the native executor — the
/// binary feed `AIClient.feedTranscriptionStream` posts. There is no HTTP listener here,
/// so the page's `fetchImpl` routes that URL to this export through the Worker. Resolves
/// when every stream took the utterance; rejects with the first failure's message, as the
/// feed's error is.
#[wasm_bindgen]
pub fn transcription_feed(stream_ids_json: String, body: &[u8]) -> js_sys::Promise {
    let stream_ids: Vec<String> = match serde_json::from_str(&stream_ids_json) {
        Ok(ids) => ids,
        Err(e) => return js_sys::Promise::reject(&JsValue::from_str(&format!("stream ids: {e}"))),
    };
    let body = body.to_vec();
    wasm_bindgen_futures::future_to_promise(async move {
        rust_executor::web::ai::transcription_feed(stream_ids, &body)
            .await
            .map(|()| JsValue::from_str("true"))
            .map_err(|e| JsValue::from_str(&e))
    })
}

/// `neighbourhood.publish`/`join` on the web executor: gives `uuid` a
/// neighbourhood over the already-registered `link_language` address.
/// `creator` is the publish path: the perspective's shared links go out once
/// the language attaches.
#[wasm_bindgen]
pub fn attach_link_language(uuid: String, link_language: String, creator: bool) -> js_sys::Promise {
    wasm_bindgen_futures::future_to_promise(async move {
        boot::attach_link_language(&uuid, &link_language, creator)
            .await
            .map_err(|e| JsValue::from_str(&e))?;
        Ok(JsValue::NULL)
    })
}

/// Refused: a link language, once attached in this Worker, stays until the
/// perspective is torn down (reload the Worker to change it).
#[wasm_bindgen]
pub fn detach_link_language(uuid: String) -> js_sys::Promise {
    wasm_bindgen_futures::future_to_promise(async move {
        boot::detach_link_language(&uuid)
            .await
            .map_err(|e| JsValue::from_str(&e))?;
        Ok(JsValue::NULL)
    })
}
