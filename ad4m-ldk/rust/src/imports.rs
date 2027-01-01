//! Typed wrappers around the runtime imports the AD4M executor exposes
//! to a WASM Language module. Spec §7.
//!
//! The extern block uses `module = "ad4m:host"` so wasm-bindgen emits
//! `import { agentDid, holochainCall, ... } from "ad4m:host"` at the
//! top of the generated language bundle. The executor registers a
//! synthetic module at the `ad4m:host` specifier (see
//! `rust-executor/src/js_core/options.rs` and `host.js`) that bridges
//! the runtime-provided globals to the canonical camelCase API surface.
//!
//! Every import that calls a host operation which can fail is declared
//! `catch` and returns `Result<_, JsValue>`. A JS exception that crosses
//! into WASM unwinds the module without running Rust destructors, so the
//! call never releases the language's instance lock and every later call
//! waits forever. `?` turns the error into a `LanguageError`.

use wasm_bindgen::prelude::*;

#[wasm_bindgen(module = "ad4m:host")]
extern "C" {
    // ----- Agent (spec §7.1) -----
    // Every agent import takes the call's `CallAgent` token as its last
    // argument: wasm-bindgen-futures does not restore each task's V8 async
    // context, so the ambient token an exported future resumes under may be
    // another call's. `agent.rs` keeps the caller's token in a thread-local
    // for these wrappers to pass explicitly. A host that predates the
    // argument ignores it and answers as the ambient call agent — extra
    // arguments are the one ABI change an older host absorbs without
    // breaking, unlike a new named import that would fail to link.
    #[wasm_bindgen(js_name = "agentDid", catch)]
    fn agent_did_with(call: JsValue) -> Result<String, JsValue>;
    #[wasm_bindgen(js_name = "agentSigningKeyId", catch)]
    fn agent_signing_key_id_with(call: JsValue) -> Result<String, JsValue>;
    #[wasm_bindgen(js_name = "agentSign", catch)]
    fn agent_sign_with(payload: &[u8], call: JsValue) -> Result<Vec<u8>, JsValue>;
    #[wasm_bindgen(js_name = "agentSignStringHex", catch)]
    fn agent_sign_string_hex_with(payload: &str, call: JsValue) -> Result<String, JsValue>;
    /// Opens a box sealed to the calling agent; returns the plaintext as hex.
    /// Fails for a box sealed to any other DID.
    #[wasm_bindgen(js_name = "agentOpenSealed", catch)]
    fn agent_open_sealed_with(sealed: JsValue, call: JsValue) -> Result<String, JsValue>;
    #[wasm_bindgen(js_name = "agentCreateSignedExpression", catch)]
    fn agent_create_signed_expression_with(
        data: JsValue,
        call: JsValue,
    ) -> Result<JsValue, JsValue>;

    // ----- Holochain (spec §7.2) -----
    // These JS-side imports return Promises — `registerDNAs` installs an
    // app via the HOLOCHAIN_SERVICE ops which are async, and `call`
    // forwards to `callZomeFunction` which is likewise async. Declaring
    // them as plain sync `-> JsValue` returns handed the raw Promise
    // object through to Rust callers, who then could not await it
    // without manual JsFuture::from(promise) gymnastics — and most
    // language authors would silently receive a `Promise { <pending> }`
    // payload instead of the actual result. Use `async fn` so
    // wasm-bindgen emits the JsFuture conversion automatically and the
    // Rust caller just writes `.await`.
    #[wasm_bindgen(js_name = "holochainRegisterDnas", catch)]
    pub async fn holochain_register_dnas(dnas: JsValue) -> Result<JsValue, JsValue>;
    #[wasm_bindgen(js_name = "holochainCall", catch)]
    pub async fn holochain_call(
        dna_nick: &str,
        zome: &str,
        fn_name: &str,
        params: JsValue,
    ) -> Result<JsValue, JsValue>;

    // ----- Runtime utilities (spec §7.7) -----
    // Canonical AD4M content-address hash: SHA-256 multihash in a CIDv1
    // (raw codec), base32-lower multibase — a "bafk…" string. The
    // deterministic address function used by every content-addressed
    // Language. (Legacy "Qmz…" addresses were `ad4m-legacy-hash-v0`.)
    #[wasm_bindgen(js_name = "hash", catch)]
    pub fn hash(data: &str) -> Result<String, JsValue>;

    // ----- HTTP fetch (spec §7.2b) -----
    // Thin wrapper around Deno's native fetch(). `headers_json` is a JSON
    // string of `{ "Header": "Value", ... }` (empty string for no
    // headers), `body` is a raw request body string (empty for GET/HEAD).
    // Returns `{ status: number, body: string }` — the caller decides
    // how to handle non-2xx status codes. Only rejects on network-level
    // failures (DNS, connection refused, etc.), when the call, body
    // included, takes longer than 10 s (the error names the URL), and when
    // the reply body passes the host's limit (32 MiB; the error's `code` is
    // "too-large", see `http_fetch_too_large`).
    #[wasm_bindgen(js_name = "httpFetch", catch)]
    pub async fn http_fetch(
        url: &str,
        method: &str,
        headers_json: &str,
        body: &str,
    ) -> Result<JsValue, JsValue>;
    // `http_fetch` with a lower limit on the reply body: the host reads the
    // body as a stream and refuses it ("too-large") as soon as it passes
    // `max_bytes` (or the host's own limit, whichever is lower). A host
    // older than the limit ignores `max_bytes`, so a caller still checks the
    // length of what it gets.
    #[wasm_bindgen(js_name = "httpFetch", catch)]
    pub async fn http_fetch_capped(
        url: &str,
        method: &str,
        headers_json: &str,
        body: &str,
        max_bytes: f64,
    ) -> Result<JsValue, JsValue>;

    // ----- Language context (spec §7.3) -----
    #[wasm_bindgen(js_name = "languageAddress")]
    pub fn language_address() -> String;
    #[wasm_bindgen(js_name = "languageSettings")]
    pub fn language_settings() -> String;
    #[wasm_bindgen(js_name = "languageStorageDirectory")]
    pub fn language_storage_directory() -> String;

    // ----- Storage KV -- CORE (spec §7.4) -----
    #[wasm_bindgen(js_name = "storageGet", catch)]
    pub fn storage_get(key: &str) -> Result<JsValue, JsValue>;
    #[wasm_bindgen(js_name = "storagePut", catch)]
    pub fn storage_put(key: &str, value: &str) -> Result<(), JsValue>;
    #[wasm_bindgen(js_name = "storageDelete", catch)]
    pub fn storage_delete(key: &str) -> Result<(), JsValue>;
    #[wasm_bindgen(js_name = "storageListKeys", catch)]
    pub fn storage_list_keys(prefix: Option<String>) -> Result<Vec<JsValue>, JsValue>;

    // ----- Storage File I/O -- OPTIONAL EXTENSION (spec §7.6) -----
    // Raw read/write access to a filesystem-like storage layer.
    // `catch` because the JS wrapper throws on runtimes that don't
    // install the extension -- Rust callers get Err(JsValue) instead
    // of a panic. Prefer the KV API above unless you specifically
    // need filesystem-like semantics.
    #[wasm_bindgen(js_name = "readStorageFile", catch)]
    pub fn read_storage_file(path: &str) -> Result<String, JsValue>;
    #[wasm_bindgen(js_name = "writeStorageFile", catch)]
    pub fn write_storage_file(path: &str, content: &str) -> Result<(), JsValue>;

    // ----- Event emission (spec §7.5) -----
    #[wasm_bindgen(js_name = "emitPerspectiveDiff")]
    pub fn emit_perspective_diff(diff: JsValue);
    #[wasm_bindgen(js_name = "emitSyncStateChange")]
    pub fn emit_sync_state_change(state: &str);
    #[wasm_bindgen(js_name = "emitTelepresenceSignal")]
    pub fn emit_telepresence_signal(payload: JsValue, recipient_did: Option<String>);
    #[wasm_bindgen(js_name = "emitSignal")]
    pub fn emit_signal(data: JsValue);
}

// ---------------------------------------------------------------------------
// Agent imports — thin wrappers that pass the call's agent token through.
// `agent::current_arg()` is the token `agent::export_future` installed for
// the polling call, `undefined` outside an export poll (a sync export's
// whole body runs at entry, so the ambient context is then the call's own).
// ---------------------------------------------------------------------------

/// The DID of the agent the current call acts as.
pub fn agent_did() -> Result<String, JsValue> {
    agent_did_with(crate::agent::current_arg())
}

/// The signing key id of the agent the current call acts as.
pub fn agent_signing_key_id() -> Result<String, JsValue> {
    agent_signing_key_id_with(crate::agent::current_arg())
}

/// Sign `payload` as the agent the current call acts as.
pub fn agent_sign(payload: &[u8]) -> Result<Vec<u8>, JsValue> {
    agent_sign_with(payload, crate::agent::current_arg())
}

/// Sign `payload` as the agent the current call acts as; hex output.
pub fn agent_sign_string_hex(payload: &str) -> Result<String, JsValue> {
    agent_sign_string_hex_with(payload, crate::agent::current_arg())
}

/// Opens a box sealed to the calling agent; returns the plaintext as hex.
/// Fails for a box sealed to any other DID.
pub fn agent_open_sealed(sealed: JsValue) -> Result<String, JsValue> {
    agent_open_sealed_with(sealed, crate::agent::current_arg())
}

/// Create a signed expression as the agent the current call acts as.
pub fn agent_create_signed_expression(data: JsValue) -> Result<JsValue, JsValue> {
    agent_create_signed_expression_with(data, crate::agent::current_arg())
}

// ---------------------------------------------------------------------------
// Safe typed wrappers around the JsValue-shaped emit imports.
//
// `serde_wasm_bindgen::to_value` defaults to serializing Rust maps and
// `serde_json::Value::Object` as JS `Map` objects. The runtime dispatcher
// then runs `JSON.stringify(...)` on the result and gets `"{}"` because
// `Map` is not enumerable as own properties — every structured payload is
// silently lost.
//
// All cross-boundary serialization in this crate goes through `__serde::to_js`
// which sets `serialize_maps_as_objects(true)`. Expose typed wrappers for
// the emit imports so language authors don't have to know this detail and
// can't accidentally pass a `serde_wasm_bindgen::to_value` JsValue.
// ---------------------------------------------------------------------------

use serde::Serialize;

/// Emit a perspective diff. Type-safe wrapper around `emit_perspective_diff`.
/// Serializes the diff via the maps-as-objects serializer so the runtime
/// dispatcher actually receives the diff data instead of an empty object.
pub fn emit_perspective_diff_typed<T: Serialize + ?Sized>(diff: &T) {
    if let Ok(v) = crate::__serde::to_js(diff) {
        emit_perspective_diff(v);
    }
}

/// Emit a telepresence signal. Type-safe wrapper around
/// `emit_telepresence_signal` — see `emit_perspective_diff_typed` for the
/// reason this exists.
pub fn emit_telepresence_signal_typed<T: Serialize + ?Sized>(
    payload: &T,
    recipient_did: Option<String>,
) {
    if let Ok(v) = crate::__serde::to_js(payload) {
        emit_telepresence_signal(v, recipient_did);
    }
}

/// Emit an arbitrary signal. Type-safe wrapper around `emit_signal`.
pub fn emit_signal_typed<T: Serialize + ?Sized>(data: &T) {
    if let Ok(v) = crate::__serde::to_js(data) {
        emit_signal(v);
    }
}

/// Report a token transfer (new, or a change of state) to the executor as
/// the `token-transfer` language signal (section 5.9 of
/// `docs-src/language-interface-spec.md`).
pub fn emit_token_transfer(transfer: &crate::token::TokenTransfer) {
    emit_signal_typed(&crate::token::TokenTransferSignal::new(transfer.clone()));
}

// ---------------------------------------------------------------------------
// Typed wrappers for the remaining JsValue-shaped imports.
//
// Same reason as above: language authors must route every cross-boundary
// Serialize through `__serde::to_js` so maps serialize as objects. These
// wrappers cover the rest of the §7 surface that still takes raw JsValue.
// ---------------------------------------------------------------------------

/// Register DNAs with the Holochain delegate. Type-safe wrapper around
/// `holochain_register_dnas`. Returns the resulting AppInfo list as a
/// JsValue (callers typically deserialize it via `__serde::from_js`).
/// Async because the underlying JS import is a Promise.
pub async fn holochain_register_dnas_typed<T: Serialize + ?Sized>(
    dnas: &T,
) -> Result<JsValue, JsValue> {
    let v = crate::__serde::to_js(dnas).map_err(|e| JsValue::from_str(&e.to_string()))?;
    holochain_register_dnas(v).await
}

/// Call a zome function. Type-safe wrapper around `holochain_call` — only
/// the params payload needs the maps-as-objects serializer; the three
/// identifier strings go through unchanged. Async because the underlying
/// JS import is a Promise.
pub async fn holochain_call_typed<T: Serialize + ?Sized>(
    dna_nick: &str,
    zome: &str,
    fn_name: &str,
    params: &T,
) -> Result<JsValue, JsValue> {
    let v = crate::__serde::to_js(params).map_err(|e| JsValue::from_str(&e.to_string()))?;
    holochain_call(dna_nick, zome, fn_name, v).await
}

/// Create a signed expression. Type-safe wrapper around
/// `agent_create_signed_expression` — ensures the wrapped data crosses
/// the boundary as a plain object, not a Map.
pub fn agent_create_signed_expression_typed<T: Serialize + ?Sized>(
    data: &T,
) -> crate::errors::LanguageResult<JsValue> {
    Ok(agent_create_signed_expression(crate::__serde::to_js(
        data,
    )?)?)
}

/// Response from `http_fetch_typed`.
pub struct HttpFetchResponse {
    pub status: u16,
    pub body: String,
}

impl HttpFetchResponse {
    /// Returns `true` when the status code falls in the 200–299 range.
    pub fn ok(&self) -> bool {
        (200..300).contains(&self.status)
    }
}

/// Typed wrapper around `http_fetch` — extracts `{ status, body }` from
/// the JS response object. Only returns `Err` on network-level failures
/// and the host's 10 s timeout;
/// HTTP error codes (4xx, 5xx) appear in the `Ok` variant's `status` field.
pub async fn http_fetch_typed(
    url: &str,
    method: &str,
    headers_json: &str,
    body: &str,
) -> Result<HttpFetchResponse, JsValue> {
    let v = http_fetch(url, method, headers_json, body).await?;
    Ok(fetch_response(&v))
}

/// [`http_fetch_typed`] over [`http_fetch_capped`]: the host refuses a reply body past
/// `max_bytes` before reading it all ([`http_fetch_too_large`] tells that refusal apart).
pub async fn http_fetch_typed_capped(
    url: &str,
    method: &str,
    headers_json: &str,
    body: &str,
    max_bytes: usize,
) -> Result<HttpFetchResponse, JsValue> {
    let v = http_fetch_capped(url, method, headers_json, body, max_bytes as f64).await?;
    Ok(fetch_response(&v))
}

/// True when `err`, from `http_fetch` or `http_fetch_capped`, is the host's refusal of a reply
/// body over its limit (an error whose `code` is `"too-large"`).
pub fn http_fetch_too_large(err: &JsValue) -> bool {
    js_sys::Reflect::get(err, &JsValue::from_str("code"))
        .ok()
        .and_then(|code| code.as_string())
        .is_some_and(|code| code == "too-large")
}

fn fetch_response(v: &JsValue) -> HttpFetchResponse {
    let status = js_sys::Reflect::get(v, &JsValue::from_str("status"))
        .ok()
        .and_then(|s| s.as_f64())
        .unwrap_or(0.0) as u16;
    let resp_body = js_sys::Reflect::get(v, &JsValue::from_str("body"))
        .ok()
        .and_then(|b| b.as_string())
        .unwrap_or_default();
    HttpFetchResponse {
        status,
        body: resp_body,
    }
}

/// POST a JSON-serializable body to `url` and return the response body as
/// a String. Sets `Content-Type: application/json` automatically. Returns
/// `Err` on non-2xx status codes or network failures.
pub async fn http_post_json<T: Serialize + ?Sized>(url: &str, body: &T) -> Result<String, JsValue> {
    let body_s = serde_json::to_string(body)
        .map_err(|e| JsValue::from_str(&format!("http_post_json serialize: {}", e)))?;
    let headers = "{\"Content-Type\":\"application/json\"}";
    let resp = http_fetch_typed(url, "POST", headers, &body_s).await?;
    if !resp.ok() {
        return Err(JsValue::from_str(&format!(
            "http_post_json POST {} -> {}: {}",
            url, resp.status, resp.body
        )));
    }
    Ok(resp.body)
}

/// GET `url` and return the response body as a String. Returns `Err` on
/// non-2xx status codes or network failures.
pub async fn http_get(url: &str) -> Result<String, JsValue> {
    let resp = http_fetch_typed(url, "GET", "", "").await?;
    if !resp.ok() {
        return Err(JsValue::from_str(&format!(
            "http_get GET {} -> {}: {}",
            url, resp.status, resp.body
        )));
    }
    Ok(resp.body)
}
