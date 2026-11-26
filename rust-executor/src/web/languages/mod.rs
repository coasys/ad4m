//! The language host channel: typed language/export/args calls to the page's
//! language host, answered one at a time on the JS event loop.
//!
//! The web executor has no language runtime. A language lives on the JS side
//! (an object with flat exports); this channel is the bridge. The core's half
//! is a request queue plus the registry of the addresses the host serves; the
//! host's half is one `js_sys::Function` the owner task calls once per
//! request. JS values stay out of the core's structs: the host function lives
//! in the spawned owner task, and `crate::languages` (`LanguageController`,
//! `Language`) only ever sees the queue's sender.
//!
//! A request is `(language, export, args)`: the export names a flat export
//! (`Capability::export_name`), never a script — nothing here evaluates a
//! Rust-built JavaScript string.

use std::cell::RefCell;
use std::collections::HashSet;

use futures::channel::{mpsc, oneshot};
use futures::StreamExt;
use serde_json::Value as JsonValue;
use wasm_bindgen::prelude::*;
use wasm_bindgen_futures::JsFuture;

use crate::languages::capability::{self, Capability};
use crate::languages::error::LanguageError;

pub mod language;

/// One call the host serves: the language's address, the flat export to call,
/// and the export's arguments as JSON values.
struct HostRequest {
    language: String,
    export: &'static str,
    args: Vec<JsonValue>,
    reply: oneshot::Sender<Result<JsonValue, String>>,
}

thread_local! {
    /// The request end of the channel, once a host is registered.
    static HOST_REQUESTS: RefCell<Option<mpsc::UnboundedSender<HostRequest>>> =
        const { RefCell::new(None) };

    /// The addresses the host serves: `register_language` inserts;
    /// `is_registered`, `is_language_loaded` and `language_by_address` read.
    static REGISTERED: RefCell<HashSet<String>> = RefCell::new(HashSet::new());
}

/// Registers the page's language host: `call(language, export, argsJson)` must
/// resolve to a JSON string with the export's result (`"null"` for none) or
/// reject with the call's error. The owner task spawned here owns `call` and
/// serves requests in send order, one at a time, as a native language runtime
/// serves its calls. Registers once; a second registration is an error.
pub fn register_language_host(call: js_sys::Function) -> Result<(), String> {
    HOST_REQUESTS.with(|slot| {
        if slot.borrow().is_some() {
            return Err("a language host is already registered".to_string());
        }
        let (tx, mut requests) = mpsc::unbounded::<HostRequest>();
        wasm_bindgen_futures::spawn_local(async move {
            while let Some(request) = requests.next().await {
                let answer = serve(&call, &request).await;
                // A caller that dropped its receiver still got one full serve:
                // the request completed exactly once either way.
                let _ = request.reply.send(answer);
            }
        });
        *slot.borrow_mut() = Some(tx);
        Ok(())
    })
}

/// Whether the channel has a host (`register_language_host` ran).
pub fn host_registered() -> bool {
    HOST_REQUESTS.with(|slot| slot.borrow().is_some())
}

/// Registers one language with its capability set, as the host reported it.
/// The address then answers `is_registered`, `is_language_loaded` and
/// `language_by_address`, and its exports take calls through the channel.
/// Install-by-address stays unavailable: this is the only way a language
/// arrives in this slice.
pub fn register_language(address: &str, capabilities: HashSet<Capability>) {
    capability::register_capabilities(address, capabilities);
    REGISTERED.with(|set| set.borrow_mut().insert(address.to_string()));
}

/// `register_language` with a call deadline other than the standard one (the
/// tests' short one; a deadline test does not wait a minute). The per-language
/// queues the deadline applies to land with the fix; until then the language
/// shares the one queue and the parameter does nothing.
pub fn register_language_with_deadline(
    address: &str,
    capabilities: HashSet<Capability>,
    _deadline: std::time::Duration,
) {
    register_language(address, capabilities);
}

/// `register_language` from the JS side: `exports` are flat export names
/// (`Capability::export_name`); an unknown name is an error, not a capability.
pub fn register_language_exports(address: &str, exports: Vec<String>) -> Result<(), String> {
    let mut capabilities = HashSet::new();
    for export in exports {
        match Capability::ALL
            .iter()
            .find(|cap| cap.export_name() == export)
        {
            Some(cap) => {
                capabilities.insert(*cap);
            }
            None => return Err(format!("unknown language export {export:?}")),
        }
    }
    register_language(address, capabilities);
    Ok(())
}

/// Whether `address` is a language the host serves. Synchronous: a language
/// callback may re-enter it while its own request is in flight.
pub fn is_registered(address: &str) -> bool {
    REGISTERED.with(|set| set.borrow().contains(address))
}

/// Sends one typed request and waits for its answer, outside every lock: the
/// thread-local slot is borrowed only for the send, and the reply oneshot is
/// awaited with nothing held, so the language may re-enter a synchronous host
/// function while its call is in flight.
pub async fn call(
    language: &str,
    export: &'static str,
    args: Vec<JsonValue>,
) -> Result<JsonValue, LanguageError> {
    let (reply, answer) = oneshot::channel();
    let sent = HOST_REQUESTS.with(|slot| {
        slot.borrow().as_ref().map(|requests| {
            requests.unbounded_send(HostRequest {
                language: language.to_string(),
                export,
                args,
                reply,
            })
        })
    });
    match sent {
        Some(Ok(())) => {}
        _ => return Err(unavailable(language)),
    }
    let answer = answer.await.map_err(|_| unavailable(language))?;
    answer.map_err(|message| LanguageError::RuntimeError {
        address: language.to_string(),
        message,
    })
}

/// The error a call gets with no host to serve it, and any `crate::languages`
/// answer that stays "not available" in this slice.
pub(crate) fn unavailable(address: &str) -> LanguageError {
    LanguageError::RuntimeError {
        address: address.to_string(),
        message: crate::web::stubs::NotAvailable("the language runtime").to_string(),
    }
}

/// One request through the host: `call` invoked once, its answer sent once.
async fn serve(call: &js_sys::Function, request: &HostRequest) -> Result<JsonValue, String> {
    let args = serde_json::to_string(&request.args).map_err(|e| e.to_string())?;
    let promise = call
        .call3(
            &JsValue::NULL,
            &JsValue::from_str(&request.language),
            &JsValue::from_str(request.export),
            &JsValue::from_str(&args),
        )
        .map_err(describe_error)?;
    let promise: js_sys::Promise = promise
        .dyn_into()
        .map_err(|_| "the language host did not answer a Promise".to_string())?;
    let value = JsFuture::from(promise).await.map_err(describe_error)?;
    let text = value
        .as_string()
        .ok_or_else(|| "the language host did not answer a string".to_string())?;
    serde_json::from_str(&text).map_err(|e| format!("the language host answered invalid JSON: {e}"))
}

fn describe_error(error: JsValue) -> String {
    if let Some(js_error) = error.dyn_ref::<js_sys::Error>() {
        js_error.message().into()
    } else if let Some(text) = error.as_string() {
        text
    } else {
        format!("{error:?}")
    }
}
