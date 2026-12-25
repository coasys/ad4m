//! The language host channel: typed language/export/args calls to the page's
//! language host, answered one language at a time on the JS event loop.
//!
//! The web executor has no language runtime. A language lives on the JS side
//! (an object with flat exports); this channel is the bridge. The core's half
//! is one request queue per language address plus the registry of the
//! addresses the host serves; the host's half is one `js_sys::Function` each
//! request's serve task calls once. JS values stay out of the
//! core's structs: the host function lives in the spawned owner tasks, and
//! `crate::languages` (`LanguageController`, `Language`) only ever sees its
//! queue's sender.
//!
//! A request is `(language, export, args)`: the export names a flat export
//! (`Capability::export_name`), never a script — nothing here evaluates a
//! Rust-built JavaScript string.
//!
//! Each language's calls are served as a native language runtime serves them:
//! ordered calls one at a time in send order, concurrent calls
//! (`CallKind::Concurrent`, the same exports native marks) beside the ordered
//! call and each other up to `MAX_CONCURRENT_CALLS` — so a store fetch or an
//! expression read does not wait behind the installs and calls ahead of it.
//! A call that never returns blocks only its own language. Once the running
//! ordered call has run for `LANGUAGE_CALL_DEADLINE` its own caller gets the
//! unanswered error (the promise still runs to its end — it cannot be
//! interrupted — and keeps the language's place until it settles), a queued
//! caller gets an error, a new ordered call fails at once instead of being
//! queued, a concurrent call that has not started by its deadline gets an
//! error, and a request whose caller has gone is never started — the
//! semantics of `languages::language_runtime_handle`, but for a host whose
//! calls are JS promises rather than isolate calls.

use std::cell::{Cell, RefCell};
use std::collections::{HashMap, HashSet};
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use futures::channel::{mpsc, oneshot};
use futures::StreamExt;
use serde_json::Value as JsonValue;
use tokio::sync::Notify;
use wasm_bindgen::prelude::*;
use wasm_bindgen_futures::JsFuture;

use crate::languages::capability::{self, Capability};
use crate::languages::error::LanguageError;
use crate::rt::time::{sleep_until, TimerInstant};

pub mod install;
pub mod language;

/// How long the host's call into a language may run before the calls behind it
/// stop waiting for it: native's `LANGUAGE_CALL_DEADLINE`
/// (languages/language_runtime_handle.rs), for the same reason.
///
/// A language serves its calls one at a time, and nothing interrupts a call
/// once it runs: a call that never returns blocks every later call to it. Once
/// the running call has run for the deadline, a caller whose call is still
/// queued gets an error, and a new call fails at once instead of being queued.
/// The owner task never starts a call whose caller has gone, so a caller that
/// got the error can retry without doing the work twice. The running call's
/// own caller gets the unanswered error at the deadline too — native waits it
/// out, but the web host is a JS promise that may never settle, and a caller
/// waiting on one would see silence forever: the bound is on the caller's
/// wait, never on the call, which runs to its end holding the language's
/// place.
pub(crate) const LANGUAGE_CALL_DEADLINE: Duration = Duration::from_secs(60);

/// Ids for `HostRequest::id`.
static NEXT_REQUEST_ID: AtomicU64 = AtomicU64::new(0);

/// Whether a call holds its place in the language's send order or runs beside
/// the others: native's `CallKind` (languages/language_runtime.rs).
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum CallKind {
    /// One at a time, in send order — a commit, a sync read, a create, a
    /// settings write: the language's own state changes across its awaits.
    Ordered,
    /// Starts as it arrives and runs beside the ordered call and other
    /// concurrent calls, up to `MAX_CONCURRENT_CALLS` in flight — a read
    /// that changes no state a later call depends on and needs no place in
    /// the send order, or a message whose order the protocol tolerates
    /// (telepresence signals).
    Concurrent,
}

/// The calls one language may serve at once beside its ordered call:
/// native's `MAX_CONCURRENT_CALLS` (languages/language_runtime.rs). `pub` so a
/// link-test fills exactly the lane instead of guessing a number.
pub const MAX_CONCURRENT_CALLS: usize = 16;

/// What a served call answered: the JSON result, or `undefined` — which the
/// host marks (its answer is `{"ok": <result>, "undefined": <bool>}`, so an
/// `undefined` result is not `null` on the wire) for the caller that judges
/// it: the identity backend, for which an `undefined` answer from an export
/// whose contract knows none is `read_answer`'s `Invalid` on native, never a
/// missing value. `call` and `call_concurrent` read it as `null`, the answer
/// the channel has always given.
pub enum CallAnswer {
    Value(JsonValue),
    Undefined,
}

impl CallAnswer {
    /// The result with `undefined` read as `null` — every caller but the
    /// identity reads an `undefined` answer as the absence of a value.
    fn into_value(self) -> JsonValue {
        match self {
            CallAnswer::Value(value) => value,
            CallAnswer::Undefined => JsonValue::Null,
        }
    }
}

/// The concurrent calls in flight on one language, and the wake a finished
/// one gives a waiter for its slot.
struct ConcurrentCalls {
    in_flight: AtomicUsize,
    free: Notify,
}

/// One call the host serves: the flat export to call, its arguments as JSON
/// values, when it was sent (a concurrent call's deadline runs from then),
/// and the caller's answer channel.
struct HostRequest {
    id: u64,
    kind: CallKind,
    export: &'static str,
    args: Vec<JsonValue>,
    sent_at: TimerInstant,
    reply: oneshot::Sender<Result<CallAnswer, String>>,
}

/// The call a language's owner task is running: its request id and when it
/// started. The callers queued behind it give up once it has run for the
/// language's deadline. The shape of native's `RunningRequest`
/// (languages/language_runtime.rs), so a caller may hold it across an await.
type RunningCall = Arc<Mutex<Option<(u64, TimerInstant)>>>;

/// What `call` holds across its await: the running-call record it watches and
/// the deadline, all `Send` — the callers' futures go into `Send` task sets
/// (`perspective_instance`'s query futures). The sender sent already; the
/// receiver and the host function stay on the owner task's side. `closed`
/// and `closed_wake` are this queue's generation's end: `unregister_language`
/// sets them so a still-queued caller errors at once instead of waiting for
/// a request the old owner must never serve.
struct CallSide {
    running: RunningCall,
    deadline: Duration,
    closed: Arc<AtomicBool>,
    closed_wake: Arc<Notify>,
}

/// One language's queue: the owner task takes requests off `receiver` in send
/// order and hands each to its own serve task (ordered calls chain on the
/// one before them and keep `running`); the callers keep `requests`. `deadline` is
/// `LANGUAGE_CALL_DEADLINE` but for a test's language. `closed`/`closed_wake`
/// end this generation on `unregister_language`: a re-register starts a new
/// queue with its own, so the old owner's drain never reaches it.
struct LanguageQueue {
    requests: mpsc::UnboundedSender<HostRequest>,
    receiver: RefCell<Option<mpsc::UnboundedReceiver<HostRequest>>>,
    running: RunningCall,
    /// The concurrent calls in flight, shared with each concurrent request's
    /// own serve task.
    concurrent: Arc<ConcurrentCalls>,
    deadline: Duration,
    closed: Arc<AtomicBool>,
    closed_wake: Arc<Notify>,
    /// Requests admitted onto `requests` so far. A call the pre-enqueue busy
    /// check refuses never counts, so a test can tell "was queued, then the
    /// deadline hit" from "failed the busy check on arrival" — the two read
    /// the same otherwise.
    enqueued: Cell<u64>,
}

impl LanguageQueue {
    /// The caller side of this queue, for `call` to take out of the map.
    fn call_side(&self) -> CallSide {
        CallSide {
            running: self.running.clone(),
            deadline: self.deadline,
            closed: self.closed.clone(),
            closed_wake: self.closed_wake.clone(),
        }
    }
}

thread_local! {
    /// The page's host function, once `register_language_host` ran. It lives
    /// here, not in a core type: only the owner tasks call it.
    static HOST_CALL: RefCell<Option<js_sys::Function>> = const { RefCell::new(None) };

    /// The request queue of each registered language address.
    static QUEUES: RefCell<HashMap<String, LanguageQueue>> =
        RefCell::new(HashMap::new());

    /// The addresses the host serves: `register_language` inserts;
    /// `is_registered`, `is_language_loaded` and `language_by_address` read.
    static REGISTERED: RefCell<HashSet<String>> = RefCell::new(HashSet::new());

    /// The page's language loader, once `register_language_loader` ran:
    /// install-by-address hands it a verified bundle's source.
    static HOST_LOADER: RefCell<Option<js_sys::Function>> = const { RefCell::new(None) };

    /// The name each language's module declared (`export const name`), by
    /// address — `LanguageController::get_language_name`'s cache.
    static NAMES: RefCell<HashMap<String, String>> = RefCell::new(HashMap::new());
}

/// Registers the page's language host: `call(language, export, argsJson)` must
/// resolve to a JSON string with the export's result (`"null"` for none) or
/// reject with the call's error. Each registered language's owner task calls
/// it for that language's ordered requests, one at a time and in send order,
/// while concurrent requests run beside them — as a native language runtime
/// serves its calls. Registers once; a second registration is an error.
pub fn register_language_host(call: js_sys::Function) -> Result<(), String> {
    HOST_CALL.with(|slot| {
        if slot.borrow().is_some() {
            return Err("a language host is already registered".to_string());
        }
        *slot.borrow_mut() = Some(call);
        Ok(())
    })?;
    // Languages registered before the host get their owner task now.
    let addresses: Vec<String> = QUEUES.with(|queues| queues.borrow().keys().cloned().collect());
    for address in addresses {
        maybe_spawn_owner(&address);
    }
    Ok(())
}

/// Whether the channel has a host (`register_language_host` ran).
pub fn host_registered() -> bool {
    HOST_CALL.with(|slot| slot.borrow().is_some())
}

/// Registers the page's language loader: `load(address, source, settingsJson)`
/// must import `source`, register the module's exports with the language host
/// under `address`, run its `init` and resolve (the resolved value is ignored),
/// or reject with the load's error. Install-by-address calls it only for a
/// bundle that already verified — the address's hash and, for a user-named
/// address, the meta's proof and author. Registers once; a second registration
/// is an error.
pub fn register_language_loader(call: js_sys::Function) -> Result<(), String> {
    HOST_LOADER.with(|slot| {
        if slot.borrow().is_some() {
            return Err("a language loader is already registered".to_string());
        }
        *slot.borrow_mut() = Some(call);
        Ok(())
    })
}

/// Whether the channel has a loader (`register_language_loader` ran).
pub fn loader_registered() -> bool {
    HOST_LOADER.with(|slot| slot.borrow().is_some())
}

/// One verified bundle through the page's loader: resolves when the bundle is
/// imported, registered and initialized. A rejection is the load's error; a
/// missing loader is "the install path is not wired".
pub(crate) async fn call_language_loader(
    address: &str,
    source: &str,
    settings_json: &str,
) -> Result<(), String> {
    let call = HOST_LOADER
        .with(|slot| slot.borrow().clone())
        .ok_or_else(|| {
            "no language loader is registered: the page's install path is not wired".to_string()
        })?;
    let promise = call
        .call3(
            &JsValue::NULL,
            &JsValue::from_str(address),
            &JsValue::from_str(source),
            &JsValue::from_str(settings_json),
        )
        .map_err(describe_error)?;
    let promise: js_sys::Promise = promise
        .dyn_into()
        .map_err(|_| "the language loader did not answer a Promise".to_string())?;
    JsFuture::from(promise).await.map_err(describe_error)?;
    Ok(())
}

/// Registers one language with its capability set, as the host reported it.
/// The address then answers `is_registered`, `is_language_loaded` and
/// `language_by_address`, and its exports take calls through its own queue
/// with `LANGUAGE_CALL_DEADLINE`. Every way a language arrives ends here: a
/// `localLanguage.load`, or install-by-address handing the verified bundle
/// to the page's loader (`call_language_loader`), which registers its
/// exports before its `init` runs.
pub fn register_language(address: &str, capabilities: HashSet<Capability>) {
    register_language_with_deadline(address, capabilities, LANGUAGE_CALL_DEADLINE);
}

/// `register_language` with a call deadline other than
/// `LANGUAGE_CALL_DEADLINE` (a test's short one; a deadline test does not wait
/// a minute). Registering the same address again keeps the first queue and
/// its deadline.
pub fn register_language_with_deadline(
    address: &str,
    capabilities: HashSet<Capability>,
    deadline: Duration,
) {
    capability::register_capabilities(address, capabilities);
    REGISTERED.with(|set| set.borrow_mut().insert(address.to_string()));
    QUEUES.with(|queues| {
        queues
            .borrow_mut()
            .entry(address.to_string())
            .or_insert_with(|| {
                let (tx, rx) = mpsc::unbounded();
                LanguageQueue {
                    requests: tx,
                    receiver: RefCell::new(Some(rx)),
                    running: Arc::new(Mutex::new(None)),
                    concurrent: Arc::new(ConcurrentCalls {
                        in_flight: AtomicUsize::new(0),
                        free: Notify::new(),
                    }),
                    deadline,
                    closed: Arc::new(AtomicBool::new(false)),
                    closed_wake: Arc::new(Notify::new()),
                    enqueued: Cell::new(0),
                }
            });
    });
    maybe_spawn_owner(address);
}

/// The capabilities the JS host's dispatch table serves
/// (web-executor/js/language-host.ts `EXPORTS`): the 17 flat exports it can
/// actually call. `handleHolochainSignal` and the other identity/token exports
/// are real capabilities but the web host has no dispatch case for them;
/// registering them would claim a capability that can never be invoked.
const DISPATCHED: [Capability; 17] = [
    Capability::ExpressionGet,
    Capability::ExpressionCreate,
    Capability::LanguageGetSource,
    Capability::PerspectiveCommit,
    Capability::PerspectiveSync,
    Capability::PerspectiveRender,
    Capability::PerspectiveCurrentRevision,
    Capability::PerspectiveMissing,
    Capability::PerspectiveQuery,
    Capability::PeersLocal,
    Capability::PeersRemote,
    Capability::TelepresenceSetStatus,
    Capability::TelepresenceGetAgents,
    Capability::TelepresenceSendSignal,
    Capability::TelepresenceSendBroadcast,
    Capability::IdentityLog,
    Capability::IdentityKeyOwner,
];

/// `register_language` from the JS side: `exports` are flat export names the
/// TS host can dispatch (`Capability::export_name`). A real capability the
/// web host does not dispatch, or an unknown name, is an error — the language
/// is not registered.
pub fn register_language_exports(address: &str, exports: Vec<String>) -> Result<(), String> {
    let mut capabilities = HashSet::new();
    for export in exports {
        match DISPATCHED.iter().find(|cap| cap.export_name() == export) {
            Some(cap) => {
                capabilities.insert(*cap);
            }
            None if Capability::ALL
                .iter()
                .any(|cap| cap.export_name() == export) =>
            {
                return Err(format!(
                    "the web language host does not serve export {export:?}"
                ));
            }
            None => return Err(format!("unknown language export {export:?}")),
        }
    }
    register_language(address, capabilities);
    Ok(())
}

/// `register_language_exports` plus the name the bundle's module declared:
/// `languageHost.register` passes `module.name`, which fills
/// `get_language_name` until an install's meta name overrides it.
pub fn register_language_exports_named(
    address: &str,
    exports: Vec<String>,
    name: Option<String>,
) -> Result<(), String> {
    register_language_exports(address, exports)?;
    if let Some(name) = name.filter(|name| !name.is_empty()) {
        set_language_name(address, &name);
    }
    Ok(())
}

/// The cached name of a language, as `get_language_name` answers it.
pub fn language_name(address: &str) -> Option<String> {
    NAMES.with(|names| names.borrow().get(address).cloned())
}

/// Sets a language's cached name (the meta's `name` after an install, or the
/// module's own at registration).
pub fn set_language_name(address: &str, name: &str) {
    NAMES.with(|names| {
        names
            .borrow_mut()
            .insert(address.to_string(), name.to_string())
    });
}

/// Whether `address` is a language the host serves. Synchronous: a language
/// callback may re-enter it while its own request is in flight.
pub fn is_registered(address: &str) -> bool {
    REGISTERED.with(|set| set.borrow().contains(address))
}

/// Every registered address — `install::languages_status` lists the ones no
/// install record or boot plan covers (a `localLanguage.load`, a fixture).
pub fn registered_addresses() -> Vec<String> {
    REGISTERED.with(|set| set.borrow().iter().cloned().collect())
}

/// The requests `language`'s queue has admitted so far — the test seam for
/// queue admission: a call refused at the pre-enqueue busy check is never
/// counted, and an admitted one is, so "queued, then the running call's
/// deadline hit" reads differently from "failed the busy check on arrival"
/// only through here.
pub fn enqueued_calls(language: &str) -> u64 {
    QUEUES.with(|queues| {
        queues
            .borrow()
            .get(language)
            .map(|queue| queue.enqueued.get())
            .unwrap_or(0)
    })
}

/// Starts the language's owner task, when a host is registered and the task is
/// not running yet: `receiver` is the task's own end, so a taken one means the
/// task runs.
fn maybe_spawn_owner(address: &str) {
    let Some(call) = HOST_CALL.with(|slot| slot.borrow().clone()) else {
        return;
    };
    let Some((mut requests, running, concurrent, deadline, closed, closed_wake)) =
        QUEUES.with(|queues| {
            let queues = queues.borrow();
            let queue = queues.get(address)?;
            let receiver = queue.receiver.borrow_mut().take()?;
            Some((
                receiver,
                queue.running.clone(),
                queue.concurrent.clone(),
                queue.deadline,
                queue.closed.clone(),
                queue.closed_wake.clone(),
            ))
        })
    else {
        return;
    };
    let language = address.to_string();
    wasm_bindgen_futures::spawn_local(async move {
        // The loop only dispatches — it never awaits a serve: an ordered
        // call that never returns must not keep the requests behind it from
        // their tasks. Ordered calls chain on `ordered_tail` (each waits on
        // the one before it = the language's send order); concurrent calls
        // get their task at once and run beside them.
        let mut ordered_tail: Option<oneshot::Receiver<()>> = None;
        while let Some(request) = requests.next().await {
            // The language was unregistered: this generation is over, so the
            // request — and each still buffered behind it — fails instead of
            // being served into whatever registered under this address next
            // (two owners for one address). The receiver drains until the
            // dropped sender ends it, and the task ends with it.
            if closed.load(Ordering::Acquire) {
                let _ = request.reply.send(Err(unregistered_error(&language)));
                continue;
            }
            // A request whose caller has gone is never started: nobody would
            // get the result, and the caller may have queued the work again.
            // Native drops it under the running lock; here the check and the
            // dispatch are one step on the one thread.
            if request.reply.is_canceled() {
                continue;
            }
            match request.kind {
                // A concurrent request runs beside the running call on its
                // own task.
                CallKind::Concurrent => spawn_concurrent_serve(
                    call.clone(),
                    language.clone(),
                    request,
                    concurrent.clone(),
                    deadline,
                    closed.clone(),
                    closed_wake.clone(),
                ),
                CallKind::Ordered => {
                    let (done, next) = oneshot::channel::<()>();
                    let prev = ordered_tail.replace(next);
                    spawn_ordered_serve(
                        call.clone(),
                        language.clone(),
                        request,
                        prev,
                        done,
                        running.clone(),
                        deadline,
                        closed.clone(),
                        closed_wake.clone(),
                    );
                }
            }
        }
    });
}

/// One ordered request's own task: waits its turn behind the ordered call
/// before it — the language's send order — then marks itself the running
/// call, serves, and ends. A caller that gave up while its call waited for
/// its place gets no serve at all, and a generation that closed while the
/// request waited answers it with the unregistered error instead of serving
/// it into the next registration. The serve itself is bounded for the
/// caller, not for the call: past the deadline the caller gets the
/// unanswered error while the JS promise runs on — it cannot be
/// interrupted, and it holds the language's send order until it settles.
fn spawn_ordered_serve(
    call: js_sys::Function,
    language: String,
    request: HostRequest,
    prev: Option<oneshot::Receiver<()>>,
    done: oneshot::Sender<()>,
    running: RunningCall,
    deadline: Duration,
    closed: Arc<AtomicBool>,
    closed_wake: Arc<Notify>,
) {
    wasm_bindgen_futures::spawn_local(async move {
        // `done` is held, never sent: the next ordered call's wait ends when
        // this task does, however it ends.
        let _done = done;
        if let Some(prev) = prev {
            let mut closed_now = std::pin::pin!(closed_wake.notified());
            tokio::select! {
                _ = prev => {}
                _ = &mut closed_now => {
                    let _ = request.reply.send(Err(unregistered_error(&language)));
                    return;
                }
            }
        }
        if closed.load(Ordering::Acquire) {
            let _ = request.reply.send(Err(unregistered_error(&language)));
            return;
        }
        // A caller that gave up while its call waited for its place gets no
        // serve at all: nobody would get the result, and the caller may
        // have queued the work again.
        if request.reply.is_canceled() {
            return;
        }
        let HostRequest {
            id,
            reply,
            args,
            export,
            ..
        } = request;
        let mut reply = Some(reply);
        let started = TimerInstant::now();
        *running.lock().unwrap() = Some((id, started));
        let answer = serve_bounded(
            &call, &language, export, &args, &mut reply, started, deadline,
        )
        .await;
        *running.lock().unwrap() = None;
        // A caller that dropped its receiver still got one full serve: the
        // request completed exactly once either way.
        if let Some(reply) = reply {
            let _ = reply.send(answer);
        }
    });
}

/// One concurrent request's own task: waits for one of the
/// `MAX_CONCURRENT_CALLS` slots beside the language's ordered call, answers
/// the not-started error when the wait outlives the call's deadline (native's
/// answer for a call the runtime did not start in time), else serves the call
/// and gives the slot back. Running calls are never interrupted: a started
/// one serves to the end, closed generation or not — its caller gets the
/// unanswered error at the deadline meanwhile ([`serve_bounded`]).
fn spawn_concurrent_serve(
    call: js_sys::Function,
    language: String,
    request: HostRequest,
    concurrent: Arc<ConcurrentCalls>,
    deadline: Duration,
    closed: Arc<AtomicBool>,
    closed_wake: Arc<Notify>,
) {
    wasm_bindgen_futures::spawn_local(async move {
        if request.reply.is_canceled() {
            return;
        }
        let mut closed_now = std::pin::pin!(closed_wake.notified());
        if closed.load(Ordering::Acquire) {
            let _ = request.reply.send(Err(unregistered_error(&language)));
            return;
        }
        // A slot beside the ordered call, or the deadline running out while
        // every slot is held: native's "did not start the call within the
        // call deadline" answer.
        let start_by = request.sent_at + deadline;
        loop {
            if concurrent.in_flight.load(Ordering::Acquire) < MAX_CONCURRENT_CALLS {
                // The count grows only through this check, and the check and
                // the add are one step on the one thread.
                concurrent.in_flight.fetch_add(1, Ordering::AcqRel);
                break;
            }
            tokio::select! {
                _ = concurrent.free.notified() => {}
                _ = &mut closed_now => {
                    let _ = request.reply.send(Err(unregistered_error(&language)));
                    return;
                }
                _ = sleep_until(start_by) => {
                    let _ = request.reply.send(Err(not_started_error(&language, deadline)));
                    return;
                }
            }
            if closed.load(Ordering::Acquire) {
                let _ = request.reply.send(Err(unregistered_error(&language)));
                return;
            }
        }
        // Checked again at the actual start, as the ordered path and native
        // `LanguageRuntime::begin` do: a caller that gave up while the call
        // waited for a slot is never served; the slot goes to the next one.
        if request.reply.is_canceled() {
            concurrent.in_flight.fetch_sub(1, Ordering::AcqRel);
            concurrent.free.notify_one();
            return;
        }
        let HostRequest {
            reply,
            args,
            export,
            ..
        } = request;
        let mut reply = Some(reply);
        let answer = serve_bounded(
            &call,
            &language,
            export,
            &args,
            &mut reply,
            TimerInstant::now(),
            deadline,
        )
        .await;
        concurrent.in_flight.fetch_sub(1, Ordering::AcqRel);
        concurrent.free.notify_one();
        if let Some(reply) = reply {
            let _ = reply.send(answer);
        }
    });
}

/// Sends one typed request on the language's own queue and waits for its
/// answer, outside every lock: the thread-local map is borrowed only for the
/// send, and the reply oneshot is awaited with nothing held, so the language
/// may re-enter a synchronous host function while its call is in flight.
/// Ordered: the call takes its place in the send order.
pub async fn call(
    language: &str,
    export: &'static str,
    args: Vec<JsonValue>,
) -> Result<JsonValue, LanguageError> {
    call_answer(language, export, args, CallKind::Ordered)
        .await
        .map(CallAnswer::into_value)
}

/// `call` scheduled `CallKind::Concurrent`: starts beside the language's
/// ordered call and its other concurrent calls, up to `MAX_CONCURRENT_CALLS`
/// in flight. Only for a call that changes no state a later call depends on
/// and needs no place in the send order — the same rule native marks
/// `CallKind::Concurrent` by.
pub async fn call_concurrent(
    language: &str,
    export: &'static str,
    args: Vec<JsonValue>,
) -> Result<JsonValue, LanguageError> {
    call_answer(language, export, args, CallKind::Concurrent)
        .await
        .map(CallAnswer::into_value)
}

/// `call`/`call_concurrent` for the caller that judges `undefined` itself —
/// the identity backend ([`CallAnswer`]).
pub(crate) async fn call_answer(
    language: &str,
    export: &'static str,
    args: Vec<JsonValue>,
    kind: CallKind,
) -> Result<CallAnswer, LanguageError> {
    if !host_registered() {
        return Err(unavailable(language));
    }
    let (reply, answer) = oneshot::channel();
    let id = NEXT_REQUEST_ID.fetch_add(1, Ordering::Relaxed);
    let sent = QUEUES.with(|queues| {
        queues.borrow().get(language).map(|queue| {
            // An ordered call is not queued behind a call that has run past
            // the deadline: retries during a hang would pile up in the
            // channel (native's `send`). A concurrent call does not wait for
            // that call, so it takes no busy check here.
            if kind == CallKind::Ordered {
                if let Some((_, since)) = *queue.running.lock().unwrap() {
                    if since.elapsed() >= queue.deadline {
                        return Err(LanguageError::RuntimeError {
                            address: language.to_string(),
                            message: busy_error(language, since, queue.deadline),
                        });
                    }
                }
            }
            queue
                .requests
                .unbounded_send(HostRequest {
                    id,
                    kind,
                    export,
                    args,
                    sent_at: TimerInstant::now(),
                    reply,
                })
                .map(|()| {
                    queue.enqueued.set(queue.enqueued.get() + 1);
                    queue.call_side()
                })
                .map_err(|_| unavailable(language))
        })
    });
    let queue = match sent {
        Some(Ok(queue)) => queue,
        Some(Err(error)) => return Err(error),
        // Native's answer when no runtime serves the address
        // (`execute_on_language_with_context` on a missing handle).
        None => {
            return Err(LanguageError::NotFound {
                address: language.to_string(),
            })
        }
    };
    let result = match kind {
        CallKind::Ordered => wait_for_call(language, &queue, id, answer).await,
        // A concurrent request's own task enforces the closed flag and the
        // start and answer deadlines and always answers; the caller only
        // waits on it.
        CallKind::Concurrent => answer
            .await
            .unwrap_or_else(|_| Err(dropped_reply(language))),
    };
    result.map_err(|message| LanguageError::RuntimeError {
        address: language.to_string(),
        message,
    })
}

/// Waits for the call's answer, as native's `wait_for_call` — except that the
/// caller of the running call does not wait until it ends: the serve answers
/// the unanswered error at the deadline ([`serve_bounded`]) while the promise
/// runs on. A caller whose call is still queued gets the busy error once the
/// running call has run for the deadline — and a caller whose language's
/// generation closed (`unregister_language`) gets the unregistered error at
/// once, not when the running call happens to end.
async fn wait_for_call(
    language: &str,
    queue: &CallSide,
    id: u64,
    mut answer: oneshot::Receiver<Result<CallAnswer, String>>,
) -> Result<CallAnswer, String> {
    // Created before the flag is read so a close between the two still wakes.
    let mut closed = std::pin::pin!(queue.closed_wake.notified());
    loop {
        if queue.closed.load(Ordering::Acquire) {
            drop(answer);
            return Err(unregistered_error(language));
        }
        let check_at = match *queue.running.lock().unwrap() {
            // Our call is the running one: it runs until it ends.
            Some((running_id, _)) if running_id == id => break,
            Some((_, since)) if since.elapsed() >= queue.deadline => {
                // The caller is gone from now on: dropping the receiver makes
                // the owner task skip this request instead of running it.
                drop(answer);
                return Err(busy_error(language, since, queue.deadline));
            }
            Some((_, since)) => since + queue.deadline,
            None => TimerInstant::now() + queue.deadline,
        };
        // Any wake re-checks the flag and the running call's deadline.
        tokio::select! {
            response = &mut answer => {
                return response.unwrap_or_else(|_| Err(dropped_reply(language)))
            }
            _ = sleep_until(check_at) => {}
            _ = closed.as_mut() => {}
        }
    }
    answer
        .await
        .unwrap_or_else(|_| Err(dropped_reply(language)))
}

/// The error a call gets with no host to serve it, and any `crate::languages`
/// answer that stays "not available" in this slice.
pub(crate) fn unavailable(address: &str) -> LanguageError {
    LanguageError::RuntimeError {
        address: address.to_string(),
        message: crate::web::stubs::NotAvailable("the language runtime").to_string(),
    }
}

/// The error for a call that will not run because the language's running call
/// has run for the deadline (native's `busy_error`).
fn busy_error(language: &str, since: TimerInstant, deadline: Duration) -> String {
    format!(
        "Language {language} is busy: its running call has run for {:?}, past the call deadline of {deadline:?}",
        since.elapsed()
    )
}

/// The answer a concurrent call gets when it still holds no slot once it has
/// waited for the deadline (native's `wait_for_call` for an unstarted call).
fn not_started_error(language: &str, deadline: Duration) -> String {
    format!("Language {language} did not start the call within the call deadline of {deadline:?}")
}

/// The answer the running call's own caller gets once the call has run for
/// the deadline: the call itself still runs — a JS promise cannot be
/// interrupted — so the error says it may still be running rather than that
/// it stopped (a retry would queue behind it, not beside it).
fn unanswered_error(language: &str, deadline: Duration) -> String {
    format!("Language {language} did not answer its call within the call deadline of {deadline:?}; the call may still be running")
}

/// The answer channel is gone: the owner task ended with the request unserved.
fn dropped_reply(language: &str) -> String {
    format!("the language host dropped the call to {language} without answering")
}

/// The error a still-queued call gets when its language's generation closes:
/// the request never runs — it is not served into the next registration.
fn unregistered_error(language: &str) -> String {
    format!("language {language} was unregistered")
}

/// The answer's wire shape: `{"ok": <result>, "undefined": <bool>}` — an
/// `undefined` result is marked, not serialized as `null` (see [`CallAnswer`]).
#[derive(serde::Deserialize)]
struct AnswerEnvelope {
    ok: JsonValue,
    #[serde(default)]
    undefined: bool,
}

/// One request through the host: `call` invoked once, its answer sent once.
async fn serve(
    call: &js_sys::Function,
    language: &str,
    export: &'static str,
    args: &[JsonValue],
) -> Result<CallAnswer, String> {
    let args = serde_json::to_string(args).map_err(|e| e.to_string())?;
    let promise = call
        .call3(
            &JsValue::NULL,
            &JsValue::from_str(language),
            &JsValue::from_str(export),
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
    let envelope: AnswerEnvelope = serde_json::from_str(&text)
        .map_err(|e| format!("the language host answered invalid JSON: {e}"))?;
    Ok(if envelope.undefined {
        CallAnswer::Undefined
    } else {
        CallAnswer::Value(envelope.ok)
    })
}

/// Runs [`serve`], answering `reply` itself once the call has run for the
/// deadline: `reply.take()` consumes the channel, so the serve task sends
/// nothing after a deadline answer. The promise keeps running to its end —
/// it cannot be interrupted. Native lets the caller wait out the call (the
/// deadline is for hangs, not slow calls); here a promise that never
/// settles would leave the caller — an RPC handler whose client sees only
/// silence — pending forever, so the bound is on the caller's wait, never
/// on the call: a language that will never answer still holds its send
/// order (ordered) or its slot (concurrent) until its promise settles.
async fn serve_bounded(
    call: &js_sys::Function,
    language: &str,
    export: &'static str,
    args: &[JsonValue],
    reply: &mut Option<oneshot::Sender<Result<CallAnswer, String>>>,
    started: TimerInstant,
    deadline: Duration,
) -> Result<CallAnswer, String> {
    let mut pending = std::pin::pin!(serve(call, language, export, args));
    tokio::select! {
        answer = &mut pending => answer,
        _ = sleep_until(started + deadline) => {
            if let Some(reply) = reply.take() {
                let _ = reply.send(Err(unanswered_error(language, deadline)));
            }
            pending.await
        }
    }
}

fn describe_error(error: JsValue) -> String {
    if let Some(js_error) = error.dyn_ref::<js_sys::Error>() {
        js_error.message().into()
    } else if let Some(text) = error.as_string() {
        text
    } else {
        // A structured throw — an LDK language rejects with its `LanguageError`
        // object, whose `message` carries the refusal (its identity refusals
        // arrive this way, `IdentityErrorCode` as JSON).
        js_sys::Reflect::get(&error, &JsValue::from_str("message"))
            .ok()
            .and_then(|message| message.as_string())
            .unwrap_or_else(|| format!("{error:?}"))
    }
}

// ── `ad4m:host` host functions ──
//
// The synchronous half of `ad4m:host` (host-contract.md §7): what the JS shim
// module (`web-executor/js/ad4m-host-shim.mjs`) delegates to. These are
// synchronous wasm-bindgen exports — a language calls them in any state of
// its own calls, mid-`perspectiveCommit` included, as native's ops answer a
// language runtime under any lock (`share_links_mutex` included, which the
// pending-diff retry and the publish push hold across `commit`,
// perspective_instance.rs). They run on the JS event loop the owner task
// lives on, so they never wait on the language's queue — no re-entry (a
// language call that needed its own queue first would deadlock it).
//
// Agent calls act as the main agent: the page is the operator and the
// language is in-process, beside the Wasm core.
//
// `PerspectiveDiff`/`PerspectiveExpression`/`PerspectiveState` are the wire
// shapes from `crate::types`; the emit functions are fire-and-forget by
// contract (§7.5 of the spec): a language emitting mid-call never waits on
// its own queue. The diff and sync-state emits enqueue their event and
// answer before the handler's spawned task does anything. The telepresence
// emit is different: on a routing-cache hit it verifies and publishes its
// signal synchronously in the caller (perspectives/mod.rs), still without
// touching the language's queue.

/// `ad4m:host`'s `agentDid`: the main agent's DID, an error before
/// `agent.generate` writes it.
pub fn host_agent_did() -> Result<String, String> {
    crate::agent::did_for_context(&crate::agent::AgentContext::main_agent())
        .map_err(|e| e.to_string())
}

/// `agentSigningKeyId`: the DID with the key-id fragment, the `kid` of every
/// signature proof the executor answers (`agent.sign` in api/agent_ws.rs).
pub fn host_agent_signing_key_id() -> Result<String, String> {
    crate::agent::signing_key_id_for_context(&crate::agent::AgentContext::main_agent())
        .map_err(|e| e.to_string())
}

/// `agentSignStringHex`: ed25519 over SHA-256 of the message, hex — as the
/// native `agent_sign_string_hex` op answers (agent/signatures.rs
/// `hash_message` is inside `sign_string_hex`). A link-server challenge signs
/// the digest it got — the only payload server-link-language signs; its
/// commits carry the link expressions the executor already signed.
pub fn host_agent_sign_string_hex(payload: String) -> Result<String, String> {
    crate::agent::sign_string_hex(payload).map_err(|e| e.to_string())
}

/// `agentSign`: a raw ed25519 signature over `payload` exactly as the
/// `agent_sign` op answers it (js_core/agent_extension.rs) — no message
/// hashing, that is the caller's. The agent languages sign their
/// expression proofs through it; as the other `host_agent_*` fns it acts
/// as the main agent, the only agent the web executor holds.
pub fn host_agent_sign(payload: &[u8]) -> Result<Vec<u8>, String> {
    crate::agent::sign_for_context(payload, &crate::agent::AgentContext::main_agent())
        .map_err(|e| e.to_string())
}

/// `agentOpenSealed`: opens a `SealedBox` (agent/sealed_box.rs: x25519 +
/// hkdf "ad4m:sealed-box:v1" + aes-gcm) sealed to the main agent's DID; the
/// opened bytes as hex, the shape `agent_open_sealed` in
/// js_core/agent_extension.rs returns. server-link-language opens the room's
/// E2E key through it (`openRoomKey` in its `e2e.ts`).
pub fn host_agent_open_sealed(sealed_json: String) -> Result<String, String> {
    let sealed: crate::agent::sealed_box::SealedBox =
        serde_json::from_str(&sealed_json).map_err(|e| format!("sealed box: {e}"))?;
    crate::agent::sealed_box::open_sealed_for_context(
        &sealed,
        &crate::agent::AgentContext::main_agent(),
    )
    .map(hex::encode)
    .map_err(|e| e.to_string())
}

/// `agentCreateSignedExpression`: `data_json` is the expression's data as
/// JSON; the answer is the `Expression` the main agent signed, serialized.
/// The store languages sign their meta and neighbourhood expressions
/// through it, as the native `agent_create_signed_expression` op does
/// (js_core/agent_extension.rs).
pub fn host_agent_create_signed_expression(data_json: String) -> Result<String, String> {
    let data: JsonValue =
        serde_json::from_str(&data_json).map_err(|e| format!("expression data: {e}"))?;
    let expression =
        crate::agent::create_signed_expression(data, &crate::agent::AgentContext::main_agent())
            .map_err(|e| e.to_string())?;
    serde_json::to_string(&expression).map_err(|e| e.to_string())
}

/// `hash`: the shared content address (`crate::content_hash::content_hash`),
/// the same function native's `utils_extension::hash` and
/// `calculate_language_hash` call, so a bundle has one address everywhere.
pub fn host_hash(data: String) -> String {
    language_hash(&data)
}

/// The same hash over borrowed data: the address of a bundle whose source is
/// `data`, checked by install-by-address before any bundle is evaluated.
pub(crate) fn language_hash(data: &str) -> String {
    crate::content_hash::content_hash(data)
}

// ── The language's callbacks into the core (fire-and-forget) ──

/// `emitPerspectiveDiff`: a diff the link language received. Goes to the
/// perspectives registry, which routes it by language address to the
/// perspectives attached to that address and ingests it on a spawned task —
/// the export answers without the ingest's result.
pub fn language_emit_perspective_diff(language: String, diff_json: String) -> Result<(), String> {
    let diff: crate::types::PerspectiveDiff =
        serde_json::from_str(&diff_json).map_err(|e| format!("perspective diff: {e}"))?;
    crate::perspectives::handle_perspective_diff_from_link_language(diff, language);
    Ok(())
}

/// `emitSyncStateChange`: the link language's read of the room's sync state,
/// on the same routing path as a diff.
pub fn language_emit_sync_state(language: String, state: String) -> Result<(), String> {
    let state: crate::types::PerspectiveState =
        serde_json::from_value(JsonValue::String(state)).map_err(|e| format!("sync state: {e}"))?;
    crate::perspectives::handle_sync_state_changed_from_link_language(state, language);
    Ok(())
}

/// `emitTelepresenceSignal`: `recipient_did` names the one agent the signal
/// goes to; a null goes to every owner, as
/// `handle_telepresence_signal_from_link_language` routes it.
pub fn language_emit_telepresence_signal(
    language: String,
    payload_json: String,
    recipient_did: Option<String>,
) -> Result<(), String> {
    let signal: crate::types::PerspectiveExpression =
        serde_json::from_str(&payload_json).map_err(|e| format!("telepresence signal: {e}"))?;
    crate::perspectives::handle_telepresence_signal_from_link_language(
        signal,
        language,
        recipient_did,
    );
    Ok(())
}

/// Drops a language's registration: `is_registered` and `language_by_address`
/// answer for it no more, its queue generation closes (a still-queued caller
/// gets the unregistered error at once, and each buffered request answers
/// with it instead of being served into the next registration, then the
/// owner task ends), and a later registration starts a fresh queue.
/// Calls already answered keep their reply; a request in flight keeps its
/// caller's channel, which the dropped host answers or the close answers.
pub fn unregister_language(address: &str) {
    REGISTERED.with(|set| set.borrow_mut().remove(address));
    QUEUES.with(|queues| {
        if let Some(queue) = queues.borrow_mut().remove(address) {
            queue.closed.store(true, Ordering::Release);
            queue.closed_wake.notify_waiters();
            // `queue` drops here: its sender goes, so the owner task's
            // receiver ends once the buffered requests are failed.
        }
    });
    capability::remove_capabilities(address);
    NAMES.with(|names| names.borrow_mut().remove(address));
}
