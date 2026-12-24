//! Install-by-address and the boot-time system-language load.
//!
//! Two paths, both of native `LanguageController` (languages/mod.rs):
//!
//! - `install_language` (native `install_language`/`fetch_language`): the
//!   bundle the language language's `languageGetSource` serves must hash to
//!   the requested address — the content address is the whole check, so no
//!   meta and no author is read. Neighbourhood joins, the seed's pins and
//!   the known link languages install this way.
//! - `language_by_address` (native `language_by_ref`): the meta expression
//!   the store serves must carry a proof that verifies, and its author must
//!   be a DID the executor trusts (the runtime's trusted agents, the seed's
//!   `trustedAgents`, or its own DID), unless the meta names a template
//!   source whose own author is trusted. Only then is the fetched source
//!   checked and evaluated. `language.get` comes in this way.
//!
//! Either path ends by handing the verified source to the page's loader
//! (`register_language_loader`), which imports it, registers its exports
//! and runs `init` — the moment `is_registered` becomes true.

use std::cell::RefCell;
use std::collections::HashMap;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use serde_json::{json, Value as JsonValue};
use tokio::sync::Notify;
use wasm_bindgen::JsValue;

use super::{call_concurrent, call_language_loader, language, language_hash, set_language_name};
use crate::api::events_ws::BootProgressEvent;
use crate::events::{Audience, Event, Topic};
use crate::languages::error::LanguageError;
use crate::types::{Expression, LanguageLanguageInput, LanguageMeta};
use crate::web::boot::{self, BootSeed};

/// Where install's source fetches go (`language-host.ts` `EXPORTS`).
const LANGUAGE_GET_SOURCE: &str = "languageGetSource";

/// How long one caller waits on one language's install record before it
/// answers with the timeout error. The wait is per-language and per-caller:
/// a timed-out install keeps running (its record stays `Running`) and the
/// next caller joins it again — the error says the language is still
/// installing, not that it failed.
const LANGUAGE_READY_TIMEOUT: Duration = Duration::from_secs(120);

/// One address's load: the record every caller and waiter of it shares
/// (native keeps a lock per address in `installs`,
/// `LanguageController::install_language`).
enum InstallState {
    /// Running now; `done` fires the moment it leaves this state.
    Running { done: Arc<Notify> },
    /// Serving calls: the answer an install exists for.
    Loaded,
    /// Ended with this error — never cached as "not installable": the next
    /// caller's `ensure_install` re-runs the pipeline (`ensure_link_language`
    /// retries failed installs on native, and so does an explicit re-get).
    Failed(String),
}

/// What an install of one address leaves for `language.get`: the meta the
/// trusted path verified (`None` for the language language, which has none,
/// and for a hash-only install that read none). `Mutex`ed so a caller's
/// future is `Send`: ring-2 callers box them `+ Send`.
struct InstallRecord {
    state: Mutex<InstallState>,
    meta: Mutex<Option<LanguageMeta>>,
}

/// Which of native's two install paths an attempt runs.
#[derive(Clone)]
enum Pipeline {
    /// `fetch_language` + load: the source's hash must be the requested
    /// address. Nothing else is checked — a join asks for a language its
    /// publisher wrote, and the CID it names is the pin.
    HashOnly,
    /// `language_by_ref`: meta, proof and author (or a trusted template
    /// source) first; the fetched source checked against the meta's own
    /// address; then the load.
    Trusted,
    /// `language.applyTemplate`: a bundle this executor templated and
    /// published itself. Its source is already here and hashes to the
    /// address by construction; it only goes to the loader.
    Local { source: String, meta: LanguageMeta },
}

/// The seed's system languages, once their installs finished
/// (`LanguageController::system_addresses` on native): the neighbourhood
/// create/get calls run on the neighbourhood language's.
#[derive(Default)]
struct SystemLanguages {
    agent: Option<String>,
    neighbourhood: Option<String>,
    perspective: Option<String>,
}

#[derive(Clone, Copy)]
enum SystemSlot {
    Agent,
    Neighbourhood,
    Perspective,
}

thread_local! {
    /// Every install ever started, by address: the dedup map. A record stays
    /// past `Loaded` (callers answer without a second load) and past
    /// `Failed` (the next caller's retry re-runs it).
    static INSTALLS: RefCell<HashMap<String, Arc<InstallRecord>>> =
        RefCell::new(HashMap::new());

    /// `system_addresses` on native.
    static SYSTEM_LANGUAGES: RefCell<SystemLanguages> =
        RefCell::new(SystemLanguages::default());

    /// The system load's own record: `start_system_languages` creates it,
    /// `wait_system_languages` waits on it.
    static SYSTEM_LOAD: RefCell<Option<Arc<InstallRecord>>> = const { RefCell::new(None) };

    /// The page's progress callback (`register_boot_progress`): the worker
    /// forwards each update to the host, which shows it in Connect's
    /// "Starting ADAM" view and relays it to follower tabs.
    static PROGRESS_SINK: RefCell<Option<js_sys::Function>> = const { RefCell::new(None) };

    /// The last emitted update: an `events.watch` that names
    /// `boot-progress` gets it again on that connection alone, so a client
    /// that connects mid-boot (or after it) learns where boot stands
    /// without waiting for the next language.
    static LAST_PROGRESS: RefCell<Option<BootProgressEvent>> = const { RefCell::new(None) };

    /// The boot plan's order — address → (index, total) — for the languages
    /// the system load installs, so a progress line can say "language n of
    /// m". Installs the plan does not name (a join's link language, a
    /// `language.get`) carry no index.
    static BOOT_PLAN: RefCell<HashMap<String, (u32, u32)>> = RefCell::new(HashMap::new());

    /// Addresses whose verified bundle proved it needs a Holochain conductor,
    /// which the web executor does not run ([`load_bundle`]). Once marked, an
    /// address's `Failed` record is never re-run ([`ensure_install`]): every
    /// caller gets the recorded error instead of another fetch that ends the
    /// same way, and `ensure_link_language` stops on it rather than retrying
    /// an install that cannot ever succeed here.
    static UNINSTALLABLE: RefCell<std::collections::HashSet<String>> =
        RefCell::new(std::collections::HashSet::new());
}

// ── Boot progress ──

/// Registers the page's progress callback: `(progressJson) => void`. Called
/// once per worker at boot; a second registration is an error (same rule as
/// the language host and loader).
pub fn register_progress_sink(call: js_sys::Function) -> Result<(), String> {
    PROGRESS_SINK.with(|slot| {
        if slot.borrow().is_some() {
            return Err("a boot-progress sink is already registered".to_string());
        }
        *slot.borrow_mut() = Some(call);
        Ok(())
    })
}

/// Whether `address`'s fetched bundle proved it needs a Holochain conductor
/// (marked in [`load_bundle`]): the address cannot ever load here, so its
/// `Failed` record answers callers directly and `ensure_link_language` stops
/// retrying it.
pub fn uninstallable(address: &str) -> bool {
    UNINSTALLABLE.with(|set| set.borrow().contains(address))
}

/// The addresses whose install records are `Running` right now.
fn pending_installs() -> Vec<String> {
    INSTALLS.with(|installs| {
        installs
            .borrow()
            .iter()
            .filter(|(_, record)| {
                matches!(&*record.state.lock().unwrap(), InstallState::Running { .. })
            })
            .map(|(address, _)| address.clone())
            .collect()
    })
}

/// One progress update: remembers it (for `events.watch` replays), hands it
/// to the page (the worker posts it to the host, for Connect's boot view
/// and follower tabs), and publishes it as the `boot-progress` RPC event
/// for every client that watched.
fn emit_progress(
    phase: &str,
    language: Option<String>,
    status: Option<&str>,
    error: Option<String>,
    detail: Option<String>,
) {
    let (index, total) = language
        .as_ref()
        .and_then(|address| BOOT_PLAN.with(|plan| plan.borrow().get(address).copied()))
        .map(|(index, total)| (Some(index), Some(total)))
        .unwrap_or((None, None));
    emit(phase, language, status, index, total, error, detail);
}

/// The counted update of a step that is no language install: a perspective's
/// rows restored or proofs rejudged (`index` of `total`), the boot plan's
/// "perspective n of m", a space's `synced`. `status` names which counter
/// `index`/`total` is when a phase carries more than one.
pub(crate) fn emit_step(
    phase: &str,
    status: Option<&str>,
    index: Option<u32>,
    total: Option<u32>,
    detail: Option<String>,
) {
    emit(phase, None, status, index, total, None, detail);
}

fn emit(
    phase: &str,
    language: Option<String>,
    status: Option<&str>,
    index: Option<u32>,
    total: Option<u32>,
    error: Option<String>,
    detail: Option<String>,
) {
    let progress = BootProgressEvent {
        phase: phase.to_string(),
        language,
        status: status.map(str::to_string),
        index,
        total,
        pending: Some(pending_installs()),
        error,
        detail,
    };
    LAST_PROGRESS.with(|slot| *slot.borrow_mut() = Some(progress.clone()));
    if let Ok(payload) = serde_json::to_value(&progress) {
        crate::pubsub::get_global_pubsub_sync().publish_event(Event::new(
            Topic::BootProgress,
            Audience::Operator,
            payload,
        ));
    }
    PROGRESS_SINK.with(|slot| {
        if let Some(sink) = &*slot.borrow() {
            if let Ok(json) = serde_json::to_string(&progress) {
                let _ = sink.call1(&JsValue::NULL, &JsValue::from_str(&json));
            }
        }
    });
}

/// A boot phase that is no language install — a stored perspective's restore, `done` —
/// through the same channel as the language updates. `detail` is a free-form line the
/// worker logs as `[ad4m boot] …` next to its `phase <phase> took …` line.
pub(crate) fn emit_phase(phase: &str, detail: Option<String>) {
    emit_progress(phase, None, None, None, detail);
}

/// An `events.watch` that names `boot-progress` (unscoped — the event has
/// no perspective) gets the last update again on that connection alone.
/// `connection_id` is `None` for a `dispatch` frame (no connection); it
/// replays nothing then.
pub fn replay_boot_progress(
    interest: &crate::api::event_interest::SharedInterest,
    connection_id: Option<&str>,
) {
    let Some(connection_id) = connection_id else {
        return;
    };
    let Some(progress) = LAST_PROGRESS.with(|slot| slot.borrow().clone()) else {
        return;
    };
    let Ok(payload) = serde_json::to_value(&progress) else {
        return;
    };
    let event = Event::new(Topic::BootProgress, Audience::Operator, payload);
    if crate::api::event_interest::wants(interest, &event) {
        crate::pubsub::get_global_pubsub_sync().publish_event(event.for_connection(connection_id));
    }
}

/// The wait every "this call needs that language" path takes: the
/// address's own install record, bounded by `LANGUAGE_READY_TIMEOUT`. A
/// call that needs one language never waits on the rest of the boot: a
/// stalled install answers the timeout error while the record keeps
/// running for the next caller.
pub async fn wait_language_ready(address: &str) -> Result<(), String> {
    if super::is_registered(address) && !install_running(address) {
        return Ok(());
    }
    let record = ensure_install(address, Pipeline::HashOnly);
    wait_ready_timeout(&record, address).await
}

/// `wait_ready` bounded by `LANGUAGE_READY_TIMEOUT`; the error names the
/// address and says the install is still running, which is what the
/// `boot-progress` stream reports live.
async fn wait_ready_timeout(record: &Arc<InstallRecord>, address: &str) -> Result<(), String> {
    crate::rt::time::timeout(LANGUAGE_READY_TIMEOUT, wait_ready(record))
        .await
        .map_err(|_| {
            format!(
                "language {address} is still installing after {}s",
                LANGUAGE_READY_TIMEOUT.as_secs()
            )
        })?
}

// ── The records: dedup, spawn, wait ──

/// The address's record, starting the pipeline when none runs: a fresh or a
/// previously failed record goes to `Running` and spawns; a `Running` or
/// `Loaded` one answers as-is — concurrent installs of one address are one
/// load (the dedup the fix's case e asks for).
fn ensure_install(address: &str, pipeline: Pipeline) -> Arc<InstallRecord> {
    let (record, spawn) = INSTALLS.with(|installs| {
        let mut installs = installs.borrow_mut();
        if let Some(record) = installs.get(address) {
            let mut state = record.state.lock().unwrap();
            match &*state {
                InstallState::Failed(_) => {
                    if uninstallable(address) {
                        // The bundle proved it needs a conductor: a re-run
                        // fails the same way, so the record stays `Failed`
                        // and the caller gets its error at once.
                        (record.clone(), false)
                    } else {
                        *state = InstallState::Running {
                            done: Arc::new(Notify::new()),
                        };
                        (record.clone(), true)
                    }
                }
                InstallState::Running { .. } | InstallState::Loaded => (record.clone(), false),
            }
        } else {
            let record = Arc::new(InstallRecord {
                state: Mutex::new(InstallState::Running {
                    done: Arc::new(Notify::new()),
                }),
                meta: Mutex::new(None),
            });
            installs.insert(address.to_string(), record.clone());
            (record, true)
        }
    });
    if spawn {
        let record = record.clone();
        let address = address.to_string();
        crate::rt::spawn(async move {
            emit_progress(
                "languages",
                Some(address.clone()),
                Some("installing"),
                None,
                None,
            );
            let result = run_pipeline(&address, pipeline).await;
            let error = result.as_ref().err().cloned();
            let prev = {
                let mut state = record.state.lock().unwrap();
                std::mem::replace(
                    &mut *state,
                    match &result {
                        Ok(_) => InstallState::Loaded,
                        Err(error) => InstallState::Failed(error.clone()),
                    },
                )
            };
            if let Ok(Some(meta)) = result {
                *record.meta.lock().unwrap() = Some(meta);
            }
            if let InstallState::Running { done } = prev {
                done.notify_waiters();
            }
            emit_progress(
                "languages",
                Some(address.clone()),
                Some(if error.is_none() { "loaded" } else { "failed" }),
                error,
                None,
            );
        });
    }
    record
}

/// Waits out a record's `Running` and answers its end: `Loaded`, or the
/// `Failed` error as it was recorded.
async fn wait_ready(record: &Arc<InstallRecord>) -> Result<(), String> {
    loop {
        let done = {
            let state = record.state.lock().unwrap();
            match &*state {
                InstallState::Loaded => return Ok(()),
                InstallState::Failed(error) => return Err(error.clone()),
                InstallState::Running { done } => done.clone(),
            }
        };
        done.notified().await;
    }
}

/// The address's install record, when an install ever ran or runs for it
/// (`Running`, `Loaded` or `Failed`). `None` for a language that reached
/// the registry without install-by-address — the test fixture's local
/// load, or an address nobody asked for.
fn install_record(address: &str) -> Option<Arc<InstallRecord>> {
    INSTALLS.with(|installs| installs.borrow().get(address).cloned())
}

/// Whether an install is mid-run for `address`. The loader registers the
/// bundle before `init` runs — an init-time emit must route — so the
/// record is the clock that says "loaded": an address that answers
/// `is_registered` while its record is `Running` is a language whose init
/// is still pending. `is_language_loaded`, `language_by_address` and
/// `language.get` read this to match native, where the runtime only
/// enters the controller's map once init has completed.
pub fn install_running(address: &str) -> bool {
    install_record(address)
        .map(|record| matches!(&*record.state.lock().unwrap(), InstallState::Running { .. }))
        .unwrap_or(false)
}

/// Every language the boot plan or an install record knows, for Connect's
/// "ADAM status" panel: `[{address, name, state, error}]`, the plan's order
/// first. `state` is `pending` (the plan names it; nothing started),
/// `loading` (the install record runs), `ready` or `failed` (with `error`);
/// a registered address with no record is `ready` — a local load or a test
/// fixture that never went through install-by-address. `name` is the
/// verified meta's or the registered bundle's.
pub fn languages_status() -> JsonValue {
    let mut languages = Vec::new();
    let mut seen = std::collections::HashSet::new();
    let mut push = |address: &str| {
        if !seen.insert(address.to_string()) {
            return;
        }
        let record = install_record(address);
        let (state, error) = record
            .as_ref()
            .map(|record| match &*record.state.lock().unwrap() {
                InstallState::Running { .. } => ("loading", None),
                InstallState::Loaded => ("ready", None),
                InstallState::Failed(error) => ("failed", Some(error.clone())),
            })
            .unwrap_or_else(|| {
                if super::is_registered(address) {
                    ("ready", None)
                } else {
                    ("pending", None)
                }
            });
        let name = record
            .and_then(|record| record.meta.lock().unwrap().clone())
            .map(|meta| meta.name)
            .filter(|name| !name.is_empty())
            .or_else(|| super::language_name(address));
        languages.push(json!({
            "address": address,
            "name": name,
            "state": state,
            "error": error,
        }));
    };
    let planned = BOOT_PLAN.with(|plan| {
        let mut ordered: Vec<(String, u32)> = plan
            .borrow()
            .iter()
            .map(|(address, (index, _))| (address.clone(), *index))
            .collect();
        ordered.sort_by_key(|(_, index)| *index);
        ordered
            .into_iter()
            .map(|(address, _)| address)
            .collect::<Vec<_>>()
    });
    for address in planned {
        push(&address);
    }
    INSTALLS.with(|installs| {
        for address in installs.borrow().keys() {
            push(address);
        }
    });
    for address in super::registered_addresses() {
        push(&address);
    }
    json!(languages)
}

// ── Entry points ──

/// `LanguageController::install_language`: dedup on the record and wait out
/// its run. The hash is the whole verification — a language a join asks for
/// is identified by the CID the publisher wrote, and the fetched bytes
/// verify themselves against it.
pub async fn install_language(address: &str) -> Result<(), String> {
    wait_language_ready(address).await
}

/// `LanguageController::language_by_ref` for the one argument the web
/// callers pass (an address, no alias). Answers the meta the install
/// verified, or the empty meta of a bundle that reached the registry
/// without one (the language language, a direct local load).
pub async fn language_by_address(address: &str) -> Result<LanguageMeta, String> {
    // A language that registered without an install record (a local load)
    // answers at once. Anything an install record tracks waits out the
    // record — the loader registers before `init` runs, so "registered"
    // alone cannot answer "loaded" while the install is still pending
    // (native's concurrent `language.get` waits on the install lock the
    // same way).
    let record = if super::is_registered(address) && install_record(address).is_none() {
        None
    } else {
        Some(ensure_install(address, Pipeline::Trusted))
    };
    if let Some(record) = &record {
        wait_ready_timeout(record, address).await?;
    }
    Ok(record
        .and_then(|record| record.meta.lock().unwrap().clone())
        .unwrap_or_else(|| LanguageMeta {
            address: address.to_string(),
            ..LanguageMeta::default()
        }))
}

/// Waits on the language language's own record:
/// `load_core_system_languages(true)`, the flag's scope. Bounded by
/// `LANGUAGE_READY_TIMEOUT` like every other per-language wait, so a
/// language-language init that never resolves answers "still installing"
/// instead of hanging `runtime.linkLanguageTemplates`.
pub async fn wait_language_language(seed: &BootSeed) -> Result<(), String> {
    let address = language_language_address(seed);
    let record = ensure_install(&address, Pipeline::HashOnly);
    wait_ready_timeout(&record, &address).await
}

/// `system_addresses.neighbourhood_language` on native, for the
/// neighbourhood create/get calls.
pub fn neighbourhood_language() -> Option<String> {
    SYSTEM_LANGUAGES.with(|sys| sys.borrow().neighbourhood.clone())
}

/// `system_addresses.agent_language` on native.
pub fn agent_language() -> Option<String> {
    SYSTEM_LANGUAGES.with(|sys| sys.borrow().agent.clone())
}

/// `system_addresses.perspective_language` on native.
pub fn perspective_language() -> Option<String> {
    SYSTEM_LANGUAGES.with(|sys| sys.borrow().perspective.clone())
}

/// `system_addresses.language_language` on native: `Some` while the
/// language language serves calls (its record is `Loaded` and it is
/// registered), `None` before the seed's bundle loaded or without a seed.
pub fn language_language() -> Option<String> {
    let seed = boot::seed()?;
    let address = language_language_address(&seed);
    super::is_registered(&address).then_some(address)
}

// ── The system load ──

/// `boot`'s system-language load, run once on the event loop: the language
/// language out of the seed's bundle — the trust root, evaluated directly —
/// then the seed's other addresses through it, each hash-pinned.
/// `start_system_languages` runs after the caller's synchronous wiring, so
/// the host channel and the page's loader are already registered.
pub fn start_system_languages() {
    let created = SYSTEM_LOAD.with(|slot| {
        let mut slot = slot.borrow_mut();
        if slot.is_some() {
            return false;
        }
        let record = Arc::new(InstallRecord {
            state: Mutex::new(InstallState::Running {
                done: Arc::new(Notify::new()),
            }),
            meta: Mutex::new(None),
        });
        *slot = Some(record.clone());
        crate::rt::spawn(run_system_load(record));
        true
    });
    let _ = created;
}

/// `load_core_system_languages`: answers once the system load ran. The
/// language language's failure ends it failed (native errors the same way);
/// a system language that fails installs is logged, never propagated —
/// native's per-language `error!`s.
///
/// The seed's known link languages start here, not in the boot-time load:
/// their `init` can read the agent DID (server-link's does), which has no
/// answer until `agent.generate`/`agent.unlock` — the calls that reach this
/// wait — made one. Native installs them the same way, in the background
/// after generate/unlock (`conductor_languages.rs`); a failed one retries on
/// the next wait (`ensure_install` re-runs a `Failed` record).
pub async fn wait_system_languages() -> Result<(), String> {
    start_system_languages();
    let record = SYSTEM_LOAD.with(|slot| slot.borrow().clone());
    let Some(record) = record else {
        return Ok(());
    };
    wait_ready(&record).await?;
    crate::rt::spawn(start_known_link_languages());
    Ok(())
}

/// `load_link_and_installed_languages`' share the web runs: the seed's
/// `knownLinkLanguages`, in parallel, each failure logged and never
/// propagated — native's `warn!`s. Awaited nowhere: a `generate`/`unlock`
/// reply does not wait on them.
async fn start_known_link_languages() {
    let Some(seed) = boot::seed() else {
        return;
    };
    let records: Vec<(String, Arc<InstallRecord>)> = seed
        .known_link_languages
        .iter()
        .map(|address| (address.clone(), ensure_install(address, Pipeline::HashOnly)))
        .collect();
    for (address, record) in records {
        if let Err(error) = wait_ready(&record).await {
            log::warn!("known link language {address} failed to install: {error}");
        }
    }
}

async fn run_system_load(record: Arc<InstallRecord>) {
    let result = run_system_load_inner().await;
    let prev = {
        let mut state = record.state.lock().unwrap();
        std::mem::replace(
            &mut *state,
            match &result {
                Ok(()) => InstallState::Loaded,
                Err(error) => InstallState::Failed(error.clone()),
            },
        )
    };
    if let InstallState::Running { done } = prev {
        done.notify_waiters();
    }
}

async fn run_system_load_inner() -> Result<(), String> {
    let Some(seed) = boot::seed() else {
        // No seed: no store, no system languages — the load is done with
        // nothing installed, and install-by-address errors when asked.
        return Ok(());
    };
    let language_language = language_language_address(&seed);

    // The boot plan — what the "n of m" of each progress update counts:
    // the language language first (everything below it is fetched through
    // it), then the seed's system addresses in native's order, then the
    // known link languages, which `wait_system_languages` starts once an
    // agent exists.
    let slots = system_slots(&seed);
    let plan: Vec<String> = [language_language.clone()]
        .into_iter()
        .chain(slots.iter().map(|(_, address)| address.clone()))
        .chain(seed.known_link_languages.iter().cloned())
        .collect();
    let total = plan.len() as u32;
    BOOT_PLAN.with(|map| {
        let mut map = map.borrow_mut();
        for (index, address) in plan.iter().enumerate() {
            map.insert(address.clone(), (index as u32 + 1, total));
        }
    });

    let language_language_only = crate::config::get_global_config()
        .language_language_only
        .unwrap_or(false);
    // The system slots are set before the language language is waited on:
    // a neighbourhood join or publish made while it is still loading reads
    // `neighbourhood_language()` and waits on that address's own record
    // (bounded, and failing with the language language's error), rather
    // than answering "not loaded" for a slot boot just had not reached.
    if !language_language_only {
        for (slot, address) in &slots {
            set_system_language(*slot, address.clone());
        }
    }

    let first = ensure_install(&language_language, Pipeline::HashOnly);
    wait_ready(&first)
        .await
        .map_err(|error| format!("the language language did not load: {error}"))?;

    if language_language_only {
        emit_phase("done", None);
        return Ok(());
    }

    // The rest of the plan installs at once: a call that needs one of them
    // waits on its record only, and the first to finish is the first to
    // serve. Each address's slot was set above, before the language
    // language's wait — whatever the outcome, as `sys.*_language =
    // Some(...)` is unconditional on native — so a caller that reads
    // `system_addresses` finds the record and waits on it rather than
    // answering "not loaded". The known link languages are not here:
    // their `init` can need the agent, so `wait_system_languages` starts
    // them, as `load_link_and_installed_languages` does on native.
    let mut records = Vec::with_capacity(slots.len());
    for (_, address) in slots {
        records.push((
            address.clone(),
            ensure_install(&address, Pipeline::HashOnly),
        ));
    }
    // One loop step between kicking and waiting: queued worker messages
    // (the first RPC frames of the page) run before the installs' awaits
    // pile onto the event loop.
    crate::rt::time::yield_now().await;
    for (address, record) in records {
        if let Err(error) = wait_ready(&record).await {
            log::error!("system language {address} failed to install: {error}");
        }
    }
    emit_phase("done", None);
    Ok(())
}

fn system_slots(seed: &BootSeed) -> Vec<(SystemSlot, String)> {
    [
        (SystemSlot::Agent, seed.agent_language.as_deref()),
        (
            SystemSlot::Neighbourhood,
            seed.neighbourhood_language.as_deref(),
        ),
        (
            SystemSlot::Perspective,
            seed.perspective_language.as_deref(),
        ),
    ]
    .into_iter()
    .filter_map(|(slot, address)| {
        address
            .filter(|address| !address.is_empty())
            .map(|address| (slot, address.to_string()))
    })
    .collect()
}

fn set_system_language(slot: SystemSlot, address: String) {
    SYSTEM_LANGUAGES.with(|sys| {
        let mut sys = sys.borrow_mut();
        match slot {
            SystemSlot::Agent => sys.agent = Some(address),
            SystemSlot::Neighbourhood => sys.neighbourhood = Some(address),
            SystemSlot::Perspective => sys.perspective = Some(address),
        }
    });
}

/// The language language's channel address: the legacy-format hash of the
/// seed's bundle. Native saves the embedded language language under
/// `legacy_content_hash` too, whatever `content_hash` produces: that is the
/// address the seed and the language language's own store know it by.
fn language_language_address(seed: &BootSeed) -> String {
    crate::content_hash::legacy_content_hash(&seed.language_language_bundle)
}

// ── The pipelines ──

/// The whole attempt for one address: resolve, verify, evaluate. The first
/// error ends it; `Ok(Some)` carries the meta the trusted path verified.
async fn run_pipeline(address: &str, pipeline: Pipeline) -> Result<Option<LanguageMeta>, String> {
    if super::is_registered(address) {
        return Ok(None);
    }
    let seed =
        boot::seed().ok_or_else(|| "install by address needs a seed: boot got none".to_string())?;

    // The language language's own bundle comes straight from the seed —
    // the trust root is never fetched through the store it opens.
    let language_language = language_language_address(&seed);
    if address == language_language {
        if seed.language_language_bundle.is_empty() {
            return Err("the seed carries no languageLanguageBundle".to_string());
        }
        return load_bundle(address, &seed.language_language_bundle)
            .await
            .map(|_| None);
    }

    // Everything below the language language is fetched through it.
    let first = ensure_install(&language_language, Pipeline::HashOnly);
    {
        let _wait = crate::logging::span(format!("language.waitLL [{address}]"));
        wait_ready(&first)
            .await
            .map_err(|error| format!("the language language is not available: {error}"))?;
    }

    match pipeline {
        Pipeline::HashOnly => run_hash_only(address, &language_language)
            .await
            .map(|_| None),
        Pipeline::Trusted => run_trusted(address, &language_language, &seed).await,
        Pipeline::Local { source, meta } => {
            require_requested_hash(address, &source)?;
            load_bundle(address, &source).await?;
            if !meta.name.is_empty() {
                set_language_name(address, &meta.name);
            }
            Ok(Some(meta))
        }
    }
}

/// `install_language`/`fetch_language` (languages/mod.rs): the source must
/// hash to the address it was fetched under; nothing else is checked.
async fn run_hash_only(address: &str, language_language: &str) -> Result<(), String> {
    let source = verified_source(address, language_language).await?;
    load_bundle(address, &source).await
}

/// The check every fetched bundle passes right before `load_bundle`
/// registers it under `address`: the exact bytes the loader runs hash to
/// the requested content address, as `fetch_language`'s `verify` checks
/// them on native. Without it a store can answer a request for one address
/// with a valid signed meta and bundle of another — every earlier check is
/// about the meta — and that bundle registers under an address that does
/// not name it.
fn require_requested_hash(address: &str, source: &str) -> Result<(), String> {
    if !crate::content_hash::verify_content_address(address, source) {
        return Err(format!(
            "install_language: hash mismatch for {address}. \
             The language language returned source that does not match \
             the requested content address; refusing to install."
        ));
    }
    Ok(())
}

/// A verified bundle's place in the web file store — `bundle_path` is the
/// content address itself, so a stored bundle is what its name claims or
/// the hash check on it fails and the fetch runs anyway. A reload then
/// skips the fetch entirely: the source is read, verified and loaded from
/// the store, and nothing goes through the language language's queue.
fn cached_bundle(address: &str) -> Option<String> {
    crate::web::fs::read_to_string(bundle_path(address))
        .ok()
        .filter(|source| !source.trim().is_empty())
}

/// The bundle that hashes to `address`: from the file store's cache when it
/// verifies (a reload's fast path), else fetched, verified and cached for
/// the next boot. Verification always runs — the cache answers for bytes
/// that prove themselves against the requested address, and bytes written
/// between boots that no longer hash to it are fetched fresh.
async fn verified_source(address: &str, language_language: &str) -> Result<String, String> {
    if let Some(source) = cached_bundle(address) {
        if crate::content_hash::verify_content_address(address, &source) {
            return Ok(source);
        }
        log::warn!("the cached bundle for {address} did not verify; fetching it again");
    }
    yield_now().await;
    let source = {
        let _fetch = crate::logging::span(format!("language.fetchSource [{address}]"));
        fetch_source(language_language, address).await?
    };
    yield_now().await;
    require_requested_hash(address, &source)?;
    if let Err(error) = crate::web::fs::write(bundle_path(address), &source) {
        log::warn!("the verified bundle for {address} could not be cached: {error}");
    }
    yield_now().await;
    Ok(source)
}

/// One loop step so an install's synchronous stretches (the hash check, the
/// loader call's setup) never keep the worker's message loop for long —
/// the RPC of the page and the other installs get their frame between
/// steps.
async fn yield_now() {
    crate::rt::time::yield_now().await;
}

/// `language_by_ref` (languages/mod.rs): proof, then author (or a trusted
/// template source), then the hash check and the load.
async fn run_trusted(
    address: &str,
    language_language: &str,
    seed: &BootSeed,
) -> Result<Option<LanguageMeta>, String> {
    let expression = fetch_meta_expression(language_language, address).await?;
    if !proof_valid(&expression) {
        return Err("Language to be installed does not have valid proof".to_string());
    }

    let data = meta_data(&expression);
    let mut meta: LanguageMeta = serde_json::from_value(data.clone()).unwrap_or_default();
    meta.author = expression.author.clone();
    meta.address = address.to_string();
    if meta.templated.is_none() {
        meta.templated = Some(false);
    }
    let trusted = trusted_agents(seed);

    if trusted.contains(&expression.author) {
        // Trusted author: the meta must name the requested address — a meta
        // signed for another language does not install here — and the
        // fetched source must hash to that same address, the one the bundle
        // registers under. Native gets the second half from
        // `install_language` re-checking the source against the requested
        // address inside `fetch_language`; here it is `require_requested_hash`.
        let meta_address = data.get("address").and_then(|a| a.as_str()).unwrap_or("");
        if meta_address.is_empty() {
            return Err(format!(
                "Could not find 'address' value inside languageMetaData: {data}"
            ));
        }
        if meta_address != address {
            return Err(format!(
                "Language meta for {address} carries address {meta_address}: \
                 a meta that names another language does not install"
            ));
        }
        let source = verified_source(address, language_language).await?;
        load_bundle(address, &source).await?;
        if !meta.name.is_empty() {
            set_language_name(address, &meta.name);
        }
        return Ok(Some(meta));
    }

    // Untrusted author: only a templated language may still install — its
    // meta must name template params and a template source whose own meta
    // was signed by a trusted agent, and templating that source must
    // produce the hash the fetched bundle's address claims.
    let applied = meta.template_applied_params.clone().unwrap_or_default();
    let template_source = meta
        .template_source_language_address
        .clone()
        .unwrap_or_default();
    if applied.is_empty() || template_source.is_empty() {
        return Err(format!(
            "Language not created by trusted agent: {} and is not templated... \
             aborting language install. Language metadata: {}",
            expression.author,
            serde_json::to_string(&data).unwrap_or_default()
        ));
    }

    let source_expression = fetch_meta_expression(language_language, &template_source).await?;
    // The template's own meta is the approval: its proof must verify, its
    // author must be trusted, and its signed data must name `template_source`
    // — else a store can claim any DID published this template, or that a
    // meta signed for another language did.
    if !proof_valid(&source_expression) {
        return Err(
            "The meta of the language's template source does not have valid proof".to_string(),
        );
    }
    if !trusted.contains(&source_expression.author) {
        return Err(
            "Agent which created source language for language trying to be installed \
             is not a trustedAgent... aborting language install"
                .to_string(),
        );
    }
    let source_meta_data = meta_data(&source_expression);
    let source_meta_address = source_meta_data
        .get("address")
        .and_then(|a| a.as_str())
        .unwrap_or("");
    if source_meta_address != template_source {
        return Err(format!(
            "Language meta for the template source carries address {source_meta_address}: \
             a meta that names another language does not approve this template"
        ));
    }

    let template_params: serde_json::Map<String, JsonValue> = serde_json::from_str(&applied)
        .map_err(|e| format!("Failed to parse template params: {e}"))?;
    let template_bundle = verified_source(&template_source, language_language).await?;
    let templated = apply_template_on_source(
        language_language,
        &template_source,
        &template_bundle,
        template_params,
    )
    .await?;

    let source = verified_source(address, language_language).await?;
    // `templated.meta.address` is what `content_hash` gives the re-templated
    // bundle; the fetched source must hash to it in whatever format it uses.
    if !crate::content_hash::verify_content_address(&templated.meta.address, &source) {
        return Err(format!(
            "Templating of original source language did not result in the language \
             at {address}. Re-templated address: {}",
            templated.meta.address
        ));
    }
    load_bundle(address, &source).await?;
    if !meta.name.is_empty() {
        set_language_name(address, &meta.name);
    }
    Ok(Some(meta))
}

// ── The store's answers ──

/// `expressionGet` on the language language: the meta expression the store
/// serves for `address`, its `data` untouched — the proof's signature
/// covers the data exactly as it was signed.
async fn fetch_meta_expression(
    language_language: &str,
    address: &str,
) -> Result<Expression<JsonValue>, String> {
    let _meta = crate::logging::span(format!("language.fetchMeta [{address}]"));
    let value = language::expression_get(language_language, address)
        .await
        .map_err(|e| e.to_string())?
        .ok_or_else(|| {
            LanguageError::NotFound {
                address: address.to_string(),
            }
            .to_string()
        })?;
    serde_json::from_value(value).map_err(|e| format!("Failed to parse language meta: {e}"))
}

/// The expression's `data` as an object: a meta whose data is its own JSON
/// text (native's `language_meta` unwraps it the same way).
fn meta_data(expression: &Expression<JsonValue>) -> JsonValue {
    match &expression.data {
        JsonValue::String(text) => serde_json::from_str::<JsonValue>(text).unwrap_or_default(),
        data => data.clone(),
    }
}

/// `languageGetSource` on the store: the bundle's text. An absent or empty
/// answer is refused the way native's fetch refuses the nullish strings.
async fn fetch_source(language_language: &str, address: &str) -> Result<String, String> {
    let result = call_concurrent(language_language, LANGUAGE_GET_SOURCE, vec![json!(address)])
        .await
        .map_err(|e| format!("Failed to get language source: {e}"))?;
    let source = match result {
        JsonValue::String(text) => text,
        other if other.is_null() => String::new(),
        other => serde_json::to_string(&other).unwrap_or_default(),
    };
    if source.trim().is_empty() {
        return Err(format!(
            "Could not get language source for {address} — the address may be \
             unknown to the language language"
        ));
    }
    Ok(source)
}

/// `verify_expression_proof` for the web executor: the signature holds under
/// the expression's own `did:key` author (`signatures::signature_holds`).
/// Not `signatures::verify`: the web identity has no key map, so its link
/// verdict for any author but this executor's agents is `cantCheck`, and no
/// published meta would ever verify. Whether the author is trusted is the
/// separate check after this one. Native asks the identity service first for
/// a `did:scid` author; the web executor has none, so only a `did:key` author
/// can prove — anything else answers not verified here.
fn proof_valid(expression: &Expression<JsonValue>) -> bool {
    if expression.proof.signature.is_empty() {
        return false;
    }
    crate::agent::signatures::signature_holds(expression)
}

/// The DIDs a meta's author may be: the runtime's list (the database's plus
/// the executor's own DID — the stub's answer, as native's is the seed's
/// plus the database's) and the seed's `trustedAgents` beside them.
fn trusted_agents(seed: &BootSeed) -> Vec<String> {
    let mut trusted = crate::runtime_service::RuntimeService::trusted_agents();
    for did in &seed.trusted_agents {
        if !trusted.contains(did) {
            trusted.push(did.clone());
        }
    }
    trusted
}

/// A verified bundle to the page's loader: it imports the source,
/// registers the module's exports under `address` and runs `init`. The
/// settings are the seed's `languageSettings[address]` as `languageSettings()`
/// answers them.
///
/// An address latches uninstallable only when the load really reached a host
/// capability the web executor lacks: `init` rejected with the `ad4m:host`
/// shim's structured error (`code: "AD4M_HOST_UNSUPPORTED"`,
/// `capability: "holochain"`, read by field in `unsupported_capability`).
/// The bundle's text is not inspected: a comment or string that mentions
/// Holochain, or an optional code path `init` never runs, loads normally.
async fn load_bundle(address: &str, source: &str) -> Result<(), String> {
    let settings = boot::language_settings(address)
        .map(|settings| settings.to_string())
        .unwrap_or_else(|| "null".to_string());
    let _load = crate::logging::span(format!("language.load [{address}]"));
    match call_language_loader(address, source, &settings).await {
        Ok(()) => Ok(()),
        Err(failure) if failure.unsupported.as_deref() == Some("holochain") => {
            UNINSTALLABLE.with(|set| {
                set.borrow_mut().insert(address.to_string());
            });
            Err(format!(
                "language {address} needs Holochain, which the web executor does not run \
                 (its init called a Holochain host function: {})",
                failure.message
            ))
        }
        Err(failure) => Err(failure.message),
    }
}

// ── Templated languages ──

/// Where `language.applyTemplate` keeps a templated bundle in the web file
/// store: native's `languages/<hash>/bundle.js` under the web root.
pub fn bundle_path(address: &str) -> String {
    format!("/ad4m-web/languages/{address}/bundle.js")
}

/// `language.applyTemplate` (api/languages_ws.rs `apply_template`) on the
/// web executor. Template `template_address` from the store's source (no
/// Holochain DNA step: a source with a `var happ = ` line is refused), save
/// the bundle in the web file store, publish `{ bundle, meta }` through the
/// language language's `expressionCreate` (the host channel), then hand the
/// bundle to the page's loader under its hash. Answers the address and name.
pub async fn apply_template_and_publish(
    template_address: &str,
    template_data: serde_json::Map<String, JsonValue>,
) -> Result<(String, String), String> {
    let seed = boot::seed()
        .ok_or_else(|| "language.applyTemplate needs a seed: boot got none".to_string())?;
    let language_language = language_language_address(&seed);
    wait_ready(&ensure_install(&language_language, Pipeline::HashOnly))
        .await
        .map_err(|error| {
            format!("Language language not loaded - cannot apply template and publish: {error}")
        })?;

    let source = verified_source(template_address, &language_language).await?;
    if source.split('\n').any(|line| line.contains("var happ = ")) {
        return Err(format!(
            "language.applyTemplate: template {template_address} carries a Holochain DNA \
             (`var happ = `); the web executor has no conductor to template it"
        ));
    }
    // The bytes the DNA check passed are the bytes templated: a second fetch
    // could answer a different bundle (native's apply_template_local fetches
    // once too).
    let input =
        apply_template_on_source(&language_language, template_address, &source, template_data)
            .await?;
    let address = input.meta.address.clone();
    let name = input.meta.name.clone();

    crate::web::fs::write(bundle_path(&address), &input.bundle)
        .map_err(|e| format!("Failed to save templated language bundle: {e}"))?;

    let content = serde_json::to_value(&input)
        .map_err(|e| format!("Failed to serialize language input: {e}"))?;
    language::expression_create(&language_language, content)
        .await
        .map_err(|e| format!("Failed to publish language: {e}"))?;

    let record = ensure_install(
        &address,
        Pipeline::Local {
            source: input.bundle,
            meta: input.meta,
        },
    );
    wait_ready(&record).await?;
    Ok((address, name))
}

/// `language_apply_template_on_source` (languages/mod.rs) without the
/// Holochain DNA step: fetch the template's meta through the store, take
/// the source the caller already fetched and checked, substitute the applied params into it, and answer the input the
/// templated bundle claims — `meta.address` is the hash the caller's
/// fetched source must produce.
async fn apply_template_on_source(
    language_language: &str,
    template_address: &str,
    source: &str,
    mut template_data: serde_json::Map<String, JsonValue>,
) -> Result<LanguageLanguageInput, String> {
    let expression = fetch_meta_expression(language_language, template_address).await?;
    let mut source_lines: Vec<String> = source.split('\n').map(String::from).collect();

    // `orderObject`: the substitution must be deterministic, so the hash is.
    let mut keys: Vec<String> = template_data.keys().cloned().collect();
    keys.sort();
    let mut sorted = serde_json::Map::new();
    for key in keys {
        if let Some(value) = template_data.remove(&key) {
            sorted.insert(key, value);
        }
    }
    template_data = sorted;

    apply_template_data(&mut source_lines, &template_data);
    let unfilled = unfilled_template_variables(&source_lines);
    if !unfilled.is_empty() {
        return Err(format!(
            "template variable(s) {} left unfilled; the template data has {:?}",
            unfilled.join(", "),
            template_data.keys().collect::<Vec<_>>()
        ));
    }

    let data = meta_data(&expression);
    let mut meta: LanguageMeta = serde_json::from_value(data).unwrap_or_default();
    if let Some(JsonValue::String(name)) = template_data.get("name") {
        meta.name = name.clone();
    }
    if let Some(JsonValue::String(description)) = template_data.get("description") {
        meta.description = Some(description.clone());
    }
    meta.template_applied_params =
        Some(serde_json::to_string(&JsonValue::Object(template_data)).unwrap_or_default());
    meta.template_source_language_address = Some(template_address.to_string());
    meta.address = language_hash(&source_lines.join("\n"));
    Ok(LanguageLanguageInput {
        bundle: source_lines.join("\n"),
        meta,
    })
}

/// `LanguageController::unfilled_template_variables` (languages/mod.rs),
/// copied: the `//!@ad4m-template-variable` markers whose declaration still
/// holds the unfilled placeholder.
fn unfilled_template_variables(source_lines: &[String]) -> Vec<String> {
    let declaration =
        regex::Regex::new(r#"(?:var|const|let) ([a-zA-Z0-9_-]+)\s*=\s*"(.*)""#).unwrap();
    source_lines
        .windows(2)
        .filter(|pair| pair[0].contains("//!@ad4m-template-variable"))
        .filter_map(|pair| declaration.captures(&pair[1]))
        .filter(|c| &c[2] == "<to-be-filled>")
        .map(|c| c[1].to_string())
        .collect()
}

/// `LanguageController::apply_template_data` (languages/mod.rs), copied:
/// each `//!@ad4m-template-variable` marker's next line has its declared
/// variable rewritten to the params' value, as a JSON literal.
fn apply_template_data(
    source_lines: &mut Vec<String>,
    template_data: &serde_json::Map<String, JsonValue>,
) {
    let ad4m_template_pattern = "//!@ad4m-template-variable";
    let indexes: Vec<usize> = source_lines
        .iter()
        .enumerate()
        .filter(|(_, line)| line.contains(ad4m_template_pattern))
        .map(|(i, _)| i)
        .collect();

    let patterns = [
        regex::Regex::new(r"var ([a-zA-Z0-9_-]+)").unwrap(),
        regex::Regex::new(r"const ([a-zA-Z0-9_-]+)").unwrap(),
        regex::Regex::new(r"let ([a-zA-Z0-9_-]+)").unwrap(),
    ];

    for &marker_index in &indexes {
        let variable_index = marker_index + 1;
        if variable_index >= source_lines.len() {
            continue;
        }
        let variable_line = source_lines[variable_index].clone();
        for pattern in &patterns {
            if let Some(captures) = pattern.captures(&variable_line) {
                let full_match = captures.get(0).unwrap().as_str();
                let parts: Vec<&str> = full_match.splitn(2, ' ').collect();
                if parts.len() != 2 {
                    continue;
                }
                let variable_type = parts[0];
                let variable_name = parts[1];
                if let Some(value) = template_data.get(variable_name) {
                    // The templated value goes in as a JSON literal, a strict
                    // subset of JS expressions — as native writes it.
                    let literal = serde_json::to_string(value).unwrap_or_else(|_| match value {
                        JsonValue::String(s) => format!("\"{s}\""),
                        other => other.to_string(),
                    });
                    source_lines[variable_index] =
                        format!("{variable_type} {variable_name} = {literal}");
                }
            }
        }
    }
}
