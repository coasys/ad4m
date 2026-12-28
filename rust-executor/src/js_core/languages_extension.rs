use deno_core::op2;
use serde_json::Value as JsonValue;
use std::cell::RefCell;
use std::collections::HashMap;
use std::sync::{Arc, RwLock};

use crate::{
    js_core::error::AnyhowWrapperError,
    types::PerspectiveDiff,
    types::{PerspectiveExpression, PerspectiveState},
};

use super::language_kv::{language_kv_delete, language_kv_get, language_kv_list, language_kv_put};
use super::IsolateState;

lazy_static::lazy_static! {
    /// Global registry mapping cell_id hex key ("dnaHash:agentPubkey") → language_address.
    /// Populated by the per-language runtimes when they call registerDNAs.
    /// Read by the central Holochain signal loop to route signals to per-language runtimes.
    pub static ref HOLOCHAIN_SIGNAL_HANDLERS: Arc<RwLock<HashMap<String, String>>> =
        Arc::new(RwLock::new(HashMap::new()));
}

/// The address of the language this isolate runs, if `claimed` names it. The
/// `LANGUAGE_CONTROLLER` ops take the address from language code, and a language could name
/// another neighbourhood's link language (its address is public in the neighbourhood URL):
/// inject link diffs into that perspective, forge its sync state, address signals for it or
/// route its Holochain signals to itself. Each `LANGUAGE_CONTROLLER` op in this file acts for
/// its own isolate's language only, so a call that names another one is refused, like
/// `PUBSUB.publish`.
///
/// Not covered (follow-up): the `HOLOCHAIN_SERVICE` ops
/// (`holochain_service/holochain_service_extension.rs`) still take an app id from language
/// code, so a language can name another language's Holochain app.
fn own_language(claimed: &str) -> Result<String, AnyhowWrapperError> {
    let own = try_with_isolate_state(|state| state.language_address.clone())
        .flatten()
        .ok_or_else(|| anyhow::anyhow!("No language is loaded in this runtime"))?;
    if claimed != own {
        let claimed: String = claimed.chars().take(100).collect();
        log::warn!("Language {own} tried to act for language {claimed:?}; refused");
        return Err(anyhow::anyhow!(
            "A language may only act for itself, not for language {claimed:?}"
        )
        .into());
    }
    Ok(own)
}

#[op2]
fn perspective_diff_received(
    #[serde] diff: PerspectiveDiff,
    #[string] language_address: String,
) -> Result<(), AnyhowWrapperError> {
    let own = own_language(&language_address)?;
    crate::perspectives::handle_perspective_diff_from_link_language(diff, own);
    Ok(())
}

/// Like `perspective_diff_received`, but resolves once the diff is stored, and
/// rejects if it was not. A link language that moves its own revision past a
/// diff awaits this first.
///
/// `fn -> impl Future`, not `async fn`: the body up to the returned future
/// runs when the language's call is dispatched, in the order of those calls —
/// the apply is queued on the language's host queue then
/// (`apply_perspective_diff_from_link_language` documents why). An `async fn`
/// body would not run until the first poll, which the op driver may do after a
/// later call's, so a removal could queue ahead of its add.
#[op2(async(lazy))]
fn perspective_diff_applied(
    #[serde] diff: PerspectiveDiff,
    #[string] language_address: String,
) -> impl std::future::Future<Output = Result<(), AnyhowWrapperError>> {
    let applied = own_language(&language_address)
        .map(|own| crate::perspectives::apply_perspective_diff_from_link_language(diff, own));
    async move {
        match applied {
            Err(e) => Err(e),
            Ok(applied) => applied.await.map_err(|e| anyhow::anyhow!("{e}").into()),
        }
    }
}

#[op2]
fn sync_state_changed(
    #[serde] state: PerspectiveState,
    #[string] language_address: String,
) -> Result<(), AnyhowWrapperError> {
    let own = own_language(&language_address)?;
    crate::perspectives::handle_sync_state_changed_from_link_language(state, own);
    Ok(())
}

#[op2]
fn telepresence_signal_received(
    #[serde] signal: PerspectiveExpression,
    #[string] language_address: String,
    #[string] recipient_did: Option<String>,
) -> Result<(), AnyhowWrapperError> {
    let own = own_language(&language_address)?;
    crate::perspectives::handle_telepresence_signal_from_link_language(signal, own, recipient_did);
    Ok(())
}

/// Drop every `HOLOCHAIN_SIGNAL_HANDLERS` entry that routes to the given
/// language address. Called from `LanguageController::language_remove`
/// so signals arriving after a removal don't keep trying to execute on a
/// teardown-ed runtime and spamming NotFound warnings in the log.
pub fn drop_holochain_signal_handlers_for_language(language_address: &str) {
    match HOLOCHAIN_SIGNAL_HANDLERS.write() {
        Ok(mut map) => {
            map.retain(|_cell_id, addr| addr != language_address);
        }
        Err(poisoned) => {
            log::warn!(
                "HOLOCHAIN_SIGNAL_HANDLERS lock was poisoned; recovering and retaining anyway"
            );
            let mut map = poisoned.into_inner();
            map.retain(|_cell_id, addr| addr != language_address);
        }
    }
}

/// Routes the Holochain signals of cell `cell_id_key` to this isolate's language. A cell
/// another loaded language already routes keeps its route: one language cannot take another's
/// signals. The route goes when that language is removed
/// ([`drop_holochain_signal_handlers_for_language`]).
#[op2(fast)]
fn register_holochain_signal_handler(
    #[string] cell_id_key: String,
    #[string] language_address: String,
) -> Result<(), AnyhowWrapperError> {
    let language_address = own_language(&language_address)?;
    // Synchronous write into the global map. The previous implementation
    // used a `tokio::sync::RwLock` and a fire-and-forget `tokio::spawn` to
    // perform the write, which returned from the op before the mapping
    // was actually installed. Any Holochain signal arriving during that
    // async gap (e.g. a peer-join from the DNA that was literally just
    // registered) would miss the handler entry and drop the signal with
    // only a debug-level log. Using a `std::sync::RwLock` lets us write
    // synchronously inside the op, so `registerDNAs` has full
    // happens-before ordering by the time it returns to JS. A poisoned lock means some previous writer panicked, but the map itself is still usable.
    let mut map = HOLOCHAIN_SIGNAL_HANDLERS
        .write()
        .unwrap_or_else(|poisoned| {
            log::warn!(
                "HOLOCHAIN_SIGNAL_HANDLERS lock was poisoned; recovering and inserting anyway"
            );
            poisoned.into_inner()
        });
    match map.get(&cell_id_key) {
        Some(owner) if *owner != language_address => log::warn!(
            "Language {language_address} tried to take the Holochain signals of cell \
             {cell_id_key}, which language {owner} receives; refused"
        ),
        _ => {
            map.insert(cell_id_key, language_address);
        }
    }
    Ok(())
}

#[op2]
fn ad4m_signal_emitted(
    #[serde] signal: JsonValue,
    #[string] language_address: String,
) -> Result<(), AnyhowWrapperError> {
    let language_address = own_language(&language_address)?;
    // Spec §7.5 `emitSignal` is defined as an arbitrary language→runtime
    // signal — no perspective/recipient envelope, no specific shape.
    //
    // The legacy implementation published onto NEIGHBOURHOOD_SIGNAL_TOPIC
    // wrapped in `{ signal, languageAddress }`, but every subscriber on
    // that topic deserializes payloads as `NeighbourhoodSignalFilter`
    // (`{ perspective, signal, recipient }`). The wrong-shape publish
    // silently failed deserialization in each subscriber — so every
    // `emitSignal` from a flat Language quietly disappeared, with no
    // error surface for the author to notice.
    //
    // Until a dedicated `AD4M_SIGNAL_TOPIC` + SSE subscription is
    // wired (tracked as a post-refactor follow-up — see Phase F of
    // docs-src/language-interface-migration-plan.md), route through the
    // telepresence path when the payload happens to be a
    // PerspectiveExpression — that's the only shape a current subscriber
    // can actually deliver. For everything else, warn loudly instead of
    // publishing onto a topic whose consumers cannot deserialize us.
    match serde_json::from_value::<PerspectiveExpression>(signal.clone()) {
        Ok(perspective_signal) => {
            crate::perspectives::handle_telepresence_signal_from_link_language(
                perspective_signal,
                language_address,
                None,
            );
        }
        Err(_) => {
            log::warn!(
                "emitSignal from language `{}` dropped: payload is not a \
                 PerspectiveExpression and no generic ad4m-signal topic is \
                 wired yet. Payload: {}",
                language_address,
                serde_json::to_string(&signal).unwrap_or_default()
            );
        }
    }
    Ok(())
}

// ============================================================================
// Language context getters — set by JsCore before calling init()
// ============================================================================

thread_local! {
    static ISOLATE_STATE: RefCell<Option<IsolateState>> = const { RefCell::new(None) };
}

/// Initialize the thread-local isolate state with the language context.
/// Must be called by LanguageRuntime before init_for_language().
pub fn init_isolate_state(state: IsolateState) {
    ISOLATE_STATE.with(|cell| {
        *cell.borrow_mut() = Some(state);
    });
    // The storage calls from now on go to this language's store.
    super::language_kv::reset();
}

/// Read the current isolate state (for use in op functions).
///
/// Returns `None` if the isolate state has not been initialized yet so
/// callers can convert the absence into an op-level error instead of a
/// panic that would abort the entire v8 isolate. The previous
/// `expect("IsolateState not set")` behavior meant any op call in a
/// pre-init code path (e.g. a language's module-top-level `emitSignal`
/// logging) crashed the whole Language worker instead of throwing a
/// catchable error into JS.
pub fn try_with_isolate_state<R>(f: impl FnOnce(&IsolateState) -> R) -> Option<R> {
    ISOLATE_STATE.with(|cell| {
        let borrowed = cell.borrow();
        borrowed.as_ref().map(f)
    })
}

/// Panicking variant kept for callers that are structurally past init.
pub fn with_isolate_state<R>(f: impl FnOnce(&IsolateState) -> R) -> R {
    ISOLATE_STATE.with(|cell| {
        let borrowed = cell.borrow();
        let state = borrowed.as_ref().expect("IsolateState not set");
        f(state)
    })
}

#[op2]
#[string]
fn language_storage_directory() -> Result<String, AnyhowWrapperError> {
    try_with_isolate_state(|state| state.language_storage_directory.clone())
        .flatten()
        .ok_or_else(|| anyhow::anyhow!("languageStorageDirectory not set yet").into())
}

#[op2]
#[string]
fn language_address() -> Result<String, AnyhowWrapperError> {
    try_with_isolate_state(|state| state.language_address.clone())
        .flatten()
        .ok_or_else(|| anyhow::anyhow!("languageAddress not set yet").into())
}

#[op2]
#[string]
fn language_settings() -> Result<String, AnyhowWrapperError> {
    try_with_isolate_state(|state| state.language_settings.clone())
        .flatten()
        .ok_or_else(|| anyhow::anyhow!("languageSettings not set yet").into())
}

deno_core::extension!(
    language_service,
    ops = [
        perspective_diff_received,
        perspective_diff_applied,
        sync_state_changed,
        telepresence_signal_received,
        register_holochain_signal_handler,
        ad4m_signal_emitted,
        language_storage_directory,
        language_address,
        language_settings,
        language_kv_get,
        language_kv_put,
        language_kv_delete,
        language_kv_list,
    ],
    esm_entry_point = "ext:language_service/languages_extension.js",
    esm = [dir "src/js_core", "languages_extension.js"]
);

#[cfg(test)]
mod tests {
    use super::*;
    use crate::perspectives::perspective_instance::PerspectiveInstance;
    use crate::types::PerspectiveHandle;

    /// `LANGUAGE_CONTROLLER` took the language address from language code, so a language could
    /// name another neighbourhood's link language: forge its sync state, inject diffs and
    /// signals into its perspective, or take its cells' Holochain signals. Now each op acts for
    /// the isolate's own language: a call naming another is refused, and another language's
    /// cell route stays.
    #[tokio::test]
    async fn a_language_cannot_act_for_another_language() {
        let run = uuid::Uuid::new_v4().to_string();
        let (own, victim) = (format!("own-{run}"), format!("victim-{run}"));
        let handle = PerspectiveHandle {
            uuid: format!("victim-perspective-{run}"),
            ..Default::default()
        };
        crate::perspectives::register_perspective(
            handle.uuid.clone(),
            PerspectiveInstance::new(handle.clone(), None),
        );
        crate::perspectives::register_link_language_perspective(victim.clone(), handle.clone());
        let victim_cell = format!("victim-cell-{run}");
        HOLOCHAIN_SIGNAL_HANDLERS
            .write()
            .unwrap()
            .insert(victim_cell.clone(), victim.clone());

        let dir = tempfile::tempdir().unwrap();
        let runtime = crate::languages::language_runtime::LanguageRuntime::new(
            own.clone(),
            dir.path().to_path_buf(),
            false,
        );
        runtime.init().await.unwrap();
        let mut state = IsolateState::new();
        state.language_address = Some(own.clone());
        init_isolate_state(state);

        let call = |op: &str, args: String| {
            format!(
                r#"(async () => LANGUAGE_CONTROLLER.{op}({args}))().then(
                    () => "ok", e => "refused: " + (e && e.message))"#
            )
        };
        let lit = |s: &str| serde_json::to_string(s).unwrap();
        let signal = r#"{ author: "did:key:x", timestamp: "", data: { links: [] }, proof: { signature: "", key: "" } }"#;
        let diff = "{ additions: [], removals: [] }";
        for (address, expected) in [(&victim, "refused: A language may only act"), (&own, "ok")] {
            let a = lit(address);
            for script in [
                call("syncStateChanged", format!(r#""SYNCED", {a}"#)),
                call("perspectiveDiffReceived", format!("{diff}, {a}")),
                call("telepresenceSignalReceived", format!("{signal}, {a}, null")),
                call("ad4mSignalEmitted", format!("{signal}, {a}")),
                call(
                    "registerHolochainSignalHandler",
                    format!("{}, {a}", lit(&format!("cell-{address}"))),
                ),
            ] {
                let out = runtime.execute(&script).await.unwrap();
                assert!(out.contains(expected), "{address}: {script}: {out}");
            }
        }
        let take = call(
            "registerHolochainSignalHandler",
            format!("{}, {}", lit(&victim_cell), lit(&own)),
        );
        runtime.execute(&take).await.unwrap();

        tokio::time::sleep(std::time::Duration::from_millis(300)).await;
        let victim_state = crate::perspectives::get_perspective(&handle.uuid)
            .unwrap()
            .persisted
            .load()
            .state
            .clone();
        assert_eq!(
            victim_state, handle.state,
            "the victim's sync state was forged"
        );
        let routes = HOLOCHAIN_SIGNAL_HANDLERS.read().unwrap().clone();
        assert_eq!(
            routes.get(&victim_cell),
            Some(&victim),
            "the cell was taken"
        );
        assert_eq!(routes.get(&format!("cell-{victim}")), None);
        assert_eq!(routes.get(&format!("cell-{own}")), Some(&own));
        drop_holochain_signal_handlers_for_language(&own);
        drop_holochain_signal_handlers_for_language(&victim);
        crate::perspectives::unregister_perspective(&handle.uuid);
    }

    /// `perspectiveDiffApplied` resolves only once the diff is stored, and rejects
    /// otherwise. p-diff-sync moves its revision past a diff only after it resolved,
    /// so a diff that was not stored is pulled again (it used to be lost for good).
    #[tokio::test]
    async fn perspective_diff_applied_rejects_a_diff_it_did_not_store() {
        let run = uuid::Uuid::new_v4().to_string();
        let (own, other) = (format!("own-{run}"), format!("other-{run}"));
        let dir = tempfile::tempdir().unwrap();
        let runtime = crate::languages::language_runtime::LanguageRuntime::new(
            own.clone(),
            dir.path().to_path_buf(),
            false,
        );
        runtime.init().await.unwrap();
        let mut state = IsolateState::new();
        state.language_address = Some(own.clone());
        init_isolate_state(state);

        let apply = |address: &str| {
            format!(
                r#"(async () => LANGUAGE_CONTROLLER.perspectiveDiffApplied(
                    {{ additions: [], removals: [] }}, {}))().then(
                    () => "ok", e => "refused: " + (e && e.message))"#,
                serde_json::to_string(address).unwrap()
            )
        };

        // No perspective uses this link language: nothing was stored.
        let out = runtime.execute(&apply(&own)).await.unwrap();
        assert!(out.contains("refused: No perspective found"), "{out}");
        // Another language's address is refused, as for the other ops.
        let out = runtime.execute(&apply(&other)).await.unwrap();
        assert!(out.contains("refused: A language may only act"), "{out}");

        // Once a perspective uses it, the diff is stored and the call resolves.
        let handle = PerspectiveHandle {
            uuid: format!("own-perspective-{run}"),
            ..Default::default()
        };
        crate::perspectives::register_perspective(
            handle.uuid.clone(),
            PerspectiveInstance::new(handle.clone(), None),
        );
        crate::perspectives::register_link_language_perspective(own.clone(), handle.clone());
        let out = runtime.execute(&apply(&own)).await.unwrap();
        assert!(out.contains("ok"), "{out}");
        crate::perspectives::unregister_perspective(&handle.uuid);
    }
}
