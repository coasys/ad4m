//! A perspective's link-language lifecycle on the web executor (S13b): attach,
//! detach, attach another language. The instance's attached language slot and
//! the emit routing follow the handle's `neighbourhood`: a detached
//! perspective ingests nothing the language emits and stays Private, and a
//! re-attached one commits through the new language — not the old one.
#![cfg(target_arch = "wasm32")]

use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::time::Duration;

use rust_executor::agent::{AgentContext, AgentService};
use rust_executor::db::Ad4mDb;
use rust_executor::language_host as host;
use rust_executor::languages::capability::Capability;
use rust_executor::perspectives;
use rust_executor::perspectives::perspective_instance::PerspectiveInstance;
use rust_executor::rt;
use rust_executor::types::{
    Link, LinkExpression, LinkStatus, PerspectiveDiff, PerspectiveHandle, PerspectiveState,
};
use rust_executor::web::boot;
use serde_json::{json, Value as JsonValue};
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen]
extern "C" {
    #[wasm_bindgen(js_namespace = console)]
    fn log(s: &str);
}

/// Two rooms, one language address each.
const ROOM_A: &str = "QmWebLifecycleRoomA";
const ROOM_B: &str = "QmWebLifecycleRoomB";

thread_local! {
    /// The `perspectiveCommit` diffs each registered language got, by its
    /// address: what a room received, in these tests.
    static COMMITS: RefCell<HashMap<String, Vec<PerspectiveDiff>>> =
        RefCell::new(HashMap::new());
}

fn commits_for(address: &str) -> Vec<PerspectiveDiff> {
    COMMITS.with(|commits| commits.borrow().get(address).cloned().unwrap_or_default())
}

fn has_target(address: &str, target: &str) -> bool {
    commits_for(address)
        .iter()
        .flat_map(|diff| diff.additions.iter())
        .any(|link| link.data.target == target)
}

async fn serve(language: &str, export: &str, args_json: &str) -> Result<String, String> {
    match export {
        // Record the committed diff — what reached the room — and answer the
        // revision-less success a commit-only language gives.
        "perspectiveCommit" => {
            let args: Vec<JsonValue> =
                serde_json::from_str(args_json).map_err(|e| format!("commit args: {e}"))?;
            let diff: PerspectiveDiff =
                serde_json::from_value(args.into_iter().next().unwrap_or_default())
                    .map_err(|e| format!("commit diff: {e}"))?;
            COMMITS.with(|commits| {
                commits
                    .borrow_mut()
                    .entry(language.to_string())
                    .or_default()
                    .push(diff);
            });
            Ok("null".to_string())
        }
        // The remote holds nothing: the publish push commits straight to the
        // language.
        "perspectiveSyncRender" => Ok(json!({ "links": [] }).to_string()),
        other => Err(format!("the test host has no export {other}")),
    }
}

/// The test languages' host, `call(language, export, argsJson)` answering a
/// JSON string as `web-executor/js/language-host.ts` does.
fn recording_host() -> js_sys::Function {
    let closure = Closure::wrap(Box::new(
        |language: String, export: String, args_json: String| -> js_sys::Promise {
            js_sys::Promise::new(&mut move |resolve, reject| {
                let language = language.clone();
                let export = export.clone();
                let args_json = args_json.clone();
                wasm_bindgen_futures::spawn_local(async move {
                    match serve(&language, &export, &args_json).await {
                        Ok(text) => {
                            let _ = resolve.call1(&JsValue::NULL, &JsValue::from_str(&text));
                        }
                        Err(message) => {
                            let _ = reject.call1(&JsValue::NULL, &JsValue::from_str(&message));
                        }
                    }
                });
            })
        },
    )
        as Box<dyn Fn(String, String, String) -> js_sys::Promise>);
    closure.into_js_value().unchecked_into()
}

/// The state these tests need, once per binary: an in-memory DB, a config
/// (the wallet and `add_perspective` read `get_global_config`; the data path
/// stays in `rt::fs`'s memory), the test agent (for
/// `create_signed_expression`), the language host channel and the two room
/// languages.
fn init_state() {
    if host::host_registered() {
        return;
    }
    // `unprepared`, not `default`: `Ad4mConfig::default` runs `prepare`,
    // which fills `app_data_path` from `home_dir` — absent under wasm.
    rust_executor::config::set_global_config(rust_executor::config::Ad4mConfig {
        app_data_path: Some("test-lifecycle".to_string()),
        ..rust_executor::config::Ad4mConfig::unprepared()
    });
    rust_executor::utils::set_languages_directory("test-lifecycle");
    host::register_language_host(recording_host()).expect("the host registers once");
    Ad4mDb::init_global_instance(":memory:").expect("in-memory db");
    AgentService::init_global_test_instance();
    for room in [ROOM_A, ROOM_B] {
        host::register_language(
            room,
            HashSet::from([Capability::PerspectiveCommit, Capability::PerspectiveRender]),
        );
    }
}

/// Poll `check` until it returns `Some`, up to `timeout`. The loops this
/// waits on run on the same event loop, so a `sleep` between polls is enough.
async fn wait_for<T>(what: &str, mut check: impl FnMut() -> Option<T>, timeout: Duration) -> T {
    let deadline = rt::time::TimerInstant::now() + timeout;
    loop {
        if let Some(value) = check() {
            return value;
        }
        if rt::time::TimerInstant::now() >= deadline {
            panic!("{what} did not happen in {timeout:?}");
        }
        rt::time::sleep(Duration::from_millis(20)).await;
    }
}

async fn new_perspective(name: &str) -> PerspectiveInstance {
    let handle = PerspectiveHandle::new_from_name(name.to_string());
    let uuid = handle.uuid.clone();
    perspectives::add_perspective(handle, None)
        .await
        .expect("add_perspective");
    perspectives::get_perspective(&uuid).expect("the perspective is registered")
}

/// Wait until the perspective's link language attached and the sync loop
/// marked it `Synced` (the test languages have no `perspective-sync` export,
/// so the loop marks the attach done itself).
async fn attached(perspective: &PerspectiveInstance) {
    let perspective = perspective.clone();
    wait_for(
        "the link language to attach",
        move || {
            let state = perspective.persisted.try_lock().ok()?.state.clone();
            (state == PerspectiveState::Synced).then_some(())
        },
        Duration::from_secs(10),
    )
    .await;
}

/// A signed link expression, as a real diff's addition is signed by its
/// author: `retain_ingestible` drops an unverifiable one.
fn signed_link(target: &str) -> LinkExpression {
    rust_executor::agent::create_signed_expression(
        Link {
            source: "test://lifecycle/source".to_string(),
            predicate: Some("test://lifecycle/predicate".to_string()),
            target: target.to_string(),
        },
        &AgentContext::main_agent(),
    )
    .expect("the test agent signs")
    .into()
}

fn test_link(target: &str) -> Link {
    Link {
        source: "test://lifecycle/source".to_string(),
        predicate: Some("test://lifecycle/predicate".to_string()),
        target: target.to_string(),
    }
}

/// Add a shared link and wait for `room` to get it: the round trip a commit
/// takes through the language's queue.
async fn link_reaches(perspective: &mut PerspectiveInstance, room: &str, target: &str) {
    perspective
        .add_link(
            test_link(target),
            LinkStatus::Shared,
            None,
            &AgentContext::main_agent(),
        )
        .await
        .expect("add_link");
    wait_for(
        &format!("link {target} to reach {room}"),
        || has_target(room, target).then_some(()),
        Duration::from_secs(10),
    )
    .await;
}

/// attach room A, detach, attach room B: the link made after that must go to
/// room B and NOT to room A (finding 1). A stale attached language would keep
/// committing through A.
#[wasm_bindgen_test]
async fn a_reattached_perspective_commits_through_the_new_language() {
    init_state();
    let mut perspective = new_perspective("lifecycle-reattach").await;

    boot::attach_link_language(&perspective.uuid, ROOM_A, false)
        .await
        .expect("attach room A");
    attached(&perspective).await;
    link_reaches(&mut perspective, ROOM_A, "test://lifecycle/before-detach").await;

    boot::detach_link_language(&perspective.uuid)
        .await
        .expect("detach");
    boot::attach_link_language(&perspective.uuid, ROOM_B, false)
        .await
        .expect("attach room B");

    link_reaches(&mut perspective, ROOM_B, "test://lifecycle/after-reattach").await;
    assert!(
        !has_target(ROOM_A, "test://lifecycle/after-reattach"),
        "the post-reattach link went to room A: {:?}",
        commits_for(ROOM_A),
    );
}

/// attach room B directly on a perspective whose link language is room A: the
/// second attach is a transition — the slot and route move to B, so the next
/// link commits through B (finding 1).
#[wasm_bindgen_test]
async fn a_second_attach_transitions_to_the_new_language() {
    init_state();
    let mut perspective = new_perspective("lifecycle-transition").await;

    boot::attach_link_language(&perspective.uuid, ROOM_A, false)
        .await
        .expect("attach room A");
    attached(&perspective).await;
    link_reaches(
        &mut perspective,
        ROOM_A,
        "test://lifecycle/transition-before",
    )
    .await;

    boot::attach_link_language(&perspective.uuid, ROOM_B, false)
        .await
        .expect("attach room B while room A is attached");
    link_reaches(
        &mut perspective,
        ROOM_B,
        "test://lifecycle/transition-after",
    )
    .await;
    assert!(
        !has_target(ROOM_A, "test://lifecycle/transition-after"),
        "the post-transition link went to room A",
    );
}

/// After detach: nothing the language emits is routed in (the route cache
/// entry is gone), the state does not flip back from Private (the sync loop
/// idles), and a local link write returns without queueing — the queue is
/// for a neighbourhood's commits, which a private perspective has none of
/// (finding 2).
#[wasm_bindgen_test]
async fn a_detached_perspective_ingests_nothing_and_stays_private() {
    log("M0 before init");
    init_state();
    log("M1 after init");
    let mut perspective = new_perspective("lifecycle-detach").await;
    log("M2 after new_perspective");

    boot::attach_link_language(&perspective.uuid, ROOM_A, false)
        .await
        .expect("attach room A");
    log("M3 after attach");
    attached(&perspective).await;
    link_reaches(&mut perspective, ROOM_A, "test://lifecycle/detach-before").await;

    boot::detach_link_language(&perspective.uuid)
        .await
        .expect("detach");
    assert_eq!(
        perspective.persisted.lock().await.state,
        PerspectiveState::Private,
    );

    // The language still emits: its address's route is gone, so the diff and
    // the sync-state change reach no perspective.
    host::language_emit_perspective_diff(
        ROOM_A.to_string(),
        serde_json::to_string(&PerspectiveDiff {
            additions: vec![signed_link("test://lifecycle/detached-remote")],
            removals: vec![],
        })
        .unwrap(),
    )
    .expect("the emit answers");
    host::language_emit_sync_state(ROOM_A.to_string(), "Synced".to_string())
        .expect("the sync-state emit answers");

    // Give the spawned ingest task and the sync loop their chance to flip
    // the state: on the bug both run and land their writes.
    rt::time::sleep(Duration::from_millis(500)).await;

    assert_eq!(
        perspective.persisted.lock().await.state,
        PerspectiveState::Private,
        "the state flipped back from Private",
    );
    let links = perspective
        .get_links(&Default::default())
        .await
        .expect("get_links");
    assert!(
        !links
            .iter()
            .any(|l| l.data.target == "test://lifecycle/detached-remote"),
        "a diff arrived after detach: {links:?}",
    );

    // A link written on the detached perspective returns without queueing:
    // `commit` answers early for a private perspective.
    perspective
        .add_link(
            test_link("test://lifecycle/detached-local"),
            LinkStatus::Shared,
            None,
            &AgentContext::main_agent(),
        )
        .await
        .expect("add_link");
    rt::time::sleep(Duration::from_millis(200)).await;
    let pending_ids = rust_executor::db_backend::db_backend()
        .get_pending_diffs(&perspective.uuid, Some(10))
        .map(|(_, ids)| ids)
        .unwrap_or_default();
    assert!(
        pending_ids.is_empty(),
        "the detached commit queued diffs: {pending_ids:?}",
    );
    assert!(
        !has_target(ROOM_A, "test://lifecycle/detached-local"),
        "the post-detach link went to room A",
    );
}
