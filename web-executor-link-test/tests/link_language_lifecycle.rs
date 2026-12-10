//! A perspective's link-language lifecycle on the web executor (S13b): one
//! attach per perspective, ever. A second attach with a different address is
//! refused — the error says to reload the Worker to change it — and
//! re-attaching the same address is a no-op. Detach is refused: the only way
//! to end a link language is to tear its perspective down, and even a
//! perspective re-created under a uuid this Worker attached keeps that
//! uuid's address.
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
    Link, LinkStatus, PerspectiveDiff, PerspectiveHandle, PerspectiveState,
};
use rust_executor::web::boot;
use serde_json::{json, Value as JsonValue};
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

/// Two rooms, one language address each.
const ROOM_A: &str = "QmWebLifecycleRoomA";
const ROOM_B: &str = "QmWebLifecycleRoomB";
/// A room that also says which links it lacks (`perspectiveSyncMissing`).
const ROOM_MISSING: &str = "QmWebLifecycleRoomMissing";

thread_local! {
    /// The `perspectiveCommit` diffs each registered language got, by its
    /// address: what a room received, in these tests.
    static COMMITS: RefCell<HashMap<String, Vec<PerspectiveDiff>>> =
        RefCell::new(HashMap::new());
    /// The first link of each `perspectiveSyncMissing` ask, by language: what
    /// the missing test host names as the one it lacks.
    static MISSING_FIRST: RefCell<HashMap<String, Vec<String>>> =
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
        // Only the first link of the asked set is missing remotely, so the
        // fallback pass commits that one and no more.
        "perspectiveSyncMissing" => {
            let args: Vec<JsonValue> =
                serde_json::from_str(args_json).map_err(|e| format!("missing args: {e}"))?;
            let links: Vec<JsonValue> =
                serde_json::from_value(args.into_iter().next().unwrap_or_default())
                    .map_err(|e| format!("missing links: {e}"))?;
            if let Some(first) = links.first() {
                MISSING_FIRST.with(|asked| {
                    asked
                        .borrow_mut()
                        .entry(language.to_string())
                        .or_default()
                        .push(first["data"]["target"].as_str().unwrap_or("").to_string());
                });
            }
            let lacking: Vec<JsonValue> = links.into_iter().take(1).collect();
            Ok(json!(lacking).to_string())
        }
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
                            // The host's reply envelope (`language-host.ts`:
                            // `{ok, undefined}`); the fixture never answers
                            // `undefined`.
                            let text = format!("{{\"ok\":{text},\"undefined\":false}}");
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
    host::register_language(
        ROOM_MISSING,
        HashSet::from([
            Capability::PerspectiveCommit,
            Capability::PerspectiveMissing,
        ]),
    );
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
            let state = perspective.persisted.load().state.clone();
            (state == PerspectiveState::Synced).then_some(())
        },
        Duration::from_secs(10),
    )
    .await;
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

/// Attach room B on a perspective already on room A: the second attach is
/// refused — a perspective never moves rooms in one Worker — and the first
/// language still syncs.
#[wasm_bindgen_test]
async fn a_second_attach_with_another_address_is_refused() {
    init_state();
    let mut perspective = new_perspective("lifecycle-attach-refused").await;

    boot::attach_link_language(&perspective.uuid, ROOM_A, false)
        .await
        .expect("attach room A");
    attached(&perspective).await;

    let error = boot::attach_link_language(&perspective.uuid, ROOM_B, false)
        .await
        .expect_err("a second attach with a different address is refused");
    assert!(
        error.contains("reload the Worker"),
        "the refusal says to reload the Worker: {error}"
    );

    // Room A's attach is untouched: the perspective still syncs through it.
    link_reaches(&mut perspective, ROOM_A, "test://lifecycle/after-refused").await;
    assert!(
        !has_target(ROOM_B, "test://lifecycle/after-refused"),
        "a link reached the refused room: {:?}",
        commits_for(ROOM_B),
    );
}

/// Re-attaching the address the perspective already has is a no-op: the
/// handle is not rewritten (its state stays Synced, no neighbourhood write
/// wakes the attach loop again) and nothing new commits.
#[wasm_bindgen_test]
async fn reattaching_the_same_address_is_a_noop() {
    init_state();
    let mut perspective = new_perspective("lifecycle-attach-noop").await;

    boot::attach_link_language(&perspective.uuid, ROOM_A, false)
        .await
        .expect("attach room A");
    attached(&perspective).await;
    link_reaches(&mut perspective, ROOM_A, "test://lifecycle/noop-before").await;
    let commits_before = commits_for(ROOM_A).len();

    boot::attach_link_language(&perspective.uuid, ROOM_A, false)
        .await
        .expect("re-attaching the same address answers Ok");
    assert_eq!(
        perspective.persisted.load().state,
        PerspectiveState::Synced,
        "a real second attach would have reset the state",
    );
    rt::time::sleep(Duration::from_millis(300)).await;
    assert_eq!(
        commits_for(ROOM_A).len(),
        commits_before,
        "the no-op attach sent commits of its own: {:?}",
        commits_for(ROOM_A),
    );

    link_reaches(&mut perspective, ROOM_A, "test://lifecycle/noop-after").await;
}

/// Detach is refused — the only way to end a link language is to tear the
/// perspective down — and the attached perspective keeps working.
#[wasm_bindgen_test]
async fn detach_is_refused_and_the_perspective_keeps_syncing() {
    init_state();
    let mut perspective = new_perspective("lifecycle-detach-refused").await;

    boot::attach_link_language(&perspective.uuid, ROOM_A, false)
        .await
        .expect("attach room A");
    attached(&perspective).await;

    let error = boot::detach_link_language(&perspective.uuid)
        .await
        .expect_err("detach is refused");
    assert!(
        error.contains("tear the perspective down"),
        "the refusal names the only way out: {error}"
    );
    assert_eq!(
        perspective.persisted.load().state,
        PerspectiveState::Synced,
        "a refused detach still changed the handle",
    );

    link_reaches(&mut perspective, ROOM_A, "test://lifecycle/detach-refused").await;
}

/// The Worker remembers an address even after its perspective is gone: a
/// perspective re-created under a uuid that was attached before still cannot
/// take another address — and re-attaching the one it had is a no-op, so the
/// re-created perspective gets no neighbourhood back.
#[wasm_bindgen_test]
async fn a_uuid_that_had_a_language_keeps_it_after_teardown() {
    init_state();
    let name = "lifecycle-ever-had";
    let perspective = new_perspective(name).await;
    let uuid = perspective.uuid.clone();

    boot::attach_link_language(&uuid, ROOM_A, false)
        .await
        .expect("attach room A");
    attached(&perspective).await;

    perspectives::remove_perspective(&uuid)
        .await
        .expect("the perspective is torn down");
    let mut handle = PerspectiveHandle::new_from_name(name.to_string());
    handle.uuid = uuid.clone();
    perspectives::add_perspective(handle, None)
        .await
        .expect("a perspective re-added under the same uuid");
    let perspective = perspectives::get_perspective(&uuid).expect("the new instance");

    let error = boot::attach_link_language(&uuid, ROOM_B, false)
        .await
        .expect_err("a uuid this Worker attached to A is refused room B");
    assert!(error.contains("reload the Worker"), "{error}");

    boot::attach_link_language(&uuid, ROOM_A, false)
        .await
        .expect("the address it had is a no-op");
    rt::time::sleep(Duration::from_millis(300)).await;
    assert_eq!(
        perspective.persisted.load().state,
        PerspectiveState::Private,
        "the no-op attach gave the re-created perspective a neighbourhood",
    );
}

/// The fallback pass asks a language with `perspectiveSyncMissing` which of
/// the shared links it lacks, and commits only those — the link the test host
/// names (the first it is asked about), never the whole set a `render()`-less
/// language would look missing.
#[wasm_bindgen_test]
async fn the_fallback_pass_commits_only_the_links_the_language_lacks() {
    init_state();
    let mut perspective = new_perspective("lifecycle-missing").await;

    boot::attach_link_language(&perspective.uuid, ROOM_MISSING, false)
        .await
        .expect("attach the missing room");
    attached(&perspective).await;
    for target in [
        "test://lifecycle/missing-a",
        "test://lifecycle/missing-b",
        "test://lifecycle/missing-c",
    ] {
        link_reaches(&mut perspective, ROOM_MISSING, target).await;
    }
    let commits_before = commits_for(ROOM_MISSING).len();

    assert!(
        perspective.ensure_public_links_are_shared().await,
        "the fallback pass failed"
    );

    let new_commits = &commits_for(ROOM_MISSING)[commits_before..];
    assert_eq!(new_commits.len(), 1, "the pass committed {new_commits:?}");
    assert_eq!(
        new_commits[0].additions.len(),
        1,
        "the pass committed more than the one missing link: {:?}",
        new_commits[0]
    );
    let asked = MISSING_FIRST.with(|asked| {
        asked
            .borrow()
            .get(ROOM_MISSING)
            .cloned()
            .unwrap_or_default()
    });
    assert!(
        !asked.is_empty(),
        "missing() never reached the language host"
    );
    assert_eq!(
        new_commits[0].additions[0].data.target,
        *asked.first().unwrap(),
        "the committed link is not the one missing() named: {:?} (asked {asked:?})",
        new_commits[0]
    );
}
