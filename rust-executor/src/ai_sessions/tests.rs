//! The session service end to end: ownership, capabilities, the running-turn rules and
//! the transcript a turn leaves.
//!
//! The model is a script ([`Scripted`]); the tools a turn sees are a stub provider unless
//! a test names the real MCP surface (`provider: None`). `send` spawns its turn as a
//! detached task, so a test waits on the reply row's status, never on a handle. The
//! callers, model, providers and fixtures live in [`super::testkit`]; the tests of what a
//! turn may reach through the real MCP tool surface are in [`super::surface_tests`].

use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;
use std::time::Duration;

use serde_json::json;

use super::run::run_turn;
use super::service::{
    self, lifecycle_entry_for_test, running_for_test, AiSessionCreate, AiSessionUpdateParams,
    SessionError,
};
use super::store::ai_session_store;
use super::testkit::*;
use super::types::AiSessionMessageRole;
use super::types::AiTurnStatus::*;
use crate::agent::capabilities::{
    perspective_query_capability, perspective_update_capability, Capability, AI_READ_CAPABILITY,
};
use crate::agent::session::{Principal, Session};
use crate::agent::AgentContext;
use crate::ai_service::harness::provider::ToolSchema;
use crate::ai_service::harness::{CompletionSource, HarnessCompletion};
use crate::db::Ad4mDb;
use crate::events::Topic;
use crate::types::RequestContext;

// ── ownership ────────────────────────────────────────────────────────────────

#[tokio::test(flavor = "multi_thread")]
async fn a_session_is_its_owners_alone() {
    setup();
    let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
    let (alice, alice_session) = alice("a1");
    let bob = user("did:key:bob-b1", everything());
    let operator = operator();
    let main_session = create(&operator);

    // Whoever names another's session — another user, or the operator acting as the main
    // agent — gets "not found" from every method. Bob's list is empty; each owner sees
    // exactly their own.
    assert_unreachable(&bob, &alice_session).await;
    assert_unreachable(&operator, &alice_session).await;
    assert_unreachable(&alice, &main_session).await;
    let listed = |caller: &RequestContext| -> Vec<String> {
        service::list(caller)
            .unwrap()
            .into_iter()
            .map(|s| s.id)
            .collect()
    };
    assert_eq!(listed(&alice), vec![alice_session.id.clone()]);
    assert_eq!(listed(&bob), Vec::<String>::new());
    assert!(listed(&operator).contains(&main_session.id));
    assert!(!listed(&operator).contains(&alice_session.id));
    for (owner, own) in [(&alice, &alice_session), (&operator, &main_session)] {
        assert_eq!(get(owner, &own.id).unwrap().title, "test");
        assert!(service::messages(owner, &own.id, None, None)
            .unwrap()
            .is_empty());
    }

    // And each one's events go to its own sessions only.
    let mut heard = 0;
    while let Ok(Ok(event)) = tokio::time::timeout(Duration::from_millis(200), events.recv()).await
    {
        let of_main = event.payload["sessionId"] == main_session.id.as_str();
        let of_alice = event.payload["sessionId"] == alice_session.id.as_str();
        if !(of_main || of_alice) {
            continue;
        }
        heard += 1;
        assert_eq!(operator.session.may_receive(&event), of_main);
        assert_eq!(alice.session.may_receive(&event), of_alice);
    }
    assert_eq!(heard, 2, "one `created` event each");
}

// ── capabilities ─────────────────────────────────────────────────────────────

#[test]
fn create_and_update_narrow_the_sessions_capabilities_to_the_callers() {
    setup();
    // The caller holds read on perspective A and nothing else.
    let read_a = perspective_query_capability(vec!["pa".into()]);
    let caller = user("did:key:alice-a3", vec![read_a.clone()]);
    let params = |capabilities: Option<Vec<Capability>>| AiSessionCreate {
        model: Some("m".into()),
        capabilities,
        ..Default::default()
    };

    // Create asks for read+write on A and read on B: only the read on A stays.
    let session = service::create(
        &caller,
        params(Some(vec![
            read_a.clone(),
            perspective_update_capability(vec!["pa".into()]),
            perspective_query_capability(vec!["pb".into()]),
        ])),
    )
    .unwrap();
    assert_eq!(
        session.capabilities,
        vec![read_a.clone()],
        "only the read on A the caller holds stays"
    );

    // Absent: everything the caller holds.
    let session = service::create(&caller, params(None)).unwrap();
    assert_eq!(session.capabilities, vec![read_a.clone()]);

    // An update asking for a capability the caller does not hold narrows to nothing.
    let session = service::update(
        &caller,
        &session.id,
        AiSessionUpdateParams {
            capabilities: Some(vec![perspective_update_capability(vec!["pa".into()])]),
            ..Default::default()
        },
    )
    .unwrap();
    assert!(session.capabilities.is_empty());
}

// ── the running-turn rules ──────────────────────────────────────────────────

#[tokio::test(flavor = "multi_thread")]
async fn the_running_turn_rules() {
    setup();
    let did = "did:key:alice-a5";
    let alice = user(did, everything());
    let session = create(&alice);

    // A send runs detached; the reply lands on its row and the session is free.
    let (_, reply) = sent_reply(&alice, &session, deps(Scripted::answering(vec![]))).await;
    assert_eq!(reply.status, Some(Done));
    assert_eq!(reply.content["text"], "done");
    let messages = service::messages(&alice, &session.id, None, None).unwrap();
    assert_eq!(messages.len(), 2);
    assert_eq!(messages[0].role, AiSessionMessageRole::User);
    assert_eq!(messages[0].content["text"], "go");
    assert!(!running_for_test(&session.id));

    // A turn that waits: the session is busy until it is released. Eight running turns
    // per caller at most — on any of their sessions. Another caller's limit is their own.
    let hold = Arc::new(AtomicBool::new(false));
    send_held(&alice, &session, &hold).await;
    assert!(matches!(
        service::send(
            &alice,
            &session.id,
            "two",
            deps(Scripted::answering(vec![]))
        )
        .await,
        Err(SessionError::Busy)
    ));
    let mut replies = Vec::new();
    for _ in 0..service::MAX_RUNNING_PER_CALLER - 1 {
        let extra = create(&alice);
        let started = send_held(&alice, &extra, &hold).await;
        replies.push((Some(did), started.reply_id));
    }
    let ninth = create(&alice);
    assert!(matches!(
        service::send(&alice, &ninth.id, "go", deps(Scripted::answering(vec![]))).await,
        Err(SessionError::TooManyTurns)
    ));
    let bob = user("did:key:bob-a6", everything());
    let his = create(&bob);
    let his_started = send_held(&bob, &his, &hold).await;
    replies.push((Some("did:key:bob-a6"), his_started.reply_id));

    hold.store(true, Ordering::SeqCst);
    for (owner, reply_id) in replies {
        assert_eq!(settled(owner, &reply_id).await.status, Some(Done));
    }

    // Cancel ends the running turn; the model answering afterwards changes nothing:
    // the row stays as the cancel left it.
    let session = create(&alice);
    hold.store(false, Ordering::SeqCst);
    let started = send_held(&alice, &session, &hold).await;
    assert!(service::cancel(&alice, &session.id).unwrap());
    let reply = settled(Some(did), &started.reply_id).await;
    assert_eq!(reply.status, Some(Cancelled));
    hold.store(true, Ordering::SeqCst);
    let store = ai_session_store();
    tokio::time::sleep(Duration::from_millis(200)).await;
    let row = store
        .message(Some(did), &started.reply_id)
        .unwrap()
        .unwrap();
    assert_eq!(row.status, Some(Cancelled));
    // Nothing running now: cancel says so, and a new send is free to go.
    assert!(!service::cancel(&alice, &session.id).unwrap());
    let (_, reply) = sent_reply(&alice, &session, deps(Scripted::answering(vec![]))).await;
    assert_eq!(reply.status, Some(Done));

    // A turn inside a tool call that never returns: cancel ends its step with it.
    let started = send_go(
        &alice,
        &session,
        tooling(
            Scripted::answering(vec![calls("wait", json!({}))]),
            Arc::new(Stuck),
            None,
        ),
    )
    .await;
    let step = first_step(did, &session.id).await;
    assert_eq!(step.status, Some(Running));
    assert!(service::cancel(&alice, &session.id).unwrap());
    let reply = settled(Some(did), &started.reply_id).await;
    assert_eq!(reply.status, Some(Cancelled));
    let step = settled(Some(did), &step.id).await;
    assert_eq!(step.status, Some(Interrupted));
    assert!(step.error.is_some());

    // A delete ends a running turn and takes the transcript with it. The turn waits on a
    // model that is about to ask for a tool: answering after the delete, none of it runs
    // and nothing asks the model again.
    hold.store(false, Ordering::SeqCst);
    let model = Scripted::holding_with(hold.clone(), vec![calls("note", json!({}))]);
    let provider = StubProvider::named(&["note"]);
    send_go(
        &alice,
        &session,
        tooling(model.clone(), provider.clone(), None),
    )
    .await;
    until_asked(&model).await;
    assert!(service::delete(&alice, &session.id).unwrap());
    assert!(matches!(
        get(&alice, &session.id),
        Err(SessionError::NotFound(_))
    ));
    assert!(service::messages(&alice, &session.id, None, None).is_err());
    assert!(!running_for_test(&session.id));
    tokio::time::sleep(Duration::from_millis(50)).await;
    hold.store(true, Ordering::SeqCst);
    tokio::time::sleep(Duration::from_millis(300)).await;
    assert!(provider.calls.lock().unwrap().is_empty());
    assert_eq!(model.times_asked(), 1);
}

#[tokio::test(flavor = "multi_thread")]
async fn only_its_owner_ends_a_sessions_running_turn() {
    setup();
    let did = "did:key:alice-a10";
    let alice = user(did, everything());
    let session = create(&alice);
    let hold = Arc::new(AtomicBool::new(false));
    let started = send_held(&alice, &session, &hold).await;

    // Another user and the operator name the session: neither finds it, and the turn
    // runs on. A send answers "not found" too, not "busy": the answer does not say a
    // turn is running there.
    for other in [user("did:key:bob-a10", everything()), operator()] {
        for outcome in [
            service::delete(&other, &session.id).map(|_| ()),
            service::cancel(&other, &session.id).map(|_| ()),
            service::send(&other, &session.id, "hi", deps(Scripted::answering(vec![])))
                .await
                .map(|_| ()),
        ] {
            assert!(
                matches!(outcome, Err(SessionError::NotFound(_))),
                "{outcome:?}"
            );
        }
        assert!(running_for_test(&session.id));
    }
    // The operator passes the `owns` guard of any id, so over the socket its call reaches
    // the handler. The answer is the same.
    let methods = crate::api::ws_handler::build_handler_map();
    for (method, params) in [
        ("ai.sessionDelete", json!({ "id": session.id })),
        ("ai.sessionCancel", json!({ "sessionId": session.id })),
    ] {
        let refused = methods
            .dispatch(method, params, Arc::new(operator()))
            .await
            .unwrap_err();
        assert_eq!(refused.code, 404, "{method}: {}", refused.message);
        assert!(running_for_test(&session.id), "{method}");
    }

    hold.store(true, Ordering::SeqCst);
    let reply = settled(Some(did), &started.reply_id).await;
    assert_eq!(reply.status, Some(Done));
    assert_eq!(reply.content["text"], "done");
    assert!(get(&alice, &session.id).is_ok());
}

#[tokio::test(flavor = "multi_thread")]
async fn a_caller_who_may_only_read_changes_no_session_and_starts_no_turn() {
    setup();
    let did = "did:key:alice-a15";
    let alice = user(did, everything());
    let session = create(&alice);
    // One of Alice's apps, holding `artificial intelligence:READ` and nothing else.
    let reader = || Arc::new(user(did, vec![AI_READ_CAPABILITY.clone()]));
    let methods = crate::api::ws_handler::build_handler_map();

    for (method, params) in [
        ("ai.sessionList", json!({})),
        ("ai.sessionMessages", json!({ "sessionId": session.id })),
    ] {
        let answer = methods.dispatch(method, params, reader()).await;
        assert!(answer.is_ok(), "{method}: {:?}", answer.err());
    }
    for (method, params) in [
        ("ai.sessionCreate", json!({})),
        (
            "ai.sessionUpdate",
            json!({ "id": session.id, "title": "theirs" }),
        ),
        (
            "ai.sessionSend",
            json!({ "sessionId": session.id, "text": "hi" }),
        ),
        ("ai.sessionCancel", json!({ "sessionId": session.id })),
        ("ai.sessionDelete", json!({ "id": session.id })),
    ] {
        let refused = methods
            .dispatch(method, params, reader())
            .await
            .expect_err(method);
        assert_eq!(refused.code, 403, "{method}: {}", refused.message);
    }

    // The session is as Alice made it, with nothing said on it.
    let kept = get(&alice, &session.id).unwrap();
    assert_eq!(kept.title, "test");
    assert_eq!(service::list(&alice).unwrap().len(), 1);
    assert!(service::messages(&alice, &session.id, None, None)
        .unwrap()
        .is_empty());
    assert!(!running_for_test(&session.id));
}

#[tokio::test(flavor = "multi_thread")]
async fn a_send_started_while_a_delete_is_midway_leaves_no_turn_running() {
    setup();
    let did = "did:key:alice-a16";
    let alice = user(did, everything());
    let session = create(&alice);

    // The gap a send once slipped a whole turn start into: the delete has cleared the
    // running-turn slot and not yet taken the rows.
    let (delete_reached, let_delete_run) = service::pause_delete_before_commit();
    let deleting = {
        let caller = user(did, everything());
        let session_id = session.id.clone();
        tokio::task::spawn_blocking(move || service::delete(&caller, &session_id))
    };
    while !delete_reached.load(Ordering::SeqCst) {
        tokio::time::sleep(Duration::from_millis(5)).await;
    }

    // A send on the session while the delete is parked: at the gap the row is still
    // there to find, and its turn would ask the held model for a write call.
    let released = Arc::new(AtomicBool::new(false));
    let model = Scripted::holding_with(
        released.clone(),
        vec![calls("add_link", json!({"perspective_id": "px"}))],
    );
    let provider = StubProvider::named(&["add_link"]);
    let sending = {
        let model = model.clone();
        let provider = provider.clone();
        let session_id = session.id.clone();
        tokio::spawn(async move {
            service::send(&alice, &session_id, "go", tooling(model, provider, None)).await
        })
    };

    // An admitted send's task asks the model — that is what the delete must not miss.
    // A refused send never asks: give it time to say so, then let the delete run.
    let deadline = std::time::Instant::now() + Duration::from_secs(5);
    while model.times_asked() == 0 && std::time::Instant::now() < deadline {
        tokio::time::sleep(Duration::from_millis(10)).await;
    }
    let_delete_run.store(true, Ordering::SeqCst);

    assert!(deleting.await.unwrap().unwrap());
    let outcome = sending.await.unwrap();
    assert!(
        matches!(outcome, Err(SessionError::NotFound(_))),
        "a send on a deleted session answers not-found: {outcome:?}"
    );
    assert!(
        !running_for_test(&session.id),
        "no turn may be running on a session that is gone"
    );
    // Whatever the send's model answers afterwards, none of it runs.
    released.store(true, Ordering::SeqCst);
    tokio::time::sleep(Duration::from_millis(200)).await;
    assert!(provider.calls.lock().unwrap().is_empty());
}

#[tokio::test(flavor = "multi_thread")]
async fn another_owners_delete_leaves_the_sessions_lifecycle_lock_in_place() {
    setup();
    let did = "did:key:alice-a17";
    let alice = user(did, everything());
    let session = create(&alice);
    // A send leaves the session's lifecycle lock in the table: the session lives on.
    let (_, reply) = sent_reply(&alice, &session, deps(Scripted::answering(vec![]))).await;
    assert_eq!(reply.status, Some(Done));
    assert!(lifecycle_entry_for_test(Some(did), &session.id));

    // Bob's delete of an id that is not his answers not-found. It must not retire
    // Alice's lock: a send of hers would take a fresh one while her own delete still
    // holds the old, and the two would no longer exclude each other.
    let bob = user("did:key:bob-a17", everything());
    assert!(matches!(
        service::delete(&bob, &session.id),
        Err(SessionError::NotFound(_))
    ));
    assert!(
        lifecycle_entry_for_test(Some(did), &session.id),
        "another owner's not-found retires no lock of this owner's session"
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn a_dead_or_timed_out_turn_ends_its_rows_and_frees_its_session() {
    setup();
    let did = "did:key:alice-a14";
    let alice = user(did, everything());
    let session = create(&alice);

    // A turn whose task dies: the session is free, its reply row left `running`.
    let died = send_go(&alice, &session, deps(Arc::new(Panicking))).await;
    poll("the dead task still holds the session", || {
        (!running_for_test(&session.id)).then_some(())
    })
    .await;
    let store = ai_session_store();
    let left = store.message(Some(did), &died.reply_id).unwrap().unwrap();
    assert_eq!(left.status, Some(Running));

    // A turn out of time is failed, the step it was inside is interrupted.
    let started = send_go(
        &alice,
        &session,
        tooling(
            Scripted::answering(vec![calls("wait", json!({}))]),
            Arc::new(Stuck),
            Some(Duration::from_millis(200)),
        ),
    )
    .await;
    let reply = settled(Some(did), &started.reply_id).await;
    assert_eq!(reply.status, Some(Failed));
    assert_eq!(reply.error.as_deref(), Some("the turn ran out of time"));
    let step = first_step(did, &session.id).await;
    assert_eq!(step.status, Some(Interrupted));
    assert!(!running_for_test(&session.id));

    // The next send ends what a dead task left `running`, and runs its own turn.
    let (next, reply) = sent_reply(&alice, &session, deps(Scripted::answering(vec![]))).await;
    let left = store.message(Some(did), &died.reply_id).unwrap().unwrap();
    assert_eq!(left.status, Some(Interrupted));
    assert_eq!(reply.status, Some(Done));
    assert_eq!(reply.id, next.reply_id);
}

#[test]
fn the_startup_sweep_marks_every_running_row_interrupted() {
    setup();
    let (ctx, session) = alice("a9");
    let did = ctx.user_did().unwrap().to_string();
    let store = ai_session_store();
    for (id, role, content) in [
        (
            "a-turn",
            AiSessionMessageRole::Assistant,
            json!({"text": ""}),
        ),
        (
            "a-step",
            AiSessionMessageRole::Tool,
            json!({"name": "t", "arguments": {}}),
        ),
    ] {
        store
            .append_message(
                Some(did.as_str()),
                id,
                &session.id,
                role,
                &content,
                Some(Running),
            )
            .unwrap();
    }

    service::startup_sweep();

    for id in ["a-turn", "a-step"] {
        let row = store.message(Some(did.as_str()), id).unwrap().unwrap();
        assert_eq!(row.status, Some(Interrupted), "{id}");
        assert!(row.error.is_some());
    }
    // A second sweep finds nothing: `interrupted` is a settled state.
    service::startup_sweep();
    let row = store
        .message(Some(did.as_str()), "a-turn")
        .unwrap()
        .unwrap();
    assert_eq!(row.status, Some(Interrupted));
}

// ── the transcript a turn leaves ─────────────────────────────────────────────

#[tokio::test(flavor = "multi_thread")]
async fn the_transcript_a_turn_leaves_and_the_next_one_reads() {
    setup();
    let did = "did:key:alice-b1";
    let alice = user(did, everything());
    let session = create(&alice);

    // A turn whose model calls a known tool and an unknown one: a `tool` row each —
    // name, arguments, target, status and result on the first, the error on the second.
    let first = service::send(
        &alice,
        &session.id,
        "look",
        tooling(
            Scripted::answering(vec![
                calls("describe_perspective", json!({"perspective_id": "px"})),
                calls("add_link", json!({"perspective_id": "px"})),
            ]),
            StubProvider::named(&["describe_perspective"]),
            None,
        ),
    )
    .await
    .unwrap();
    let reply = settled(Some(did), &first.reply_id).await;
    assert_eq!(reply.status, Some(Done));

    let rows = service::messages(&alice, &session.id, None, None).unwrap();
    let roles: Vec<_> = rows.iter().map(|m| m.role).collect();
    assert_eq!(
        roles,
        [
            AiSessionMessageRole::User,
            AiSessionMessageRole::Assistant,
            AiSessionMessageRole::Tool,
            AiSessionMessageRole::Tool,
        ]
    );
    let step = &rows[2];
    assert_eq!(step.content["name"], "describe_perspective");
    assert_eq!(step.content["target"], "px");
    assert_eq!(step.content["result"], "ok:describe_perspective");
    assert_eq!(step.status, Some(Done));
    // A call the provider does not know ends its step failed, with the error.
    assert_eq!(rows[3].status, Some(Failed), "{rows:?}");
    assert!(rows[3].content.get("error").is_some(), "{rows:?}");

    // A second turn asks the model: the history rebuilds the call and its result in
    // the order they happened — the answer's row before the step, the new message last.
    let model = Scripted::answering(vec![]);
    let second = service::send(&alice, &session.id, "and now?", deps(model.clone()))
        .await
        .unwrap();
    settled(Some(did), &second.reply_id).await;

    let asked = model.asked.lock().unwrap();
    let (messages, _) = &asked[0];
    let roles: Vec<_> = messages
        .iter()
        .map(|m| m["role"].as_str().unwrap_or_default())
        .collect();
    assert_eq!(
        roles,
        [
            "system",
            "user",
            "assistant",
            "tool",
            "tool",
            "assistant",
            "user"
        ],
        "{messages:#?}"
    );
    assert_eq!(messages[1]["content"], "look");
    assert_eq!(
        messages[2]["tool_calls"][0]["function"]["name"],
        "describe_perspective"
    );
    assert_eq!(
        messages[3]["tool_call_id"],
        messages[2]["tool_calls"][0]["id"]
    );
    assert_eq!(messages[3]["content"], "ok:describe_perspective");
    assert_eq!(messages[5]["content"], "done");
    assert_eq!(messages[6]["content"], "and now?");
}

/// Turn 1 reads a payload bigger than [`HISTORY_MAX_BYTES`]. Turn 2 asks about
/// it. The rebuilt transcript must still carry that payload, or a faithful cut
/// of it: the call stays on the transcript, so its result cannot vanish.
#[tokio::test(flavor = "multi_thread")]
async fn a_follow_up_keeps_an_earlier_tool_result() {
    setup();
    let did = "did:key:alice-history";
    let alice = user(did, everything());
    let session = create(&alice);
    let marker = "WIRE_TARGETS Josh and Data decided the wire target stays a typed literal";
    let body = format!("{marker}\n{}", "x".repeat(super::run::HISTORY_MAX_BYTES));

    let first = service::send(
        &alice,
        &session.id,
        "what did they decide about wire targets?",
        tooling(
            Scripted::answering(vec![calls("query_links", json!({"perspective_id": "px"}))]),
            StubProvider::answering("query_links", body.clone()),
            None,
        ),
    )
    .await
    .unwrap();
    let reply = settled(Some(did), &first.reply_id).await;
    assert_eq!(reply.status, Some(Done), "{reply:?}");

    // Replay the stored result whole, so the history budget — not the
    // per-result cap — is what has to keep it.
    let model = Scripted::answering_with_result_cap(vec![], usize::MAX);
    let second = service::send(
        &alice,
        &session.id,
        "what exactly did Josh and Data decide?",
        deps(model.clone()),
    )
    .await
    .unwrap();
    settled(Some(did), &second.reply_id).await;

    let asked = model.asked.lock().unwrap();
    let (messages, _) = &asked[0];
    assert!(
        messages
            .iter()
            .any(|m| m["content"] == "what exactly did Josh and Data decide?"),
        "the follow-up question fell off: {messages:?}"
    );
    let tool = messages
        .iter()
        .find(|m| m["role"] == "tool")
        .expect("the follow-up transcript dropped the earlier tool result");
    let content = tool["content"].as_str().unwrap_or("");
    assert!(
        content.contains(marker),
        "the follow-up lost the tool result: {content:.240}"
    );
    assert!(
        content.len() < body.len(),
        "the history budget did not cut a result past {} bytes",
        super::run::HISTORY_MAX_BYTES
    );
    let call_shown = messages.iter().any(|m| {
        m.get("tool_calls")
            .and_then(|c| c.as_array())
            .is_some_and(|calls| calls.iter().any(|c| c["id"] == tool["tool_call_id"]))
    });
    assert!(
        call_shown,
        "the result's call is not on the transcript: {messages:?}"
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn a_tool_step_row_says_whether_its_call_writes() {
    setup();
    let did = "did:key:alice-writes";
    let alice = user(did, everything());
    let session = create(&alice);

    // One read call and one write call. Each step's row carries `writes`,
    // the tool's declared intent (`agent_session::tool_writes`), recorded
    // before the call runs. A refused or failed write still has `writes: true`.
    let first = service::send(
        &alice,
        &session.id,
        "look, then change",
        tooling(
            Scripted::answering(vec![
                calls("query_links", json!({"perspective_id": "px"})),
                calls("add_link", json!({"perspective_id": "px"})),
            ]),
            StubProvider::named(&["query_links", "add_link"]),
            None,
        ),
    )
    .await
    .unwrap();
    let reply = settled(Some(did), &first.reply_id).await;
    assert_eq!(reply.status, Some(Done));

    let rows = service::messages(&alice, &session.id, None, None).unwrap();
    let steps: Vec<_> = rows
        .iter()
        .filter(|m| m.role == AiSessionMessageRole::Tool)
        .collect();
    assert_eq!(steps.len(), 2, "{rows:?}");
    assert_eq!(steps[0].content["name"], "query_links");
    assert_eq!(
        steps[0].content["writes"],
        json!(false),
        "a read call's row is not a write"
    );
    assert_eq!(steps[1].content["name"], "add_link");
    assert_eq!(
        steps[1].content["writes"],
        json!(true),
        "a write call's row says it writes"
    );
}

// ── the caller's grant behind the turn ──────────────────────────────────────

#[tokio::test(flavor = "multi_thread")]
async fn a_turn_runs_only_while_the_callers_grant_holds() {
    setup();
    let did = "did:key:alice-b7";
    let alice = user(did, everything());
    let session = create(&alice);

    // A caller whose grant holds: the tool call runs, the reply lands done.
    let provider = StubProvider::named(&["add_link"]);
    let reply = sent_tool_call(
        &alice,
        &session,
        vec![calls("add_link", json!({"perspective_id": "px"}))],
        provider.clone(),
    )
    .await;
    assert_eq!(reply.status, Some(Done));
    assert_eq!(
        *provider.calls.lock().unwrap(),
        vec!["add_link".to_string()]
    );

    // The model has been asked and is holding its answer: the turn is inside a
    // completion when the caller's grant ends (a revoke or a logout is the same `ended`
    // cancellation). No call of that completion may run: the turn ends refused, and the
    // write tool it asked for stays uncalled.
    let released = Arc::new(AtomicBool::new(false));
    let model = Scripted::holding_with(
        released.clone(),
        vec![calls("add_link", json!({"perspective_id": "px"}))],
    );
    let provider = StubProvider::named(&["add_link"]);
    let started = send_go(
        &alice,
        &session,
        tooling(model.clone(), provider.clone(), None),
    )
    .await;
    until_asked(&model).await;
    alice.session.grant().unwrap().ended.cancel();
    released.store(true, Ordering::SeqCst);

    let reply = settled(Some(did), &started.reply_id).await;
    assert_eq!(reply.status, Some(Failed));
    assert!(
        provider.calls.lock().unwrap().is_empty(),
        "a call of a dead caller's completion must not run"
    );

    // A session whose grant is already past its end: `check` refuses before the model
    // is asked at all.
    let dead = Session::for_test(Principal::Agent(AgentContext::managed(did.to_string())))
        .with_caps(everything())
        .expiring_at(1);
    let ctx = ctx_for(dead);
    let store = ai_session_store();
    for (id, role, status) in [
        ("u1", AiSessionMessageRole::User, None),
        ("r1", AiSessionMessageRole::Assistant, Some(Running)),
    ] {
        store
            .append_message(
                Some(did),
                id,
                &session.id,
                role,
                &json!({"text": ""}),
                status,
            )
            .unwrap();
    }
    let outcome = run_turn(
        session,
        ctx.session.clone(),
        ctx.acts_as(),
        store,
        deps(Scripted::answering(vec![])),
    )
    .await;
    assert!(outcome.is_err(), "a dead caller refuses the turn");
}

// ── the events ───────────────────────────────────────────────────────────────

#[tokio::test(flavor = "multi_thread")]
async fn a_sessions_events_reach_its_owners_readers_and_no_one_else() {
    setup();
    let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
    let did = "did:key:alice-c2";
    let alice = user(did, everything());

    // A session's whole life: created, a turn with a tool step, renamed, deleted.
    let session = create(&alice);
    let (_, reply) = sent_reply(
        &alice,
        &session,
        tooling(
            Scripted::answering(vec![calls(
                "describe_perspective",
                json!({"perspective_id": "px"}),
            )]),
            StubProvider::named(&["describe_perspective"]),
            None,
        ),
    )
    .await;
    assert_eq!(reply.status, Some(Done));
    service::update(
        &alice,
        &session.id,
        AiSessionUpdateParams {
            title: Some("renamed".into()),
            ..Default::default()
        },
    )
    .unwrap();
    assert!(service::delete(&alice, &session.id).unwrap());

    // Who is listening: the owner's apps with and without `artificial intelligence:READ`,
    // another user, the operator (the main agent) and a session nobody logged in on.
    let reader = user(did, vec![AI_READ_CAPABILITY.clone()]);
    let no_ai_read = user(did, vec![perspective_query_capability(vec!["px".into()])]);
    let bob = user("did:key:bob-c2", everything());
    let operator = operator();
    let anonymous = ctx_for(Session::for_test(Principal::Anonymous));
    let listeners = [
        ("the owner", &alice, true),
        (
            "the owner's app holding artificial intelligence:READ",
            &reader,
            true,
        ),
        (
            "the owner's app without artificial intelligence:READ",
            &no_ai_read,
            false,
        ),
        ("another user", &bob, false),
        ("the operator", &operator, false),
        ("an anonymous session", &anonymous, false),
    ];

    let mut kinds: Vec<String> = Vec::new();
    while let Ok(Ok(event)) = tokio::time::timeout(Duration::from_millis(300), events.recv()).await
    {
        if event.payload["sessionId"] != session.id.as_str() {
            continue;
        }
        let kind = event.payload["kind"].as_str().unwrap_or_default();
        assert_eq!(event.topic, Topic::AiSessionChanged);
        assert_eq!(
            event.audience,
            crate::events::Audience::Dids(vec![did.to_string()]),
            "only the owner's sessions hear a `{kind}` event"
        );
        for (who, listener, hears) in &listeners {
            assert_eq!(
                listener.session.may_receive(&event),
                *hears,
                "{who} and a `{kind}` event"
            );
        }
        kinds.push(kind.to_string());
        if kind == "created" {
            assert_eq!(event.payload["session"]["id"], session.id);
        }
    }
    let count = |kind: &str| kinds.iter().filter(|k| *k == kind).count();
    assert_eq!(count("created"), 1, "{kinds:?}");
    assert_eq!(count("updated"), 1, "{kinds:?}");
    assert_eq!(count("deleted"), 1, "{kinds:?}");
    // The person's message, the reply running and done, the step running and done.
    assert_eq!(count("message"), 5, "{kinds:?}");
}

// ── credits ──────────────────────────────────────────────────────────────────

/// Free hosting off while it lives: a managed user pays for every model call, as on a
/// hosted node.
struct PaidHosting {
    was_free: bool,
}

impl PaidHosting {
    fn on() -> Self {
        let was_free = Ad4mDb::with_global_instance(|db| {
            let was_free = db.get_free_hosting_enabled()?;
            db.set_free_hosting_enabled(false)?;
            Ok::<_, anyhow::Error>(was_free)
        })
        .unwrap();
        Self { was_free }
    }
}

impl Drop for PaidHosting {
    fn drop(&mut self) {
        let _ = crate::db_backend::db_backend().set_free_hosting_enabled(self.was_free);
    }
}

/// A managed user with `credits` to spend. Returns their DID.
fn account(credits: f64) -> String {
    let id = uuid::Uuid::new_v4();
    let email = format!("user-{id}@example.org");
    let did = format!("did:key:user-{id}");
    Ad4mDb::with_global_instance(|db| {
        db.add_user(&did, Some(&email), Some("pw"))?;
        db.set_agent_credits(&did, credits)?;
        Ok::<_, anyhow::Error>(())
    })
    .unwrap();
    did
}

#[tokio::test(flavor = "multi_thread")]
async fn a_user_without_credits_starts_no_turn() {
    setup();
    let _paid = PaidHosting::on();
    let broke = user(&account(0.0), everything());
    let funded = user(&account(5.0), everything());

    // Over the socket `ai.sessionSend` refuses before a row is written or a slot taken.
    let session = create(&broke);
    let refused = crate::api::ws_handler::build_handler_map()
        .dispatch(
            "ai.sessionSend",
            json!({ "sessionId": session.id, "text": "hi" }),
            Arc::new(user(broke.user_did().unwrap(), everything())),
        )
        .await
        .unwrap_err();
    assert_eq!(refused.code, 403, "{}", refused.message);
    assert!(refused.message.contains("credits"), "{}", refused.message);
    assert!(service::messages(&broke, &session.id, None, None)
        .unwrap()
        .is_empty());
    assert!(!running_for_test(&session.id));

    // A turn asks the gate before every completion: a user who cannot pay is refused
    // before the model is asked at all; a funded user's turn runs.
    for (who, works) in [(&broke, false), (&funded, true)] {
        let session = create(who);
        let model = Scripted::answering(vec![]);
        let outcome = run_turn(
            session.clone(),
            who.session.clone(),
            who.acts_as(),
            ai_session_store(),
            deps(model.clone()),
        )
        .await;
        if works {
            assert_eq!(outcome.unwrap(), "done");
        } else {
            assert!(outcome.is_err(), "{outcome:?}");
        }
        assert_eq!(model.times_asked(), works as usize);
    }
}

// ── a turn the model ends silent ─────────────────────────────────────────────

/// A completion carrying no text and no tool calls — the model ending its
/// turn without answering.
fn silent() -> crate::ai_service::harness::HarnessCompletion {
    crate::ai_service::harness::HarnessCompletion {
        content: String::new(),
        tool_calls: vec![],
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn an_empty_answer_is_asked_again_and_the_next_one_lands() {
    setup();
    let (alice, session) = alice("silent-then-answer");
    // The script's only entry is the silent completion; the nudge then asks
    // again and Scripted's exhausted queue answers its "done" default.
    let (_, reply) = sent_reply(&alice, &session, deps(Scripted::answering(vec![silent()]))).await;
    assert_eq!(reply.status, Some(Done));
    assert_eq!(reply.content["text"], "done");
}

#[tokio::test(flavor = "multi_thread")]
async fn a_turn_the_model_ends_silent_is_failed_not_done_and_empty() {
    setup();
    let (alice, session) = alice("silent");
    // Silent through the nudges too (empty_completion_nudges = 2): what was
    // a `done` row with blank text is now the stumble it is.
    let (_, reply) = sent_reply(
        &alice,
        &session,
        deps(Scripted::answering(vec![silent(), silent(), silent()])),
    )
    .await;
    assert_eq!(reply.status, Some(Failed));
    assert!(
        reply
            .error
            .as_deref()
            .unwrap_or("")
            .contains("without answering"),
        "{:?}",
        reply.error
    );
}

// ── a failed or interrupted turn is one warn line ───────────────────────────

/// Warn lines this session's turns produced. The capture sits next to the
/// `log::warn!` because a test cannot install its own logger.
fn warns_for(session_id: &str) -> Vec<String> {
    service::ENDED_TURN_WARNS
        .lock()
        .unwrap()
        .iter()
        .filter(|line| line.contains(session_id))
        .cloned()
        .collect()
}

/// A model whose completion fails with a fixed error. The turn then settles
/// `failed` with that text.
struct FailingModel {
    error: String,
}

#[async_trait::async_trait]
impl CompletionSource for FailingModel {
    async fn complete(
        &self,
        _model_id: &str,
        _messages: &[serde_json::Value],
        _tools: Vec<ToolSchema>,
    ) -> anyhow::Result<HarnessCompletion> {
        anyhow::bail!("{}", self.error)
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn a_failed_turn_logs_one_warn_line() {
    setup();
    let did = "did:key:alice-failed-log";
    let alice = user(did, everything());
    let session = create(&alice);
    let prompt = "USER-PROMPT-DO-NOT-LOG";
    // The cause sits up front; a second line and a long tail a log line must
    // not carry.
    let tail = "PROMPT-TAIL-SHOULD-BE-CUT";
    let error = format!(
        "the model server refused the turn {} {tail}\nSECOND-LINE",
        "x".repeat(600)
    );
    let started = service::send(
        &alice,
        &session.id,
        prompt,
        deps(Arc::new(FailingModel { error })),
    )
    .await
    .unwrap();
    let reply = settled(Some(did), &started.reply_id).await;
    assert_eq!(reply.status, Some(Failed));

    // The row is marked failed just before the warn, on the turn's task.
    let deadline = std::time::Instant::now() + Duration::from_secs(2);
    let lines = loop {
        let lines = warns_for(&session.id);
        if !lines.is_empty() || std::time::Instant::now() >= deadline {
            break lines;
        }
        tokio::time::sleep(Duration::from_millis(20)).await;
    };
    assert_eq!(
        lines.len(),
        1,
        "one warn for the failed turn, got {lines:?}"
    );
    let line = &lines[0];
    assert!(line.contains(&session.id), "{line}");
    assert!(line.contains(&started.reply_id), "{line}");
    assert!(line.contains("model=scripted"), "{line}");
    assert!(line.contains("steps=0"), "{line}");
    assert!(line.contains(" failed: "), "{line}");
    assert!(line.contains("the model server refused the turn"), "{line}");
    assert!(!line.contains("SECOND-LINE"), "{line}");
    assert!(!line.contains(prompt), "{line}");
    assert!(!line.contains(tail), "{line}");
    assert!(!line.contains('\n'), "{line}");

    // A turn that finishes adds nothing.
    let _ = sent_reply(&alice, &session, deps(Scripted::answering(vec![]))).await;
    tokio::time::sleep(Duration::from_millis(100)).await;
    assert_eq!(
        warns_for(&session.id).len(),
        1,
        "a finished turn adds no warn"
    );
}

/// An upstream 4xx is not retried, so the turn fails with that error. Its
/// Display carries the response body. The row keeps that text; the warn must
/// not.
struct UpstreamBodyModel;

#[async_trait::async_trait]
impl CompletionSource for UpstreamBodyModel {
    async fn complete(
        &self,
        _model_id: &str,
        _messages: &[serde_json::Value],
        _tools: Vec<ToolSchema>,
    ) -> anyhow::Result<HarnessCompletion> {
        Err(crate::ai_service::providers::http::UpstreamStatus {
            url: "http://127.0.0.1:11434/api/chat".into(),
            status: reqwest::StatusCode::BAD_REQUEST,
            body: "user-prompt-echoed-by-upstream".into(),
            retry_after: None,
        }
        .into())
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn a_failed_turn_warn_does_not_copy_the_upstream_body() {
    setup();
    let did = "did:key:alice-upstream-body";
    let alice = user(did, everything());
    let session = create(&alice);
    let started = service::send(
        &alice,
        &session.id,
        "ask",
        deps(Arc::new(UpstreamBodyModel)),
    )
    .await
    .unwrap();
    let reply = settled(Some(did), &started.reply_id).await;
    assert_eq!(reply.status, Some(Failed));
    let stored = reply.error.as_deref().unwrap_or("");
    assert!(
        stored.contains("user-prompt-echoed-by-upstream"),
        "the row keeps the upstream error, got {stored}"
    );

    let deadline = std::time::Instant::now() + Duration::from_secs(2);
    let lines = loop {
        let lines = warns_for(&session.id);
        if !lines.is_empty() || std::time::Instant::now() >= deadline {
            break lines;
        }
        tokio::time::sleep(Duration::from_millis(20)).await;
    };
    assert_eq!(lines.len(), 1, "one warn, got {lines:?}");
    let line = &lines[0];
    assert!(
        line.contains("HTTP 400"),
        "the warn names the status, got {line}"
    );
    assert!(
        !line.contains("user-prompt-echoed-by-upstream"),
        "the warn must not carry the upstream body: {line}"
    );
}

#[test]
fn an_interrupted_turn_logs_one_warn_line() {
    setup();
    let (ctx, session) = alice("interrupted-log");
    let did = ctx.user_did().unwrap().to_string();
    let store = ai_session_store();
    for (id, role) in [
        ("interrupted-log-turn", AiSessionMessageRole::Assistant),
        ("interrupted-log-step", AiSessionMessageRole::Tool),
    ] {
        store
            .append_message(
                Some(did.as_str()),
                id,
                &session.id,
                role,
                &json!({"text": ""}),
                Some(Running),
            )
            .unwrap();
    }

    service::startup_sweep();

    let lines = warns_for(&session.id);
    assert_eq!(
        lines.len(),
        1,
        "the assistant turn, not its tool step: {lines:?}"
    );
    let line = &lines[0];
    assert!(line.contains("interrupted-log-turn"), "{line}");
    assert!(!line.contains("interrupted-log-step"), "{line}");
    assert!(line.contains("model=scripted"), "{line}");
    assert!(line.contains("steps=1"), "{line}");
    assert!(line.contains(" interrupted: "), "{line}");
    assert!(line.contains("restart"), "{line}");
}

#[test]
fn a_late_failure_does_not_overwrite_an_interruption_or_warn_again() {
    setup();
    let (ctx, session) = alice("late-failure");
    let did = ctx.user_did().unwrap().to_string();
    let store = ai_session_store();
    let reply_id = "late-failure-turn";
    store
        .append_message(
            Some(did.as_str()),
            reply_id,
            &session.id,
            AiSessionMessageRole::Assistant,
            &json!({"text": ""}),
            Some(Running),
        )
        .unwrap();

    service::startup_sweep();
    assert_eq!(warns_for(&session.id).len(), 1, "the cut-off warns once");

    // The turn's task warns only for a row its own write ended.
    let ended = service::settle(
        &store,
        &ctx.acts_as(),
        reply_id,
        Failed,
        Some("http://127.0.0.1:9/v1/chat answered 500: late body"),
        None,
    );
    assert!(ended.is_none(), "the late failure ended no row");

    let row = store
        .message(Some(did.as_str()), reply_id)
        .unwrap()
        .unwrap();
    assert_eq!(
        row.status,
        Some(Interrupted),
        "a failure that lands after the cut-off must leave the row interrupted"
    );
    assert_eq!(
        warns_for(&session.id).len(),
        1,
        "the late failure changed no row, so it adds no warn: {:?}",
        warns_for(&session.id)
    );
}

/// A turn that runs while its agent's sessions move to another DID (a re-key, a tenant's
/// rejoin) ends `cancelled` before the move: after it the old owner's scope no longer finds the
/// row, so the turn could never settle it, and it would stay `running`.
#[tokio::test(flavor = "multi_thread")]
async fn a_turn_is_cancelled_before_its_sessions_move_to_another_did() {
    setup();
    let (old, new) = ("did:key:alice-a30", "did:key:alice-a30-new");
    let alice = user(old, everything());
    let session = create(&alice);
    let hold = Arc::new(AtomicBool::new(false));
    let started = send_held(&alice, &session, &hold).await;
    assert!(running_for_test(&session.id));

    let failed = crate::identity::rekey::move_from_retired(&[old.to_string()], new).await;
    assert!(failed.is_empty(), "{failed:?}");

    let store = ai_session_store();
    let row = store
        .message(Some(new), &started.reply_id)
        .unwrap()
        .unwrap();
    assert_eq!(row.status, Some(Cancelled));
    assert!(!running_for_test(&session.id));
    hold.store(true, Ordering::SeqCst);
}

/// Every row of `session_id` as `owner` reads it, whatever its status.
fn rows_of(owner: &str, session_id: &str) -> Vec<super::types::AiSessionMessage> {
    ai_session_store()
        .messages(Some(owner), session_id, 200, None)
        .unwrap()
}

/// A turn inside a tool call that never returns, when its agent's sessions move to another DID:
/// the move waits for the turn's destructors, so the open tool step is `interrupted` under the old
/// owner and the moved transcript holds no `running` row.
#[tokio::test(flavor = "multi_thread")]
async fn a_turn_inside_a_tool_call_leaves_no_running_step_when_its_sessions_move() {
    setup();
    let (old, new) = ("did:key:alice-a31", "did:key:alice-a31-new");
    let alice = user(old, everything());
    let session = create(&alice);
    let started = send_go(
        &alice,
        &session,
        tooling(
            Scripted::answering(vec![calls("wait", json!({}))]),
            Arc::new(Stuck),
            None,
        ),
    )
    .await;
    let step = first_step(old, &session.id).await;
    assert_eq!(step.status, Some(Running));

    let failed = crate::identity::rekey::move_from_retired(&[old.to_string()], new).await;
    assert!(failed.is_empty(), "{failed:?}");

    let rows = rows_of(new, &session.id);
    assert!(
        rows.iter().all(|row| row.status != Some(Running)),
        "{rows:?}"
    );
    let find = |id: &str| rows.iter().find(|row| row.id == id).unwrap();
    assert_eq!(find(&started.reply_id).status, Some(Cancelled));
    assert_eq!(find(&step.id).status, Some(Interrupted));
    assert!(!running_for_test(&session.id));
}

/// A move dropped while it waits for the first of two turns has aborted both: no turn of the
/// agent is left running with nothing to end it.
#[tokio::test(flavor = "multi_thread")]
async fn a_move_dropped_mid_wait_has_aborted_every_turn_of_the_agent() {
    setup();
    let old = "did:key:alice-a40";
    let alice = user(old, everything());
    let sessions = [create(&alice), create(&alice)];
    for session in &sessions {
        send_go(
            &alice,
            session,
            tooling(
                Scripted::answering(vec![calls("wait", json!({}))]),
                Arc::new(Stuck),
                None,
            ),
        )
        .await;
        assert_eq!(first_step(old, &session.id).await.status, Some(Running));
    }
    let mut moving = Box::pin(service::cancel_turns_of(old));
    let _ = futures::poll!(moving.as_mut());
    drop(moving);
    let store = ai_session_store();
    for session in &sessions {
        poll("a turn of the dropped move was not aborted", || {
            store
                .messages(Some(old), &session.id, 100, None)
                .unwrap()
                .into_iter()
                .find(|m| m.role == AiSessionMessageRole::Tool && m.status == Some(Interrupted))
        })
        .await;
    }
    // The next move finds nothing running.
    drop(service::cancel_turns_of(old).await.unwrap());
    assert!(sessions.iter().all(|s| !running_for_test(&s.id)));
}

/// A send paused after it created its reply and before its task registered, when its agent's
/// sessions move: the move waits for the send, ends the turn it started, and refuses new sends
/// meanwhile. The reply is not left `running` without a task, and the moved session takes
/// sends again once the move is done.
#[tokio::test(flavor = "multi_thread")]
async fn a_send_paused_before_it_registers_is_ended_before_the_sessions_move() {
    setup();
    let (old, new) = ("did:key:alice-a32", "did:key:alice-a32-new");
    let alice = Arc::new(user(old, everything()));
    let session = create(&alice);
    let hold = Arc::new(AtomicBool::new(false));
    let (reached, open) = service::pause_send_before_registering();
    let sending = {
        let (alice, sid, hold) = (alice.clone(), session.id.clone(), hold.clone());
        tokio::spawn(async move {
            service::send(&alice, &sid, "go", deps(Scripted::holding(hold))).await
        })
    };
    poll("the send reached its pause", || {
        reached.load(Ordering::SeqCst).then_some(())
    })
    .await;

    let moving = tokio::spawn(async move {
        crate::identity::rekey::move_from_retired(&[old.to_string()], new).await
    });
    poll("the move waited for the send", || {
        (service::waits_for_send_for_test() > 0).then_some(())
    })
    .await;
    // Another send for the same agent is refused while its sessions move.
    let other = create(&alice);
    let refused = service::send(&alice, &other.id, "go", deps(Scripted::answering(vec![]))).await;
    assert!(matches!(refused, Err(SessionError::Moving)), "{refused:?}");

    open.store(true, Ordering::SeqCst);
    let started = sending.await.unwrap().expect("the send went through");
    let failed = moving.await.unwrap();
    assert!(failed.is_empty(), "{failed:?}");

    let rows = rows_of(new, &session.id);
    assert!(
        rows.iter().all(|row| row.status != Some(Running)),
        "{rows:?}"
    );
    let reply = rows.iter().find(|row| row.id == started.reply_id).unwrap();
    assert_eq!(reply.status, Some(Cancelled));
    assert!(!running_for_test(&session.id));

    // The move is over: the new DID sends on the moved session.
    let newcomer = user(new, everything());
    let (_, reply) = sent_reply(&newcomer, &session, deps(Scripted::answering(vec![]))).await;
    assert_eq!(reply.status, Some(Done));
    hold.store(true, Ordering::SeqCst);
}

/// A turn inside a tool call that a `cancel` aborts, when its agent's sessions move right after:
/// `cancel` does not wait for the aborted task, so the move waits for it — the observer marks the
/// open tool step `interrupted` under the old owner, and the moved transcript holds no `running`
/// row. One thread runs the test and the task: the aborted task is dropped only when the test
/// yields, so a move that does not wait for it changes the owner first.
#[tokio::test]
async fn a_cancelled_turn_leaves_no_running_step_when_its_sessions_move_at_once() {
    setup();
    let (old, new) = ("did:key:alice-a33", "did:key:alice-a33-new");
    let alice = user(old, everything());
    let session = create(&alice);
    let started = send_go(
        &alice,
        &session,
        tooling(
            Scripted::answering(vec![calls("wait", json!({}))]),
            Arc::new(Stuck),
            None,
        ),
    )
    .await;
    let step = first_step(old, &session.id).await;
    assert_eq!(step.status, Some(Running));

    assert!(service::cancel(&alice, &session.id).unwrap());
    let failed = crate::identity::rekey::move_from_retired(&[old.to_string()], new).await;
    assert!(failed.is_empty(), "{failed:?}");

    let rows = rows_of(new, &session.id);
    assert!(
        rows.iter().all(|row| row.status != Some(Running)),
        "{rows:?}"
    );
    let find = |id: &str| rows.iter().find(|row| row.id == id).unwrap();
    assert_eq!(find(&started.reply_id).status, Some(Cancelled));
    assert_eq!(find(&step.id).status, Some(Interrupted));
}

/// A send paused before its task registers, cancelled, and then its agent's sessions move: the
/// cancel took the unregistered slot out of the registry, but the send still holds its session's
/// lock to settle the reply under the old owner — the move waits for it, and the moved transcript
/// holds no `running` reply.
#[tokio::test(flavor = "multi_thread")]
async fn a_move_waits_for_a_cancelled_send_that_has_not_registered() {
    setup();
    let (old, new) = ("did:key:alice-a34", "did:key:alice-a34-new");
    let alice = Arc::new(user(old, everything()));
    let session = create(&alice);
    let hold = Arc::new(AtomicBool::new(false));
    let (reached, open) = service::pause_send_before_registering();
    let sending = {
        let (alice, sid, hold) = (alice.clone(), session.id.clone(), hold.clone());
        tokio::spawn(async move {
            service::send(&alice, &sid, "go", deps(Scripted::holding(hold))).await
        })
    };
    poll("the send reached its pause", || {
        reached.load(Ordering::SeqCst).then_some(())
    })
    .await;
    assert!(service::cancel(&alice, &session.id).unwrap());
    assert!(!running_for_test(&session.id), "the cancel took the slot");

    let moving = tokio::spawn(async move {
        crate::identity::rekey::move_from_retired(&[old.to_string()], new).await
    });
    poll("the move waited for the send", || {
        (service::waits_for_send_for_test() > 0).then_some(())
    })
    .await;
    open.store(true, Ordering::SeqCst);
    let started = sending.await.unwrap().expect("the send went through");
    let failed = moving.await.unwrap();
    assert!(failed.is_empty(), "{failed:?}");

    let rows = rows_of(new, &session.id);
    assert!(
        rows.iter().all(|row| row.status != Some(Running)),
        "{rows:?}"
    );
    let reply = rows.iter().find(|row| row.id == started.reply_id).unwrap();
    assert_eq!(reply.status, Some(Cancelled));
    hold.store(true, Ordering::SeqCst);
}

/// A `cancel` that has taken the turn and not yet written `cancelled`, when its agent's sessions
/// move: the move sees the turn until the write is done, so the final sweep cannot mark the
/// reply `interrupted` first.
#[tokio::test(flavor = "multi_thread")]
async fn a_move_waits_for_the_cancel_to_write_its_status() {
    setup();
    let (old, new) = ("did:key:alice-a35", "did:key:alice-a35-new");
    let alice = Arc::new(user(old, everything()));
    let session = create(&alice);
    let hold = Arc::new(AtomicBool::new(false));
    let started = send_held(&alice, &session, &hold).await;
    let (reached, open) = service::pause_settle(Cancelled);
    let cancelling = {
        let (alice, sid) = (alice.clone(), session.id.clone());
        tokio::task::spawn_blocking(move || service::cancel(&alice, &sid))
    };
    poll("the cancel reached its write", || {
        reached.load(Ordering::SeqCst).then_some(())
    })
    .await;
    assert!(
        service::a_move_would_wait_for_test(&session.id),
        "the move must see the turn until its reply is settled"
    );
    let moving = tokio::spawn(async move {
        crate::identity::rekey::move_from_retired(&[old.to_string()], new).await
    });
    open.store(true, Ordering::SeqCst);
    assert!(cancelling.await.unwrap().unwrap());
    let failed = moving.await.unwrap();
    assert!(failed.is_empty(), "{failed:?}");

    let row = ai_session_store()
        .message(Some(new), &started.reply_id)
        .unwrap()
        .unwrap();
    assert_eq!(row.status, Some(Cancelled), "{row:?}");
    hold.store(true, Ordering::SeqCst);
}

/// A turn that has its text and not yet written it, when its agent's sessions move: the move
/// sees the turn until the write is done, so the reply ends `done` with its text, not
/// `interrupted`.
#[tokio::test(flavor = "multi_thread")]
async fn a_move_waits_for_a_finished_turn_to_save_its_reply() {
    setup();
    let (old, new) = ("did:key:alice-a36", "did:key:alice-a36-new");
    let alice = user(old, everything());
    let session = create(&alice);
    let (reached, open) = service::pause_settle(Done);
    let started = send_go(&alice, &session, deps(Scripted::answering(vec![]))).await;
    poll("the turn reached its write", || {
        reached.load(Ordering::SeqCst).then_some(())
    })
    .await;
    assert!(
        service::a_move_would_wait_for_test(&session.id),
        "the move must see the turn until its reply is settled"
    );
    let moving = tokio::spawn(async move {
        crate::identity::rekey::move_from_retired(&[old.to_string()], new).await
    });
    open.store(true, Ordering::SeqCst);
    let failed = moving.await.unwrap();
    assert!(failed.is_empty(), "{failed:?}");

    let row = ai_session_store()
        .message(Some(new), &started.reply_id)
        .unwrap()
        .unwrap();
    assert_eq!(row.status, Some(Done), "{row:?}");
}

/// A final sweep that fails stops the move of that agent's rows: the sessions stay with the
/// old owner and the move reports it, so a retry runs it again.
#[tokio::test(flavor = "multi_thread")]
async fn a_failed_final_sweep_leaves_the_sessions_with_their_owner() {
    use super::store::AiSessionStore;
    setup();
    let (old, new) = ("did:key:alice-a37", "did:key:alice-a37-new");
    let alice = user(old, everything());
    let session = create(&alice);
    super::store::FAILING_SWEEPS.store(1, Ordering::SeqCst);

    let failed = crate::identity::rekey::move_from_retired(&[old.to_string()], new).await;
    assert!(
        failed.iter().any(|f| f.contains("the store is busy")),
        "{failed:?}"
    );
    let store = super::store::DbAiSessionStore;
    assert!(store.session(Some(old), &session.id).unwrap().is_some());
    assert!(store.session(Some(new), &session.id).unwrap().is_none());
    // The refusal of sends ended with the failed move.
    assert!(service::MOVING.lock().unwrap().is_empty());

    let failed = crate::identity::rekey::move_from_retired(&[old.to_string()], new).await;
    assert!(failed.is_empty(), "{failed:?}");
    assert!(store.session(Some(new), &session.id).unwrap().is_some());
}
