//! Live result graphs, replacement of a query, results in parts, the debounce and the
//! scope of a wake.

use std::collections::BTreeSet;
use std::time::Duration;

use ad4m_client::subscription::{apply_update, QueryUpdate};
use serde_json::{json, Value};
use tokio::sync::broadcast;

use super::registry::DEBOUNCE;
use super::{reruns, Subscribed, PART_ITEMS};
use crate::agent::signatures::TestSigner;
use crate::agent::{did_for_context, AgentContext};
use crate::events::{Event, Topic};
use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::perspectives::sparql_store::EvalStop;
use crate::pubsub::get_global_pubsub;
use crate::rt::time::TimerInstant;
use crate::types::{Link, LinkExpression, LinkStatus};

const COPY: &str = "CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o }";
const LOCAL_COPY: &str = "CONSTRUCT { ?s ?p ?o } WHERE { GRAPH <ad4m://graph/local> { ?s ?p ?o } }";

fn link(source: &str, predicate: &str, target: &str) -> Link {
    Link {
        source: source.into(),
        predicate: Some(predicate.into()),
        target: target.into(),
    }
}

async fn add(
    p: &mut PerspectiveInstance,
    ctx: &AgentContext,
    status: LinkStatus,
    data: Link,
) -> LinkExpression {
    p.add_link(data, status, None, ctx).await.unwrap().into()
}

async fn subscribe(p: &PerspectiveInstance, id: &str, query: &str) -> Subscribed {
    p.subscribe_and_query(
        &EvalStop::none(),
        query.into(),
        id.into(),
        "c".into(),
        None,
        None,
    )
    .await
    .unwrap()
}

fn uri(value: &str) -> Value {
    json!({ "type": "uri", "value": value })
}

fn triple(s: &str, p: &str, o: &str) -> Value {
    json!({ "subject": uri(s), "predicate": uri(p), "object": uri(o) })
}

fn array(value: &Value) -> Vec<Value> {
    value.as_array().cloned().unwrap_or_default()
}

/// The updates of `id` on `rx` up to the one `until` accepts. A pass publishes its updates
/// before it returns, so after the pass of a sentinel write they are all here.
async fn updates_until(
    rx: &mut broadcast::Receiver<std::sync::Arc<Event>>,
    p: &PerspectiveInstance,
    id: &str,
    until: impl Fn(&Value) -> bool,
) -> Vec<Value> {
    let mut updates = Vec::new();
    let wait = async {
        loop {
            let event = match rx.recv().await {
                Ok(event) => event,
                // Other tests' events share the channel.
                Err(broadcast::error::RecvError::Lagged(_)) => continue,
                Err(e) => panic!("pubsub receiver closed: {e}"),
            };
            if event.topic != Topic::PerspectiveQuerySubscription
                || event.payload["perspectiveUuid"] != p.uuid
                || event.payload["subscriptionId"] != id
            {
                continue;
            }
            updates.push(event.payload.clone());
            if until(&event.payload) {
                return;
            }
        }
    };
    tokio::time::timeout(Duration::from_secs(10), wait)
        .await
        .unwrap_or_else(|_| panic!("no such update of {id}"));
    updates
}

/// The result of `query` as a client holds it: the subscribe reply and its parts.
async fn whole(p: &PerspectiveInstance, id: &str, query: &str) -> Value {
    let first = subscribe(p, id, query).await;
    let mut items = array(&first.result.unwrap());
    let mut next = first.next;
    while let Some(offset) = next {
        let part = p
            .subscription_state(id, "c", Some(offset))
            .await
            .unwrap()
            .expect("subscribed");
        items.extend(array(&part.result.unwrap()));
        next = part.next;
    }
    Value::Array(items)
}

/// `held` after `update`, as the Rust client applies it.
fn applied(held: &Value, update: &Value) -> Value {
    let list = |key: &str| update[key].as_array().cloned();
    let update = QueryUpdate {
        added: list("added"),
        removed: list("removed"),
        removed_subjects: list("removedSubjects"),
        ..Default::default()
    };
    apply_update(held, &update).expect("applies")
}

fn set(triples: &Value) -> BTreeSet<String> {
    array(triples).iter().map(Value::to_string).collect()
}

/// The result of the `CONSTRUCT` `query`, run by the store.
fn queried(p: &PerspectiveInstance, query: &str) -> BTreeSet<String> {
    p.sparql_store
        .query_graph(&EvalStop::none(), query)
        .unwrap()
        .iter()
        .map(|t| serde_json::from_str::<Value>(t).unwrap().to_string())
        .collect()
}

/// Add a link of another agent's `Local` links, and one whose signature does not verify:
/// neither is in the caller's dataset.
async fn add_unseen(p: &mut PerspectiveInstance) {
    let other = TestSigner::generate();
    let hidden = LinkExpression::from(other.sign(link("test://hidden", "test://p", "test://x")));
    p.viewed_as(Some(&other.did))
        .add_link_expression(hidden, LinkStatus::Local, None)
        .await
        .unwrap();
    let mut forged =
        LinkExpression::from(other.sign(link("test://forged", "test://p", "test://x")));
    forged.proof.signature = other
        .sign(link("test://forged", "test://p", "test://y"))
        .proof
        .signature;
    p.add_link_expression(forged, LinkStatus::Shared, None)
        .await
        .unwrap();
}

/// One pass over what is woken, and the update of `id` it sends.
async fn pass(
    rx: &mut broadcast::Receiver<std::sync::Arc<Event>>,
    p: &PerspectiveInstance,
    id: &str,
) -> Value {
    p.check_subscribed_queries().await;
    updates_until(rx, p, id, |_| true).await.remove(0)
}

#[tokio::test(flavor = "multi_thread")]
async fn a_construct_subscription_sends_the_triples_added_to_and_removed_from_its_graph() {
    let (mut p, _, ctx) = setup_perspective_no_llm(&[]).await;
    let first = subscribe(
        &p,
        "g",
        "CONSTRUCT { ?s <test://label> ?o } WHERE { ?s <test://p> ?o }",
    )
    .await;
    assert_eq!(first.revision, 0);
    assert_eq!(first.result, Some(json!([])));
    let mut rx = get_global_pubsub().await.subscribe_events();

    let one = add(
        &mut p,
        &ctx,
        LinkStatus::Shared,
        link("test://a", "test://p", "test://x"),
    )
    .await;
    let update = pass(&mut rx, &p, "g").await;
    assert_eq!(update["revision"], json!(1));
    assert_eq!(
        update["added"],
        json!([triple("test://a", "test://label", "test://x")])
    );
    assert_eq!(update["removed"], json!([]));

    // A second link asserts the same triple: the graph is a set, so nothing changes, and
    // removing one of the two keeps the triple.
    tokio::time::sleep(Duration::from_millis(2)).await;
    let two = add(
        &mut p,
        &ctx,
        LinkStatus::Shared,
        link("test://a", "test://p", "test://x"),
    )
    .await;
    p.check_subscribed_queries().await;
    p.remove_link(one, None).await.unwrap();
    p.check_subscribed_queries().await;
    assert_eq!(p.held_result("g").unwrap().0, 1, "no update in between");

    p.remove_link(two, None).await.unwrap();
    let update = pass(&mut rx, &p, "g").await;
    assert_eq!(update["revision"], json!(2));
    assert_eq!(update["added"], json!([]));
    assert_eq!(
        update["removed"],
        json!([triple("test://a", "test://label", "test://x")])
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn a_new_query_under_the_same_id_sends_only_the_difference() {
    let (mut p, _, ctx) = setup_perspective_no_llm(&[]).await;
    for name in ["a", "b", "c"] {
        let data = link(&format!("test://{name}"), "test://p", "test://x");
        add(&mut p, &ctx, LinkStatus::Shared, data).await;
    }
    let of = |first: &str, second: &str| {
        format!(
            "CONSTRUCT {{ ?s <test://p> ?o }} WHERE {{ \
             VALUES ?s {{ <test://{first}> <test://{second}> }} ?s <test://p> ?o }}"
        )
    };
    let first = subscribe(&p, "replaced", &of("a", "b")).await;
    assert_eq!(array(&first.result.unwrap()).len(), 2);
    let mut rx = get_global_pubsub().await.subscribe_events();

    let replaced = subscribe(&p, "replaced", &of("b", "c")).await;
    assert_eq!(replaced.revision, 1);
    assert_eq!(replaced.result, None, "the change comes as an update");
    let update = updates_until(&mut rx, &p, "replaced", |_| true)
        .await
        .remove(0);
    assert_eq!(
        update["added"],
        json!([triple("test://c", "test://p", "test://x")])
    );
    assert_eq!(
        update["removed"],
        json!([triple("test://a", "test://p", "test://x")])
    );

    // The new query is the one that wakes.
    let data = link("test://a", "test://p", "test://y");
    add(&mut p, &ctx, LinkStatus::Shared, data).await;
    p.check_subscribed_queries().await;
    assert_eq!(reruns::count("replaced"), 0, "`a` is no longer read");
    let data = link("test://c", "test://p", "test://y");
    add(&mut p, &ctx, LinkStatus::Shared, data).await;
    let update = pass(&mut rx, &p, "replaced").await;
    assert_eq!(
        update["added"],
        json!([triple("test://c", "test://p", "test://y")])
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn a_large_first_result_comes_in_parts() {
    let (p, _, _) = setup_perspective_no_llm(&[]).await;
    let signer = TestSigner::generate();
    let total = PART_ITEMS + 7;
    for i in 0..total {
        let data = link(&format!("test://n{i}"), "test://p", "test://x");
        let mut signed = LinkExpression::from(signer.sign(data));
        signed.status = Some(LinkStatus::Shared);
        p.sparql_store.add_link(&signed).unwrap();
    }
    for query in [
        "CONSTRUCT { ?s <test://p> ?o } WHERE { ?s <test://p> ?o }",
        "SELECT ?s WHERE { ?s <test://p> ?o }",
    ] {
        let id = &query[..6];
        let first = subscribe(&p, id, query).await;
        let mut items = array(&first.result.unwrap());
        assert_eq!(items.len(), PART_ITEMS, "{query}");
        let next = first.next.expect("more parts");
        assert_eq!(next, PART_ITEMS as u64);

        let rest = p
            .subscription_state(id, "c", Some(next))
            .await
            .unwrap()
            .expect("subscribed");
        assert_eq!((rest.revision, rest.next), (0, None), "{query}");
        items.extend(array(&rest.result.unwrap()));
        let distinct: std::collections::BTreeSet<String> =
            items.iter().map(Value::to_string).collect();
        assert_eq!((items.len(), distinct.len()), (total, total), "{query}");

        // The last part was taken: nothing is kept.
        p.subscription_state(id, "c", Some(next))
            .await
            .expect_err("no part left");
    }
}

/// A copy of the dataset reads the shared links that are admitted and the caller's own
/// `Local` links, and a write changes it without a run of the query.
#[tokio::test(flavor = "multi_thread")]
async fn a_dataset_copy_gets_each_admitted_write_of_its_caller_without_a_rerun() {
    let (mut p, _, ctx) = setup_perspective_no_llm(&[]).await;
    let me = did_for_context(&ctx).unwrap();
    let mine = p.viewed_as(Some(&me));
    let mut held = whole(&mine, "copy", COPY).await;
    let mut held_local = whole(&mine, "local-copy", LOCAL_COPY).await;
    let mut rx = get_global_pubsub().await.subscribe_events();
    let mut rx_local = get_global_pubsub().await.subscribe_events();
    let counters = p.metrics.clone();
    let rechecks = || {
        counters
            .subscription_rechecks
            .load(std::sync::atomic::Ordering::Relaxed)
    };
    let before = rechecks();

    add_unseen(&mut p).await;
    let local = link("test://mine", "test://p", "test://x");
    add(&mut p, &ctx, LinkStatus::Local, local).await;
    let shared = link("test://shared", "test://p", "test://x");
    let shared = add(&mut p, &ctx, LinkStatus::Shared, shared).await;

    let update = pass(&mut rx, &p, "copy").await;
    held = applied(&held, &update);
    // The copy of the `Local` links alone has the caller's one.
    let update_local = updates_until(&mut rx_local, &p, "local-copy", |_| true)
        .await
        .remove(0);
    held_local = applied(&held_local, &update_local);
    let local_only = held_local.to_string();
    assert!(local_only.contains("test://mine"), "{local_only}");
    for unseen in ["test://shared", "test://hidden", "test://forged"] {
        assert!(!local_only.contains(unseen), "{unseen}: {local_only}");
    }
    let all = update.to_string();
    for seen in ["test://mine", "test://shared"] {
        assert!(
            array(&update["added"]).contains(&triple(seen, "test://p", "test://x")),
            "{seen}: {all}"
        );
    }
    // The facts about each admitted link come with it.
    assert!(all.contains("ad4m://ontology/author"), "{all}");
    for unseen in ["test://hidden", "test://forged"] {
        assert!(!all.contains(unseen), "{unseen}: {all}");
    }

    p.remove_link(shared, None).await.unwrap();
    let update = pass(&mut rx, &p, "copy").await;
    held = applied(&held, &update);
    assert_eq!(update["added"], json!([]));
    let removed = array(&update["removed"]);
    assert!(removed.contains(&triple("test://shared", "test://p", "test://x")));
    assert_eq!(rechecks(), before, "no write ran the query");

    // What was applied write by write is what the query gives.
    assert_eq!(set(&held), queried(&mine, COPY));
    assert_eq!(set(&held_local), queried(&mine, LOCAL_COPY));
}

/// A link that was never admitted is not in the copy, so its removal names neither its
/// triple nor its reifier.
#[tokio::test(flavor = "multi_thread")]
async fn the_removal_of_a_link_that_was_never_admitted_leaves_a_dataset_copy_alone() {
    let (mut p, _, ctx) = setup_perspective_no_llm(&[]).await;
    let other = TestSigner::generate();
    let mut forged =
        LinkExpression::from(other.sign(link("test://forged", "test://p", "test://x")));
    forged.proof.signature = other
        .sign(link("test://forged", "test://p", "test://y"))
        .proof
        .signature;
    let forged = p
        .add_link_expression(forged, LinkStatus::Shared, None)
        .await
        .unwrap();
    let mine = p.viewed_as(Some(&did_for_context(&ctx).unwrap()));
    let held = whole(&mine, "never-admitted", COPY).await;
    let mut rx = get_global_pubsub().await.subscribe_events();

    p.remove_link(forged.into(), None).await.unwrap();
    p.check_subscribed_queries().await;
    let sentinel = link("test://sentinel", "test://p", "test://x");
    add(&mut p, &ctx, LinkStatus::Shared, sentinel).await;
    p.check_subscribed_queries().await;
    let updates = updates_until(&mut rx, &p, "never-admitted", |u| {
        u.to_string().contains("test://sentinel")
    })
    .await;
    let mut held = held;
    let mut subjects = 0;
    for update in &updates {
        assert!(!update.to_string().contains("test://forged"), "{update}");
        assert_eq!(update["removed"], json!([]), "{update}");
        subjects += array(&update["removedSubjects"]).len();
        held = applied(&held, update);
    }
    assert_eq!(subjects, 1, "the sentinel's reifier alone: {updates:?}");
    assert_eq!(set(&held), queried(&mine, COPY));
}

/// A variable predicate also matches the facts on a link's reifier: a query for what names an
/// agent wakes on that agent's links, and its update is what the query gives.
#[tokio::test(flavor = "multi_thread")]
async fn a_query_for_what_names_an_agent_wakes_on_its_links() {
    let (mut p, _, ctx) = setup_perspective_no_llm(&[]).await;
    let me = did_for_context(&ctx).unwrap();
    let query = format!("CONSTRUCT {{ ?s <test://names> <{me}> }} WHERE {{ ?s ?p <{me}> }}");
    let held = whole(&p, "names-me", &query).await;
    let mut rx = get_global_pubsub().await.subscribe_events();

    add(
        &mut p,
        &ctx,
        LinkStatus::Shared,
        link("test://a", "test://p", "test://x"),
    )
    .await;
    let update = pass(&mut rx, &p, "names-me").await;
    let held = applied(&held, &update);
    assert_eq!(array(&held).len(), 1, "{held}");
    assert_eq!(set(&held), queried(&p, &query));
}

/// The reply of a copy is read from the stores part by part, and is what the query gives:
/// each triple once, without another agent's `Local` links or the unadmitted ones.
#[tokio::test(flavor = "multi_thread")]
async fn the_parts_of_a_dataset_copy_are_the_result_of_its_query() {
    let (mut p, _, ctx) = setup_perspective_no_llm(&[]).await;
    let mine = p.viewed_as(Some(&did_for_context(&ctx).unwrap()));
    add_unseen(&mut p).await;
    // One triple that a `Local` and a shared link assert.
    let both = link("test://both", "test://p", "test://x");
    add(&mut p, &ctx, LinkStatus::Local, both.clone()).await;
    add(&mut p, &ctx, LinkStatus::Shared, both).await;
    // Enough links for more than one part.
    let signer = TestSigner::generate();
    for i in 0..PART_ITEMS / 4 {
        let data = link(&format!("test://n{i}"), "test://p", "test://x");
        let mut signed = LinkExpression::from(signer.sign(data));
        signed.status = Some(LinkStatus::Shared);
        p.sparql_store.add_link(&signed).unwrap();
    }

    for (id, query) in [("all", COPY), ("own", LOCAL_COPY)] {
        let held = whole(&mine, id, query).await;
        let result = set(&held);
        assert_eq!(array(&held).len(), result.len(), "{id}: each triple once");
        assert_eq!(result, queried(&mine, query), "{id}");
        let held = held.to_string();
        assert!(held.contains("test://both"), "{id}");
        for unseen in ["test://hidden", "test://forged"] {
            assert!(!held.contains(unseen), "{id}: {unseen}");
        }
    }
    assert!(
        mine.subscription_state("all", "c", None)
            .await
            .unwrap()
            .expect("subscribed")
            .next
            .is_some(),
        "the copy spans parts"
    );
}

/// An import writes links with no diff, and the executor has no old copy to compare with:
/// the update skips a revision, which makes the client read the copy again. New shapes
/// change no link, and send a copy nothing.
#[tokio::test(flavor = "multi_thread")]
async fn a_dataset_copy_is_read_again_after_a_change_with_no_diff() {
    let (p, _, _) = setup_perspective_no_llm(&[]).await;
    let first = subscribe(&p, "unchanged-copy", COPY).await;
    let mut rx = get_global_pubsub().await.subscribe_events();

    p.forget_derived_shapes();
    p.check_subscribed_queries().await;
    assert_eq!(reruns::count("unchanged-copy"), 0, "shapes change no link");

    p.wake_all_subscriptions();
    let update = pass(&mut rx, &p, "unchanged-copy").await;
    assert_eq!(update["revision"], json!(first.revision + 2));
}

#[tokio::test(flavor = "multi_thread")]
async fn the_writes_within_the_debounce_are_read_by_one_run() {
    let (mut p, _, ctx) = setup_perspective_no_llm(&[]).await;
    subscribe(
        &p,
        "debounce",
        "SELECT ?o WHERE { <test://a> <test://p> ?o }",
    )
    .await;
    let mut rx = get_global_pubsub().await.subscribe_events();

    let before_the_write = TimerInstant::now();
    let data = link("test://a", "test://p", "test://one");
    add(&mut p, &ctx, LinkStatus::Shared, data).await;
    let after_the_write = TimerInstant::now();
    p.run_due_subscriptions(before_the_write + DEBOUNCE - Duration::from_millis(1))
        .await;
    assert_eq!(reruns::count("debounce"), 0, "not due yet");

    // A later write does not push the run out.
    tokio::time::sleep(Duration::from_millis(5)).await;
    let data = link("test://a", "test://p", "test://two");
    add(&mut p, &ctx, LinkStatus::Shared, data).await;
    p.run_due_subscriptions(after_the_write + DEBOUNCE).await;
    assert_eq!(reruns::count("debounce"), 1);
    let update = updates_until(&mut rx, &p, "debounce", |_| true)
        .await
        .remove(0);
    let rows = update.to_string();
    assert!(
        rows.contains("test://one") && rows.contains("test://two"),
        "{rows}"
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn a_query_of_one_channel_does_not_run_for_a_write_in_another() {
    let (mut p, _, ctx) = setup_perspective_no_llm(&[]).await;
    for (s, o) in [("test://a", "test://m1"), ("test://b", "test://m2")] {
        add(&mut p, &ctx, LinkStatus::Shared, link(s, "test://has", o)).await;
    }
    subscribe(
        &p,
        "channel-a",
        "SELECT ?m ?body WHERE { <test://a> <test://has> ?m . ?m <test://body> ?body }",
    )
    .await;

    let data = link("test://m2", "test://body", "test://elsewhere");
    add(&mut p, &ctx, LinkStatus::Shared, data).await;
    p.check_subscribed_queries().await;
    assert_eq!(reruns::count("channel-a"), 0);

    let data = link("test://m1", "test://body", "test://here");
    add(&mut p, &ctx, LinkStatus::Shared, data).await;
    p.check_subscribed_queries().await;
    assert_eq!(reruns::count("channel-a"), 1);
}

/// A query whose reads no pattern narrows runs after any write.
#[tokio::test(flavor = "multi_thread")]
async fn a_query_with_an_open_read_set_runs_for_every_write() {
    let (mut p, _, ctx) = setup_perspective_no_llm(&[]).await;
    subscribe(&p, "open", "SELECT ?s ?p ?o WHERE { ?s ?p ?o }").await;

    for (n, predicate) in [(1, "test://p"), (2, "test://unrelated")] {
        let data = link("test://any", predicate, "test://x");
        add(&mut p, &ctx, LinkStatus::Shared, data).await;
        p.check_subscribed_queries().await;
        assert_eq!(reruns::count("open"), n, "{predicate}");
    }
}

/// A `Local` link that another key signed wakes the live queries of the agent that stores it,
/// whose view is the one that changed, and no query of the signer. The storing agent is the
/// caller of the write, or the main agent for a write with no caller.
#[tokio::test(flavor = "multi_thread")]
async fn a_local_link_signed_elsewhere_wakes_the_storing_agents_subscriptions() {
    let (p, _, _) = setup_perspective_no_llm(&[]).await;
    let main = did_for_context(&AgentContext::main_agent()).unwrap();
    let caller = TestSigner::generate().did;
    let signer = TestSigner::generate();
    let mut rx = get_global_pubsub().await.subscribe_events();

    for (name, writer, owner) in [
        ("caller", Some(caller.as_str()), caller.as_str()),
        ("no-caller", None, main.as_str()),
    ] {
        let predicate = format!("test://note-{name}");
        let query = format!("SELECT ?o WHERE {{ ?s <{predicate}> ?o }}");
        let owners = format!("elsewhere-owner-{name}");
        let signers = format!("elsewhere-signer-{name}");
        for (id, viewer) in [(&owners, owner), (&signers, signer.did.as_str())] {
            let first = subscribe(&p.viewed_as(Some(viewer)), id, &query).await;
            assert_eq!(first.result, Some(json!([])), "{id}");
        }

        let signed = signer.sign(link("test://s", &predicate, "test://signed-elsewhere"));
        p.viewed_as(writer)
            .add_link_expression(LinkExpression::from(signed), LinkStatus::Local, None)
            .await
            .unwrap();
        p.check_subscribed_queries().await;

        assert_eq!(reruns::count(&owners), 1, "{name}: the owner's query runs");
        assert_eq!(reruns::count(&signers), 0, "{name}: the signer's does not");
        let update = updates_until(&mut rx, &p, &owners, |_| true)
            .await
            .remove(0);
        let added = array(&update["added"]);
        assert_eq!(added.len(), 1, "{name}: {update}");
        assert!(
            added[0].to_string().contains("test://signed-elsewhere"),
            "{name}: {update}"
        );
    }
}

/// A link whose signature does not verify changes the answer of a query that includes the
/// unverified links and of no other: the first gets it, the second keeps its revision. A write
/// over a predicate neither reads runs neither; a verified link reaches both.
#[tokio::test(flavor = "multi_thread")]
async fn an_unverified_link_reaches_only_the_queries_that_include_unverified_links() {
    let (mut p, _, ctx) = setup_perspective_no_llm(&[]).await;
    let query = "SELECT ?s WHERE { ?s <test://unverified> ?o }";
    for (id, include) in [("unverified-widened", true), ("unverified-admitted", false)] {
        let first = p
            .subscribe_and_query(
                &EvalStop::none(),
                query.into(),
                id.into(),
                "c".into(),
                None,
                Some(include),
            )
            .await
            .unwrap();
        assert_eq!(first.result, Some(json!([])), "{id}");
    }

    add(
        &mut p,
        &ctx,
        LinkStatus::Shared,
        link("test://s", "test://elsewhere", "test://x"),
    )
    .await;
    p.check_subscribed_queries().await;
    assert_eq!(
        reruns::count("unverified-widened"),
        0,
        "no query reads test://elsewhere"
    );
    assert_eq!(
        reruns::count("unverified-admitted"),
        0,
        "no query reads test://elsewhere"
    );

    let other = TestSigner::generate();
    let mut forged =
        LinkExpression::from(other.sign(link("test://forged", "test://unverified", "test://x")));
    forged.proof.signature = other
        .sign(link("test://forged", "test://unverified", "test://y"))
        .proof
        .signature;
    p.add_link_expression(forged, LinkStatus::Shared, None)
        .await
        .unwrap();
    p.check_subscribed_queries().await;
    let (revision, rows) = p.held_result("unverified-widened").expect("subscribed");
    assert_eq!(revision, 1);
    assert!(rows.to_string().contains("test://forged"), "{rows}");
    assert_eq!(
        p.held_result("unverified-admitted"),
        Some((0, json!([]))),
        "the admitted links did not change"
    );

    add(
        &mut p,
        &ctx,
        LinkStatus::Shared,
        link("test://valid", "test://unverified", "test://x"),
    )
    .await;
    p.check_subscribed_queries().await;
    for (id, revision) in [("unverified-widened", 2), ("unverified-admitted", 1)] {
        let (at, rows) = p.held_result(id).expect("subscribed");
        assert_eq!(at, revision, "{id}");
        assert!(rows.to_string().contains("test://valid"), "{id}: {rows}");
    }
}
