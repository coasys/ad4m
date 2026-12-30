//! Which writes re-run a live model query.
//!
//! Each test writes links the way an app does, then runs the queries those
//! writes woke, without the wait of the debounce. The background loop is not
//! running here. [`reruns::count`] says how many times a subscription's query
//! has run again.
//!
//! Classes share the flag predicate `ns://type` and differ in its value, as
//! apps built on one base class do.

use super::reruns;
use crate::agent::AgentContext;
use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
use crate::perspectives::model_query::test_helpers::wire;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::types::{DecoratedLinkExpression, Link, LinkStatus};
use serde_json::{json, Value};
use std::time::Duration;

const FLAG: &str = "ns://type";

/// SDNA for class `name`: flag `ns://type` = `ns://<name lowercased>`,
/// string properties `(name, predicate)`, and hasMany relations
/// `(name, predicate, target class)`; an empty target class declares none
/// (a polymorphic relation). A relation with a target class carries the
/// conformance getter the SDK's `buildConformanceFilter` writes for it
/// (target flag only: these test classes have no required property), so
/// hydration lists only targets that carry the target's flag.
pub(super) fn sdna(name: &str, props: &[(&str, &str)], relations: &[(&str, &str, &str)]) -> String {
    let flag_value = format!("ns://{}", name.to_lowercase());
    let mut properties = vec![json!({
        "path": FLAG, "name": "type", "has_value": flag_value, "min_count": 1, "max_count": 1
    })];
    for (prop, predicate) in props {
        properties.push(json!({
            "path": predicate, "name": prop, "datatype": "xsd:string",
            "min_count": 0, "max_count": 1, "writable": true,
            "setter": [{"action": "setSingleTarget", "source": "this", "predicate": predicate, "target": "value"}]
        }));
    }
    for (rel, predicate, target) in relations {
        let mut r = json!({ "path": predicate, "name": rel, "relation_kind": "hasMany" });
        if !target.is_empty() {
            r["target_class_name"] = json!(target);
            r["class"] = json!(format!("ns://{target}Shape"));
            r["getter"] = json!(conformance_getter(
                predicate,
                &format!("ns://{}", target.to_lowercase()),
                &[]
            ));
        }
        properties.push(r);
    }
    json!({
        "target_class": format!("ns://{name}"),
        "constructor_actions": [{"action": "addLink", "source": "this", "predicate": FLAG, "target": flag_value}],
        "properties": properties,
    })
    .to_string()
}

/// The getter `buildConformanceFilter` (core/src/model/decorators.ts) writes
/// for a relation to a class with flag `ns://type` = `flag_value` and
/// `required` (non-flag) predicates.
fn conformance_getter(relation: &str, flag_value: &str, required: &[&str]) -> String {
    let mut conditions = format!("?target <{FLAG}> <{flag_value}> .");
    for (i, predicate) in required.iter().enumerate() {
        conditions.push_str(&format!(" ?target <{predicate}> ?_v{i} ."));
    }
    format!("SELECT ?target WHERE {{ <Base> <{relation}> ?target . {conditions} }}")
}

/// Post (title, status, comments → Comment, attachments → any class),
/// Comment (text, replies → Comment), Note (title, body, remarks → Comment).
async fn blog() -> PerspectiveInstance {
    let post = sdna(
        "Post",
        &[("title", "ns://title"), ("status", "ns://status")],
        &[
            ("comments", "ns://comment", "Comment"),
            ("attachments", "ns://attachment", ""),
        ],
    );
    let comment = sdna(
        "Comment",
        &[("text", "ns://text")],
        &[("replies", "ns://reply", "Comment")],
    );
    let note = sdna(
        "Note",
        &[("title", "ns://title"), ("body", "ns://body")],
        &[("remarks", "ns://remark", "Comment")],
    );
    let (p, _, _) =
        setup_perspective_no_llm(&[("Post", &post), ("Comment", &comment), ("Note", &note)]).await;
    p
}

async fn add(
    p: &mut PerspectiveInstance,
    source: &str,
    predicate: &str,
    target: &str,
) -> DecoratedLinkExpression {
    p.add_link(
        Link {
            source: source.into(),
            predicate: Some(predicate.into()),
            target: target.into(),
        },
        // The subscriptions here are the instance's own, which read the shared links.
        LinkStatus::Shared,
        None,
        &AgentContext::main_agent(),
    )
    .await
    .expect("add_link")
}

/// A record of `class` (its flag link), plus `props` as `(predicate, value)`.
async fn record(p: &mut PerspectiveInstance, id: &str, class: &str, props: &[(&str, &str)]) {
    add(p, id, FLAG, &format!("ns://{}", class.to_lowercase())).await;
    for (predicate, value) in props {
        add(p, id, predicate, &format!("literal:string:{value}")).await;
    }
}

/// Run the queries the writes since the last call woke.
async fn check(p: &PerspectiveInstance) {
    p.check_subscribed_queries().await;
}

async fn subscribe(p: &PerspectiveInstance, class: &str, query: Value) -> (String, Value) {
    let id = uuid::Uuid::new_v4().to_string();
    let subscribed = p
        .model_subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            class.into(),
            wire(query.to_string()),
            id.clone(),
            "c".into(),
            None,
            None,
        )
        .await
        .expect("model subscribe");
    (id, subscribed.result.expect("first result"))
}

async fn last_result(p: &PerspectiveInstance, id: &str) -> Value {
    p.subscription_state(id, "c", None)
        .await
        .expect("resync")
        .expect("subscribed")
        .result
        .expect("result")
}

fn ids(result: &Value) -> Vec<String> {
    result["instances"]
        .as_array()
        .expect("instances")
        .iter()
        .map(|i| i["id"].as_str().expect("id").to_string())
        .collect()
}

// ── Too narrow: writes that must re-run ──────────────────────────────────

/// An edit to a property of an included record, a predicate only the
/// included class declares. Red on `dev`: the trigger held `Post`'s
/// predicates only, so the edit re-ran nothing.
#[tokio::test(flavor = "multi_thread")]
async fn an_included_records_edit_reruns_the_including_subscription() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    record(&mut p, "ns://c1", "Comment", &[]).await;
    add(&mut p, "ns://p1", "ns://comment", "ns://c1").await;
    check(&p).await;

    let (id, first) = subscribe(&p, "Post", json!({ "include": { "comments": true } })).await;
    assert!(first.to_string().contains("ns://c1"), "{first}");

    add(&mut p, "ns://c1", "ns://text", "literal:string:edited").await;
    check(&p).await;

    assert_eq!(
        reruns::count(&id),
        1,
        "the edit must re-run the subscription"
    );
    let now = last_result(&p, &id).await;
    assert!(now.to_string().contains("edited"), "{now}");
}

/// Post, whose `pins` names `Note` and is declared polymorphic, in a
/// perspective holding `classes` besides it; `ns://p1` pins the comment
/// `ns://c1`.
async fn pinned_comment(classes: &[(&str, &str)]) -> PerspectiveInstance {
    let mut post: Value = serde_json::from_str(&sdna("Post", &[], &[])).unwrap();
    post["properties"].as_array_mut().unwrap().push(json!({
        "path": "ns://pin", "name": "pins", "relation_kind": "hasMany",
        "target_class_name": "Note", "class": "ns://NoteShape", "polymorphic": true
    }));
    let post = post.to_string();
    let comment = sdna("Comment", &[("text", "ns://text")], &[]);
    let mut all = vec![("Post", post.as_str()), ("Comment", comment.as_str())];
    all.extend_from_slice(classes);
    let (mut p, _, _) = setup_perspective_no_llm(&all).await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    record(&mut p, "ns://c1", "Comment", &[]).await;
    add(&mut p, "ns://p1", "ns://pin", "ns://c1").await;
    check(&p).await;
    p
}

/// A relation declared polymorphic is read member by member even though it
/// names a target class, and the query need not say so: an edit to a property
/// only the member's own class declares re-runs the subscription.
#[tokio::test(flavor = "multi_thread")]
async fn a_member_of_a_relation_declared_polymorphic_is_watched() {
    let note = sdna("Note", &[("body", "ns://body")], &[]);
    let mut p = pinned_comment(&[("Note", &note)]).await;

    let (id, first) = subscribe(&p, "Post", json!({ "include": { "pins": true } })).await;
    assert!(first.to_string().contains("ns://c1"), "{first}");

    add(&mut p, "ns://c1", "ns://text", "literal:string:edited").await;
    check(&p).await;

    assert_eq!(
        reruns::count(&id),
        1,
        "the edit must re-run the subscription"
    );
    let now = last_result(&p, &id).await;
    assert!(now.to_string().contains("edited"), "{now}");
}

/// The class such a relation names is not needed to read it: an include that
/// does not say `polymorphic` does not wait for that class to be stored.
#[tokio::test(flavor = "multi_thread")]
async fn a_relation_declared_polymorphic_does_not_need_its_target_class() {
    let p = pinned_comment(&[]).await;
    let (_, first) = subscribe(&p, "Post", json!({ "include": { "pins": true } })).await;
    assert_eq!(first["instances"][0]["pins"][0]["id"], "ns://c1", "{first}");
}

/// The subscription is registered before its first result exists, reading
/// everything; the first run then says what it reads. An edit to a record the
/// first result includes reaches the subscriber as update revision 1.
#[tokio::test(flavor = "multi_thread")]
async fn an_edit_to_a_record_in_the_first_result_sends_update_revision_1() {
    use crate::events::Topic;
    use crate::pubsub::get_global_pubsub;
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    record(&mut p, "ns://c1", "Comment", &[]).await;
    add(&mut p, "ns://p1", "ns://comment", "ns://c1").await;
    check(&p).await;

    let (id, first) = subscribe(&p, "Post", json!({ "include": { "comments": true } })).await;
    assert!(first.to_string().contains("ns://c1"), "{first}");
    let mut rx = get_global_pubsub().await.subscribe_events();

    add(&mut p, "ns://c1", "ns://text", "literal:string:edited").await;
    check(&p).await;

    let update = tokio::time::timeout(Duration::from_secs(10), async {
        loop {
            let event = rx.recv().await.expect("pubsub receiver closed");
            if event.topic != Topic::PerspectiveQuerySubscription {
                continue;
            }
            let update = event.payload.clone();
            if update["perspectiveUuid"] == json!(p.uuid) && update["subscriptionId"] == json!(id) {
                return update;
            }
        }
    })
    .await
    .expect("the edit must send an update");
    assert_eq!(update["revision"], json!(1), "{update}");
    assert!(update.to_string().contains("edited"), "{update}");
}

/// The same for a polymorphic include, whose members' class is not known
/// when subscribing. Red on `dev`.
#[tokio::test(flavor = "multi_thread")]
async fn a_polymorphic_members_edit_reruns_the_including_subscription() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    record(&mut p, "ns://n1", "Note", &[]).await;
    add(&mut p, "ns://p1", "ns://attachment", "ns://n1").await;
    check(&p).await;

    let (id, first) = subscribe(
        &p,
        "Post",
        json!({ "include": { "attachments": { "polymorphic": true } } }),
    )
    .await;
    assert!(first.to_string().contains("ns://n1"), "{first}");

    add(&mut p, "ns://n1", "ns://body", "literal:string:attached").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1);
    let now = last_result(&p, &id).await;
    assert!(now.to_string().contains("attached"), "{now}");
}

/// A polymorphic member's typed relation. The member's class is not known
/// when subscribing, but its conformance getter runs on every query, so
/// `remarks` lists `c3` once `c3` carries Comment's flag. Red at 0b57e590b
/// (#1386 re-review): `via` held only `ns://attachment`, and `c3` is linked
/// to the member through `ns://remark`.
#[tokio::test(flavor = "multi_thread")]
async fn a_polymorphic_members_related_record_that_starts_to_conform_reruns() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    record(&mut p, "ns://n1", "Note", &[]).await;
    add(&mut p, "ns://p1", "ns://attachment", "ns://n1").await;
    add(&mut p, "ns://n1", "ns://remark", "ns://c3").await;
    check(&p).await;

    let (id, first) = subscribe(
        &p,
        "Post",
        json!({ "include": { "attachments": { "polymorphic": true } } }),
    )
    .await;
    let remarks = |r: &Value| r["instances"][0]["attachments"][0]["remarks"].clone();
    assert_eq!(remarks(&first), json!([]), "{first}");

    add(&mut p, "ns://c3", FLAG, "ns://comment").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1, "c3 now conforms");
    let now = last_result(&p, &id).await;
    assert_eq!(remarks(&now), json!(["ns://c3"]), "{now}");
}

/// Records that entered the result in earlier batches are watched too: a
/// reply added under a new comment, then edited. The reply is two includes
/// deep, so only the result's own nodes say it is shown: it is linked to the
/// comment, not to the post. Red on `dev` (the reply's predicate is
/// `Comment`'s); red with the fix if the trigger kept the first result's nodes.
#[tokio::test(flavor = "multi_thread")]
async fn a_record_that_entered_later_is_watched_two_includes_deep() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    check(&p).await;

    let (id, _) = subscribe(
        &p,
        "Post",
        json!({ "include": { "comments": { "include": { "replies": true } } } }),
    )
    .await;

    record(&mut p, "ns://c1", "Comment", &[]).await;
    add(&mut p, "ns://p1", "ns://comment", "ns://c1").await;
    check(&p).await;
    record(&mut p, "ns://r1", "Comment", &[]).await;
    add(&mut p, "ns://c1", "ns://reply", "ns://r1").await;
    check(&p).await;
    assert!(last_result(&p, &id).await.to_string().contains("ns://r1"));

    let before = reruns::count(&id);
    add(&mut p, "ns://r1", "ns://text", "literal:string:deep").await;
    check(&p).await;

    assert_eq!(
        reruns::count(&id),
        before + 1,
        "the reply's edit must re-run"
    );
    assert!(last_result(&p, &id).await.to_string().contains("deep"));
}

// ── Too wide: writes that must not re-run ───────────────────────────────

/// Creating a record of another class that shares the flag predicate and a
/// property predicate. Red on `dev`: both predicates are `Post`'s too.
#[tokio::test(flavor = "multi_thread")]
async fn another_classs_create_does_not_rerun_the_subscription() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[("ns://title", "post")]).await;
    check(&p).await;

    let (posts, _) = subscribe(&p, "Post", json!({})).await;
    let (notes, _) = subscribe(&p, "Note", json!({})).await;

    record(&mut p, "ns://n2", "Note", &[("ns://title", "note")]).await;
    check(&p).await;

    assert_eq!(reruns::count(&posts), 0, "a Note is not a Post");
    assert_eq!(reruns::count(&notes), 1, "the Note subscription sees it");
    assert_eq!(ids(&last_result(&p, &notes).await), vec!["ns://n2"]);
}

// ── Guards: what predicate matching got right must stay ─────────────────

/// A new record of the subscribed class enters: its flag value says which
/// class it joins.
#[tokio::test(flavor = "multi_thread")]
async fn a_new_record_of_the_class_enters() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    check(&p).await;

    let (id, _) = subscribe(&p, "Post", json!({})).await;
    record(&mut p, "ns://p2", "Post", &[("ns://title", "new")]).await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1);
    let mut now = ids(&last_result(&p, &id).await);
    now.sort();
    assert_eq!(now, vec!["ns://p1", "ns://p2"]);
}

/// Deleting a record outside the page changes `totalCount`. The record is
/// in no result and no longer carries its flag, so only the removed flag
/// link's value says it was a Post.
#[tokio::test(flavor = "multi_thread")]
async fn deleting_a_record_outside_the_page_reruns() {
    let mut p = blog().await;
    let f1 = add(&mut p, "ns://p1", FLAG, "ns://post").await;
    let f2 = add(&mut p, "ns://p2", FLAG, "ns://post").await;
    check(&p).await;

    let (id, first) = subscribe(&p, "Post", json!({ "limit": 1, "count": true })).await;
    assert_eq!(first["totalCount"], json!(2), "{first}");
    let shown = ids(&first);
    assert_eq!(shown.len(), 1, "{first}");
    let hidden = if shown[0] == "ns://p1" { f2 } else { f1 };

    p.remove_link(hidden.into(), None)
        .await
        .expect("remove_link");
    check(&p).await;

    assert_eq!(reruns::count(&id), 1);
    assert_eq!(last_result(&p, &id).await["totalCount"], json!(1));
}

/// SDNA of `Memo`, a class with no flag: its instances are the nodes with both the required
/// properties `ns://memo` and `ns://tag`.
fn memo_sdna() -> String {
    let required = |predicate: &str, name: &str| {
        json!({
            "path": predicate, "name": name, "datatype": "xsd:string",
            "min_count": 1, "max_count": 1, "writable": true,
            "setter": [{"action": "setSingleTarget", "source": "this", "predicate": predicate, "target": "value"}]
        })
    };
    json!({
        "target_class": "ns://Memo",
        "constructor_actions": [],
        "properties": [required("ns://memo", "memo"), required("ns://tag", "tag")],
    })
    .to_string()
}

async fn memos() -> PerspectiveInstance {
    let (p, _, _) = setup_perspective_no_llm(&[("Memo", &memo_sdna())]).await;
    p
}

/// A node of a class with no flag becomes an instance when its last required property lands:
/// its membership test now holds, and that write re-runs the subscription. A write of one of the
/// properties alone, on a node that lacks the other, may wake the query (it reads both
/// properties), but the node is no member: the result stays at its revision and nothing is sent.
#[tokio::test(flavor = "multi_thread")]
async fn a_new_member_of_a_flagless_class_enters() {
    let mut p = memos().await;
    let (id, first) = subscribe(&p, "Memo", json!({})).await;
    assert!(ids(&first).is_empty(), "{first}");

    add(&mut p, "ns://m1", "ns://memo", "literal:string:a").await;
    check(&p).await;
    assert_eq!(
        p.held_result(&id).expect("subscribed").0,
        0,
        "m1 lacks `tag`: no member, no update"
    );

    add(&mut p, "ns://m1", "ns://tag", "literal:string:b").await;
    check(&p).await;
    assert_eq!(
        reruns::count(&id),
        2,
        "both writes read by the query ran it"
    );
    assert_eq!(
        p.held_result(&id).expect("subscribed").0,
        1,
        "m1 became a member"
    );
    assert_eq!(ids(&last_result(&p, &id).await), vec!["ns://m1"]);
}

/// A member of a flagless class outside the page leaves when one of its required properties
/// goes: the count changes, and no flag says the node was a member.
#[tokio::test(flavor = "multi_thread")]
async fn a_flagless_member_outside_the_page_leaving_reruns() {
    let mut p = memos().await;
    let mut tags = Vec::new();
    for id in ["ns://m1", "ns://m2"] {
        add(&mut p, id, "ns://memo", "literal:string:a").await;
        tags.push(add(&mut p, id, "ns://tag", "literal:string:b").await);
    }
    check(&p).await;

    let (id, first) = subscribe(&p, "Memo", json!({ "limit": 1, "count": true })).await;
    assert_eq!(first["totalCount"], json!(2), "{first}");
    let shown = ids(&first);
    assert_eq!(shown.len(), 1, "{first}");
    let hidden = tags
        .into_iter()
        .find(|t| t.data.source != shown[0])
        .expect("the hidden member's link");

    p.remove_link(hidden.into(), None)
        .await
        .expect("remove_link");
    check(&p).await;

    assert_eq!(reruns::count(&id), 1);
    assert_eq!(last_result(&p, &id).await["totalCount"], json!(1));
}

/// A node with a required property alone may wake a flagless class's subscription, but it is no
/// member and changes nothing sent; a write of a predicate the class does not read wakes nothing.
#[tokio::test(flavor = "multi_thread")]
async fn a_node_that_is_no_member_does_not_rerun_a_flagless_class() {
    let mut p = memos().await;
    add(&mut p, "ns://m1", "ns://memo", "literal:string:a").await;
    add(&mut p, "ns://m1", "ns://tag", "literal:string:b").await;
    check(&p).await;
    let (id, _) = subscribe(&p, "Memo", json!({})).await;

    add(&mut p, "ns://z1", "ns://tag", "literal:string:b").await;
    check(&p).await;
    let ran = reruns::count(&id);

    add(&mut p, "ns://z2", "ns://unrelated", "literal:string:b").await;
    check(&p).await;

    assert_eq!(
        reruns::count(&id),
        ran,
        "`unrelated` is read by no Memo rule"
    );
    assert_eq!(
        p.held_result(&id).expect("subscribed").0,
        0,
        "neither node is a Memo: no update"
    );
    assert_eq!(ids(&last_result(&p, &id).await), vec!["ns://m1"]);
}

/// An edit to a record in the last result re-runs.
#[tokio::test(flavor = "multi_thread")]
async fn an_edit_to_a_record_in_the_result_reruns() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    check(&p).await;

    let (id, _) = subscribe(&p, "Post", json!({})).await;
    add(&mut p, "ns://p1", "ns://title", "literal:string:retitled").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1);
    assert!(last_result(&p, &id).await.to_string().contains("retitled"));
}

/// A write that moves an existing record into a filter. The record is not in
/// the last result, so only a lookup of its flag finds it is a Post.
#[tokio::test(flavor = "multi_thread")]
async fn a_write_moving_a_record_into_a_filter_reruns() {
    let mut p = blog().await;
    record(&mut p, "ns://p3", "Post", &[]).await;
    check(&p).await;

    let (id, first) = subscribe(&p, "Post", json!({ "where": { "status": "done" } })).await;
    assert!(ids(&first).is_empty(), "{first}");

    add(&mut p, "ns://p3", "ns://status", "literal:string:done").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1);
    assert_eq!(ids(&last_result(&p, &id).await), vec!["ns://p3"]);
}

/// A related record that did not conform yet (no flag) enters the include
/// when it gets its flag. It is in no result, and it is not a Post; only its
/// link to a Post in the result says it matters.
#[tokio::test(flavor = "multi_thread")]
async fn a_related_record_that_starts_to_conform_enters_the_include() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    add(&mut p, "ns://c2", "ns://text", "literal:string:late").await;
    add(&mut p, "ns://p1", "ns://comment", "ns://c2").await;
    check(&p).await;

    let (id, first) = subscribe(&p, "Post", json!({ "include": { "comments": true } })).await;
    assert!(!first.to_string().contains("late"), "{first}");

    add(&mut p, "ns://c2", FLAG, "ns://comment").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1);
    assert!(last_result(&p, &id).await.to_string().contains("late"));
}

/// The same without `include`. A typed relation (`@HasMany(() => Comment)`)
/// is filled by its conformance getter on every query, so `post.comments`
/// lists `c2` once `c2` carries Comment's flag, include or not. Red at
/// a779ec58d: no rule watched the relation's target (#1386 review).
#[tokio::test(flavor = "multi_thread")]
async fn a_related_record_that_starts_to_conform_enters_a_typed_relation() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    add(&mut p, "ns://p1", "ns://comment", "ns://c2").await;
    check(&p).await;

    let (id, first) = subscribe(&p, "Post", json!({})).await;
    assert_eq!(first["instances"][0]["comments"], json!([]), "{first}");

    add(&mut p, "ns://c2", FLAG, "ns://comment").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1, "c2 now conforms");
    let now = last_result(&p, &id).await;
    assert_eq!(now["instances"][0]["comments"], json!(["ns://c2"]), "{now}");
}

/// A dotted `order` key reads the relation's targets without `include`:
/// `comments.text` is pushed into the page query through the class's declared
/// relation (`SortKey::RelationProperty`), so a comment's text decides its
/// post's place. Red at 0befb3b8b (#1386 review): the walker never read
/// `order`, so the edit matched no rule and the page kept its stale order.
#[tokio::test(flavor = "multi_thread")]
async fn an_edit_moving_a_record_in_a_relation_property_order_reruns() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    record(&mut p, "ns://c1", "Comment", &[]).await;
    let old_text = add(&mut p, "ns://c1", "ns://text", "literal:string:m").await;
    add(&mut p, "ns://p1", "ns://comment", "ns://c1").await;
    record(&mut p, "ns://p2", "Post", &[]).await;
    record(&mut p, "ns://c2", "Comment", &[("ns://text", "k")]).await;
    add(&mut p, "ns://p2", "ns://comment", "ns://c2").await;
    check(&p).await;

    let (id, first) = subscribe(
        &p,
        "Post",
        json!({ "order": [["comments.text", "ASC"]], "limit": 10 }),
    )
    .await;
    assert_eq!(ids(&first), vec!["ns://p2", "ns://p1"], "k < m: {first}");

    p.remove_link(old_text.into(), None)
        .await
        .expect("remove_link");
    add(&mut p, "ns://c1", "ns://text", "literal:string:a").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1, "c1's text decides p1's place");
    assert_eq!(
        ids(&last_result(&p, &id).await),
        vec!["ns://p1", "ns://p2"],
        "a < k"
    );
}

/// The same edit as an_edit_moving_a_record_in_a_relation_property_order_reruns,
/// but the moved post is outside a one-row page, so it is not in the last result.
#[tokio::test(flavor = "multi_thread")]
async fn an_edit_moving_a_record_into_a_relation_property_ordered_page_reruns() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    record(&mut p, "ns://c1", "Comment", &[]).await;
    let old_text = add(&mut p, "ns://c1", "ns://text", "literal:string:m").await;
    add(&mut p, "ns://p1", "ns://comment", "ns://c1").await;
    record(&mut p, "ns://p2", "Post", &[]).await;
    record(&mut p, "ns://c2", "Comment", &[("ns://text", "k")]).await;
    add(&mut p, "ns://p2", "ns://comment", "ns://c2").await;
    check(&p).await;

    let (id, first) = subscribe(
        &p,
        "Post",
        json!({ "order": [["comments.text", "ASC"]], "limit": 1, "count": true }),
    )
    .await;
    assert_eq!(ids(&first), vec!["ns://p2"], "k < m: {first}");

    p.remove_link(old_text.into(), None)
        .await
        .expect("remove_link");
    add(&mut p, "ns://c1", "ns://text", "literal:string:a").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1, "c1's text moves p1 onto the page"); // fails: 0
    assert_eq!(ids(&last_result(&p, &id).await), vec!["ns://p1"], "a < k");
}

/// As above, but c1 has no Comment flag: the sort reads `text` on every
/// linked target, so its edit still moves p1 onto the page, and no class scan
/// sees a node without the flag.
#[tokio::test(flavor = "multi_thread")]
async fn an_edit_on_an_unflagged_target_moving_a_record_into_an_ordered_page_reruns() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    let old_text = add(&mut p, "ns://c1", "ns://text", "literal:string:m").await;
    add(&mut p, "ns://p1", "ns://comment", "ns://c1").await;
    record(&mut p, "ns://p2", "Post", &[]).await;
    record(&mut p, "ns://c2", "Comment", &[("ns://text", "k")]).await;
    add(&mut p, "ns://p2", "ns://comment", "ns://c2").await;
    check(&p).await;

    let (id, first) = subscribe(
        &p,
        "Post",
        json!({ "order": [["comments.text", "ASC"]], "limit": 1, "count": true }),
    )
    .await;
    assert_eq!(ids(&first), vec!["ns://p2"], "k < m: {first}");

    p.remove_link(old_text.into(), None)
        .await
        .expect("remove_link");
    add(&mut p, "ns://c1", "ns://text", "literal:string:a").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1, "c1's text moves p1 onto the page");
    assert_eq!(ids(&last_result(&p, &id).await), vec!["ns://p1"], "a < k");
}

/// Task (steps → Step, conformance requires Step's `label`; `open` → Step
/// filtered on `state = "done"`), Step (label, state).
async fn tasks() -> PerspectiveInstance {
    let mut task: Value = serde_json::from_str(&sdna(
        "Task",
        &[],
        &[
            ("steps", "ns://has_step", "Step"),
            ("done", "ns://done_step", "Step"),
        ],
    ))
    .unwrap();
    for prop in task["properties"].as_array_mut().unwrap() {
        match prop["name"].as_str() {
            Some("steps") => {
                prop["getter"] = json!(conformance_getter(
                    "ns://has_step",
                    "ns://step",
                    &["ns://label"]
                ))
            }
            Some("done") => {
                prop["where_filter"] = json!({ "state": "done" });
                prop["where_predicates"] = json!({ "state": "ns://state" });
            }
            _ => {}
        }
    }
    let mut step: Value = serde_json::from_str(&sdna(
        "Step",
        &[("label", "ns://label"), ("state", "ns://state")],
        &[],
    ))
    .unwrap();
    for prop in step["properties"].as_array_mut().unwrap() {
        if prop["name"] == "label" {
            prop["min_count"] = json!(1);
        }
    }
    let (p, _, _) =
        setup_perspective_no_llm(&[("Task", &task.to_string()), ("Step", &step.to_string())]).await;
    p
}

/// A typed relation's target gets the required property its conformance
/// reads, after the relation link. Red at a779ec58d.
#[tokio::test(flavor = "multi_thread")]
async fn a_required_property_landing_after_the_relation_link_reruns() {
    let mut p = tasks().await;
    record(&mut p, "ns://t1", "Task", &[]).await;
    record(&mut p, "ns://s1", "Step", &[]).await;
    add(&mut p, "ns://t1", "ns://has_step", "ns://s1").await;
    check(&p).await;

    let (id, first) = subscribe(&p, "Task", json!({})).await;
    assert_eq!(first["instances"][0]["steps"], json!([]), "{first}");

    add(&mut p, "ns://s1", "ns://label", "literal:string:write").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1, "s1 now conforms");
    let now = last_result(&p, &id).await;
    assert_eq!(now["instances"][0]["steps"], json!(["ns://s1"]), "{now}");
}

/// A typed relation's `where_filter` reads a target property the conformance
/// does not. Red at a779ec58d.
#[tokio::test(flavor = "multi_thread")]
async fn a_write_moving_a_target_into_a_relation_filter_reruns() {
    let mut p = tasks().await;
    record(&mut p, "ns://t1", "Task", &[]).await;
    record(&mut p, "ns://s1", "Step", &[("ns://label", "write")]).await;
    add(&mut p, "ns://t1", "ns://done_step", "ns://s1").await;
    check(&p).await;

    let (id, first) = subscribe(&p, "Task", json!({})).await;
    assert_eq!(first["instances"][0]["done"], json!([]), "{first}");

    add(&mut p, "ns://s1", "ns://state", "literal:string:done").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1, "s1 now passes the filter");
    let now = last_result(&p, &id).await;
    assert_eq!(now["instances"][0]["done"], json!(["ns://s1"]), "{now}");
}

/// A record linked under a parent-scope anchor enters.
#[tokio::test(flavor = "multi_thread")]
async fn a_record_linked_under_the_parent_anchor_enters() {
    let mut p = blog().await;
    record(&mut p, "ns://p4", "Post", &[]).await;
    check(&p).await;

    let (id, first) = subscribe(
        &p,
        "Post",
        json!({ "parent": { "id": "ns://board", "predicate": "ns://child" } }),
    )
    .await;
    assert!(ids(&first).is_empty(), "{first}");

    add(&mut p, "ns://board", "ns://child", "ns://p4").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1);
    assert_eq!(ids(&last_result(&p, &id).await), vec!["ns://p4"]);
}

/// A record moving under a parent several levels down a transitive
/// traversal. The link's source is neither an anchor nor in the result, so
/// only the predicate can say it matters.
#[tokio::test(flavor = "multi_thread")]
async fn a_record_linked_deep_under_a_transitive_parent_enters() {
    let mut p = blog().await;
    record(&mut p, "ns://p4", "Post", &[]).await;
    add(&mut p, "ns://board", "ns://child", "ns://folder").await;
    check(&p).await;

    let (id, first) = subscribe(
        &p,
        "Post",
        json!({ "parent": { "ids": ["ns://board"], "predicate": "ns://child", "transitive": true } }),
    )
    .await;
    assert!(ids(&first).is_empty(), "{first}");

    add(&mut p, "ns://folder", "ns://child", "ns://p4").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1);
    assert_eq!(ids(&last_result(&p, &id).await), vec!["ns://p4"]);
}

/// A write on a related record that makes a `some` quantifier hold. The
/// comment is in no result and is not a Post: only its own flag says the
/// quantifier reads it.
#[tokio::test(flavor = "multi_thread")]
async fn a_write_making_a_quantifier_hold_reruns() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    record(&mut p, "ns://c1", "Comment", &[("ns://text", "cold")]).await;
    add(&mut p, "ns://p1", "ns://comment", "ns://c1").await;
    check(&p).await;

    let (id, first) = subscribe(
        &p,
        "Post",
        json!({ "where": { "comments": { "some": { "text": "hot" } } } }),
    )
    .await;
    assert!(ids(&first).is_empty(), "{first}");

    add(&mut p, "ns://c1", "ns://text", "literal:string:hot").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1);
    assert_eq!(ids(&last_result(&p, &id).await), vec!["ns://p1"]);
}

/// A Comment create, with other Comments in the store. Post reads the Comment
/// flag through its typed relation, only on the targets of its posts.
#[tokio::test(flavor = "multi_thread")]
async fn a_create_of_an_unlinked_related_record_reruns_nothing() {
    let mut p = blog().await;
    record(&mut p, "ns://p1", "Post", &[]).await;
    for i in 0..20 {
        record(&mut p, &format!("ns://old{i}"), "Comment", &[]).await;
    }
    check(&p).await;
    let (id, _) = subscribe(&p, "Post", json!({})).await;

    record(&mut p, "ns://c9", "Comment", &[]).await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 0, "c9 is not a Post, nor linked to one");
}

/// A getter with a variable predicate reads any link of its record, so a write
/// on a predicate no class names re-runs it.
#[tokio::test(flavor = "multi_thread")]
async fn a_getter_with_a_variable_predicate_reruns_on_any_link_of_its_record() {
    let mut open: Value = serde_json::from_str(&sdna("Open", &[], &[])).unwrap();
    open["properties"].as_array_mut().unwrap().push(json!({
        "path": "ns://count", "name": "count", "datatype": "xsd:integer",
        "min_count": 0, "max_count": 1,
        "getter": "SELECT ?value WHERE { <Base> ?anything ?value . }"
    }));
    let (mut p, _, _) = setup_perspective_no_llm(&[("Open", &open.to_string())]).await;
    record(&mut p, "ns://o1", "Open", &[]).await;
    check(&p).await;
    let (id, _) = subscribe(&p, "Open", json!({})).await;

    add(&mut p, "ns://o1", "ns://unrelated", "literal:string:x").await;
    check(&p).await;

    assert_eq!(reruns::count(&id), 1);
}

/// A union subscription: a create of either class re-runs it, a create of a
/// third class does not.
#[tokio::test(flavor = "multi_thread")]
async fn a_union_reruns_on_a_create_of_either_class_alone() {
    let mut p = blog().await;
    let id = "union".to_string();
    p.model_subscribe_and_query(
        &crate::perspectives::sparql_store::EvalStop::none(),
        crate::perspectives::model_query::QueryClasses::union(vec![
            "Post".to_string(),
            "Note".to_string(),
        ]),
        Default::default(),
        id.clone(),
        "c".into(),
        None,
        None,
    )
    .await
    .expect("subscribe");

    record(&mut p, "ns://c1", "Comment", &[("ns://text", "t")]).await;
    check(&p).await;
    assert_eq!(reruns::count(&id), 0, "a Comment is neither");
    record(&mut p, "ns://n1", "Note", &[("ns://body", "b")]).await;
    check(&p).await;
    assert_eq!(reruns::count(&id), 1, "a Note joins the union");
    record(&mut p, "ns://p1", "Post", &[]).await;
    check(&p).await;
    assert_eq!(reruns::count(&id), 2, "a Post joins the union");
}

// ── Measured: one app's shape ───────────────────────────────────────────

/// The issue's measurement, reproduced: 40 classes sharing the flag
/// predicate, 10 sharing `ns://title`, 32 sharing a `reactions` relation to
/// `Reaction` (class 39), one subscription per class. Prints how many
/// subscriptions each write re-ran.
#[tokio::test(flavor = "multi_thread")]
async fn forty_classes_rerun_counts() {
    let names: Vec<String> = (0..39)
        .map(|i| format!("C{i}"))
        .chain(["Reaction".to_string()])
        .collect();
    let sdnas: Vec<String> = names
        .iter()
        .enumerate()
        .map(|(i, name)| {
            let own = format!("ns://own{i}");
            let mut props = vec![("own", own.as_str())];
            if i < 10 {
                props.push(("title", "ns://title"));
            }
            let relations: &[(&str, &str, &str)] = if i < 32 {
                &[("reactions", "ns://reaction", "Reaction")]
            } else {
                &[]
            };
            sdna(name, &props, relations)
        })
        .collect();
    let classes: Vec<(&str, &str)> = names
        .iter()
        .map(String::as_str)
        .zip(sdnas.iter().map(String::as_str))
        .collect();
    let (mut p, _, _) = setup_perspective_no_llm(&classes).await;

    record(&mut p, "ns://x2", "C2", &[("ns://title", "two")]).await;
    record(&mut p, "ns://x3", "C3", &[]).await;
    record(&mut p, "ns://x7", "C7", &[]).await;
    check(&p).await;

    let mut subs = vec![];
    for name in &names {
        subs.push(subscribe(&p, name, json!({})).await.0);
    }
    let counts = |subs: &[String]| subs.iter().map(|s| reruns::count(s)).collect::<Vec<_>>();

    let mut table = vec![];
    let mut measure = |label: &'static str, before: Vec<usize>, after: Vec<usize>| {
        let n = before.iter().zip(&after).filter(|(b, a)| a > b).count();
        table.push((label, n));
        n
    };

    let before = counts(&subs);
    record(&mut p, "ns://new5", "C5", &[("ns://own5", "x")]).await;
    check(&p).await;
    let create = measure("create a C5 record", before, counts(&subs));

    let before = counts(&subs);
    record(&mut p, "ns://r1", "Reaction", &[("ns://own39", "+1")]).await;
    add(&mut p, "ns://x3", "ns://reaction", "ns://r1").await;
    check(&p).await;
    let reaction = measure("react to a C3 record", before, counts(&subs));

    let before = counts(&subs);
    add(&mut p, "ns://x2", "ns://title", "literal:string:retitled").await;
    check(&p).await;
    let title = measure("edit a C2 record's title", before, counts(&subs));

    let before = counts(&subs);
    add(&mut p, "ns://x7", "ns://own7", "literal:string:x").await;
    check(&p).await;
    let own = measure("edit a C7-only property", before, counts(&subs));

    for (label, n) in &table {
        println!("rerun count | {label:<26} | {n:>2} / 40");
    }
    assert_eq!(create, 1, "only C5");
    assert_eq!(reaction, 2, "C3 (its record) and Reaction (a new record)");
    assert_eq!(title, 1, "only C2");
    assert_eq!(own, 1, "only C7");
}

/// A `linkStatus: local` read tests membership over the shared links and the viewer's `Local`
/// ones (`GRAPH <ad4m://graph/view>`), and the read set names those links: a `Shared` flag of
/// another class runs nothing, the viewer's `Local` flag of the class runs the query and adds
/// the member.
#[tokio::test(flavor = "multi_thread")]
async fn a_local_read_wakes_for_the_flag_links_of_its_membership_test() {
    let mut p = blog().await;
    let main = crate::agent::did_for_context(&AgentContext::main_agent()).unwrap();
    let mut viewer = p.viewed_as(Some(&main));
    let (id, first) = subscribe(&viewer, "Post", json!({"linkStatus": "local"})).await;
    assert!(ids(&first).is_empty(), "{first}");

    record(&mut p, "ns://c1", "Comment", &[]).await;
    check(&p).await;
    assert_eq!(
        reruns::count(&id),
        0,
        "a Comment's flag is read by no Post rule"
    );

    viewer
        .add_link(
            Link {
                source: "ns://p1".into(),
                predicate: Some(FLAG.into()),
                target: "ns://post".into(),
            },
            LinkStatus::Local,
            None,
            &AgentContext::main_agent(),
        )
        .await
        .expect("the Local flag");
    check(&p).await;
    assert_eq!(
        reruns::count(&id),
        1,
        "the viewer's Local flag of a Post runs the query"
    );
    assert_eq!(ids(&last_result(&viewer, &id).await), vec!["ns://p1"]);
}
