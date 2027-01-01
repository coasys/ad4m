//! Abstract classes on a perspective (#1435): writes dispatched to the
//! record's own classes, the resolution cache, reads on their own, and
//! subscriptions that follow the installed shapes. The background
//! `subscribed_queries_loop` is not running: `check_subscribed_queries` is
//! driven directly with the writes each step reports.

use super::*;
use crate::agent::signatures::TestSigner;
use crate::perspectives::interpretation_test_support::{setup_perspective_no_llm, TASK_SDNA};
use crate::perspectives::model_query::QueryClasses;
use crate::pubsub::get_global_pubsub;
use serde_json::{json, Value};
use tokio::sync::broadcast;

/// Anything with `text`. Its setter writes `ns://text`, which no concrete
/// class reads: a write through it that is not dispatched lands there.
const TEXT_CONTENT_SDNA: &str = r#"{
  "target_class":"ns://TextContent",
  "abstract":true,
  "properties":[{"path":"ns://text","name":"text","max_count":1,"setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://text","target":"value"}]}]
}"#;

/// A chat message: `text` through `ns://message`.
const CHAT_SDNA: &str = r#"{
  "target_class":"ns://Chat",
  "constructor_actions":[{"action":"addLink","source":"this","predicate":"ns://type","target":"ns://chat"}],
  "properties":[
    {"path":"ns://type","name":"type","has_value":"ns://chat","min_count":1,"max_count":1},
    {"path":"ns://message","name":"text","min_count":0,"max_count":1,"resolve_language":"literal","setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://message","target":"value"}]}
  ]
}"#;

/// Flux-like: `body`, aliased `text` for TextContent. Its own predicates,
/// so a trigger built before it was installed cannot match its writes.
const MESSAGE_SDNA: &str = r#"{
  "target_class":"ns://Message",
  "constructor_actions":[{"action":"addLink","source":"this","predicate":"ns://entry_type","target":"ns://message"}],
  "destructor_actions":[{"action":"removeLink","source":"this","predicate":"ns://entry_type","target":"*"},{"action":"removeLink","source":"this","predicate":"ns://tag","target":"*"}],
  "properties":[
    {"path":"ns://entry_type","name":"type","has_value":"ns://message","min_count":1,"max_count":1},
    {"path":"ns://body","name":"body","min_count":0,"max_count":1,"resolve_language":"literal","alias":{"TextContent":"text"},"setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://body","target":"value"}]},
    {"path":"ns://tag","name":"tags","resolve_language":"literal","setter":[{"action":"addLink","source":"this","predicate":"ns://tag","target":"value"}]}
  ]
}"#;

/// Message with its alias moved from `body` to `content`.
const MESSAGE_MOVED_SDNA: &str = r#"{
  "target_class":"ns://Message",
  "constructor_actions":[{"action":"addLink","source":"this","predicate":"ns://entry_type","target":"ns://message"}],
  "properties":[
    {"path":"ns://entry_type","name":"type","has_value":"ns://message","min_count":1,"max_count":1},
    {"path":"ns://body","name":"body","min_count":0,"max_count":1},
    {"path":"ns://content","name":"content","min_count":0,"max_count":1,"alias":{"TextContent":"text"}}
  ]
}"#;

/// `question`, aliased `text`; `tags` as Message has it. Signed literals:
/// each write mints a new link, so a second append would show.
const POLL_SDNA: &str = r#"{
  "target_class":"ns://Poll",
  "constructor_actions":[{"action":"addLink","source":"this","predicate":"ns://poll","target":"ns://open"}],
  "destructor_actions":[{"action":"removeLink","source":"this","predicate":"ns://poll","target":"*"},{"action":"removeLink","source":"this","predicate":"ns://tag","target":"*"}],
  "properties":[
    {"path":"ns://poll","name":"state","has_value":"ns://open","min_count":1,"max_count":1},
    {"path":"ns://question","name":"question","max_count":1,"alias":{"TextContent":"text"},"setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://question","target":"value"}]},
    {"path":"ns://tag","name":"tags","resolve_language":"literal","setter":[{"action":"addLink","source":"this","predicate":"ns://tag","target":"value"}]}
  ]
}"#;

/// Anything with `tags`.
const TAGGED_SDNA: &str = r#"{
  "target_class":"ns://Tagged",
  "abstract":true,
  "properties":[{"path":"ns://tags","name":"tags","setter":[{"action":"addLink","source":"this","predicate":"ns://tags","target":"value"}]}]
}"#;

/// `(id, __subjectClass, text)` per row, sorted.
fn rows(json: &str) -> Vec<(String, String, String)> {
    let v: Value = serde_json::from_str(json).unwrap();
    let mut rows: Vec<_> = v["instances"]
        .as_array()
        .unwrap()
        .iter()
        .map(|r| {
            (
                r["id"].as_str().unwrap().to_string(),
                r["__subjectClass"].as_str().unwrap_or("").to_string(),
                r["text"].as_str().unwrap_or("").to_string(),
            )
        })
        .collect();
    rows.sort();
    rows
}

const ALL: &str = "{}";

async fn install(p: &mut PerspectiveInstance, ctx: &AgentContext, class: &str, sdna: &str) {
    p.register_shape_json(sdna, ctx)
        .await
        .unwrap_or_else(|e| panic!("register {class}: {e}"));
}

fn class(name: &str) -> SubjectClassOption {
    SubjectClassOption {
        class_name: Some(name.to_string()),
        query: None,
    }
}

fn one(class: &str) -> QueryClasses {
    QueryClasses::One(class.to_string())
}

async fn create(
    p: &mut PerspectiveInstance,
    ctx: &AgentContext,
    name: &str,
    base: &str,
    props: Value,
) -> Result<(), AnyError> {
    p.create_subject_raw(class(name), base.into(), Some(props), None, ctx)
        .await
        .map(|_| ())
}

async fn update(
    p: &mut PerspectiveInstance,
    ctx: &AgentContext,
    name: &str,
    base: &str,
    values: Value,
) -> Result<(), AnyError> {
    p.update_subject_raw(class(name), base.into(), values, None, ctx)
        .await
}

/// `prop` of the `class` instance at `id`, read as that class.
async fn read(p: &PerspectiveInstance, class: &str, id: &str, prop: &str) -> Value {
    let query = format!(r#"{{"where":{{"id":"{id}"}}}}"#);
    let json = p.model_query_classes(&one(class), &query).await.unwrap();
    serde_json::from_str::<Value>(&json).unwrap()["instances"][0][prop].clone()
}

fn links_on(p: &PerspectiveInstance, source: &str, predicate: &str) -> usize {
    // The forged flags this suite plants are unadmitted: count them too.
    p.with_unadmitted()
        .get_links_local(&LinkQuery {
            source: Some(source.into()),
            predicate: Some(predicate.into()),
            ..Default::default()
        })
        .unwrap()
        .len()
}

/// `m1` is a Message, a Poll and a Task (outside TextContent); `m2` only a
/// Message; `t1` only a Task.
async fn dispatch_setup() -> (PerspectiveInstance, AgentContext) {
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[
        ("TextContent", TEXT_CONTENT_SDNA),
        ("Tagged", TAGGED_SDNA),
        ("Message", MESSAGE_SDNA),
        ("Poll", POLL_SDNA),
        ("Task", TASK_SDNA),
    ])
    .await;
    let task = json!({"title": "t", "owner": "o"});
    for (class, base, props) in [
        ("Message", "ad4m://m1", json!({"body": "old"})),
        ("Poll", "ad4m://m1", json!({"question": "old?"})),
        ("Task", "ad4m://m1", task.clone()),
        ("Message", "ad4m://m2", json!({"body": "old"})),
        ("Task", "ad4m://t1", task),
    ] {
        create(&mut p, &ctx, class, base, props).await.unwrap();
    }
    (p, ctx)
}

/// An update through an abstract class runs, for each of the record's
/// classes it reads, that class's setter for the property answering to the
/// name: `text` writes Message.body and Poll.question on `m1`, only
/// Message.body on `m2`, never the abstract predicate. Values as given.
#[tokio::test(flavor = "multi_thread")]
async fn an_update_through_an_abstract_class_runs_each_classs_setter() {
    let (mut p, ctx) = dispatch_setup().await;
    for base in ["ad4m://m1", "ad4m://m2"] {
        let text = json!({"text": "<p>new</p>"});
        update(&mut p, &ctx, "TextContent", base, text)
            .await
            .unwrap();
    }
    assert_eq!(read(&p, "Message", "ad4m://m1", "body").await, "<p>new</p>");
    assert_eq!(
        read(&p, "Poll", "ad4m://m1", "question").await,
        "<p>new</p>"
    );
    assert_eq!(read(&p, "Message", "ad4m://m2", "body").await, "<p>new</p>");
    assert_eq!(links_on(&p, "ad4m://m2", "ns://question"), 0);
    for base in ["ad4m://m1", "ad4m://m2"] {
        assert_eq!(links_on(&p, base, "ns://text"), 0, "{base}");
    }
}

/// Message and Poll both write `tags` with `addLink` on `ns://tag`: through
/// Tagged, the append runs once.
#[tokio::test(flavor = "multi_thread")]
async fn a_setter_two_classes_share_runs_once() {
    let (mut p, ctx) = dispatch_setup().await;
    let tags = json!({"tags": ["a"]});
    update(&mut p, &ctx, "Tagged", "ad4m://m1", tags)
        .await
        .unwrap();
    assert_eq!(links_on(&p, "ad4m://m1", "ns://tag"), 1);
    assert_eq!(links_on(&p, "ad4m://m1", "ns://tags"), 0);
}

/// A delete through an abstract class runs the destructors of the record's
/// classes it reads; its Task, outside TextContent, stays.
#[tokio::test(flavor = "multi_thread")]
async fn a_delete_through_an_abstract_class_runs_each_destructor() {
    let (mut p, ctx) = dispatch_setup().await;
    p.remove_subject_raw(class("TextContent"), "ad4m://m1".into(), None, &ctx)
        .await
        .unwrap();
    let classes = p.subject_classes_of(&["ad4m://m1".to_string()]).unwrap();
    assert_eq!(classes["ad4m://m1"], vec!["Task".to_string()]);
}

/// Through an abstract class: a name it does not have, a record of none of
/// its classes and a create are refused, and nothing is written.
#[tokio::test(flavor = "multi_thread")]
async fn writes_through_an_abstract_class_that_cannot_dispatch_are_refused() {
    let (mut p, ctx) = dispatch_setup().await;
    let body = json!({"body": "x"});
    let err = update(&mut p, &ctx, "TextContent", "ad4m://m2", body).await;
    let err = err.unwrap_err().to_string();
    assert!(
        err.contains("'body' is not a name of the abstract class"),
        "{err}"
    );
    assert_eq!(read(&p, "Message", "ad4m://m2", "body").await, "old");

    let text = json!({"text": "x"});
    let updated = update(&mut p, &ctx, "TextContent", "ad4m://t1", text).await;
    let deleted = p
        .remove_subject_raw(class("TextContent"), "ad4m://t1".into(), None, &ctx)
        .await;
    for err in [updated.unwrap_err(), deleted.unwrap_err()] {
        let err = err.to_string();
        assert!(
            err.contains("is not a record of any class 'TextContent' reads"),
            "{err}"
        );
    }
    assert_eq!(links_on(&p, "ad4m://t1", "ns://text"), 0);
    assert_eq!(read(&p, "Task", "ad4m://t1", "title").await, "t");

    let text = json!({"text": "x"});
    let err = create(&mut p, &ctx, "TextContent", "ad4m://x", text).await;
    let err = err.unwrap_err().to_string();
    assert!(err.contains("cannot be created"), "{err}");
    assert_eq!(links_on(&p, "ad4m://x", "ns://text"), 0);
}

/// A class a record reaches only through links that do not count is not one of
/// its classes: an update through an abstract class does not run that class's
/// setter, and a delete does not run its destructor. The forged links carry a
/// real signature over a different claim, so their stored verdicts do not
/// count — as a peer's unverifiable links arrive.
#[tokio::test(flavor = "multi_thread")]
async fn a_class_reached_only_through_links_that_do_not_count_is_not_a_write_target() {
    let (mut p, ctx) = dispatch_setup().await;
    // m2 is a Message. Forge it Poll's flag and question.
    let forged = |source: &str, predicate: &str, target: &str| {
        let mut le = LinkExpression::from(
            TestSigner::generate().sign(link(source, predicate, target).normalize()),
        );
        le.status = Some(LinkStatus::Shared);
        le.proof.signature = "ab".repeat(64);
        p.sparql_store.add_link(&le).unwrap();
    };
    forged("ad4m://m2", "ns://poll", "ns://open");
    forged("ad4m://m2", "ns://question", "literal://string:rigged");

    // The flag that does not count makes m2 no Poll: it is still a Message only.
    let classes = p.subject_classes_of(&["ad4m://m2".to_string()]).unwrap();
    assert_eq!(
        classes["ad4m://m2"],
        vec!["Message".to_string()],
        "{classes:?}"
    );

    let text = json!({"text": "new"});
    update(&mut p, &ctx, "TextContent", "ad4m://m2", text.clone())
        .await
        .unwrap();
    assert_eq!(read(&p, "Message", "ad4m://m2", "body").await, "new");
    // Poll's setter would have replaced the forged `question`; it never ran.
    assert_eq!(
        targets_on(&p, "ad4m://m2", "ns://question"),
        vec!["literal://string:rigged".to_string()]
    );

    // The control: m1 is a real Poll, so its setter ran.
    update(&mut p, &ctx, "TextContent", "ad4m://m1", text)
        .await
        .unwrap();
    assert_eq!(read(&p, "Poll", "ad4m://m1", "question").await, "new");

    // The delete: Message's destructor runs (its flag goes), Poll's does not
    // (the forged flag stays).
    p.remove_subject_raw(class("TextContent"), "ad4m://m2".into(), None, &ctx)
        .await
        .unwrap();
    assert_eq!(links_on(&p, "ad4m://m2", "ns://entry_type"), 0);
    assert_eq!(
        links_on(&p, "ad4m://m2", "ns://poll"),
        1,
        "the forged flag stays: Poll's destructor never ran"
    );
    // And m1's real Poll is destructed alongside its Message.
    p.remove_subject_raw(class("TextContent"), "ad4m://m1".into(), None, &ctx)
        .await
        .unwrap();
    assert_eq!(links_on(&p, "ad4m://m1", "ns://entry_type"), 0);
    assert_eq!(links_on(&p, "ad4m://m1", "ns://poll"), 0);
}

/// Anything with `children`. Its adder and remover write `ns://children`,
/// which no concrete class reads.
const FOLDERISH_SDNA: &str = r#"{
  "target_class":"ns://Folderish",
  "abstract":true,
  "properties":[{"path":"ns://children","name":"children","relation_kind":"hasMany",
    "adder":[{"action":"addLink","source":"this","predicate":"ns://children","target":"value"}],
    "remover":[{"action":"removeLink","source":"this","predicate":"ns://children","target":"value"}]}]
}"#;

/// `children` with an explicit `collectionSetter`.
const FOLDER_SDNA: &str = r#"{
  "target_class":"ns://Folder",
  "constructor_actions":[{"action":"addLink","source":"this","predicate":"ns://folder","target":"ns://open"}],
  "properties":[
    {"path":"ns://folder","name":"state","has_value":"ns://open","min_count":1,"max_count":1},
    {"path":"ns://folder_child","name":"children","relation_kind":"hasMany",
     "setter":[{"action":"collectionSetter","source":"this","predicate":"ns://folder_child","target":"value"}],
     "adder":[{"action":"addLink","source":"this","predicate":"ns://folder_child","target":"value"}],
     "remover":[{"action":"removeLink","source":"this","predicate":"ns://folder_child","target":"value"}]}
  ]
}"#;

/// `children` as the SDK writes a relation: an adder and a remover, no setter.
const BOX_SDNA: &str = r#"{
  "target_class":"ns://Box",
  "constructor_actions":[{"action":"addLink","source":"this","predicate":"ns://box","target":"ns://open"}],
  "properties":[
    {"path":"ns://box","name":"state","has_value":"ns://open","min_count":1,"max_count":1},
    {"path":"ns://box_child","name":"children","relation_kind":"hasMany",
     "adder":[{"action":"addLink","source":"this","predicate":"ns://box_child","target":"value"}],
     "remover":[{"action":"removeLink","source":"this","predicate":"ns://box_child","target":"value"}]}
  ]
}"#;

/// `f1` is a Folder; `fb` a Folder and a Box.
async fn relation_setup() -> (PerspectiveInstance, AgentContext) {
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[
        ("Folderish", FOLDERISH_SDNA),
        ("Folder", FOLDER_SDNA),
        ("Box", BOX_SDNA),
    ])
    .await;
    for (class, base) in [
        ("Folder", "ad4m://f1"),
        ("Folder", "ad4m://fb"),
        ("Box", "ad4m://fb"),
    ] {
        create(&mut p, &ctx, class, base, json!({})).await.unwrap();
    }
    (p, ctx)
}

/// The targets of `source`'s links at `predicate`, sorted.
fn targets_on(p: &PerspectiveInstance, source: &str, predicate: &str) -> Vec<String> {
    // The forged links this suite plants are the point: read them too.
    let mut targets: Vec<String> = p
        .with_unadmitted()
        .get_links_local(&LinkQuery {
            source: Some(source.into()),
            predicate: Some(predicate.into()),
            ..Default::default()
        })
        .unwrap()
        .into_iter()
        .map(|(l, _status)| l.data.target)
        .collect();
    targets.sort();
    targets
}

/// A class whose setter is a `collectionSetter` gets the members written
/// through the abstract class, not an empty set: the member it had goes,
/// the new ones are added.
#[tokio::test(flavor = "multi_thread")]
async fn a_collection_setter_through_an_abstract_class_sets_the_members() {
    let (mut p, ctx) = relation_setup().await;
    let old = vec![link("ad4m://f1", "ns://folder_child", "ad4m://c0")];
    p.add_links(old, LinkStatus::Shared, None, &ctx)
        .await
        .unwrap();
    let children = json!({"children": ["ad4m://c1", "ad4m://c2"]});
    update(&mut p, &ctx, "Folderish", "ad4m://f1", children)
        .await
        .unwrap();
    assert_eq!(
        targets_on(&p, "ad4m://f1", "ns://folder_child"),
        ["ad4m://c1", "ad4m://c2"]
    );
    assert!(targets_on(&p, "ad4m://f1", "ns://children").is_empty());
}

/// The same on the concrete class, which a `perspective.mutate` update op
/// reaches: an update sets exactly the members given, and so does a create.
#[tokio::test(flavor = "multi_thread")]
async fn a_collection_setter_on_a_concrete_class_sets_the_members() {
    let (mut p, ctx) = relation_setup().await;
    let old = vec![link("ad4m://f1", "ns://folder_child", "ad4m://c0")];
    p.add_links(old, LinkStatus::Shared, None, &ctx)
        .await
        .unwrap();
    let children = json!({"children": ["ad4m://c1", "ad4m://c2"]});
    update(&mut p, &ctx, "Folder", "ad4m://f1", children.clone())
        .await
        .unwrap();
    assert_eq!(
        targets_on(&p, "ad4m://f1", "ns://folder_child"),
        ["ad4m://c1", "ad4m://c2"]
    );

    create(&mut p, &ctx, "Folder", "ad4m://f2", children)
        .await
        .unwrap();
    assert_eq!(
        targets_on(&p, "ad4m://f2", "ns://folder_child"),
        ["ad4m://c1", "ad4m://c2"]
    );
}

/// `addX` / `removeX` / `setX` through an abstract class (the SDK sends
/// `{"action", "value"}`) run each of the record's classes' adder, remover
/// or setter, at its own predicate. Box has no setter: its members are set
/// on its adder's predicate. Nothing lands at the abstract predicate.
#[tokio::test(flavor = "multi_thread")]
async fn relation_writes_through_an_abstract_class_run_each_classs_actions() {
    let (mut p, ctx) = relation_setup().await;
    let op =
        |action: &str, members: &[&str]| json!({"children": {"action": action, "value": members}});
    let children = |p: &PerspectiveInstance| {
        [
            targets_on(p, "ad4m://fb", "ns://folder_child"),
            targets_on(p, "ad4m://fb", "ns://box_child"),
        ]
    };

    let added = op("adder", &["ad4m://c1", "ad4m://c2"]);
    update(&mut p, &ctx, "Folderish", "ad4m://fb", added)
        .await
        .unwrap();
    assert_eq!(
        children(&p),
        [["ad4m://c1", "ad4m://c2"], ["ad4m://c1", "ad4m://c2"]]
    );

    let removed = op("remover", &["ad4m://c1"]);
    update(&mut p, &ctx, "Folderish", "ad4m://fb", removed)
        .await
        .unwrap();
    assert_eq!(children(&p), [["ad4m://c2"], ["ad4m://c2"]]);

    let set = op("setter", &["ad4m://c3"]);
    update(&mut p, &ctx, "Folderish", "ad4m://fb", set)
        .await
        .unwrap();
    assert_eq!(children(&p), [["ad4m://c3"], ["ad4m://c3"]]);
    assert!(targets_on(&p, "ad4m://fb", "ns://children").is_empty());
}

/// Read on its own: in a union of several classes, refused. No conforming
/// class is an empty result; what a union refuses is refused even then.
#[tokio::test(flavor = "multi_thread")]
async fn an_abstract_class_is_read_on_its_own() {
    let (p, _shapes, _ctx) =
        setup_perspective_no_llm(&[("TextContent", TEXT_CONTENT_SDNA), ("Task", TASK_SDNA)]).await;
    let union = QueryClasses::union(vec!["TextContent".into(), "Task".into()]);
    let err = p.model_query_classes(&union, ALL).await.unwrap_err();
    assert!(err.to_string().contains("abstract class"), "{err}");

    // The empty result counts only when asked, like any other query.
    let empty = p.model_query_classes(&one("TextContent"), ALL).await;
    let empty: Value = serde_json::from_str(&empty.unwrap()).unwrap();
    assert_eq!(empty["instances"], serde_json::json!([]), "{empty}");
    assert!(empty.get("totalCount").is_none(), "{empty}");
    let counted = r#"{"count":true}"#;
    let counted = p.model_query_classes(&one("TextContent"), counted).await;
    let counted: Value = serde_json::from_str(&counted.unwrap()).unwrap();
    assert_eq!(counted["totalCount"], 0, "{counted}");

    let scoped =
        r#"{"parent":{"ids":["ad4m://p"],"predicate":"ad4m://has_child","limitPerAnchor":2}}"#;
    let err = p.model_query_classes(&one("TextContent"), scoped).await;
    assert!(err.unwrap_err().to_string().contains("limitPerAnchor"));

    // An abstract class is read as a union, so a keyset cursor is refused.
    let paged = r#"{"after":"","limit":2}"#;
    let err = p.model_query_classes(&one("TextContent"), paged).await;
    assert!(err.unwrap_err().to_string().contains("`after`"));
}

/// The resolution is cached (the same `Arc`) until the installed shapes
/// change: a class installed later is then included, one re-registered as
/// abstract drops out, and a synced shape drops the cache too.
#[tokio::test(flavor = "multi_thread")]
async fn the_resolution_is_cached_and_dropped_when_shapes_change() {
    let (mut p, _shapes, ctx) =
        setup_perspective_no_llm(&[("TextContent", TEXT_CONTENT_SDNA), ("Chat", CHAT_SDNA)]).await;
    let resolve = |p: &PerspectiveInstance| p.resolve_abstract("TextContent").unwrap();
    let first = resolve(&p);
    assert_eq!(first.classes, vec!["ns://Chat"]);
    assert!(Arc::ptr_eq(&first, &resolve(&p)), "served from the cache");

    install(&mut p, &ctx, "Message", MESSAGE_SDNA).await;
    assert_eq!(resolve(&p).classes, vec!["ns://Chat", "ns://Message"]);

    let abstract_chat = CHAT_SDNA.replacen("{\n", "{\"abstract\":true,\n", 1);
    install(&mut p, &ctx, "Chat", &abstract_chat).await;
    assert!(p.abstract_index().unwrap().is_abstract("Chat"));
    assert_eq!(resolve(&p).classes, vec!["ns://Message"]);
    // And back: the refresh purges the marker.
    install(&mut p, &ctx, "Chat", CHAT_SDNA).await;
    assert!(!p.abstract_index().unwrap().is_abstract("Chat"));

    let before = resolve(&p);
    p.clear_shape_cache();
    assert!(!Arc::ptr_eq(&before, &resolve(&p)), "resolved again");
}

fn link(source: &str, predicate: &str, target: &str) -> Link {
    Link {
        source: source.into(),
        predicate: Some(predicate.into()),
        target: target.into(),
    }
}

/// A subscription over TextContent, its passes driven by hand.
struct Sub {
    id: String,
    rx: broadcast::Receiver<Arc<Event>>,
}

impl Sub {
    async fn open(p: &PerspectiveInstance) -> (Sub, String) {
        let (id, _, initial) = p
            .model_subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                one("TextContent"),
                ALL.into(),
                uuid::Uuid::new_v4().to_string(),
                "c".into(),
                None,
                None,
            )
            .await
            .expect("subscribe");
        let rx = get_global_pubsub().await.subscribe_events();
        (Sub { id, rx }, initial)
    }

    /// One pass over the writes a step reports; the update it pushed, if
    /// any, within 5 s.
    async fn pass(
        &mut self,
        p: &PerspectiveInstance,
        links: &[(&str, &str, &str)],
    ) -> Option<String> {
        let mut writes = subscription_triggers::Writes::new();
        for (s, pr, t) in links {
            writes.record(s, pr, t);
        }
        p.check_subscribed_queries(ChangedPredicates::Specific(writes))
            .await;
        let wait = async {
            loop {
                let event = match self.rx.recv().await {
                    Ok(event) => event,
                    // Other tests' events share the channel.
                    Err(broadcast::error::RecvError::Lagged(_)) => continue,
                    Err(e) => panic!("pubsub receiver closed: {e}"),
                };
                if event.topic != Topic::PerspectiveQuerySubscription {
                    continue;
                }
                let update = &event.payload;
                if update["perspectiveUuid"] == p.uuid && update["subscriptionId"] == self.id {
                    return update.to_string();
                }
            }
        };
        tokio::time::timeout(Duration::from_secs(5), wait)
            .await
            .ok()
    }
}

/// A subscription over an abstract class follows the installed shapes:
/// installing a class re-runs it whatever was written, so records written
/// before their class are pushed; its trigger then watches the new class's
/// predicates; and an alias that moves (same class list) moves the trigger.
#[tokio::test(flavor = "multi_thread")]
async fn a_subscription_follows_the_installed_shapes() {
    let (mut p, _shapes, ctx) =
        setup_perspective_no_llm(&[("TextContent", TEXT_CONTENT_SDNA), ("Chat", CHAT_SDNA)]).await;
    let early = "ad4m://message/early";
    let raw = vec![
        link(early, "ns://entry_type", "ns://message"),
        link(early, "ns://body", "literal://string:early"),
    ];
    p.add_links(raw, LinkStatus::Shared, None, &ctx)
        .await
        .unwrap();
    let (mut sub, initial) = Sub::open(&p).await;
    assert!(initial.contains("\"instances\":[]"), "{initial}");

    // Message's SHACL, alone: its predicates are no record's.
    install(&mut p, &ctx, "Message", MESSAGE_SDNA).await;
    let shape = [(
        "ns://MessageShape",
        "http://www.w3.org/ns/shacl#property",
        "ns://Message.body",
    )];
    let update = sub.pass(&p, &shape).await.expect("records already there");
    assert!(
        update.contains(early) && update.contains("\"text\""),
        "{update}"
    );

    // A new Message, alone in its pass: only a rebuilt trigger sees it.
    let late = "ad4m://message/late";
    let body = json!({"body": "@data hi"});
    create(&mut p, &ctx, "Message", late, body).await.unwrap();
    let writes = [
        (late, "ns://entry_type", "ns://message"),
        (late, "ns://body", "literal://string:@data hi"),
    ];
    let update = sub.pass(&p, &writes).await.expect("the new class's record");
    assert!(update.contains(late) && update.contains("\"__subjectClass\":\"ns://Message\""));

    // The alias moves to `content`, which only the new view reads.
    install(&mut p, &ctx, "Message", MESSAGE_MOVED_SDNA).await;
    let shape = [(
        "ns://MessageShape",
        "http://www.w3.org/ns/shacl#property",
        "ns://Message.content",
    )];
    sub.pass(&p, &shape).await;
    let moved = vec![link(early, "ns://content", "literal:string:moved")];
    p.add_links(moved, LinkStatus::Shared, None, &ctx)
        .await
        .unwrap();
    let writes = [(early, "ns://content", "literal:string:moved")];
    let update = sub
        .pass(&p, &writes)
        .await
        .expect("a write to the moved alias");
    assert!(update.contains("\"text\":\"moved\""), "{update}");
}

/// A store error while a subscription's classes resolve, at subscribe time
/// or on a later pass, is retried on the next pass. Kept, it would watch the
/// abstract class's own predicates, which no class writes.
#[tokio::test(flavor = "multi_thread")]
async fn a_failed_resolution_is_tried_again_on_the_next_pass() {
    use super::abstract_classes::faults::fail_next_index;
    let (mut p, _shapes, ctx) =
        setup_perspective_no_llm(&[("TextContent", TEXT_CONTENT_SDNA), ("Chat", CHAT_SDNA)]).await;

    fail_next_index(&p.uuid);
    let (mut sub, initial) = Sub::open(&p).await;
    assert!(initial.contains("\"instances\":[]"), "{initial}");
    let chat = json!({"text": "first"});
    create(&mut p, &ctx, "Chat", "ad4m://chat/1", chat)
        .await
        .unwrap();
    let writes = [
        ("ad4m://chat/1", "ns://type", "ns://chat"),
        ("ad4m://chat/1", "ns://message", "literal://string:first"),
    ];
    let update = sub
        .pass(&p, &writes)
        .await
        .expect("resolved on the next pass");
    assert!(update.contains("ad4m://chat/1"), "{update}");

    // A class is installed and its re-resolution fails.
    install(&mut p, &ctx, "Message", MESSAGE_SDNA).await;
    fail_next_index(&p.uuid);
    let shape = [(
        "ns://MessageShape",
        "http://www.w3.org/ns/shacl#property",
        "ns://Message.body",
    )];
    sub.pass(&p, &shape).await;
    let body = json!({"body": "second"});
    create(&mut p, &ctx, "Message", "ad4m://message/1", body)
        .await
        .unwrap();
    let writes = [
        ("ad4m://message/1", "ns://entry_type", "ns://message"),
        ("ad4m://message/1", "ns://body", "literal://string:second"),
    ];
    let update = sub
        .pass(&p, &writes)
        .await
        .expect("the class installed meanwhile");
    assert!(update.contains("ad4m://message/1"), "{update}");
}

/// `refresh_abstract_subscriptions` resolves a stale subscription's classes
/// outside the registry lock; the entry under the id can change before the
/// commit — a dispose and re-open is a different registration, and the dead
/// entry's resolution is not written over the replacement's own classes.
#[tokio::test(flavor = "multi_thread")]
async fn a_refresh_over_a_reused_id_writes_nothing_to_the_replacement() {
    let (mut p, _shapes, ctx) =
        setup_perspective_no_llm(&[("TextContent", TEXT_CONTENT_SDNA), ("Chat", CHAT_SDNA)]).await;
    // "s" reads the abstract TextContent at the current shapes generation.
    p.model_subscribe_and_query(
        &crate::perspectives::sparql_store::EvalStop::none(),
        one("TextContent"),
        ALL.into(),
        "s".into(),
        "c".into(),
        None,
        None,
    )
    .await
    .expect("subscribe");
    // Installing a class bumps the generation: "s" is stale.
    install(&mut p, &ctx, "Message", MESSAGE_SDNA).await;

    // The refresh resolves "s"'s classes, then holds before it commits.
    let gate = subscriptions::evaluations::gate(&p.uuid, "refresh");
    let refresh = tokio::spawn({
        let p = p.clone();
        async move { p.refresh_abstract_subscriptions().await }
    });
    gate.arrivals(1).await;

    // The client disposes "s" and subscribes it again, concrete Chat now.
    assert!(p.dispose_query_subscription("s", "c").await);
    p.model_subscribe_and_query(
        &crate::perspectives::sparql_store::EvalStop::none(),
        one("Chat"),
        ALL.into(),
        "s".into(),
        "c".into(),
        None,
        None,
    )
    .await
    .expect("re-register");
    gate.open();
    let changed = refresh.await.unwrap();
    assert!(!gate.gave_up(), "the refresh waited out the hold");
    assert!(
        !changed.contains("s"),
        "the stale resolution is the disposed registration's, not this one's"
    );
    let queries = p.subscribed_queries.lock().await;
    let params = queries["s"].model_query_params.as_ref().unwrap();
    assert_eq!(params.classes, one("Chat"));
    assert!(
        params.abstract_read.is_none(),
        "Chat is concrete: the stale resolution wrote over the replacement"
    );
}

/// The built-in TextContent (#1446) is read by its URI, never from the
/// store: an app class registered under the name `TextContent`, here with
/// another property, changes neither what the built-in reads, nor that it
/// cannot be created, nor where an update through it lands. Aliases name it
/// `TextContent`.
#[tokio::test(flavor = "multi_thread")]
async fn the_builtin_text_content_is_read_by_its_uri() {
    use crate::perspectives::model_query::builtin_classes::TEXT_CONTENT_URI;
    const APP_TEXT_CONTENT_SDNA: &str = r#"{
      "target_class":"app://TextContent",
      "abstract":true,
      "properties":[{"path":"app://title","name":"title","max_count":1}]
    }"#;
    let (mut perspective, _shapes, ctx) = setup_perspective_no_llm(&[
        ("TextContent", APP_TEXT_CONTENT_SDNA),
        ("Chat", CHAT_SDNA),
        ("Message", MESSAGE_SDNA),
    ])
    .await;
    create(
        &mut perspective,
        &ctx,
        "Chat",
        "ad4m://chat/b",
        serde_json::json!({"text": "chat text"}),
    )
    .await
    .unwrap();
    create(
        &mut perspective,
        &ctx,
        "Message",
        "ad4m://message/b",
        serde_json::json!({"body": "message body"}),
    )
    .await
    .unwrap();

    let builtin = perspective
        .model_query_classes(&one(TEXT_CONTENT_URI), ALL)
        .await
        .unwrap();
    assert_eq!(
        rows(&builtin),
        vec![
            (
                "ad4m://chat/b".into(),
                "ns://Chat".into(),
                "chat text".into()
            ),
            (
                "ad4m://message/b".into(),
                "ns://Message".into(),
                "message body".into()
            ),
        ]
    );

    // The app's own `TextContent` asks for `title`: nothing has it.
    let app: Value = serde_json::from_str(
        &perspective
            .model_query_classes(&one("TextContent"), ALL)
            .await
            .unwrap(),
    )
    .unwrap();
    assert_eq!(app["instances"], serde_json::json!([]), "{app}");

    let refused = create(
        &mut perspective,
        &ctx,
        TEXT_CONTENT_URI,
        "ad4m://text/b",
        serde_json::json!({"text": "x"}),
    )
    .await
    .unwrap_err();
    assert!(refused.to_string().contains("abstract class"), "{refused}");
    // An update through it dispatches to the record's own class, under the
    // name the class aliases to `TextContent`; never to the built-in's
    // predicate.
    perspective
        .update_subject_raw(
            SubjectClassOption {
                class_name: Some(TEXT_CONTENT_URI.into()),
                query: None,
            },
            "ad4m://message/b".into(),
            serde_json::json!({"text": "edited"}),
            None,
            &ctx,
        )
        .await
        .unwrap();
    assert_eq!(
        read(&perspective, "Message", "ad4m://message/b", "body").await,
        "edited"
    );
    assert_eq!(links_on(&perspective, "ad4m://message/b", "ad4m://text"), 0);
    // A delete through it runs the record's own destructor.
    perspective
        .remove_subject_raw(
            SubjectClassOption {
                class_name: Some(TEXT_CONTENT_URI.into()),
                query: None,
            },
            "ad4m://message/b".into(),
            None,
            &ctx,
        )
        .await
        .unwrap();
    let classes = perspective
        .subject_classes_of(&["ad4m://message/b".to_string(), "ad4m://chat/b".to_string()])
        .unwrap();
    assert_eq!(classes.get("ad4m://message/b"), None, "{classes:?}");
    assert_eq!(classes["ad4m://chat/b"], vec!["Chat".to_string()]);
    let err = perspective
        .model_query_classes(
            &QueryClasses::union(vec![TEXT_CONTENT_URI.into(), "Chat".into()]),
            ALL,
        )
        .await
        .unwrap_err();
    assert!(err.to_string().contains("abstract class"), "{err}");
}

/// Anything with a `title` and `children`. Its own predicates are `ns://`,
/// which no concrete class reads.
const NOTE_SDNA: &str = r#"{
  "target_class":"ns://Note",
  "abstract":true,
  "properties":[
    {"path":"ns://title","name":"title","max_count":1,"setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://title","target":"value"}]},
    {"path":"ns://children","name":"children","relation_kind":"hasMany",
     "adder":[{"action":"addLink","source":"this","predicate":"ns://children","target":"value"}],
     "remover":[{"action":"removeLink","source":"this","predicate":"ns://children","target":"value"}]}
  ]
}"#;

/// Two apps' `Task`, each a `Note` at its own predicates: `a://Task.title`,
/// and `b://Task.heading` aliased `title`.
fn task_sdna(ns: &str, title: &str) -> String {
    let alias = match title {
        "title" => String::new(),
        _ => r#","alias":{"Note":"title"}"#.to_string(),
    };
    format!(
        r#"{{
  "target_class":"{ns}://Task",
  "constructor_actions":[{{"action":"addLink","source":"this","predicate":"{ns}://kind","target":"{ns}://task"}}],
  "properties":[
    {{"path":"{ns}://kind","name":"kind","has_value":"{ns}://task","min_count":1,"max_count":1}},
    {{"path":"{ns}://{title}","name":"{title}","max_count":1{alias},"setter":[{{"action":"setSingleTarget","source":"this","predicate":"{ns}://{title}","target":"value"}}]}},
    {{"path":"{ns}://child","name":"children","relation_kind":"hasMany",
     "adder":[{{"action":"addLink","source":"this","predicate":"{ns}://child","target":"value"}}],
     "remover":[{{"action":"removeLink","source":"this","predicate":"{ns}://child","target":"value"}}]}}
  ]
}}"#
    )
}

/// `Note`, `a://Task` with `ta` and `b://Task` with `tb`.
async fn same_name_setup() -> (PerspectiveInstance, AgentContext) {
    let a_task = task_sdna("a", "title");
    let b_task = task_sdna("b", "heading");
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[
        ("Note", NOTE_SDNA),
        ("Task", a_task.as_str()),
        ("Task", b_task.as_str()),
    ])
    .await;
    create(&mut p, &ctx, "a://Task", "ad4m://ta", json!({"title": "A"}))
        .await
        .unwrap();
    create(
        &mut p,
        &ctx,
        "b://Task",
        "ad4m://tb",
        json!({"heading": "B"}),
    )
    .await
    .unwrap();
    (p, ctx)
}

/// `a://Task` and `b://Task` share a name. Read through `Note`, each record
/// comes back as its own class, named by its target class IRI, with its own
/// value.
#[tokio::test(flavor = "multi_thread")]
async fn an_abstract_class_reads_two_classes_of_one_name_apart() {
    let (p, _ctx) = same_name_setup().await;
    let json = p.model_query_classes(&one("Note"), ALL).await.unwrap();
    let v: Value = serde_json::from_str(&json).unwrap();
    let mut read: Vec<(String, String, String)> = v["instances"]
        .as_array()
        .unwrap()
        .iter()
        .map(|r| {
            let s = |k: &str| r[k].as_str().unwrap_or("").to_string();
            (s("id"), s("__subjectClass"), s("title"))
        })
        .collect();
    read.sort();
    let row = |id: &str, class: &str, title: &str| (id.into(), class.into(), title.into());
    assert_eq!(
        read,
        vec![
            row("ad4m://ta", "a://Task", "A"),
            row("ad4m://tb", "b://Task", "B")
        ],
        "{json}"
    );
}

/// A write through `Note` (a setter, an adder) and an add through the
/// built-in `Container` on a record of one of two classes of one name run
/// that class's actions, never the other's.
#[tokio::test(flavor = "multi_thread")]
async fn an_abstract_class_writes_two_classes_of_one_name_apart() {
    let (mut p, ctx) = same_name_setup().await;
    for (base, own, title, other) in [
        ("ad4m://tb", "b", "b://heading", "a"),
        ("ad4m://ta", "a", "a://title", "b"),
    ] {
        update(&mut p, &ctx, "Note", base, json!({"title": "new"}))
            .await
            .unwrap();
        let added = json!({"children": {"action": "adder", "value": ["ad4m://c1"]}});
        update(&mut p, &ctx, "Note", base, added).await.unwrap();
        p.add_to_container(base, "ad4m://c2", &Staged::none(), None, &ctx)
            .await
            .unwrap();

        assert_eq!(read_title(&p, own, base).await, "new", "{base}");
        assert_eq!(links_on(&p, base, title), 1, "{base}");
        assert_eq!(
            targets_on(&p, base, &format!("{own}://child")),
            ["ad4m://c1", "ad4m://c2"],
            "{base}"
        );
        for predicate in [
            format!("{other}://title"),
            format!("{other}://heading"),
            format!("{other}://child"),
            "ns://title".to_string(),
            "ns://children".to_string(),
            "ad4m://has_child".to_string(),
        ] {
            assert_eq!(links_on(&p, base, &predicate), 0, "{base} {predicate}");
        }
    }
}

/// The builtin `TextContent` over `a://Task` (its own `text`, and a `body`)
/// and `b://Task` (`body`, aliased `text`): each record reads with its own
/// value and its own IRI as `__subjectClass`. Aliases are kept per class:
/// `b://Task`'s alias does not make `a://Task`'s `body` its text.
#[tokio::test(flavor = "multi_thread")]
async fn text_content_reads_two_classes_of_one_name_apart() {
    use crate::perspectives::model_query::builtin_classes::TEXT_CONTENT_URI;
    let property = |ns: &str, name: &str, alias: &str| {
        format!(
            r#"{{"path":"{ns}://{name}","name":"{name}","max_count":1,"resolve_language":"literal"{alias},"setter":[{{"action":"setSingleTarget","source":"this","predicate":"{ns}://{name}","target":"value"}}]}}"#
        )
    };
    let task = |ns: &str, properties: &[String]| {
        format!(
            r#"{{"target_class":"{ns}://Task",
  "constructor_actions":[{{"action":"addLink","source":"this","predicate":"{ns}://kind","target":"{ns}://task"}}],
  "properties":[{{"path":"{ns}://kind","name":"kind","has_value":"{ns}://task","min_count":1,"max_count":1}},{}]}}"#,
            properties.join(",")
        )
    };
    let a = task("a", &[property("a", "text", ""), property("a", "body", "")]);
    let b = task(
        "b",
        &[property("b", "body", r#","alias":{"TextContent":"text"}"#)],
    );
    let (mut p, _shapes, ctx) =
        setup_perspective_no_llm(&[("Task", a.as_str()), ("Task", b.as_str())]).await;
    let at = json!({"text": "a text", "body": "a body"});
    create(&mut p, &ctx, "a://Task", "ad4m://at", at)
        .await
        .unwrap();
    let bt = json!({"body": "b text"});
    create(&mut p, &ctx, "b://Task", "ad4m://bt", bt)
        .await
        .unwrap();

    let read = p
        .model_query_classes(&one(TEXT_CONTENT_URI), ALL)
        .await
        .unwrap();
    assert_eq!(
        rows(&read),
        vec![
            ("ad4m://at".into(), "a://Task".into(), "a text".into()),
            ("ad4m://bt".into(), "b://Task".into(), "b text".into()),
        ],
        "{read}"
    );
}

/// The title of `base` read as `{ns}://Task`.
async fn read_title(p: &PerspectiveInstance, ns: &str, base: &str) -> Value {
    let prop = if ns == "a" { "title" } else { "heading" };
    read(p, &format!("{ns}://Task"), base, prop).await
}

/// A task of `ns`: a `kind` flag, a `text` (so TextContent reads it) and
/// `children` (so Container reads it), each on `ns`'s own predicates.
fn task_of(ns: &str) -> String {
    json!({
        "target_class": format!("{ns}Task"),
        "constructor_actions": [{"action": "addLink", "source": "this",
            "predicate": format!("{ns}kind"), "target": format!("{ns}task")}],
        "properties": [
            {"path": format!("{ns}kind"), "name": "kind", "has_value": format!("{ns}task"),
             "min_count": 1, "max_count": 1},
            {"path": format!("{ns}text"), "name": "text", "max_count": 1,
             "setter": [{"action": "setSingleTarget", "source": "this",
                         "predicate": format!("{ns}text"), "target": "value"}]},
            {"path": format!("{ns}child"), "name": "children", "relation_kind": "hasMany",
             "adder": [{"action": "addLink", "source": "this",
                        "predicate": format!("{ns}child"), "target": "value"}],
             "remover": [{"action": "removeLink", "source": "this",
                          "predicate": format!("{ns}child"), "target": "value"}]}
        ]
    })
    .to_string()
}

/// Two apps' `Task`s, `a://Task` and `b://Task`, both read by TextContent
/// and Container. A write through either on a `b://Task` record goes
/// through `b://Task`'s own actions and predicates, never through
/// `a://Task`'s, whose IRI sorts first.
#[tokio::test(flavor = "multi_thread")]
async fn an_abstract_class_over_two_classes_of_one_name_uses_the_records_class() {
    use crate::perspectives::model_query::builtin_classes::{CONTAINER_URI, TEXT_CONTENT_URI};
    let (a, b) = (task_of("a://"), task_of("b://"));
    let (mut p, _shapes, ctx) =
        setup_perspective_no_llm(&[("Task", a.as_str()), ("Task", b.as_str())]).await;
    create(
        &mut p,
        &ctx,
        "b://Task",
        "ad4m://bt",
        json!({"text": "old"}),
    )
    .await
    .unwrap();
    assert_eq!(targets_on(&p, "ad4m://bt", "b://kind"), ["b://task"]);

    update(
        &mut p,
        &ctx,
        TEXT_CONTENT_URI,
        "ad4m://bt",
        json!({"text": "new"}),
    )
    .await
    .unwrap();
    let added = json!({"children": {"action": "adder", "value": ["ad4m://c1"]}});
    update(&mut p, &ctx, CONTAINER_URI, "ad4m://bt", added)
        .await
        .unwrap();

    assert_eq!(
        links_on(&p, "ad4m://bt", "a://text"),
        0,
        "a://Task's setter ran"
    );
    assert_eq!(
        links_on(&p, "ad4m://bt", "a://child"),
        0,
        "a://Task's adder ran"
    );
    assert_eq!(read(&p, "b://Task", "ad4m://bt", "text").await, "new");
    assert_eq!(targets_on(&p, "ad4m://bt", "b://child"), ["ad4m://c1"]);
}

/// `null` and `""` clear a property: the executor's own `removeLink` on
/// `source` + `predicate`, for a concrete class and through an abstract one.
#[tokio::test(flavor = "multi_thread")]
async fn an_empty_value_clears_the_property_on_update_subject() {
    let (mut p, ctx) = dispatch_setup().await;
    for (n, empty) in [json!(""), Value::Null].into_iter().enumerate() {
        update(&mut p, &ctx, "Task", "ad4m://t1", json!({"owner": "o2"}))
            .await
            .unwrap();
        assert_eq!(links_on(&p, "ad4m://t1", "ns://owner"), 1, "case {n}");
        update(&mut p, &ctx, "Task", "ad4m://t1", json!({"owner": empty}))
            .await
            .unwrap();
        assert_eq!(links_on(&p, "ad4m://t1", "ns://owner"), 0, "case {n}");
        assert_eq!(links_on(&p, "ad4m://t1", "ns://type"), 1, "type kept");
    }
}

/// A value staged earlier in the batch is cleared too: the commit keeps
/// nothing for the property.
#[tokio::test(flavor = "multi_thread")]
async fn an_empty_value_clears_a_value_staged_in_the_same_batch() {
    let (mut p, ctx) = dispatch_setup().await;
    let batch = p.create_batch().await;
    p.update_subject_raw(
        class("Task"),
        "ad4m://t1".into(),
        json!({"owner": "staged"}),
        Some(batch.clone()),
        &ctx,
    )
    .await
    .unwrap();
    p.update_subject_raw(
        class("Task"),
        "ad4m://t1".into(),
        json!({"owner": ""}),
        Some(batch.clone()),
        &ctx,
    )
    .await
    .unwrap();
    p.commit_batch(batch, &ctx).await.unwrap();
    assert_eq!(links_on(&p, "ad4m://t1", "ns://owner"), 0);
}

/// Through an abstract class the clear reaches each record class's own
/// property: `text` is Message.body on `m2`.
#[tokio::test(flavor = "multi_thread")]
async fn an_empty_value_through_an_abstract_class_clears_the_concrete_property() {
    let (mut p, ctx) = dispatch_setup().await;
    assert_eq!(links_on(&p, "ad4m://m2", "ns://body"), 1);
    update(
        &mut p,
        &ctx,
        "TextContent",
        "ad4m://m2",
        json!({"text": ""}),
    )
    .await
    .unwrap();
    assert_eq!(links_on(&p, "ad4m://m2", "ns://body"), 0);
    update(
        &mut p,
        &ctx,
        "TextContent",
        "ad4m://m2",
        json!({"text": "back"}),
    )
    .await
    .unwrap();
    assert_eq!(links_on(&p, "ad4m://m2", "ns://body"), 1);
    update(
        &mut p,
        &ctx,
        "TextContent",
        "ad4m://m2",
        json!({"text": null}),
    )
    .await
    .unwrap();
    assert_eq!(links_on(&p, "ad4m://m2", "ns://body"), 0);
}

/// A required property (`min_count` 1) refuses to clear and writes nothing.
#[tokio::test(flavor = "multi_thread")]
async fn a_required_property_refuses_to_clear() {
    let (mut p, ctx) = dispatch_setup().await;
    for empty in [json!(""), Value::Null] {
        let err = update(
            &mut p,
            &ctx,
            "Task",
            "ad4m://t1",
            json!({"owner": empty, "title": empty}),
        )
        .await
        .unwrap_err()
        .to_string();
        assert_eq!(
            err,
            "Property `title` of class `Task` is required and cannot be cleared"
        );
        assert_eq!(links_on(&p, "ad4m://t1", "ns://title"), 1);
        assert_eq!(
            links_on(&p, "ad4m://t1", "ns://owner"),
            1,
            "nothing written"
        );
    }
}

/// `perspective.mutate` `add` / `remove` on an instance read through an abstract class write
/// each of the record's classes that has the collection, at its own predicate: `fb` is a Folder
/// and a Box, `f1` only a Folder. Nothing lands at the abstract predicate.
#[tokio::test(flavor = "multi_thread")]
async fn mutate_add_and_remove_through_an_abstract_class_reach_each_classs_collection() {
    async fn mutate(
        p: &mut PerspectiveInstance,
        ctx: &AgentContext,
        ops: Value,
    ) -> Result<
        Vec<crate::perspectives::instances::mutate::Mutated>,
        crate::perspectives::instances::MutateError,
    > {
        crate::perspectives::instances::mutate(p, ctx, serde_json::from_value(ops).unwrap(), None)
            .await
    }

    let (mut p, ctx) = relation_setup().await;
    let children = |p: &PerspectiveInstance, id: &str| {
        [
            targets_on(p, id, "ns://folder_child"),
            targets_on(p, id, "ns://box_child"),
            targets_on(p, id, "ns://children"),
        ]
    };

    mutate(&mut p, &ctx, json!([
        {"op":"update","class":"Folderish","id":"ad4m://fb","add":{"children":["ad4m://c1","ad4m://c2"]}},
        {"op":"update","class":"Folderish","id":"ad4m://f1","add":{"children":["ad4m://c1"]}}
    ]))
    .await
    .unwrap_or_else(|e| panic!("add through the abstract class: {:?}", e.error));
    assert_eq!(
        children(&p, "ad4m://fb"),
        [
            vec!["ad4m://c1".to_string(), "ad4m://c2".to_string()],
            vec!["ad4m://c1".to_string(), "ad4m://c2".to_string()],
            vec![]
        ]
    );
    assert_eq!(
        children(&p, "ad4m://f1"),
        [vec!["ad4m://c1".to_string()], vec![], vec![]]
    );

    mutate(
        &mut p,
        &ctx,
        json!([
            {"op":"update","class":"Folderish","id":"ad4m://fb","remove":{"children":["ad4m://c1"]}}
        ]),
    )
    .await
    .unwrap_or_else(|e| panic!("remove through the abstract class: {:?}", e.error));
    assert_eq!(
        children(&p, "ad4m://fb"),
        [
            vec!["ad4m://c2".to_string()],
            vec!["ad4m://c2".to_string()],
            vec![]
        ]
    );
}

/// The author of the link.
fn put(
    p: &PerspectiveInstance,
    s: &str,
    pr: &str,
    t: &str,
    status: LinkStatus,
    forge: bool,
) -> String {
    let mut le = LinkExpression::from(TestSigner::generate().sign(link(s, pr, t).normalize()));
    le.status = Some(status);
    if forge {
        le.proof.signature = "ab".repeat(64);
    }
    p.sparql_store.view_for(&le.author).add_link(&le).unwrap();
    le.author
}

/// The class IRIs the classifier reports for `s`, sorted.
fn index(p: &PerspectiveInstance, s: &str) -> Vec<String> {
    let mut classes = p.subject_class_iris_with_pending(s, &[]).unwrap();
    classes.sort();
    classes
}

/// Registering a shape again reclassifies the subjects that exist: a new class takes its
/// members, and a class turned abstract loses its members (and gives them back when it is
/// concrete again). Only concrete classes classify; an abstract class reads them at query time.
#[tokio::test(flavor = "multi_thread")]
async fn registering_a_shape_again_reclassifies_the_subjects() {
    let (mut p, _shapes, ctx) =
        setup_perspective_no_llm(&[("TextContent", TEXT_CONTENT_SDNA), ("Chat", CHAT_SDNA)]).await;
    put(
        &p,
        "ad4m://c1",
        "ns://type",
        "ns://chat",
        LinkStatus::Shared,
        false,
    );
    put(
        &p,
        "ad4m://m1",
        "ns://entry_type",
        "ns://message",
        LinkStatus::Shared,
        false,
    );
    let chat = ["ns://Chat"];
    assert_eq!(index(&p, "ad4m://c1"), chat);
    assert!(index(&p, "ad4m://m1").is_empty(), "no Message class yet");

    // A new class takes the subjects that already carry its flag.
    install(&mut p, &ctx, "Message", MESSAGE_SDNA).await;
    assert_eq!(index(&p, "ad4m://m1"), ["ns://Message"]);

    // Chat becomes abstract: it is no concrete class.
    let abstract_chat = CHAT_SDNA.replacen("{\n", "{\"abstract\":true,\n", 1);
    install(&mut p, &ctx, "Chat", &abstract_chat).await;
    assert!(
        index(&p, "ad4m://c1").is_empty(),
        "{:?}",
        index(&p, "ad4m://c1")
    );

    // Concrete again: the members come back.
    install(&mut p, &ctx, "Chat", CHAT_SDNA).await;
    assert_eq!(index(&p, "ad4m://c1"), chat);

    // A class whose flag moves to another property classifies by the new one.
    install(&mut p, &ctx, "Message", MESSAGE_MOVED_SDNA).await;
    assert_eq!(index(&p, "ad4m://m1"), ["ns://Message"]);
}

/// A flag that does not count never classifies: a forged proof never does, and a `Local` link
/// classifies for its author's reads only, not for the shared store.
#[tokio::test(flavor = "multi_thread")]
async fn an_invalid_or_local_flag_does_not_classify_in_the_shared_store() {
    use crate::perspectives::sparql_store::EvalStop;
    let (p, _shapes, _ctx) = setup_perspective_no_llm(&[("Chat", CHAT_SDNA)]).await;
    put(
        &p,
        "ad4m://forged",
        "ns://type",
        "ns://chat",
        LinkStatus::Shared,
        true,
    );
    let author = put(
        &p,
        "ad4m://local",
        "ns://type",
        "ns://chat",
        LinkStatus::Local,
        false,
    );
    put(
        &p,
        "ad4m://shared",
        "ns://type",
        "ns://chat",
        LinkStatus::Shared,
        false,
    );
    assert!(index(&p, "ad4m://forged").is_empty());
    let chat = ["ns://Chat"];
    // The shared store has no `Local` evidence; the author's own view classifies it.
    assert!(index(&p, "ad4m://local").is_empty());
    let mine = p.sparql_store.view_for(&author);
    let mut local = crate::perspectives::subject_classes_of::subject_class_iris_of_with_pending(
        &EvalStop::none(),
        &mine,
        &p.shape_resolver(),
        &["ad4m://local".to_string()],
        &[],
    )
    .unwrap()
    .remove("ad4m://local")
    .unwrap_or_default();
    local.sort();
    assert_eq!(local, chat);
    assert_eq!(index(&p, "ad4m://shared"), chat);
}

/// A `local` handle classifies a subject only with a `Local` link that matches the class's own
/// patterns: a `Local` link with the flag's predicate but another value is no evidence, even
/// when the `Shared` links prove the class.
#[tokio::test(flavor = "multi_thread")]
async fn a_local_handle_classifies_only_by_a_local_link_with_the_flag_value() {
    use crate::perspectives::sparql_store::EvalStop;
    let (p, _shapes, _ctx) = setup_perspective_no_llm(&[("Chat", CHAT_SDNA)]).await;
    put(
        &p,
        "ad4m://shared-chat",
        "ns://type",
        "ns://chat",
        LinkStatus::Shared,
        false,
    );
    // Both `Local` links are one author's, in that author's private store.
    let signer = TestSigner::generate();
    let mut author = String::new();
    for (s, t) in [
        ("ad4m://shared-chat", "ns://other"),
        ("ad4m://local-chat", "ns://chat"),
    ] {
        let mut le = LinkExpression::from(signer.sign(link(s, "ns://type", t).normalize()));
        le.status = Some(LinkStatus::Local);
        p.sparql_store.view_for(&le.author).add_link(&le).unwrap();
        author = le.author;
    }
    let local = p.sparql_store.view_for(&author).private_only();
    let classes = crate::perspectives::subject_classes_of::subject_class_iris_of_with_pending(
        &EvalStop::none(),
        &local,
        &p.shape_resolver(),
        &[
            "ad4m://shared-chat".to_string(),
            "ad4m://local-chat".to_string(),
        ],
        &[],
    )
    .unwrap();
    assert_eq!(classes.get("ad4m://shared-chat"), None, "{classes:?}");
    assert_eq!(
        classes.get("ad4m://local-chat").map(Vec::as_slice),
        Some(["ns://Chat".to_string()].as_slice()),
        "{classes:?}"
    );
}

/// Containment and class-less members are no classified instances: a parent and a child with
/// no class flag have no class, yet a query over `Container` still returns the parent.
#[tokio::test(flavor = "multi_thread")]
async fn containment_and_classless_members_have_no_class() {
    let (p, _shapes, _ctx) = setup_perspective_no_llm(&[("Chat", CHAT_SDNA)]).await;
    put(
        &p,
        "ad4m://parent",
        "ad4m://has_child",
        "ad4m://child",
        LinkStatus::Shared,
        false,
    );
    for s in ["ad4m://parent", "ad4m://child"] {
        assert!(index(&p, s).is_empty(), "{s}");
    }
    let rows = p
        .model_query_classes(&one("ad4m://Container"), ALL)
        .await
        .unwrap();
    let rows: Value = serde_json::from_str(&rows).unwrap();
    let ids: Vec<&str> = rows["instances"]
        .as_array()
        .unwrap()
        .iter()
        .map(|i| i["id"].as_str().unwrap())
        .collect();
    assert!(ids.contains(&"ad4m://parent"), "{rows}");
}

/// A read of a class under a parent, written as plain SPARQL 1.1 over the links, gives the
/// ids the model query gives: class by its flag triple, transitive parent by a property path,
/// a node that is no instance left out, an instance outside the tree left out.
#[tokio::test(flavor = "multi_thread")]
async fn a_class_read_under_a_parent_is_plain_sparql_over_the_links() {
    let (p, _shapes, _ctx) = setup_perspective_no_llm(&[("Chat", CHAT_SDNA)]).await;
    for c in ["c1", "c2", "c3", "c4"] {
        put(
            &p,
            &format!("ns://{c}"),
            "ns://type",
            "ns://chat",
            LinkStatus::Shared,
            false,
        );
    }
    for (a, b) in [
        ("root", "c1"),
        ("c1", "c2"),
        ("c2", "c3"),
        ("root", "plain"),
    ] {
        put(
            &p,
            &format!("ns://{a}"),
            "ns://reply",
            &format!("ns://{b}"),
            LinkStatus::Shared,
            false,
        );
    }

    let sparql = String::from(
        "SELECT ?s WHERE { ?s <ns://type> <ns://chat> . \
         <ns://root> <ns://reply>+ ?s } ORDER BY ?s",
    );
    let rows = p
        .sparql_store
        .query_arbitrary(
            &crate::perspectives::sparql_store::EvalStop::none(),
            &sparql,
        )
        .unwrap();
    let rows: Value = serde_json::from_str(&rows).unwrap();
    let plain: Vec<String> = rows
        .as_array()
        .unwrap_or_else(|| panic!("{rows}"))
        .iter()
        .map(|b| b["s"].as_str().unwrap().to_string())
        .collect();
    assert_eq!(plain, ["ns://c1", "ns://c2", "ns://c3"]);

    let scoped = r#"{"parent":{"ids":["ns://root"],"predicate":"ns://reply","transitive":true}}"#;
    let model = p.model_query_classes(&one("Chat"), scoped).await.unwrap();
    let model: Value = serde_json::from_str(&model).unwrap();
    let mut ids: Vec<&str> = model["instances"]
        .as_array()
        .unwrap_or_else(|| panic!("{model}"))
        .iter()
        .map(|i| i["id"].as_str().unwrap())
        .collect();
    ids.sort();
    assert_eq!(ids, plain);
}

/// A page of 20 roots read as one CONSTRUCT returns the same values the hydration returns,
/// and the two timings are printed (run with `--nocapture`).
#[tokio::test(flavor = "multi_thread")]
async fn a_construct_over_a_page_of_roots_returns_what_hydration_returns() {
    use crate::perspectives::model_query::read_roots;
    let (p, _shapes, _ctx) = setup_perspective_no_llm(&[("Chat", CHAT_SDNA)]).await;
    for i in 0..200 {
        let s = format!("ns://chat{i:03}");
        put(&p, &s, "ns://type", "ns://chat", LinkStatus::Shared, false);
        put(
            &p,
            &s,
            "ns://message",
            &format!("ns://m{i:03}"),
            LinkStatus::Shared,
            false,
        );
    }
    let roots: Vec<String> = (0..20).map(|i| format!("ns://chat{i:03}")).collect();

    let t = std::time::Instant::now();
    let rows = read_roots(
        &p.sparql_store,
        &crate::perspectives::sparql_store::EvalStop::none(),
        &roots,
        &["ns://message".to_string()],
    )
    .unwrap();
    let construct = t.elapsed();
    let rows: Value = serde_json::from_str(&rows).unwrap();
    let mut got: Vec<(String, String)> = rows
        .as_array()
        .unwrap_or_else(|| panic!("{rows}"))
        .iter()
        .map(|r| {
            let strip = |k: &str| {
                r[k].as_str()
                    .unwrap()
                    .trim_matches(|c| c == '<' || c == '>')
                    .to_string()
            };
            (strip("subject"), strip("object"))
        })
        .collect();
    got.sort();
    let want: Vec<(String, String)> = (0..20)
        .map(|i| (format!("ns://chat{i:03}"), format!("ns://m{i:03}")))
        .collect();
    assert_eq!(got, want);

    let t = std::time::Instant::now();
    let hydrated = p
        .model_query_classes(&one("Chat"), r#"{"limit":20}"#)
        .await
        .unwrap();
    let hydration = t.elapsed();
    let hydrated: Value = serde_json::from_str(&hydrated).unwrap();
    assert_eq!(
        hydrated["instances"].as_array().unwrap().len(),
        20,
        "{hydrated}"
    );
    println!("20 roots: construct {construct:?}, hydration {hydration:?}");
}
