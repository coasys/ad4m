//! `interact` commands on a shape (design §3): the constructor, a property's
//! setter and the destructor interact with a language instead of writing
//! links. `mount-test` stands in for Acorn's language; its `project`
//! address records every interaction it served, which these tests read back.

use super::*;
use crate::languages::mount_tests::load_counting_resolve_language;
use crate::languages::mount_tests::{interact, load_mount_test_language, mount_thing_shape};
use serde_json::{json, Map, Value};

fn class(name: &str) -> SubjectClassOption {
    SubjectClassOption {
        class_name: Some(name.to_string()),
        query: None,
    }
}

/// The `MountThing` shape, plus a `fail` property on the same `update`
/// interaction as `done`: `{"fail": "boom"}` makes the language throw
/// `update: boom`.
async fn thing_shape(lang: &str) -> String {
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(lang).await).unwrap();
    let update = shape["properties"][1]["setter"].clone();
    shape["properties"].as_array_mut().unwrap().push(json!({
        "path": "mounttest://fail",
        "name": "fail",
        "max_count": 1,
        "writable": true,
        "setter": update,
    }));
    shape.to_string()
}

/// A private perspective with `shape` registered through `registerShapes`.
/// The class name is the last segment of the target class IRI, so
/// `class_name` must be it (`mounttest://MountThing` → `MountThing`). The
/// context returned acts as the main agent; whether a caller may run a
/// language interaction is decided at the API boundary, not here.
async fn mounted(class_name: &str, shape: String) -> (PerspectiveInstance, AgentContext) {
    let (mut p, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let target: Value = serde_json::from_str(&shape).unwrap();
    assert!(
        target["target_class"]
            .as_str()
            .unwrap()
            .ends_with(&format!("/{class_name}")),
        "{class_name} is not the target class name"
    );
    p.register_shape_json(&shape, &ctx).await.unwrap();
    p.hold_interaction_purposes(&shape).await;
    (p, ctx)
}

/// Every interaction the language has served, in order: `{address, name, params}`.
async fn interactions(lang: &str) -> Vec<Value> {
    interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap()
        .as_array()
        .unwrap()
        .clone()
}

/// A MountThing with a `{"title": "a"}` record the language knows as `t1`.
async fn created_thing(lang: &str, ctx: &AgentContext, p: &mut PerspectiveInstance) -> String {
    p.create_subject_raw(
        class("MountThing"),
        "ignored".to_string(),
        Some(json!({"title": "a"})),
        None,
        ctx,
    )
    .await
    .unwrap();
    format!("{lang}://t1")
}

async fn link_count(p: &PerspectiveInstance) -> usize {
    p.get_links(&LinkQuery::default()).await.unwrap().len()
}

#[tokio::test]
async fn create_through_an_interaction_returns_the_new_url() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted("MountThing", thing_shape(&lang).await).await;

    let url = p
        .create_subject_raw(
            class("MountThing"),
            "ignored".to_string(),
            Some(json!({"title": "a"})),
            None,
            &ctx,
        )
        .await
        .unwrap();
    assert_eq!(url, Some(format!("{lang}://t1")));

    let served = interactions(&lang).await;
    assert_eq!(
        served,
        vec![json!({"address": "class/MountThing", "name": "create", "params": {"title": "a"}})]
    );

    // The interaction itself wrote no links: neither the caller's address nor
    // the new one appears in the perspective.
    for source in ["ignored".to_string(), format!("{lang}://t1")] {
        assert!(
            p.get_links(&LinkQuery {
                source: Some(source.clone()),
                ..Default::default()
            })
            .await
            .unwrap()
            .is_empty(),
            "a link with source {source} exists"
        );
    }
}

#[tokio::test]
async fn two_properties_make_one_update_interaction() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted("MountThing", thing_shape(&lang).await).await;
    let base = created_thing(&lang, &ctx, &mut p).await;

    p.update_subject_raw(
        class("MountThing"),
        base,
        json!({"title": "b", "done": true}),
        None,
        &ctx,
    )
    .await
    .unwrap();

    let served = interactions(&lang).await;
    let updates: Vec<&Value> = served.iter().filter(|c| c["name"] == "update").collect();
    assert_eq!(
        updates.len(),
        1,
        "the two setters must group into one update interaction: {served:?}"
    );
    assert_eq!(updates[0]["address"], json!("t1"));
    assert_eq!(updates[0]["params"], json!({"title": "b", "done": true}));
}

#[tokio::test]
async fn remove_invokes_delete_interaction() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted("MountThing", thing_shape(&lang).await).await;
    let base = created_thing(&lang, &ctx, &mut p).await;

    p.remove_subject_raw(class("MountThing"), base, None, &ctx)
        .await
        .unwrap();

    let served = interactions(&lang).await;
    assert_eq!(
        served.last().unwrap(),
        &json!({"address": "t1", "name": "delete", "params": {}})
    );
}

#[tokio::test]
async fn a_throwing_interaction_fails_with_its_text_and_writes_nothing() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted("MountThing", thing_shape(&lang).await).await;
    let base = created_thing(&lang, &ctx, &mut p).await;
    let before = link_count(&p).await;

    let err = p
        .update_subject_raw(
            class("MountThing"),
            base,
            json!({"fail": "boom"}),
            None,
            &ctx,
        )
        .await
        .unwrap_err();
    assert!(err.to_string().contains("update: boom"), "{err}");
    assert_eq!(link_count(&p).await, before);
}

#[tokio::test]
async fn an_interaction_inside_a_caller_batch_is_refused() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted("MountThing", thing_shape(&lang).await).await;
    let base = created_thing(&lang, &ctx, &mut p).await;

    let batch = p.create_batch().await;
    let err = p
        .update_subject_raw(
            class("MountThing"),
            base,
            json!({"done": true}),
            Some(batch.clone()),
            &ctx,
        )
        .await
        .unwrap_err();
    assert!(
        err.to_string().contains("cannot run inside a batch"),
        "{err}"
    );
    assert_eq!(interactions(&lang).await.len(), 1, "the update never ran");
    p.discard_batch(&batch).await;
}

#[tokio::test]
async fn a_constructor_must_return_an_address() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&thing_shape(&lang).await).unwrap();
    shape["target_class"] = json!("mounttest://MountBad");
    // `calls` exists on `project` but answers an array, not a delta: no
    // address to name the new instance.
    shape["constructor_actions"] = json!([{
        "action": "interact",
        "source": format!("{lang}://project"),
        "predicate": "calls",
        "target": "{}"
    }]);
    let (mut p, ctx) = mounted("MountBad", shape.to_string()).await;

    let err = p
        .create_subject_raw(class("MountBad"), "ignored".to_string(), None, None, &ctx)
        .await
        .unwrap_err();
    // An array is a malformed result: the interaction ran, so the error says so.
    let err = err.to_string();
    assert!(
        err.contains("the interaction succeeded but its result was malformed"),
        "{err}"
    );
    assert!(err.contains("names no address"), "{err}");
}

#[tokio::test]
async fn a_malformed_create_result_keeps_its_address() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted("MountThing", thing_shape(&lang).await).await;

    // `malformed` makes `create` answer a `changed` entry without a
    // `class`: not a `MountDelta`, but its `address` names the record.
    let url = p
        .create_subject_raw(
            class("MountThing"),
            "ignored".to_string(),
            Some(json!({"title": "a", "malformed": true})),
            None,
            &ctx,
        )
        .await
        .unwrap();
    assert_eq!(url, Some(format!("{lang}://t1")));
    assert_eq!(interactions(&lang).await.len(), 1);
}

#[tokio::test]
async fn a_managed_users_interactions_run_as_that_user() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted("MountThing", thing_shape(&lang).await).await;
    let base = created_thing(&lang, &ctx, &mut p).await;
    let alice_did = "did:key:z6MkAliceInteractionCommandUser";
    let alice = AgentContext::managed(alice_did.to_string());

    // The constructor, a setter and the destructor each run as Alice (#1775).
    let url = p
        .create_subject_raw(
            class("MountThing"),
            "ignored".to_string(),
            Some(json!({"title": "b"})),
            None,
            &alice,
        )
        .await
        .unwrap();
    assert_eq!(url, Some(format!("{lang}://t2")));
    p.update_subject_raw(
        class("MountThing"),
        base.clone(),
        json!({"done": true}),
        None,
        &alice,
    )
    .await
    .unwrap();
    p.remove_subject_raw(class("MountThing"), base, None, &alice)
        .await
        .unwrap();

    let names: Vec<String> = interactions(&lang)
        .await
        .iter()
        .map(|c| c["name"].as_str().unwrap_or_default().to_string())
        .collect();
    assert_eq!(names, ["create", "create", "update", "delete"]);
    let agents = interact(&format!("{lang}://project"), "agents", json!({}))
        .await
        .unwrap();
    let ran_as: Vec<(String, String)> = agents
        .as_array()
        .unwrap()
        .iter()
        .filter(|a| {
            ["create", "update", "delete"].contains(&a["what"].as_str().unwrap_or_default())
        })
        .map(|a| {
            (
                a["what"].as_str().unwrap().to_string(),
                a["agent"].as_str().unwrap_or_default().to_string(),
            )
        })
        .collect();
    let main_did = crate::agent::did_for_context(&AgentContext::main_agent()).unwrap();
    assert_eq!(
        ran_as,
        [
            ("create".to_string(), main_did),
            ("create".to_string(), alice_did.to_string()),
            ("update".to_string(), alice_did.to_string()),
            ("delete".to_string(), alice_did.to_string()),
        ]
    );
}

#[tokio::test]
async fn an_executor_internal_write_runs_the_interaction() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted("MountThing", thing_shape(&lang).await).await;

    // The capability check lives at the API boundary, so executor-internal
    // writes — flows, interpretation, the auto-processor — are never refused.
    let url = p
        .create_subject_raw(
            class("MountThing"),
            "ignored".to_string(),
            Some(json!({"title": "a"})),
            None,
            &AgentContext::main_agent(),
        )
        .await
        .unwrap();
    assert_eq!(url, Some(format!("{lang}://t1")));
    assert_eq!(interactions(&lang).await.len(), 1);

    let url = p
        .create_subject_raw(
            class("MountThing"),
            "ignored".to_string(),
            Some(json!({"title": "a"})),
            None,
            &ctx,
        )
        .await
        .unwrap();
    assert_eq!(url, Some(format!("{lang}://t2")));
}

/// A link-constructor create mints no id: reusing a provisional id an
/// interaction minted must not replace the alias with an identity one, or
/// later ops would name the second create's instance.
#[tokio::test]
async fn a_same_id_link_create_keeps_the_minted_alias() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted("MountThing", thing_shape(&lang).await).await;
    p.register_shape_json(
        r#"{
            "target_class": "ns://Note",
            "constructor_actions": [
                {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"ns://Note"}
            ],
            "properties": [
                {"path":"ns://note_title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
                 "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://note_title","target":"value"}]}
            ]
        }"#,
        &ctx,
    )
    .await
    .unwrap();

    crate::perspectives::instances::mutate(
        &mut p,
        &ctx,
        serde_json::from_value(json!([
            {"op":"create","class":"MountThing","id":"test://temporary","values":{"title":"a"}},
            {"op":"create","class":"Note","id":"test://temporary","values":{"title":"note"}},
            {"op":"update","class":"MountThing","id":"test://temporary","set":{"title":"b"}}
        ]))
        .unwrap(),
        None,
    )
    .await
    .unwrap();

    // The update named the minted id, not the Note the provisional now names.
    let served = interactions(&lang).await;
    assert_eq!(
        served,
        vec![
            json!({"address": "class/MountThing", "name": "create", "params": {"title": "a"}}),
            json!({"address": "t1", "name": "update", "params": {"title": "b"}}),
        ]
    );
}

#[test]
fn an_interaction_result_parses_or_says_why_not() {
    use super::interaction_commands::parse_language_interaction_result;

    let none = parse_language_interaction_result(None);
    assert_eq!(
        none.delta,
        crate::languages::mount_types::MountDelta::default()
    );
    assert!(none.malformed.is_none());
    assert!(parse_language_interaction_result(Some("null"))
        .malformed
        .is_none());

    let good = parse_language_interaction_result(Some(
        r#"{"address":"a","changed":[{"class":"C","address":"a","data":{}}]}"#,
    ));
    assert!(good.malformed.is_none());
    assert_eq!(good.delta.changed.len(), 1);

    // A bad `changed` entry drops the delta but keeps the address.
    let bad_changed =
        parse_language_interaction_result(Some(r#"{"address":"a","changed":[{"address":"a"}]}"#));
    assert!(bad_changed.malformed.is_some());
    assert_eq!(bad_changed.delta.address.as_deref(), Some("a"));
    assert!(bad_changed.delta.changed.is_empty());

    // A bad `address` is lost, and said so.
    let bad_address = parse_language_interaction_result(Some(r#"{"address":42}"#));
    assert!(bad_address.malformed.is_some());
    assert_eq!(bad_address.delta.address, None);

    assert!(parse_language_interaction_result(Some("[1]"))
        .malformed
        .is_some());
    assert!(parse_language_interaction_result(Some("not json"))
        .malformed
        .is_some());
}

#[tokio::test]
async fn a_mixed_action_list_is_refused() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&thing_shape(&lang).await).unwrap();
    shape["properties"][1]["setter"]
        .as_array_mut()
        .unwrap()
        .push(json!({
            "action": "setSingleTarget",
            "source": "this",
            "predicate": "mounttest://title",
            "target": "value"
        }));
    let (mut p, ctx) = mounted("MountThing", shape.to_string()).await;
    let base = created_thing(&lang, &ctx, &mut p).await;

    let err = p
        .update_subject_raw(class("MountThing"), base, json!({"title": "b"}), None, &ctx)
        .await
        .unwrap_err();
    assert!(
        err.to_string()
            .contains("mixes interaction and link actions"),
        "{err}"
    );
}

#[tokio::test]
async fn an_interaction_target_is_not_parameter_substituted() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&thing_shape(&lang).await).unwrap();
    // The interaction's own params are its `target` object; the caller's values
    // merge over them and are never substituted inside the text.
    shape["properties"][2]["setter"][0]["target"] = json!("{\"title\":\"fixed\"}");
    let (mut p, ctx) = mounted("MountThing", shape.to_string()).await;
    let base = created_thing(&lang, &ctx, &mut p).await;

    p.update_subject_raw(class("MountThing"), base, json!({"done": true}), None, &ctx)
        .await
        .unwrap();

    let served = interactions(&lang).await;
    let updates: Vec<&Value> = served.iter().filter(|c| c["name"] == "update").collect();
    assert_eq!(updates.len(), 1);
    assert_eq!(
        updates[0]["params"],
        json!({"title": "fixed", "done": true})
    );
}

/// two setters sharing one `(source, interaction)` group merge
/// each action's `target` defaults into the group together with the
/// caller's values. A later property's default for an earlier property
/// must not overwrite the caller's explicit value: the group's defaults
/// merge first, the caller values last — so the caller wins regardless of
/// which property's contribution lands last.
#[tokio::test]
async fn grouped_interactions_merge_defaults_before_caller_values() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&thing_shape(&lang).await).unwrap();
    // `done`'s setter defaults `title`; `title`'s setter defaults `done`
    // and `tags`; `tags`' setter defaults `title`. Every setter shares the
    // `update` interaction, so all three land in one interaction group.
    shape["properties"][2]["setter"][0]["target"] = json!("{\"title\":\"from-done-default\"}");
    shape["properties"][1]["setter"][0]["target"] =
        json!("{\"done\":\"from-title-default\",\"tags\":\"from-title-tags\"}");
    shape["properties"][3]["setter"][0]["target"] = json!("{\"title\":\"from-tags-default\"}");
    let (mut p, ctx) = mounted("MountThing", shape.to_string()).await;
    let base = created_thing(&lang, &ctx, &mut p).await;

    // done < title: `done` merges first, and `title`'s default for `done`
    // would overwrite the caller's `true`. `title`'s `tags` default is not
    // caller-supplied, so it must survive.
    p.update_subject_raw(
        class("MountThing"),
        base.clone(),
        json!({"done": true, "title": "x"}),
        None,
        &ctx,
    )
    .await
    .unwrap();
    // tags < title: `tags` merges first, and `title`'s default for `tags`
    // would overwrite the caller's `["g"]`. `title`'s `done` default is
    // not caller-supplied here, so it must survive.
    p.update_subject_raw(
        class("MountThing"),
        base,
        json!({"tags": ["g"], "title": "y"}),
        None,
        &ctx,
    )
    .await
    .unwrap();

    let served = interactions(&lang).await;
    let updates: Vec<&Value> = served.iter().filter(|c| c["name"] == "update").collect();
    assert_eq!(updates.len(), 2, "one grouped update per write: {served:?}");
    assert_eq!(
        updates[0]["params"],
        json!({"title": "x", "done": true, "tags": "from-title-tags"}),
        "a later property's default overwrote a caller value: {served:?}"
    );
    assert_eq!(
        updates[1]["params"],
        json!({"title": "y", "tags": ["g"], "done": "from-title-default"}),
        "caller values must win over every default, defaults over nothing: {served:?}"
    );
}

/// an adder/remover on a collection reached through an abstract
/// class grouped each member under the same `(source, interaction)` key
/// as `{own: member}`, so the interaction carried only the last member. The interaction
/// must carry the whole member list as the collection payload — one
/// `update` with `{children: [..]}`, which is what the mount-test
/// language's record merge can express (a per-member interaction would leave
/// only the last member on the record).
#[tokio::test]
async fn an_abstract_collection_interaction_carries_every_member() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&thing_shape(&lang).await).unwrap();
    // `children` gets interact adder/remover sharing the `update` interaction.
    let update = shape["properties"][1]["setter"].clone();
    shape["properties"][4]["adder"] = update.clone();
    shape["properties"][4]["remover"] = update;
    let (mut p, ctx) = mounted("MountThing", shape.to_string()).await;
    let base = created_thing(&lang, &ctx, &mut p).await;

    // The mounted record's class flag — the delta apply would write it;
    // until then the test writes it by hand (as
    // `abstract_update_groups_by_concrete_name` does).
    p.add_link(
        Link {
            source: base.clone(),
            predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".to_string()),
            target: "mounttest://MountThing".to_string(),
        },
        LinkStatus::Local,
        None,
        &ctx,
    )
    .await
    .unwrap();

    // Add two members through `Container.children`, then remove two.
    p.update_subject_raw(
        class("ad4m://Container"),
        base.clone(),
        json!({"children": {"action": "adder", "value": [format!("{lang}://k1"), format!("{lang}://k2")]}}),
        None,
        &ctx,
    )
    .await
    .unwrap();
    p.update_subject_raw(
        class("ad4m://Container"),
        base.clone(),
        json!({"children": {"action": "remover", "value": [format!("{lang}://k1"), format!("{lang}://k3")]}}),
        None,
        &ctx,
    )
    .await
    .unwrap();
    // A single member is a one-element payload, not a scalar.
    p.update_subject_raw(
        class("ad4m://Container"),
        base.clone(),
        json!({"children": {"action": "adder", "value": format!("{lang}://k4")}}),
        None,
        &ctx,
    )
    .await
    .unwrap();

    let log = interactions(&lang).await;
    let updates: Vec<&Value> = log.iter().filter(|c| c["name"] == "update").collect();
    assert_eq!(updates.len(), 3, "one interaction per member op: {log:?}");
    assert_eq!(
        updates[0]["params"],
        json!({"children": [format!("{lang}://k1"), format!("{lang}://k2")]}),
        "the add kept only the last member: {log:?}"
    );
    assert_eq!(
        updates[1]["params"],
        json!({"children": [format!("{lang}://k1"), format!("{lang}://k3")]}),
        "the remove kept only the last member: {log:?}"
    );
    assert_eq!(
        updates[2]["params"],
        json!({"children": [format!("{lang}://k4")]}),
        "a single member stays an array payload: {log:?}"
    );

    // An empty member list invokes nothing: there is nothing to add or
    // remove, as for link actions which write no commands for it.
    for action in ["adder", "remover"] {
        p.update_subject_raw(
            class("ad4m://Container"),
            base.clone(),
            json!({"children": {"action": action, "value": []}}),
            None,
            &ctx,
        )
        .await
        .unwrap();
    }
    let after = interactions(&lang).await;
    assert_eq!(
        after, log,
        "an empty member op made an interaction: {after:?}"
    );
}

#[tokio::test]
async fn abstract_update_groups_by_concrete_name() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&thing_shape(&lang).await).unwrap();
    // `title` answers to the abstract `TextContent.text` through this
    // alias; the interaction's params carry the concrete name, `title`.
    shape["properties"][1]["alias"] = json!({"TextContent": "text"});
    let (mut p, ctx) = mounted("MountThing", shape.to_string()).await;
    let base = created_thing(&lang, &ctx, &mut p).await;

    // The mounted record's class flag is a link — the A4 delta apply
    // writes it; until then the test writes it by hand.
    p.add_link(
        Link {
            source: base.clone(),
            predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".to_string()),
            target: "mounttest://MountThing".to_string(),
        },
        LinkStatus::Local,
        None,
        &ctx,
    )
    .await
    .unwrap();

    p.update_subject_raw(
        class("ad4m://TextContent"),
        base,
        json!({"text": "z"}),
        None,
        &ctx,
    )
    .await
    .unwrap();

    let served = interactions(&lang).await;
    let updates: Vec<&Value> = served.iter().filter(|c| c["name"] == "update").collect();
    assert_eq!(updates.len(), 1, "one grouped update: {served:?}");
    assert_eq!(updates[0]["params"], json!({"title": "z"}));
}

#[tokio::test]
async fn an_abstract_interaction_adder_never_runs_the_link_resolver() {
    let lang = load_mount_test_language().await;
    let resolver = load_counting_resolve_language().await;
    let mut shape: Value = serde_json::from_str(&thing_shape(&lang).await).unwrap();
    // `children` gets interact adder/remover, and a resolve language a link
    // adder would create its members on.
    let update = shape["properties"][1]["setter"].clone();
    shape["properties"][4]["adder"] = update.clone();
    shape["properties"][4]["remover"] = update;
    shape["properties"][4]["resolve_language"] = json!(resolver);
    let (mut p, ctx) = mounted("MountThing", shape.to_string()).await;
    let base = created_thing(&lang, &ctx, &mut p).await;
    p.add_link(
        Link {
            source: base.clone(),
            predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".to_string()),
            target: "mounttest://MountThing".to_string(),
        },
        LinkStatus::Local,
        None,
        &ctx,
    )
    .await
    .unwrap();
    let resolved = || async {
        interact(&format!("{resolver}://project"), "count", json!({}))
            .await
            .unwrap()
    };
    let children = json!({"children": {"action": "adder", "value": [format!("{lang}://k1")]}});

    // Batched: the interaction is refused inside a caller batch.
    let batch = p.create_batch().await;
    let err = p
        .update_subject_raw(
            class("ad4m://Container"),
            base.clone(),
            children.clone(),
            Some(batch.clone()),
            &ctx,
        )
        .await
        .unwrap_err();
    assert!(
        err.to_string().contains("cannot run inside a batch"),
        "{err}"
    );
    p.discard_batch(&batch).await;
    assert_eq!(
        resolved().await,
        json!(0),
        "a batched interaction ran the resolver"
    );

    // Allowed: the interaction runs, and still nothing is resolved.
    p.update_subject_raw(class("ad4m://Container"), base, children, None, &ctx)
        .await
        .unwrap();
    assert_eq!(
        resolved().await,
        json!(0),
        "an interact adder ran the resolver"
    );
    let log = interactions(&lang).await;
    let updates: Vec<&Value> = log.iter().filter(|c| c["name"] == "update").collect();
    assert_eq!(
        updates.len(),
        1,
        "the allowed adder made one update: {log:?}"
    );
    assert_eq!(
        updates[0]["params"]["children"],
        json!([format!("{lang}://k1")]),
        "the adder's children are the member urls: {log:?}"
    );
}

/// A create whose collection adder interacts with a language runs for an
/// executor-internal writer: the `expression:update` requirement lives at the
/// API boundary, so nothing in the write core refuses it.
#[tokio::test]
async fn an_interaction_adder_on_create_runs_for_an_internal_writer() {
    let lang = load_mount_test_language().await;
    // A record the adder's static source can update: `source: "this"` cannot
    // resolve on a create whose constructor is no interaction, so the adder
    // interacts on `t1`, created in the language directly.
    interact(
        &format!("{lang}://class/MountThing"),
        "create",
        json!({"title": "pre"}),
    )
    .await
    .unwrap();
    let mut shape: Value = serde_json::from_str(&thing_shape(&lang).await).unwrap();
    shape["constructor_actions"] = json!([{
        "action": "addLink",
        "source": "this",
        "predicate": "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
        "target": "mounttest://MountThing"
    }]);
    shape["properties"][4]["adder"] = json!([{
        "action": "interact",
        "source": format!("{lang}://t1"),
        "predicate": "update",
        "target": "{}"
    }]);
    let child_name = shape["properties"][4]["name"].as_str().unwrap().to_string();
    let (mut p, _ctx) = mounted("MountThing", shape.to_string()).await;
    // Only the collection: the setters interact on `this`, which a create
    // with a plain-link constructor cannot give a language address.
    let mut properties = Map::new();
    properties.insert(child_name, json!([format!("{lang}://k1")]));
    crate::perspectives::instances::create(
        &mut p,
        &AgentContext::main_agent(),
        crate::perspectives::instances::InstanceCreate {
            class_name: "MountThing".into(),
            properties: Some(properties),
            ..Default::default()
        },
    )
    .await
    .unwrap();
    let log = interactions(&lang).await;
    let updates: Vec<&Value> = log.iter().filter(|c| c["name"] == "update").collect();
    assert_eq!(
        updates.len(),
        1,
        "the adder did not make one update: {log:?}"
    );
    assert_eq!(
        updates[0]["params"]["children"],
        json!([format!("{lang}://k1")]),
        "the adder's children are the member urls: {log:?}"
    );
}

/// A constructor address that is not a safe IRI is refused. The language
/// may already hold the record, so the error says not to retry.
#[tokio::test]
async fn a_create_address_with_whitespace_is_refused() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted("MountThing", thing_shape(&lang).await).await;
    let err = p
        .create_subject_raw(
            class("MountThing"),
            "ignored".to_string(),
            Some(json!({"title": "a", "unsafeAddress": "t 1"})),
            None,
            &ctx,
        )
        .await
        .unwrap_err();
    let err = err.to_string();
    assert!(err.contains("not a safe IRI"), "{err}");
    assert!(err.contains("do not retry"), "{err}");
}

#[tokio::test]
async fn execute_commands_refuses_an_interaction_before_writing_anything() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted("MountThing", thing_shape(&lang).await).await;
    let before = link_count(&p).await;
    let commands = || {
        vec![
            Command {
                action: Action::AddLink,
                source: Some("this".to_string()),
                predicate: Some("test://p".to_string()),
                target: Some("test://t".to_string()),
                local: None,
            },
            Command {
                action: Action::Interact,
                source: Some(format!("{lang}://class/MountThing")),
                predicate: Some("create".to_string()),
                target: Some("{}".to_string()),
                local: None,
            },
        ]
    };

    let err = p
        .execute_commands(commands(), "test://base".to_string(), vec![], None, &ctx)
        .await
        .unwrap_err();
    assert!(err.to_string().contains("interaction command"), "{err}");
    assert_eq!(
        link_count(&p).await,
        before,
        "the addLink before the interaction was written"
    );

    let batch = p.create_batch().await;
    let err = p
        .execute_commands(
            commands(),
            "test://base".to_string(),
            vec![],
            Some(batch.clone()),
            &ctx,
        )
        .await
        .unwrap_err();
    assert!(err.to_string().contains("interaction command"), "{err}");
    p.commit_batch(batch, &ctx).await.unwrap();
    assert_eq!(link_count(&p).await, before, "the batch staged the addLink");
    assert!(interactions(&lang).await.is_empty(), "the interaction ran");
}

/// Final review P1-1: an interaction knows the classes it writes for, so the
/// mount engine can check that the interaction's language is held by a purpose
/// that claims each of them. The class is named apart from `where_`: a member
/// name with a dot would corrupt a class recovered from the label.
#[test]
fn a_language_interaction_run_names_the_classes_it_writes_for() {
    let command: Command = serde_json::from_value(json!({
        "action": "interact",
        "source": "lang://project",
        "predicate": "update",
        "target": "{}",
    }))
    .unwrap();
    let run = PerspectiveInstance::language_interaction_run(
        &command,
        None,
        Map::new(),
        "Task.profile.title",
        "Task",
    )
    .unwrap();
    assert_eq!(run.classes, vec!["Task".to_string()]);

    let mut groups = BTreeMap::new();
    PerspectiveInstance::group_language_interaction(
        &mut groups,
        &command,
        None,
        Map::new(),
        "Task.title",
        "Task",
    )
    .unwrap();
    PerspectiveInstance::group_language_interaction(
        &mut groups,
        &command,
        None,
        Map::new(),
        "Note.body",
        "Note",
    )
    .unwrap();
    let runs: Vec<interaction_commands::LanguageInteractionRun> = groups
        .into_values()
        .map(interaction_commands::LanguageInteractionGroup::into_run)
        .collect();
    assert_eq!(runs.len(), 1);
    assert_eq!(
        runs[0].classes,
        vec!["Note".to_string(), "Task".to_string()]
    );
}

/// An identical interaction two classes make is one interaction that keeps both
/// classes (the destructor dedup must ignore the class).
#[test]
fn an_identical_interaction_of_two_classes_is_one_interaction() {
    let command: Command = serde_json::from_value(json!({
        "action": "interact", "source": "this", "predicate": "update", "target": "{}",
    }))
    .unwrap();
    let mut a = PerspectiveInstance::language_interaction_run(
        &command,
        Some("l://x"),
        Map::new(),
        "Task.destructor",
        "Task",
    )
    .unwrap();
    let b = PerspectiveInstance::language_interaction_run(
        &command,
        Some("l://x"),
        Map::new(),
        "Note.destructor",
        "Note",
    )
    .unwrap();
    assert!(a.same_interaction(&b));
    a.add_classes(&b);
    assert_eq!(a.classes, vec!["Note".to_string(), "Task".to_string()]);
}

/// Final review P1-1: a shape's call goes only to a language a purpose in
/// force holds. Registered by hand with no purpose, the call is refused
/// before the language sees it.
#[tokio::test]
async fn a_call_on_a_language_no_purpose_holds_is_refused() {
    let lang = load_mount_test_language().await;
    interact(&format!("{lang}://project"), "reset", json!({}))
        .await
        .unwrap();
    let (mut p, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.register_shape_json(&thing_shape(&lang).await, &ctx)
        .await
        .unwrap();
    let error = p
        .create_subject_raw(
            class("MountThing"),
            "ignored".to_string(),
            Some(json!({"title": "a"})),
            None,
            &ctx,
        )
        .await
        .unwrap_err()
        .to_string();
    assert!(error.contains(&lang), "{error}");
    assert!(error.contains("no purpose in force"), "{error}");
    assert!(
        interactions(&lang).await.is_empty(),
        "the language was called"
    );
}

/// Final review P1-1: a purpose holds the language but does not claim
/// the class being written: the call is refused.
#[tokio::test]
async fn a_call_for_a_class_its_purpose_does_not_claim_is_refused() {
    let lang = load_mount_test_language().await;
    interact(&format!("{lang}://project"), "reset", json!({}))
        .await
        .unwrap();
    let (mut p, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.register_shape_json(&thing_shape(&lang).await, &ctx)
        .await
        .unwrap();
    p.hold_purpose("tasks", &lang, vec!["mounttest://Other".to_string()])
        .await;
    let error = p
        .create_subject_raw(
            class("MountThing"),
            "ignored".to_string(),
            Some(json!({"title": "a"})),
            None,
            &ctx,
        )
        .await
        .unwrap_err()
        .to_string();
    assert!(error.contains("mounttest://MountThing"), "{error}");
    assert!(error.contains("does not claim"), "{error}");
    assert!(
        interactions(&lang).await.is_empty(),
        "the language was called"
    );
}

/// One language may be held by two purposes. A call
/// is allowed when any purpose holding its language claims the class, not
/// only the first one found.
#[tokio::test]
async fn a_call_is_allowed_when_any_purpose_holding_its_language_claims_the_class() {
    let lang = load_mount_test_language().await;
    interact(&format!("{lang}://project"), "reset", json!({}))
        .await
        .unwrap();
    let (mut p, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.register_shape_json(&thing_shape(&lang).await, &ctx)
        .await
        .unwrap();
    // `a-tasks` sorts before `b-things`: a first-match lookup sees it first.
    p.hold_purpose("a-tasks", &lang, vec!["mounttest://Other".to_string()])
        .await;
    p.hold_purpose(
        "b-things",
        &lang,
        vec!["mounttest://MountThing".to_string()],
    )
    .await;
    p.create_subject_raw(
        class("MountThing"),
        "ignored".to_string(),
        Some(json!({"title": "a"})),
        None,
        &ctx,
    )
    .await
    .unwrap();
    assert!(
        !interactions(&lang).await.is_empty(),
        "the language was not called"
    );
}

/// A property's `name` may contain a dot. The run must name the class the
/// write names, not `where_` cut at its last dot: recovered that way the
/// class would be `MountThing.profile`, and the mount authorisation would
/// refuse a write its purpose does allow.
#[tokio::test]
async fn a_dotted_property_name_writes_for_its_own_class() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&thing_shape(&lang).await).unwrap();
    let update = shape["properties"][1]["setter"].clone();
    shape["properties"].as_array_mut().unwrap().push(json!({
        "path": "mounttest://profile.title",
        "name": "profile.title",
        "max_count": 1,
        "writable": true,
        "setter": update,
    }));
    let (mut p, ctx) = mounted("MountThing", shape.to_string()).await;
    let base = created_thing(&lang, &ctx, &mut p).await;

    p.update_subject_raw(
        class("MountThing"),
        base,
        json!({"profile.title": "dotted"}),
        None,
        &ctx,
    )
    .await
    .unwrap();

    let served = interactions(&lang).await;
    let updates: Vec<&Value> = served.iter().filter(|c| c["name"] == "update").collect();
    assert_eq!(updates.len(), 1, "the update never ran: {served:?}");
    assert_eq!(updates[0]["params"], json!({"profile.title": "dotted"}));
}

/// An abstract write is refused for an unheld call
/// source before any link value resolves, so no expression is created.
#[tokio::test]
async fn an_abstract_write_refuses_an_unheld_call_before_resolving_link_values() {
    let lang = load_mount_test_language().await;
    let resolver = load_counting_resolve_language().await;
    let thing: Value = serde_json::from_str(&thing_shape(&lang).await).unwrap();
    // `ns://Linked` writes `TextContent.text` as a link, through a resolve
    // language; MountThing's `title` answers to it with a call.
    let linked = json!({
        "target_class": "ns://Linked",
        "properties": [
            {"path": "rdf://type", "name": "type", "has_value": "ns://Linked",
             "min_count": 1, "max_count": 1},
            {"path": "ns://text", "name": "text", "max_count": 1, "writable": true,
             "alias": {"TextContent": "text"}, "resolve_language": resolver,
             "setter": [{"action": "setSingleTarget", "source": "this", "predicate": "ns://text", "target": "value"}]}
        ]
    });
    let (mut p, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.register_shape_json(&thing.to_string(), &ctx)
        .await
        .unwrap();
    p.register_shape_json(&linked.to_string(), &ctx)
        .await
        .unwrap();
    // No purpose holds `lang`.
    let base = format!("{lang}://t1");
    // Each class's own type predicate: the mounted shape names the full RDF one.
    for (predicate, target) in [
        (
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            "mounttest://MountThing",
        ),
        ("rdf://type", "ns://Linked"),
    ] {
        p.add_link(
            Link {
                source: base.clone(),
                predicate: Some(predicate.to_string()),
                target: target.to_string(),
            },
            LinkStatus::Local,
            None,
            &ctx,
        )
        .await
        .unwrap();
    }

    let err = p
        .update_subject_raw(
            class("ad4m://TextContent"),
            base,
            json!({"text": "some value"}),
            None,
            &ctx,
        )
        .await
        .unwrap_err()
        .to_string();
    assert!(err.contains("no purpose in force"), "{err}");
    let resolved = interact(&format!("{resolver}://project"), "count", json!({}))
        .await
        .unwrap();
    assert_eq!(
        resolved,
        json!(0),
        "the refused write resolved a link value"
    );
}

/// `mounted` without holding any purpose: every interact source the shape
/// names is unheld, so each of its interactions must be refused.
async fn mounted_unheld(class_name: &str, shape: String) -> (PerspectiveInstance, AgentContext) {
    let (mut p, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let target: Value = serde_json::from_str(&shape).unwrap();
    assert!(
        target["target_class"]
            .as_str()
            .unwrap()
            .ends_with(&format!("/{class_name}")),
        "{class_name} is not the target class name"
    );
    p.register_shape_json(&shape, &ctx).await.unwrap();
    (p, ctx)
}

/// The counting resolver's `expressionCreate` invocations so far.
async fn resolved_count(resolver: &str) -> Value {
    interact(&format!("{resolver}://project"), "count", json!({}))
        .await
        .unwrap()
}

/// `thing_shape` with a plain-link constructor: a create then reaches the
/// setter path instead of `create_through_language_interaction`.
async fn link_constructed_shape(lang: &str) -> Value {
    let mut shape: Value = serde_json::from_str(&thing_shape(lang).await).unwrap();
    shape["constructor_actions"] = json!([{
        "action": "addLink",
        "source": "this",
        "predicate": "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
        "target": "mounttest://MountThing"
    }]);
    shape
}

/// A concrete create's setter interactions are refused before any link
/// value resolves: an unheld call must not leave behind expressions a
/// custom resolve language created (they cannot be rolled back).
#[tokio::test]
async fn a_create_refuses_an_unheld_setter_call_before_resolving_link_values() {
    let lang = load_mount_test_language().await;
    let resolver = load_counting_resolve_language().await;
    let mut shape = link_constructed_shape(&lang).await;
    // `title` interacts on a static record address; `done` resolves through
    // the counting language.
    shape["properties"][1]["setter"] = json!([{
        "action": "interact",
        "source": format!("{lang}://t1"),
        "predicate": "update",
        "target": "{}"
    }]);
    shape["properties"][2]["setter"] = json!([{
        "action": "setSingleTarget",
        "source": "this",
        "predicate": "mounttest://done",
        "target": "value"
    }]);
    shape["properties"][2]["resolve_language"] = json!(resolver);
    let (mut p, ctx) = mounted_unheld("MountThing", shape.to_string()).await;

    let err = p
        .create_subject_raw(
            class("MountThing"),
            "ignored".to_string(),
            Some(json!({"title": "a", "done": true})),
            None,
            &ctx,
        )
        .await
        .unwrap_err()
        .to_string();
    assert!(err.contains("no purpose in force"), "{err}");
    assert_eq!(
        resolved_count(&resolver).await,
        json!(0),
        "the refused create resolved a link value"
    );
}

/// The same refusal before a create's collection adders: an unheld call
/// must not let `create_subject_raw` resolve the create's scalar values.
#[tokio::test]
async fn a_create_refuses_an_unheld_adder_call_before_resolving_link_values() {
    let lang = load_mount_test_language().await;
    let resolver = load_counting_resolve_language().await;
    let mut shape = link_constructed_shape(&lang).await;
    shape["properties"][2]["setter"] = json!([{
        "action": "setSingleTarget",
        "source": "this",
        "predicate": "mounttest://done",
        "target": "value"
    }]);
    shape["properties"][2]["resolve_language"] = json!(resolver);
    shape["properties"][4]["adder"] = json!([{
        "action": "interact",
        "source": format!("{lang}://t1"),
        "predicate": "update",
        "target": "{}"
    }]);
    let (mut p, _ctx) = mounted_unheld("MountThing", shape.to_string()).await;

    let mut properties = Map::new();
    properties.insert("done".to_string(), json!(true));
    properties.insert("children".to_string(), json!([format!("{lang}://k1")]));
    let err = crate::perspectives::instances::create(
        &mut p,
        &AgentContext::main_agent(),
        crate::perspectives::instances::InstanceCreate {
            class_name: "MountThing".into(),
            properties: Some(properties),
            ..Default::default()
        },
    )
    .await
    .unwrap_err();
    let crate::perspectives::instances::InstanceError::Failed { error, .. } = err else {
        panic!("expected a store failure: {err:?}");
    };
    assert!(error.to_string().contains("no purpose in force"), "{error}");
    assert_eq!(
        resolved_count(&resolver).await,
        json!(0),
        "the refused create resolved a link value"
    );
}

/// A mixed update (`set` scalars beside collection interactions): the
/// collections are authorized before the scalar setters resolve, so an
/// unheld call leaves no resolver expression behind.
#[tokio::test]
async fn an_update_refuses_an_unheld_adder_call_before_resolving_link_values() {
    let lang = load_mount_test_language().await;
    let resolver = load_counting_resolve_language().await;
    let mut shape = link_constructed_shape(&lang).await;
    shape["properties"][2]["setter"] = json!([{
        "action": "setSingleTarget",
        "source": "this",
        "predicate": "mounttest://done",
        "target": "value"
    }]);
    shape["properties"][2]["resolve_language"] = json!(resolver);
    shape["properties"][4]["adder"] = json!([{
        "action": "interact",
        "source": format!("{lang}://t1"),
        "predicate": "update",
        "target": "{}"
    }]);
    let (mut p, ctx) = mounted_unheld("MountThing", shape.to_string()).await;
    // The instance the update names, created through the plain-link
    // constructor: no interaction ran for it.
    let base = "test://thing1".to_string();
    p.create_subject_raw(class("MountThing"), base.clone(), None, None, &ctx)
        .await
        .unwrap();

    let failure = match crate::perspectives::instances::mutate(
        &mut p,
        &ctx,
        serde_json::from_value(json!([
            {"op":"update","class":"MountThing","id":base,
             "set":{"done":true},"add":{"children":[format!("{lang}://k1")]}}
        ]))
        .unwrap(),
        None,
    )
    .await
    {
        Err(failure) => failure,
        Ok(_) => panic!("an unheld call updated the instance"),
    };
    let crate::perspectives::instances::InstanceError::Failed { error, .. } = failure.error else {
        panic!("expected a store failure: {failure:?}");
    };
    assert!(error.to_string().contains("no purpose in force"), "{error}");
    assert_eq!(
        resolved_count(&resolver).await,
        json!(0),
        "the refused update resolved a link value"
    );
}

/// An update that names an interaction-backed collection with no members runs
/// no interaction, so a caller's batch admits it: the admission check waits for
/// the grouped runs. A non-empty add in the same batch is still refused.
#[tokio::test]
async fn a_caller_batch_admits_a_scalar_set_beside_empty_interaction_collections() {
    let lang = load_mount_test_language().await;
    let mut shape = link_constructed_shape(&lang).await;
    shape["properties"][2]["setter"] = json!([{
        "action": "setSingleTarget",
        "source": "this",
        "predicate": "mounttest://done",
        "target": "value"
    }]);
    shape["properties"][4]["adder"] = json!([{
        "action": "interact",
        "source": format!("{lang}://t1"),
        "predicate": "update",
        "target": "{}"
    }]);
    shape["properties"][4]["remover"] = shape["properties"][4]["adder"].clone();
    let (mut p, ctx) = mounted("MountThing", shape.to_string()).await;
    // The instance the update names, created through the plain-link
    // constructor: no interaction ran for it.
    let base = "test://thing1".to_string();
    p.create_subject_raw(class("MountThing"), base.clone(), None, None, &ctx)
        .await
        .unwrap();

    let batch = p.create_batch().await;
    crate::perspectives::instances::mutate(
        &mut p,
        &ctx,
        serde_json::from_value(json!([
            {"op":"update","class":"MountThing","id":base,
             "set":{"done":true},"add":{"children":[]}},
            {"op":"update","class":"MountThing","id":base,
             "set":{"done":false},"remove":{"children":[]}}
        ]))
        .unwrap(),
        Some(batch.clone()),
    )
    .await
    .unwrap();

    let failure = match crate::perspectives::instances::mutate(
        &mut p,
        &ctx,
        serde_json::from_value(json!([
            {"op":"update","class":"MountThing","id":base,
             "add":{"children":[format!("{lang}://k1")]}}
        ]))
        .unwrap(),
        Some(batch.clone()),
    )
    .await
    {
        Err(failure) => failure,
        Ok(_) => panic!("a batched interaction ran"),
    };
    let crate::perspectives::instances::InstanceError::Failed { error, .. } = failure.error else {
        panic!("expected a store failure: {failure:?}");
    };
    assert!(
        error.to_string().contains("cannot run inside a batch"),
        "{error}"
    );
    p.discard_batch(&batch).await;
}
