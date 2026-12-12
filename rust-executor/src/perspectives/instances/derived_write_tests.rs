//! A shape holds no write programs: the executor derives every write from what the shape
//! declares about each property.

use super::write::{
    add_to_collection, create, remove, remove_from_collection, update, InstanceAddToCollection,
    InstanceCreate, InstanceRemove, InstanceRemoveFromCollection, InstanceUpdate,
};
use crate::agent::AgentContext;
use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::types::{LinkQuery, LinkStatus};
use serde_json::{json, Map, Value};

/// A flag, a defaulted property, an optional one, a local one, a read-only one and a
/// collection; not one action.
const NOTE_SDNA: &str = r#"{
  "target_class": "ns://Note",
  "properties": [
    {"path":"ns://kind","name":"kind","has_value":"ns://note","min_count":1,"max_count":1,"writable":false},
    {"path":"ns://state","name":"state","datatype":"xsd:string","max_count":1,"default_value":"literal:string:open"},
    {"path":"ns://title","name":"title","datatype":"xsd:string","max_count":1},
    {"path":"ns://seen","name":"seen","datatype":"xsd:string","max_count":1,"local":true},
    {"path":"ns://stamp","name":"stamp","datatype":"xsd:string","max_count":1,"writable":false},
    {"path":"ns://tag","name":"tags","datatype":"xsd:string","collection":true}
  ]
}"#;

async fn links(p: &PerspectiveInstance, source: &str) -> Vec<(String, String, LinkStatus)> {
    let mut links: Vec<_> = p
        .get_links(&LinkQuery {
            source: Some(source.to_string()),
            ..Default::default()
        })
        .await
        .expect("get_links")
        .into_iter()
        .map(|l| {
            let status = l.status.clone().unwrap_or(LinkStatus::Shared);
            (l.data.predicate.unwrap_or_default(), l.data.target, status)
        })
        .collect();
    links.sort_by(|a, b| (&a.0, &a.1).cmp(&(&b.0, &b.1)));
    links
}

fn shared(predicate: &str, target: &str) -> (String, String, LinkStatus) {
    (predicate.into(), target.into(), LinkStatus::Shared)
}

fn values(object: Value) -> Map<String, Value> {
    object.as_object().expect("an object").clone()
}

async fn new_note(p: &mut PerspectiveInstance, ctx: &AgentContext, properties: Value) -> String {
    create(
        p,
        ctx,
        InstanceCreate {
            class_name: "Note".into(),
            properties: Some(values(properties)),
            ..Default::default()
        },
    )
    .await
    .expect("create")
    .base_uri
}

#[tokio::test(flavor = "multi_thread")]
async fn the_writes_of_a_class_are_derived_from_its_shape() {
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[("Note", NOTE_SDNA)]).await;

    // Create writes the flag, the default and the given values, each with its property's status.
    let base = new_note(&mut p, &ctx, json!({ "seen": "yes", "tags": ["a", "b"] })).await;
    assert_eq!(
        links(&p, &base).await,
        vec![
            shared("ns://kind", "ns://note"),
            (
                "ns://seen".into(),
                "literal:string:yes".into(),
                LinkStatus::Local
            ),
            shared("ns://state", "literal:string:open"),
            shared("ns://tag", "literal:string:a"),
            shared("ns://tag", "literal:string:b"),
        ]
    );

    // A given value replaces the default.
    let done = new_note(&mut p, &ctx, json!({ "state": "done" })).await;
    assert_eq!(
        links(&p, &done).await,
        vec![
            shared("ns://kind", "ns://note"),
            shared("ns://state", "literal:string:done"),
        ]
    );

    // Update replaces a value and a collection's members; add and remove change members.
    update(
        &mut p,
        &ctx,
        InstanceUpdate {
            class_name: "Note".into(),
            base_uri: done.clone(),
            properties: values(json!({ "state": "closed", "tags": ["c"] })),
            batch_id: None,
        },
    )
    .await
    .expect("update");
    add_to_collection(
        &mut p,
        &ctx,
        InstanceAddToCollection {
            class_name: "Note".into(),
            base_uri: done.clone(),
            collection: "tags".into(),
            item_uri: "d".into(),
            batch_id: None,
        },
    )
    .await
    .expect("add");
    remove_from_collection(
        &mut p,
        &ctx,
        InstanceRemoveFromCollection {
            class_name: "Note".into(),
            base_uri: done.clone(),
            collection: "tags".into(),
            item_uri: "c".into(),
            batch_id: None,
        },
    )
    .await
    .expect("remove");
    assert_eq!(
        links(&p, &done).await,
        vec![
            shared("ns://kind", "ns://note"),
            shared("ns://state", "literal:string:closed"),
            shared("ns://tag", "literal:string:d"),
        ]
    );

    // A property declared read-only has no write.
    let refused = update(
        &mut p,
        &ctx,
        InstanceUpdate {
            class_name: "Note".into(),
            base_uri: done.clone(),
            properties: values(json!({ "stamp": "x" })),
            batch_id: None,
        },
    )
    .await;
    assert!(refused.is_err(), "{refused:?}");

    // Delete removes every declared link.
    remove(
        &mut p,
        &ctx,
        InstanceRemove {
            class_name: "Note".into(),
            base_uri: done.clone(),
            batch_id: None,
        },
    )
    .await
    .expect("delete");
    assert_eq!(links(&p, &done).await, vec![]);
}

/// A flag and a default are written as the term the shape declares: a literal stays a literal
/// of its datatype, an IRI stays an IRI.
#[tokio::test(flavor = "multi_thread")]
async fn a_literal_flag_and_an_iri_default_keep_their_term() {
    const SDNA: &str = r#"{
      "target_class": "ns://Versioned",
      "properties": [
        {"path":"ns://version","name":"version","has_value":"literal:number:5","min_count":1},
        {"path":"ns://owner","name":"owner","max_count":1,"default_value":"ns://nobody"}
      ]
    }"#;
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[("Versioned", SDNA)]).await;
    let base = create(
        &mut p,
        &ctx,
        InstanceCreate {
            class_name: "Versioned".into(),
            ..Default::default()
        },
    )
    .await
    .expect("create")
    .base_uri;
    assert_eq!(
        links(&p, &base).await,
        vec![
            shared("ns://owner", "ns://nobody"),
            shared("ns://version", "literal:number:5"),
        ]
    );

    // A single-valued relation is replaced by a set, and has no add.
    update(
        &mut p,
        &ctx,
        InstanceUpdate {
            class_name: "Versioned".into(),
            base_uri: base.clone(),
            properties: values(json!({ "owner": "ns://alice" })),
            batch_id: None,
        },
    )
    .await
    .expect("update");
    let added = add_to_collection(
        &mut p,
        &ctx,
        InstanceAddToCollection {
            class_name: "Versioned".into(),
            base_uri: base.clone(),
            collection: "owner".into(),
            item_uri: "ns://bob".into(),
            batch_id: None,
        },
    )
    .await;
    assert!(added.is_err(), "{added:?}");
    assert_eq!(
        links(&p, &base).await,
        vec![
            shared("ns://owner", "ns://alice"),
            shared("ns://version", "literal:number:5"),
        ]
    );
}

/// A shape that brings a link write program is refused and registers nothing.
#[tokio::test(flavor = "multi_thread")]
async fn a_shape_with_a_link_write_program_is_refused() {
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    for programmed in [
        r#"{"target_class":"ns://A","properties":[],
            "constructor_actions":[{"action":"addLink","source":"this","predicate":"ns://p","target":"ns://t"}]}"#,
        r#"{"target_class":"ns://A","properties":[
            {"path":"ns://p","name":"p",
             "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://p","target":"value"}]}]}"#,
    ] {
        let refused = p.register_shape_json(programmed, &ctx).await;
        assert!(refused.is_err(), "{programmed}");
    }
    assert!(p.get_shape("ns://A").is_err());
}
