//! A relation's declared `polymorphic` is carried in its SHACL shape, so the
//! executor applies it as the default of an include at every depth, and an
//! untyped include without `polymorphic` is refused whatever the data holds.

use super::*;
use crate::perspectives::model_query::shape::parse_shape_from_json;
use crate::perspectives::model_query::test_helpers::StaticShapeResolver;
use crate::perspectives::sparql_store::SparqlStore;
use crate::types::{LinkExpression, LinkStatus};
use serde_json::{json, Value};
use std::sync::Arc;

/// Signed for real: the classifier counts only verified links.
fn make_link(source: &str, predicate: &str, target: &str, ts: &str) -> LinkExpression {
    crate::perspectives::model_query::test_helpers::signed_link(source, predicate, target, ts)
}

/// A query by the agent that owns every private link of the fixture.
async fn fixture_query(
    store: &SparqlStore,
    shape: &ModelShape,
    query: &ModelQueryInput,
    resolver: &dyn super::types::ShapeResolver,
) -> Result<ModelQueryResult, deno_core::anyhow::Error> {
    crate::perspectives::model_query::test_helpers::read_fixture(
        &store.as_sole_private_owner(),
        shape,
        query,
        resolver,
    )
    .await
}

/// `Placement.node` and `TaskBlock.extractedFrom` are untyped; `node_poly` and
/// `extracted_poly` say whether each declares `polymorphic`.
fn shapes(node_poly: bool, extracted_poly: bool) -> (StaticShapeResolver, Arc<ModelShape>) {
    let (resolver, placement) = StaticShapeResolver::from_json(
        "Placement",
        &format!(
            r#"{{"className":"Placement","properties":{{
                 "flag":{{"predicate":"we://flag","required":true,"flag":true,"initial":"we://placement"}}
               }},"relations":{{
                 "node":{{"predicate":"we://placed_node","kind":"hasOne","maxCount":1,"targetClassName":"","polymorphic":{node_poly}}}
               }}}}"#
        ),
    )
    .unwrap();
    resolver.register(
        "TaskBlock",
        parse_shape_from_json(
            &format!(
                r#"{{"className":"TaskBlock","properties":{{
                     "flag":{{"predicate":"we://flag","required":true,"flag":true,"initial":"we://task_block"}}
                   }},"relations":{{
                     "extractedFrom":{{"predicate":"we://extracted","kind":"belongsToOne","direction":"reverse","targetClassName":"","polymorphic":{extracted_poly}}}
                   }}}}"#
            ),
            "TaskBlock",
        )
        .unwrap(),
    );
    resolver.register(
        "CollectionBlock",
        parse_shape_from_json(
            r#"{"className":"CollectionBlock","properties":{
                 "flag":{"predicate":"we://flag","required":true,"flag":true,"initial":"we://collection_block"}
               },"relations":{}}"#,
            "CollectionBlock",
        )
        .unwrap(),
    );
    resolver.register(
        "EdgeRoute",
        parse_shape_from_json(
            r#"{"className":"EdgeRoute","properties":{
                 "flag":{"predicate":"we://flag","required":true,"flag":true,"initial":"we://edge_route"}
               },"relations":{}}"#,
            "EdgeRoute",
        )
        .unwrap(),
    );
    (resolver, placement)
}

/// One placement of a task; `extracted` says whether a collection was extracted
/// from the task.
fn world(extracted: bool) -> SparqlStore {
    let store = SparqlStore::new(None).unwrap();
    for uri in [
        "we://models/Placement",
        "we://models/TaskBlock",
        "we://models/CollectionBlock",
        "we://models/EdgeRoute",
    ] {
        store
            .add_link(&make_link(
                uri,
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
                "ad4m://SubjectClass",
                "1",
            ))
            .unwrap();
    }
    for (s, p, t) in [
        ("we://p/1", "we://flag", "we://placement"),
        ("we://p/1", "we://placed_node", "we://task/1"),
        ("we://task/1", "we://flag", "we://task_block"),
    ] {
        store.add_link(&make_link(s, p, t, "2")).unwrap();
    }
    if extracted {
        store
            .add_link(&make_link(
                "we://c/1",
                "we://flag",
                "we://collection_block",
                "3",
            ))
            .unwrap();
        store
            .add_link(&make_link("we://c/1", "we://extracted", "we://task/1", "3"))
            .unwrap();
    }
    store
}

fn q(v: Value) -> ModelQueryInput {
    serde_json::from_value(v).unwrap()
}

fn node(result: &ModelQueryResult) -> &Value {
    &result.instances[0]["node"]
}

fn assert_collection(task: &Value) {
    let from = &task["extractedFrom"];
    assert_eq!(from["id"], "we://c/1", "extractedFrom hydrated: {task}");
    assert_eq!(from["__subjectClass"], "we://models/CollectionBlock");
}

#[tokio::test]
async fn declared_polymorphic_applies_below_a_polymorphic_include() {
    let (resolver, placement) = shapes(true, true);
    let store = world(true);
    let query = q(json!({ "include": { "node": { "polymorphic": true,
        "include": { "extractedFrom": true } } } }));
    let result = fixture_query(&store, placement.as_ref(), &query, &resolver)
        .await
        .unwrap();
    assert_collection(node(&result));
}

#[tokio::test]
async fn declared_polymorphic_applies_to_the_include_itself() {
    let (resolver, placement) = shapes(true, true);
    let store = world(true);
    let query = q(json!({ "include": { "node": { "include": { "extractedFrom": true } } } }));
    let result = fixture_query(&store, placement.as_ref(), &query, &resolver)
        .await
        .unwrap();
    assert_collection(node(&result));
}

#[tokio::test]
async fn declared_polymorphic_applies_through_a_union() {
    for node_wire in [
        json!({ "polymorphic": true, "include": { "extractedFrom": true } }),
        json!({ "include": { "extractedFrom": true } }),
    ] {
        let (resolver, _) = shapes(true, true);
        let store = world(true);
        let query = q(json!({ "include": { "node": node_wire } }));
        let classes = vec!["Placement".to_string(), "EdgeRoute".to_string()];
        let result = crate::perspectives::model_query::test_helpers::read_union_fixture(
            &store,
            &classes,
            &query,
            &resolver,
            &Default::default(),
        )
        .await
        .unwrap();
        let row = result
            .instances
            .iter()
            .find(|r| r["id"] == "we://p/1")
            .unwrap();
        assert_collection(&row["node"]);
    }
}

#[tokio::test]
async fn untyped_include_is_refused_with_or_without_data() {
    for extracted in [true, false] {
        let (resolver, placement) = shapes(true, false);
        let store = world(extracted);
        let query = q(json!({ "include": { "node": { "polymorphic": true,
            "include": { "extractedFrom": true } } } }));
        let err = fixture_query(&store, placement.as_ref(), &query, &resolver)
            .await
            .expect_err("untyped, not polymorphic: refused");
        let msg = err.to_string();
        assert!(
            msg.contains("extractedFrom") && msg.contains("polymorphic"),
            "{msg}"
        );
    }
}

#[tokio::test]
async fn untyped_include_is_refused_without_targets_directly() {
    // No placement links at all: the relation holds no targets.
    let (resolver, placement) = shapes(false, false);
    let store = SparqlStore::new(None).unwrap();
    store
        .add_link(&make_link("we://p/9", "we://flag", "we://placement", "2"))
        .unwrap();
    let query = q(json!({ "include": { "node": true } }));
    let err = fixture_query(&store, placement.as_ref(), &query, &resolver)
        .await
        .expect_err("refused on an empty relation too");
    assert!(err.to_string().contains("polymorphic"), "{err}");
}

#[tokio::test]
async fn explicit_false_beats_the_declared_default() {
    let (resolver, placement) = shapes(true, true);
    let store = world(true);
    let query = q(json!({ "include": { "node": { "polymorphic": false } } }));
    let err = fixture_query(&store, placement.as_ref(), &query, &resolver)
        .await
        .expect_err("explicit false wins");
    assert!(err.to_string().contains("polymorphic"), "{err}");
}

#[tokio::test]
async fn declared_polymorphic_refuses_limit_without_the_caller_writing_it() {
    let (resolver, placement) = shapes(true, true);
    let store = world(true);
    let query = q(json!({ "include": { "node": { "limit": 1 } } }));
    let err = fixture_query(&store, placement.as_ref(), &query, &resolver)
        .await
        .expect_err("limit on a polymorphic include");
    assert!(err.to_string().contains("limit"), "{err}");
}

#[test]
fn shape_relation_reads_declared_polymorphic() {
    let (_, placement) = shapes(true, false);
    assert!(placement.include_relations[0].polymorphic);
    let (_, placement) = shapes(false, false);
    assert!(!placement.include_relations[0].polymorphic);
}

/// `Holder.items` is untyped and declared polymorphic; `Shelf.holder` is typed,
/// so `Shelf → holder → items` reaches the polymorphic include one level down.
/// `Special` requires everything `Base` does and a `we://kind` flag, so a target
/// carrying both ranks `Special` first.
fn status_shapes() -> (StaticShapeResolver, Arc<ModelShape>, Arc<ModelShape>) {
    let (resolver, holder) = StaticShapeResolver::from_json(
        "Holder",
        r#"{"className":"Holder","properties":{
             "flag":{"predicate":"we://flag","required":true,"flag":true,"initial":"we://holder"}
           },"relations":{
             "items":{"predicate":"we://holds","kind":"hasMany","targetClassName":"","polymorphic":true}
           }}"#,
    )
    .unwrap();
    for (name, json) in [
        (
            "Shelf",
            r#"{"className":"Shelf","properties":{
                 "flag":{"predicate":"we://flag","required":true,"flag":true,"initial":"we://shelf"}
               },"relations":{
                 "holder":{"predicate":"we://on","kind":"hasOne","maxCount":1,"targetClassName":"Holder"}
               }}"#,
        ),
        (
            "Base",
            r#"{"className":"Base","properties":{
                 "flag":{"predicate":"we://flag","required":true,"flag":true,"initial":"we://base"}
               },"relations":{}}"#,
        ),
        (
            "Special",
            r#"{"className":"Special","properties":{
                 "flag":{"predicate":"we://flag","required":true,"flag":true,"initial":"we://base"},
                 "kind":{"predicate":"we://kind","required":true,"flag":true,"initial":"we://special"}
               },"relations":{}}"#,
        ),
    ] {
        resolver.register(name, parse_shape_from_json(json, name).unwrap());
    }
    let shelf = super::types::ShapeResolver::get_shape(&resolver, "Shelf").unwrap();
    (resolver, holder, shelf)
}

/// Shelf `s/1` holds holder `h/1`, which holds three targets, each `Base`
/// through a signed Shared link. `t/1` is `Special` only through a Local
/// `we://kind` link, `t/2` through a Shared one, `t/3` through a Shared one
/// whose signature does not verify.
fn status_world() -> SparqlStore {
    use super::link_status_tests::ls_link;
    let signer = crate::agent::signatures::TestSigner::generate();
    let store = SparqlStore::new(None).unwrap();
    let shared = |s: &str, p: &str, t: &str| ls_link(&signer, s, p, t, 1, LinkStatus::Shared);
    let mut links: Vec<LinkExpression> = ["Holder", "Shelf", "Base", "Special"]
        .iter()
        .map(|c| {
            shared(
                &format!("we://models/{c}"),
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
                "ad4m://SubjectClass",
            )
        })
        .collect();
    links.extend([
        shared("we://s/1", "we://flag", "we://shelf"),
        shared("we://s/1", "we://on", "we://h/1"),
        shared("we://h/1", "we://flag", "we://holder"),
        shared("we://h/1", "we://holds", "we://t/1"),
        shared("we://h/1", "we://holds", "we://t/2"),
        shared("we://h/1", "we://holds", "we://t/3"),
        shared("we://t/1", "we://flag", "we://base"),
        shared("we://t/2", "we://flag", "we://base"),
        shared("we://t/3", "we://flag", "we://base"),
        ls_link(
            &signer,
            "we://t/1",
            "we://kind",
            "we://special",
            2,
            LinkStatus::Local,
        ),
        shared("we://t/2", "we://kind", "we://special"),
    ]);
    let mut forged = shared("we://t/3", "we://kind", "we://signed-something-else");
    forged.data.target = "we://special".to_string();
    assert!(!forged.compute_proof_valid(), "the fixture must not verify");
    links.push(forged);
    for l in links {
        store.add_link(&l).unwrap();
    }
    store
}

/// `(id, __subjectClass)` of each item, by id: the three links share a
/// timestamp, so their order is not what is under test.
fn item_classes(items: &Value) -> Vec<(String, String)> {
    let mut out: Vec<(String, String)> = items
        .as_array()
        .unwrap_or_else(|| panic!("items is a list: {items}"))
        .iter()
        .map(|i| {
            (
                i["id"].as_str().unwrap_or_default().to_string(),
                i["__subjectClass"].as_str().unwrap_or_default().to_string(),
            )
        })
        .collect();
    out.sort();
    out
}

/// `(id, class)` pairs, each class by its target class IRI: `__subjectClass`
/// on a polymorphic row is the IRI.
fn pairs(v: &[(&str, &str)]) -> Vec<(String, String)> {
    v.iter()
        .map(|(a, b)| (a.to_string(), format!("we://models/{b}")))
        .collect()
}

/// What the Shared, verified-only read of `status_world` supports: `t/1` and
/// `t/3` are `Special` only through a link that read does not admit.
fn shared_reading() -> Vec<(String, String)> {
    pairs(&[
        ("we://t/1", "Base"),
        ("we://t/2", "Special"),
        ("we://t/3", "Base"),
    ])
}

/// A target classified as a more specific class through a link the read does
/// not admit (Local under `linkStatus: SHARED`, or unverified) is not
/// dropped: its group query does not return it, so
/// it is read as the next class it conforms to, the one the admitted links
/// support.
#[tokio::test]
async fn polymorphic_target_typed_only_by_an_unadmitted_link_falls_back() {
    let (resolver, holder, _) = status_shapes();
    let store = status_world();
    let query = q(json!({ "linkStatus": "SHARED", "include": { "items": true } }));
    let result = crate::perspectives::model_query::test_helpers::read_fixture(
        &store.as_sole_private_owner(),
        holder.as_ref(),
        &query,
        &resolver,
    )
    .await
    .unwrap();
    assert_eq!(
        item_classes(&result.instances[0]["items"]),
        shared_reading(),
        "{:?}",
        result.instances
    );
}

/// The same one include down, where the declared polymorphic applies.
#[tokio::test]
async fn nested_polymorphic_target_typed_only_by_an_unadmitted_link_falls_back() {
    let (resolver, _, shelf) = status_shapes();
    let store = status_world();
    let query = q(json!({ "linkStatus": "SHARED",
        "include": { "holder": { "include": { "items": true } } } }));
    let result = crate::perspectives::model_query::test_helpers::read_fixture(
        &store.as_sole_private_owner(),
        shelf.as_ref(),
        &query,
        &resolver,
    )
    .await
    .unwrap();
    assert_eq!(
        item_classes(&result.instances[0]["holder"]["items"]),
        shared_reading(),
        "{:?}",
        result.instances
    );
}

/// The read that admits every link still reads each target as its most
/// specific class.
#[tokio::test]
async fn polymorphic_target_admitted_by_the_read_keeps_its_specific_class() {
    let (resolver, holder, shelf) = status_shapes();
    let store = status_world();
    let expected = pairs(&[
        ("we://t/1", "Special"),
        ("we://t/2", "Special"),
        // t/3's `Special` link does not verify, so it is not admitted and t/3
        // stays `Base`.
        ("we://t/3", "Base"),
    ]);

    let top = q(json!({ "include": { "items": true } }));
    let result = crate::perspectives::model_query::test_helpers::read_fixture(
        &store.as_sole_private_owner(),
        holder.as_ref(),
        &top,
        &resolver,
    )
    .await
    .unwrap();
    assert_eq!(item_classes(&result.instances[0]["items"]), expected);

    let nested = q(json!({ "include": { "holder": { "include": { "items": true } } } }));
    let result = crate::perspectives::model_query::test_helpers::read_fixture(
        &store.as_sole_private_owner(),
        shelf.as_ref(),
        &nested,
        &resolver,
    )
    .await
    .unwrap();
    assert_eq!(
        item_classes(&result.instances[0]["holder"]["items"]),
        expected
    );
}

/// A `linkStatus: local` read with a polymorphic include. The classes are registered in
/// Shared links, which a `local` read's own dataset leaves out; a `Local` abstract marker on
/// `NoteBlock` does not make the schema's class abstract; and `n/1` is a `NoteBlock` by a
/// Shared flag and a Local required `body`, so its membership counts both statuses while its
/// value is the Local one.
#[tokio::test]
async fn a_local_polymorphic_include_classifies_by_the_shared_schema() {
    let (resolver, placement) = shapes(true, true);
    resolver.register(
        "NoteBlock",
        parse_shape_from_json(
            r#"{"className":"NoteBlock","properties":{
                 "flag":{"predicate":"we://flag","required":true,"flag":true,"initial":"we://note_block"},
                 "body":{"predicate":"we://body","required":true}
               },"relations":{}}"#,
            "NoteBlock",
        )
        .unwrap(),
    );
    let store = world(false);
    for (s, p, t) in [
        (
            "we://models/NoteBlock",
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            "ad4m://SubjectClass",
        ),
        ("we://n/1", "we://flag", "we://note_block"),
    ] {
        store.add_link(&make_link(s, p, t, "3")).unwrap();
    }
    let signer = crate::agent::signatures::TestSigner::generate();
    for (s, p, t) in [
        ("we://p/1", "we://flag", "we://placement"),
        ("we://p/1", "we://placed_node", "we://task/1"),
        ("we://task/1", "we://flag", "we://task_block"),
        ("we://p/2", "we://flag", "we://placement"),
        ("we://p/2", "we://placed_node", "we://n/1"),
        ("we://n/1", "we://body", "literal:string:local"),
        ("we://models/NoteBlock", "ad4m://shape", "we://shape/note"),
        (
            "we://shape/note",
            crate::perspectives::shacl_parser::ABSTRACT_PREDICATE,
            "literal:boolean:true",
        ),
    ] {
        let mut link =
            crate::perspectives::model_query::test_helpers::signed_link_by(&signer, s, p, t, "4");
        link.status = Some(LinkStatus::Local);
        store.add_link(&link).unwrap();
    }
    let query = q(json!({ "linkStatus": "LOCAL", "include": { "node": { "polymorphic": true } } }));
    let result = fixture_query(&store, placement.as_ref(), &query, &resolver)
        .await
        .unwrap();
    let node_of = |id: &str| {
        result
            .instances
            .iter()
            .find(|r| r["id"] == id)
            .unwrap_or_else(|| panic!("{id} returned: {:?}", result.instances))["node"]
            .clone()
    };
    let task = node_of("we://p/1");
    assert_eq!(task["id"], "we://task/1", "{task}");
    assert_eq!(task["__subjectClass"], "we://models/TaskBlock");
    let note = node_of("we://p/2");
    assert_eq!(note["id"], "we://n/1", "{note}");
    assert_eq!(note["__subjectClass"], "we://models/NoteBlock");
    assert_eq!(note["body"], "local", "{note}");
}

/// A `local` polymorphic include needs `Local` evidence of the class: a `Local` link with the
/// class's flag predicate but another value is no such evidence, even though the `Shared`
/// links prove the class.
#[tokio::test]
async fn a_local_polymorphic_include_needs_the_flag_value_in_the_local_evidence() {
    let (resolver, placement) = shapes(true, true);
    resolver.register(
        "NoteBlock",
        parse_shape_from_json(
            r#"{"className":"NoteBlock","properties":{
                 "flag":{"predicate":"we://flag","required":true,"flag":true,"initial":"we://note_block"}
               },"relations":{}}"#,
            "NoteBlock",
        )
        .unwrap(),
    );
    let store = world(false);
    for (s, p, t) in [
        (
            "we://models/NoteBlock",
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            "ad4m://SubjectClass",
        ),
        ("we://n/1", "we://flag", "we://note_block"),
    ] {
        store.add_link(&make_link(s, p, t, "3")).unwrap();
    }
    let signer = crate::agent::signatures::TestSigner::generate();
    for (s, p, t) in [
        ("we://p/2", "we://flag", "we://placement"),
        ("we://p/2", "we://placed_node", "we://n/1"),
        ("we://n/1", "we://flag", "we://other_block"),
    ] {
        let mut link =
            crate::perspectives::model_query::test_helpers::signed_link_by(&signer, s, p, t, "4");
        link.status = Some(LinkStatus::Local);
        store.add_link(&link).unwrap();
    }
    let query = q(json!({ "linkStatus": "LOCAL", "include": { "node": { "polymorphic": true } } }));
    let result = fixture_query(&store, placement.as_ref(), &query, &resolver)
        .await
        .unwrap();
    let placed = result
        .instances
        .iter()
        .find(|r| r["id"] == "we://p/2")
        .unwrap_or_else(|| panic!("we://p/2 returned: {:?}", result.instances));
    assert_ne!(
        placed["node"]["__subjectClass"], "we://models/NoteBlock",
        "{placed}"
    );
}

/// A default polymorphic include classifies by the admitted shared schema, as shapes load: a
/// reader's `Local` abstract marker on a shared class's shape does not drop the class.
#[tokio::test]
async fn a_readers_local_abstract_marker_does_not_drop_a_shared_class() {
    let (resolver, placement) = shapes(true, true);
    let store = world(false);
    let signer = crate::agent::signatures::TestSigner::generate();
    for (s, p, t) in [
        ("we://models/TaskBlock", "ad4m://shape", "we://shape/task"),
        (
            "we://shape/task",
            crate::perspectives::shacl_parser::ABSTRACT_PREDICATE,
            "literal:boolean:true",
        ),
    ] {
        let mut link =
            crate::perspectives::model_query::test_helpers::signed_link_by(&signer, s, p, t, "4");
        link.status = Some(LinkStatus::Local);
        store.add_link(&link).unwrap();
    }
    let query = q(json!({ "include": { "node": { "polymorphic": true } } }));
    let result = fixture_query(&store, placement.as_ref(), &query, &resolver)
        .await
        .unwrap();
    let placed = result
        .instances
        .iter()
        .find(|r| r["id"] == "we://p/1")
        .unwrap_or_else(|| panic!("we://p/1 returned: {:?}", result.instances));
    assert_eq!(
        placed["node"]["__subjectClass"], "we://models/TaskBlock",
        "{placed}"
    );
}

/// A polymorphic include classifies its targets under the run's stop: a run that has stopped
/// ends there.
#[tokio::test]
async fn polymorphic_classification_runs_under_the_runs_stop() {
    let (resolver, placement) = shapes(true, true);
    let store = world(false);
    let query = q(json!({ "include": { "node": { "polymorphic": true } } }));
    let err = super::read::read_model(
        &crate::perspectives::sparql_store::EvalStop::cancelled(),
        &store.as_sole_private_owner(),
        &[placement],
        &query,
        &resolver,
        None,
        &[],
    )
    .await
    .expect_err("a stopped run classifies nothing");
    assert!(
        crate::perspectives::sparql_store::is_stop_error(&err),
        "{err:#}"
    );
}
