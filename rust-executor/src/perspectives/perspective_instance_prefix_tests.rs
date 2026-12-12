//! The prefix table (`types::prefixes`) at the write and read entry points of a perspective.

use super::*;
use crate::agent::{create_signed_link, AgentContext, AgentService};
use crate::db::Ad4mDb;
use crate::test_utils::setup_wallet;
use serde_json::{json, Value};

const RDF_TYPE: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type";
const SH: &str = "http://www.w3.org/ns/shacl#";

fn perspective() -> PerspectiveInstance {
    setup_wallet();
    Ad4mDb::init_global_instance(":memory:").unwrap();
    AgentService::init_global_test_instance();
    PerspectiveInstance::new(
        PerspectiveHandle {
            uuid: Uuid::new_v4().to_string(),
            name: Some("prefixes".to_string()),
            shared_url: None,
            neighbourhood: None,
            state: PerspectiveState::Private,
            owners: None,
        },
        None,
    )
}

fn link(source: &str, predicate: &str, target: &str) -> Link {
    Link {
        source: source.to_string(),
        predicate: Some(predicate.to_string()),
        target: target.to_string(),
    }
}

fn terms(link: &DecoratedLinkExpression) -> (&str, &str, &str) {
    (
        &link.data.source,
        link.data.predicate.as_deref().unwrap_or_default(),
        &link.data.target,
    )
}

/// The stored link is the expanded one, and its signature covers that form.
fn assert_signed_expanded(stored: &DecoratedLinkExpression, predicate: &str) {
    assert_eq!(stored.data.predicate.as_deref(), Some(predicate));
    assert!(
        LinkExpression::from(stored.clone()).signature_holds(),
        "the signature covers the stored terms: {stored:?}"
    );
}

#[tokio::test]
async fn each_write_path_expands_the_terms_before_it_signs() {
    let mut perspective = perspective();
    let context = AgentContext::main_agent();
    let literal = "literal:string:sh%3Apath";

    let added = perspective
        .add_link(
            link("test://a", "rdf:type", "sh:NodeShape"),
            LinkStatus::Shared,
            None,
            &context,
        )
        .await
        .unwrap();
    assert_eq!(
        terms(&added),
        ("test://a", RDF_TYPE, format!("{SH}NodeShape").as_str())
    );
    assert_signed_expanded(&added, RDF_TYPE);

    let batch = perspective
        .add_links(
            vec![link("test://b", "sh:path", literal)],
            LinkStatus::Shared,
            None,
            &context,
        )
        .await
        .unwrap();
    // A literal target stays as the client wrote it.
    assert_eq!(batch[0].data.target, literal);
    assert_signed_expanded(&batch[0], &format!("{SH}path"));

    let mutated = perspective
        .link_mutations(
            LinkMutations {
                additions: vec![link("test://c", "prov:wasAttributedTo", "did:key:rdf").into()],
                removals: vec![],
            },
            LinkStatus::Shared,
            &context,
        )
        .await
        .unwrap();
    assert_eq!(mutated.additions[0].data.target, "did:key:rdf");
    assert_signed_expanded(
        &mutated.additions[0],
        "http://www.w3.org/ns/prov#wasAttributedTo",
    );

    let updated = perspective
        .update_link(
            LinkExpression::from(added),
            link("test://a", "rdfs:label", "http://example.org/xsd:string"),
            None,
            &context,
        )
        .await
        .unwrap();
    assert_eq!(updated.data.target, "http://example.org/xsd:string");
    assert_signed_expanded(&updated, "http://www.w3.org/2000/01/rdf-schema#label");
}

#[tokio::test]
async fn a_link_signed_elsewhere_is_stored_as_signed() {
    let mut perspective = perspective();
    let signed = LinkExpression::from(
        create_signed_link(
            link("test://peer", "rdf:type", "sh:NodeShape"),
            &AgentContext::main_agent(),
        )
        .unwrap(),
    );
    let stored = perspective
        .add_link_expression(signed.clone(), LinkStatus::Shared, None)
        .await
        .unwrap();
    assert_eq!(terms(&stored), ("test://peer", "rdf:type", "sh:NodeShape"));
    assert!(stored.counts(), "{stored:?}");
}

#[tokio::test]
async fn queries_take_the_same_short_forms() {
    let mut perspective = perspective();
    let context = AgentContext::main_agent();
    perspective
        .add_link(
            link("test://a", "rdf:type", "sh:NodeShape"),
            LinkStatus::Shared,
            None,
            &context,
        )
        .await
        .unwrap();

    let found = perspective
        .get_links(&LinkQuery {
            predicate: Some("rdf:type".to_string()),
            target: Some("sh:NodeShape".to_string()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(found.len(), 1);

    // SPARQL needs no PREFIX line for the table.
    let rows: Value = serde_json::from_str(
        &perspective
            .sparql_store
            .query_arbitrary(
                &EvalStop::none(),
                "SELECT ?s WHERE { ?s rdf:type sh:NodeShape }",
            )
            .unwrap(),
    )
    .unwrap();
    assert_eq!(rows, json!([{ "s": "test://a" }]));

    let scope: crate::perspectives::model_query::types::Scope =
        serde_json::from_value(json!({ "id": "test://a", "predicate": "ldp:contains" })).unwrap();
    assert_eq!(
        serde_json::to_value(scope).unwrap()["predicate"],
        "http://www.w3.org/ns/ldp#contains"
    );
}

#[tokio::test]
async fn a_shape_with_short_forms_registers_once() {
    let mut perspective = perspective();
    let context = AgentContext::main_agent();
    let shape = json!({
        "target_class": "test://Note",
        "properties": [{ "path": "rdfs:label", "name": "title", "datatype": "xsd:string" }]
    })
    .to_string();

    let first = perspective
        .register_shape_json(&shape, &context)
        .await
        .unwrap();
    assert_eq!(first.written, vec!["test://Note".to_string()]);
    // The expected links are in the stored form, so a second registration writes nothing.
    let second = perspective
        .register_shape_json(&shape, &context)
        .await
        .unwrap();
    assert_eq!(second.unchanged, vec!["test://Note".to_string()]);
    assert!(second.written.is_empty());

    let stored = perspective
        .get_links(&LinkQuery {
            predicate: Some("sh:datatype".to_string()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(
        stored[0].data.target,
        "http://www.w3.org/2001/XMLSchema#string"
    );
}
