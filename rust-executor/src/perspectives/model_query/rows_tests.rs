//! What an instance holds for the links it has: shared predicates, duplicate links of one
//! membership, `literal:` targets with and without `sh:datatype`, and the current value of a
//! to-one relation.

use super::test_helpers::{
    flag, prop, read_fixture, relation, relation_with_datatype, scalar_relation, shape,
    signed_link, StaticShapeResolver,
};
use super::types::{ModelQueryInput, ModelShape};
use crate::perspectives::sparql_store::SparqlStore;
use serde_json::{json, Value};

/// The links of one instance, as `(predicate, target, timestamp)`.
struct Links<'a> {
    source: &'a str,
    links: Vec<(&'a str, &'a str, String)>,
}

/// The links in the order given, one second apart.
fn inst_links<'a>(source: &'a str, links: Vec<(&'a str, &'a str)>) -> Links<'a> {
    let links = links
        .into_iter()
        .enumerate()
        .map(|(i, (p, t))| (p, t, format!("2026-01-01T00:00:{i:02}.000Z")))
        .collect();
    Links { source, links }
}

/// Links with the timestamp of each: one triple twice, or links out of time order.
fn inst_links_at<'a>(source: &'a str, links: Vec<(&'a str, &'a str, &'a str)>) -> Links<'a> {
    let links = links
        .into_iter()
        .map(|(p, t, at)| (p, t, at.to_string()))
        .collect();
    Links { source, links }
}

/// Store the links, each signed by an author of its own, and read the instance.
async fn read_one(class: &ModelShape, inst: &Links<'_>) -> Value {
    let store = SparqlStore::new(None).expect("in-memory store");
    for (predicate, target, at) in &inst.links {
        store
            .add_link(&signed_link(inst.source, predicate, target, at))
            .unwrap();
    }
    let class = ModelShape {
        target_class: format!("test://class/{}", class.target_class),
        ..class.clone()
    };
    let input: ModelQueryInput =
        serde_json::from_value(json!({"where": {"id": inst.source}})).unwrap();
    let mut found = read_fixture(&store, &class, &input, &StaticShapeResolver::new())
        .await
        .unwrap()
        .instances;
    assert_eq!(found.len(), 1, "{found:?}");
    found.remove(0)
}

/// The strings of an array value.
fn strings(value: &Value) -> Vec<&str> {
    value
        .as_array()
        .expect("an array")
        .iter()
        .map(|v| v.as_str().expect("a string"))
        .collect()
}

#[tokio::test]
async fn every_relation_over_one_predicate_holds_all_its_targets() {
    let names = [
        "views",
        "messages",
        "conversations",
        "childChannels",
        "boards",
        "taskColumns",
        "tasks",
        "posts",
    ];
    let mut props = vec![
        flag("type", "flux://entry_type", "flux://has_channel"),
        prop("name", "flux://has_channel_name"),
        prop("description", "flux://has_channel_description"),
    ];
    for name in names {
        props.push(relation(name, "ad4m://has_child"));
    }
    let class = shape("Channel", props);
    let inst = inst_links(
        "literal:string:ch1",
        vec![
            ("flux://entry_type", "flux://has_channel"),
            ("flux://has_channel_name", "literal:string:General"),
            (
                "flux://has_channel_description",
                "literal:string:Main%20channel",
            ),
            ("ad4m://has_child", "literal:string:app1"),
            ("ad4m://has_child", "literal:string:conv1"),
        ],
    );

    let result = read_one(&class, &inst).await;

    assert_eq!(result["name"], json!("General"));
    assert_eq!(result["description"], json!("Main channel"));
    assert_eq!(result["type"], json!("flux://has_channel"));
    for name in names {
        assert_eq!(
            strings(&result[name]),
            ["literal:string:app1", "literal:string:conv1"],
            "{name}"
        );
    }
}

#[tokio::test]
async fn relations_over_their_own_predicates_hold_only_their_targets() {
    let class = shape(
        "Model",
        vec![
            flag("type", "test://type", "test://model"),
            relation("alpha", "test://pred_a"),
            relation("beta", "test://pred_b"),
        ],
    );
    let inst = inst_links(
        "literal:string:m1",
        vec![
            ("test://type", "test://model"),
            ("test://pred_a", "literal:string:a1"),
            ("test://pred_b", "literal:string:b1"),
            ("test://pred_b", "literal:string:b2"),
        ],
    );

    let result = read_one(&class, &inst).await;

    assert_eq!(strings(&result["alpha"]), ["literal:string:a1"]);
    assert_eq!(
        strings(&result["beta"]),
        ["literal:string:b1", "literal:string:b2"]
    );
}

#[tokio::test]
async fn a_uri_relation_returns_its_targets_as_they_are() {
    let class = shape("Channel", vec![relation("messages", "ad4m://has_child")]);
    let targets = [
        "flux://message/m1",
        "did:key:z6MkabcXYZ",
        "https://example.com/thing",
        // No `sh:datatype`: a `literal:` target is an id like any other.
        "literal:string:post_uri_1",
    ];
    let inst = inst_links(
        "flux://channel/general",
        targets.iter().map(|t| ("ad4m://has_child", *t)).collect(),
    );

    let result = read_one(&class, &inst).await;

    assert_eq!(strings(&result["messages"]), targets);
}

#[tokio::test]
async fn a_relation_with_a_datatype_decodes_its_literal_targets_alone() {
    let class = shape(
        "Run",
        vec![relation_with_datatype(
            "sources",
            "ad4m://interp/sources",
            "http://www.w3.org/2001/XMLSchema#string",
        )],
    );
    let inst = inst_links(
        "ad4m://interp/run/abc",
        vec![
            ("ad4m://interp/sources", "literal:string:turn-hex-1"),
            ("ad4m://interp/sources", "flux://message/real"),
            ("ad4m://interp/sources", "literal:string:turn-hex-2"),
        ],
    );

    let result = read_one(&class, &inst).await;

    assert_eq!(
        strings(&result["sources"]),
        ["turn-hex-1", "flux://message/real", "turn-hex-2"]
    );
}

/// Two authors state one membership: one triple, two reifiers. The target is in the list once,
/// at the place of its earliest link, as `$count` counts it once.
#[tokio::test]
async fn a_target_stated_twice_is_in_a_collection_once_at_its_earliest_link() {
    let class = shape("Post", vec![relation("children", "we://children")]);
    let inst = inst_links_at(
        "we://post/1",
        vec![
            ("we://children", "we://block/a", "2026-01-01T00:00:00.000Z"),
            ("we://children", "we://block/b", "2026-01-01T00:00:01.000Z"),
            ("we://children", "we://block/a", "2026-01-01T00:00:09.000Z"),
        ],
    );

    let result = read_one(&class, &inst).await;

    assert_eq!(
        strings(&result["children"]),
        ["we://block/a", "we://block/b"]
    );
}

#[tokio::test]
async fn a_literal_target_stated_twice_is_decoded_once() {
    let class = shape(
        "Run",
        vec![relation_with_datatype(
            "sources",
            "ad4m://interp/sources",
            "http://www.w3.org/2001/XMLSchema#string",
        )],
    );
    let inst = inst_links_at(
        "ad4m://interp/run/1",
        vec![
            (
                "ad4m://interp/sources",
                "literal:string:turn-1",
                "2026-01-01T00:00:00.000Z",
            ),
            (
                "ad4m://interp/sources",
                "literal:string:turn-1",
                "2026-01-01T00:00:01.000Z",
            ),
        ],
    );

    let result = read_one(&class, &inst).await;

    assert_eq!(strings(&result["sources"]), ["turn-1"]);
}

#[tokio::test]
async fn a_to_one_relation_holds_its_latest_link() {
    let class = shape("Space", vec![scalar_relation("location", "we://location")]);
    let old = ("we://location", "we://loc/old", "2026-01-01T00:00:00.000Z");
    let new = ("we://location", "we://loc/new", "2026-01-01T00:00:05.000Z");
    for links in [vec![old, new], vec![new, old]] {
        let result = read_one(&class, &inst_links_at("we://space/1", links)).await;
        assert_eq!(result["location"], json!("we://loc/new"));
    }
}

/// Two links with one timestamp: the greater target wins, in a relation as in a property.
#[tokio::test]
async fn a_tie_resolves_a_to_one_relation_as_it_does_a_property() {
    let class = shape(
        "Space",
        vec![
            scalar_relation("location", "we://location"),
            prop("name", "we://name"),
        ],
    );
    let at = "2026-01-01T00:00:00.000Z";
    let mut links = vec![
        ("we://location", "we://loc/a", at),
        ("we://location", "we://loc/b", at),
        ("we://name", "literal:string:a", at),
        ("we://name", "literal:string:b", at),
    ];
    for _ in 0..2 {
        let result = read_one(&class, &inst_links_at("we://space/1", links.clone())).await;
        assert_eq!(result["location"], json!("we://loc/b"));
        assert_eq!(result["name"], json!("b"));
        links.reverse();
    }
}

#[tokio::test]
async fn a_relation_with_no_link_has_no_key() {
    let class = shape(
        "Space",
        vec![
            flag("type", "we://type", "we://space"),
            scalar_relation("location", "we://location"),
            relation("views", "ad4m://has_child"),
        ],
    );
    let inst = inst_links("we://space/1", vec![("we://type", "we://space")]);

    let result = read_one(&class, &inst).await;

    assert_eq!(result.get("location"), None, "{result}");
    assert_eq!(result.get("views"), None, "{result}");
}
