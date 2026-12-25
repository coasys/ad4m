//! An include with its own `linkStatus` is read on its own and put in place of the ids that the
//! relation holds (`own_options.rs`): below another include, as a to-one, with its own page per
//! parent, and as a polymorphic include. Each member has a Local value that a read of Shared links
//! does not see.

use super::link_status_tests::ls_link;
use super::shape::parse_shape_from_json;
use super::test_helpers::{read_fixture, StaticShapeResolver};
use super::types::ModelQueryInput;
use crate::agent::signatures::TestSigner;
use crate::perspectives::sparql_store::SparqlStore;
use crate::types::LinkStatus;
use serde_json::{json, Value};

const BOARD: &str = r#"{
    "className": "Board",
    "properties": {
        "type": {"predicate":"ad4m://type","required":true,"flag":true,"initial":"own://Board"}
    },
    "relations": {
        "cards": {"predicate":"own://card","kind":"hasMany","targetClassName":"Card"},
        "things": {"predicate":"own://thing","kind":"hasMany","polymorphic":true}
    }
}"#;

const CARD: &str = r#"{
    "className": "Card",
    "properties": {
        "type": {"predicate":"ad4m://type","required":true,"flag":true,"initial":"own://Card"},
        "title": {"predicate":"own://title","required":false},
        "note": {"predicate":"own://note","required":false}
    },
    "relations": {
        "owner": {"predicate":"own://owner","kind":"hasOne","targetClassName":"Person"}
    }
}"#;

const PERSON: &str = r#"{
    "className": "Person",
    "properties": {
        "type": {"predicate":"ad4m://type","required":true,"flag":true,"initial":"own://Person"},
        "name": {"predicate":"own://name","required":false},
        "secret": {"predicate":"own://secret","required":false}
    },
    "relations": {}
}"#;

/// Two boards. Board 1 has cards a, b, c; board 2 has card d. Card a has an owner. Board 1 also
/// holds a card and a node of no class as `things`.
fn seed() -> SparqlStore {
    let store = SparqlStore::new(None).expect("in-memory store");
    let signer = TestSigner::generate();
    let mut second = 0;
    let mut add = |s: &str, p: &str, t: &str, status: LinkStatus| {
        second += 1;
        store
            .add_link(&ls_link(&signer, s, p, t, second, status))
            .unwrap();
    };
    let shared = LinkStatus::Shared;
    for class in ["Board", "Card", "Person"] {
        add(
            &format!("test://class/{class}"),
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            "ad4m://SubjectClass",
            shared.clone(),
        );
    }
    for board in ["own://b/1", "own://b/2"] {
        add(board, "ad4m://type", "own://Board", shared.clone());
    }
    for (board, card, title) in [
        ("own://b/1", "own://c/a", "a"),
        ("own://b/1", "own://c/b", "b"),
        ("own://b/1", "own://c/c", "c"),
        ("own://b/2", "own://c/d", "d"),
    ] {
        add(card, "ad4m://type", "own://Card", shared.clone());
        add(
            card,
            "own://title",
            &format!("literal:string:{title}"),
            shared.clone(),
        );
        add(card, "own://note", "literal:string:mine", LinkStatus::Local);
        add(board, "own://card", card, shared.clone());
    }
    add("own://p/1", "ad4m://type", "own://Person", shared.clone());
    add(
        "own://p/1",
        "own://name",
        "literal:string:Ann",
        shared.clone(),
    );
    add(
        "own://p/1",
        "own://secret",
        "literal:string:hidden",
        LinkStatus::Local,
    );
    add("own://c/a", "own://owner", "own://p/1", shared.clone());
    add("own://b/1", "own://thing", "own://c/a", shared.clone());
    add("own://b/1", "own://thing", "own://nothing", shared);
    store
}

async fn boards(include: Value) -> Vec<Value> {
    let resolver = StaticShapeResolver::new();
    for (name, json) in [("Board", BOARD), ("Card", CARD), ("Person", PERSON)] {
        resolver.register(name, parse_shape_from_json(json, name).unwrap());
    }
    let board = parse_shape_from_json(BOARD, "Board").unwrap();
    let input: ModelQueryInput =
        serde_json::from_value(json!({"order": [["id", "ASC"]], "include": include})).unwrap();
    let board = crate::perspectives::model_query::types::ModelShape {
        target_class: "test://class/Board".to_string(),
        ..board
    };
    // The Local links are the signer's: read them as that agent.
    read_fixture(&seed().as_sole_private_owner(), &board, &input, &resolver)
        .await
        .unwrap()
        .instances
}

fn titles(cards: &Value) -> Vec<&str> {
    cards
        .as_array()
        .expect("a list of cards")
        .iter()
        .map(|c| c["title"].as_str().expect("a card"))
        .collect()
}

#[tokio::test]
async fn a_to_one_below_an_include_is_read_under_its_own_status() {
    let all = boards(json!({"cards": {"include": {"owner": true}}})).await;
    assert_eq!(all[0]["cards"][0]["owner"]["secret"], json!("hidden"));

    let found = boards(json!({"cards": {"include": {"owner": {"linkStatus": "shared"}}}})).await;
    let cards = &found[0]["cards"];
    assert_eq!(cards[0]["note"], json!("mine"), "the cards keep every link");
    assert_eq!(cards[0]["owner"]["name"], json!("Ann"), "{cards}");
    assert_eq!(cards[0]["owner"].get("secret"), None, "{cards}");
    assert_eq!(cards[1]["owner"], Value::Null, "{cards}");
}

#[tokio::test]
async fn each_parent_gets_its_own_page_of_members() {
    let found = boards(json!({"cards": {
        "linkStatus": "shared", "order": [["title", "DESC"]], "offset": 1, "limit": 1
    }}))
    .await;
    assert_eq!(titles(&found[0]["cards"]), ["b"], "{found:?}");
    assert_eq!(titles(&found[1]["cards"]), [] as [&str; 0], "{found:?}");
    assert_eq!(found[0]["cards"][0].get("note"), None, "{found:?}");
}

#[tokio::test]
async fn a_polymorphic_include_keeps_a_member_of_no_class_as_its_id() {
    let found = boards(json!({"things": {"linkStatus": "shared"}})).await;
    let things = found[0]["things"].as_array().expect("a list");
    assert_eq!(things.len(), 2, "{things:?}");
    let card = things.iter().find(|t| t.is_object()).expect("the card");
    assert_eq!(card["id"], json!("own://c/a"));
    assert_eq!(card.get("note"), None, "{card}");
    assert!(things.contains(&json!("own://nothing")), "{things:?}");
}
