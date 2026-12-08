//! The query vectors (`fixtures/query.vectors.json`): a dataset, a read query in the IR of the
//! compiler and the rows it must give. Each world is loaded into a real store through signed links.
//! The read is: compile, run on the store, build the instances from the rows.
//!
//! To compare rows:
//!
//! - `{ count, contains? }`: how many rows, and ids that must be among them.
//! - `{ rows, ordered?, inOrder? }`: the rows by `id`, in order when `ordered`, else as a set. An
//!   expected row names only the fields that it checks. A field expected `null` has no value. A
//!   nested list is a set, or in order when its key is in `inOrder`.
//!
//! A vector with `then` writes after the first read: the rows of a one-time read do not follow the
//! writes, and a live vector reads again after them.

use super::lower::read_shapes;
use super::read::read;
use super::read_shape::ReadShape;
use super::shape::parse_shape_from_json;
use super::test_helpers::{ensure_type_rules, signed_link_by, StaticShapeResolver};
use super::types::ModelShape;
use crate::agent::signatures::TestSigner;
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::types::LinkExpression;
use percent_encoding::{utf8_percent_encode, NON_ALPHANUMERIC};
use serde_json::{json, Map, Value};
use std::collections::BTreeSet;
use std::sync::Arc;

pub(super) const FIXTURE: &str = include_str!("fixtures/query.vectors.json");
pub(super) const SEED: [u8; 32] = [7; 32];
const ENTITIES: [&str; 6] = ["Person", "Review", "Book", "Pamphlet", "Section", "Shelf"];

fn at(name: &str) -> String {
    format!("we://module/query-vectors/{name}")
}

pub(super) fn class(entity: &str) -> String {
    format!("we://class/{entity}")
}

/// The link predicate of a field of an entity, and whether the field is a relation.
fn field_of(entity: &str, field: &str) -> (String, bool) {
    let relation = matches!(
        (entity, field),
        ("Book", "writtenBy" | "reviews")
            | ("Shelf", "featured" | "items")
            | ("Section", "subsections")
    );
    let name = if (entity, field) == ("Book", "writtenBy") {
        "written_by"
    } else {
        field
    };
    (at(name), relation)
}

fn property(predicate: String, extra: Value) -> Value {
    let mut p = json!({"predicate": predicate, "required": false, "flag": false});
    p.as_object_mut()
        .unwrap()
        .extend(extra.as_object().unwrap().clone());
    p
}

fn relation(entity: &str, field: &str, kind: &str, target: Option<&str>, extra: Value) -> Value {
    let mut r = json!({
        "predicate": field_of(entity, field).0,
        "kind": kind,
        "direction": "forward",
    });
    let map = r.as_object_mut().unwrap();
    if let Some(target) = target {
        map.insert("targetClassName".into(), json!(class(target)));
    }
    map.extend(extra.as_object().unwrap().clone());
    r
}

/// The shape of one of the classes, as the shape parser reads it.
fn shape_json(entity: &str) -> Value {
    let mut properties = Map::new();
    let mut relations = Map::new();
    properties.insert(
        "flag".into(),
        json!({
            "predicate": "we://flag",
            "required": true,
            "flag": true,
            "initial": at(&entity.to_lowercase()),
        }),
    );
    let mut plain = |name: &str| {
        properties.insert(name.into(), property(field_of(entity, name).0, json!({})));
    };
    match entity {
        "Person" => ["name", "age"].iter().for_each(|n| plain(n)),
        "Review" => ["stars", "text"].iter().for_each(|n| plain(n)),
        "Book" => ["genre", "keywords", "pages", "published", "title"]
            .iter()
            .for_each(|n| plain(n)),
        "Pamphlet" => ["pages", "title"].iter().for_each(|n| plain(n)),
        "Section" => ["rank", "title"].iter().for_each(|n| plain(n)),
        _ => ["name"].iter().for_each(|n| plain(n)),
    }
    match entity {
        "Review" => {
            let mut book = relation("Book", "reviews", "belongsToOne", Some("Book"), json!({}));
            book["direction"] = json!("reverse");
            relations.insert("book".into(), book);
        }
        "Book" => {
            relations.insert(
                "writtenBy".into(),
                relation("Book", "writtenBy", "hasOne", Some("Person"), json!({})),
            );
            relations.insert(
                "reviews".into(),
                relation("Book", "reviews", "hasMany", Some("Review"), json!({})),
            );
        }
        "Section" => {
            let mut parent = relation(
                "Section",
                "subsections",
                "belongsToOne",
                Some("Section"),
                json!({}),
            );
            parent["direction"] = json!("reverse");
            relations.insert("parent".into(), parent);
            relations.insert(
                "subsections".into(),
                relation(
                    "Section",
                    "subsections",
                    "hasMany",
                    Some("Section"),
                    json!({}),
                ),
            );
        }
        "Shelf" => {
            relations.insert(
                "featured".into(),
                relation("Shelf", "featured", "hasOne", Some("Book"), json!({})),
            );
            relations.insert(
                "items".into(),
                relation(
                    "Shelf",
                    "items",
                    "hasMany",
                    None,
                    json!({"polymorphic": true, "ordering": "linkedList"}),
                ),
            );
        }
        _ => {}
    }
    json!({
        "className": class(entity),
        "properties": properties,
        "relations": relations,
    })
}

/// The target string of a value, as a link carries it.
fn term(value: &Value) -> String {
    let encoded = |text: &str| utf8_percent_encode(text, NON_ALPHANUMERIC).to_string();
    match value {
        Value::Number(n) => format!("literal:number:{n}"),
        Value::Bool(b) => format!("literal:boolean:{b}"),
        Value::String(s) => format!("literal:string:{}", encoded(s)),
        other => format!("literal:json:{}", encoded(&other.to_string())),
    }
}

/// A store with the links of the world, and the means to change it.
pub(super) struct World {
    pub(super) store: SparqlStore,
    signer: TestSigner,
    links: Vec<LinkExpression>,
    clock: i64,
}

impl World {
    fn link(&mut self, source: &str, predicate: &str, target: &str) {
        self.clock += 1;
        let link = signed_link_by(
            &self.signer,
            source,
            predicate,
            target,
            &(1_700_000_000_000 + self.clock).to_string(),
        );
        self.store.add_link(&link).expect("add link");
        self.links.push(link);
    }

    fn remove_where(&mut self, keep: impl Fn(&LinkExpression) -> bool) {
        let (kept, gone): (Vec<_>, Vec<_>) = std::mem::take(&mut self.links)
            .into_iter()
            .partition(|l| keep(l));
        for link in &gone {
            self.store.remove_link(link).expect("remove link");
        }
        self.links = kept;
    }

    fn value_of(entity: &str, field: &str, value: &Value) -> String {
        if field_of(entity, field).1 {
            value.as_str().expect("an id").to_string()
        } else {
            term(value)
        }
    }

    fn create(&mut self, entity: &str, id: &str, fields: &Map<String, Value>) {
        self.link(id, "we://flag", &at(&entity.to_lowercase()));
        for (field, value) in fields {
            if value.is_null() {
                continue;
            }
            let target = Self::value_of(entity, field, value);
            self.link(id, &field_of(entity, field).0, &target);
        }
    }

    fn write(&mut self, change: &Value) {
        let entity = change["entity"].as_str().unwrap();
        let id = change["id"].as_str().unwrap();
        let fields = change["fields"].as_object().cloned().unwrap_or_default();
        match change["op"].as_str().unwrap() {
            "create" => self.create(entity, id, &fields),
            "delete" => self.remove_where(|l| l.data.source != id && l.data.target != id),
            "add" => {
                let relation = change["relation"].as_str().unwrap();
                let target = change["target"].as_str().unwrap();
                self.link(id, &field_of(entity, relation).0, target);
            }
            "update" => {
                for (field, value) in &fields {
                    let predicate = field_of(entity, field).0;
                    self.remove_where(|l| {
                        !(l.data.source == id && l.data.predicate.as_deref() == Some(&predicate))
                    });
                    let target = Self::value_of(entity, field, value);
                    self.link(id, &predicate, &target);
                }
            }
            op => panic!("unknown write {op}"),
        }
    }
}

pub(super) struct Model {
    pub(super) roots: Vec<Arc<ModelShape>>,
    pub(super) resolver: StaticShapeResolver,
}

pub(super) fn model() -> Model {
    let resolver = StaticShapeResolver::new();
    let mut roots = Vec::new();
    for entity in ENTITIES {
        let shape = Arc::new(
            parse_shape_from_json(&shape_json(entity).to_string(), &class(entity))
                .expect("the shape parses"),
        );
        resolver.register_arc(&class(entity), shape.clone());
        roots.push(shape);
    }
    Model { roots, resolver }
}

pub(super) fn world(model: &Model, signer: TestSigner, file: &Value) -> World {
    let store = SparqlStore::new(None).expect("store");
    let refs: Vec<&ModelShape> = model.roots.iter().map(|s| s.as_ref()).collect();
    ensure_type_rules(&store, &refs, &model.resolver);
    let mut made = World {
        store,
        signer,
        links: Vec::new(),
        clock: 0,
    };
    let dataset = file["dataset"].as_array().unwrap();
    for record in dataset {
        let fields = record["fields"].as_object().unwrap();
        made.create(
            record["entity"].as_str().unwrap(),
            record["id"].as_str().unwrap(),
            fields,
        );
    }
    for record in dataset {
        let entity = record["entity"].as_str().unwrap();
        for (relation, ids) in record["relations"].as_object().into_iter().flatten() {
            for id in ids.as_array().unwrap() {
                made.link(
                    record["id"].as_str().unwrap(),
                    &field_of(entity, relation).0,
                    id.as_str().unwrap(),
                );
            }
        }
    }
    made
}

fn absent(value: &Value) -> bool {
    matches!(value, Value::Null) || value.as_str() == Some("")
}

fn id_of(value: &Value) -> String {
    match value {
        Value::String(s) => s.clone(),
        other => other
            .get("id")
            .and_then(Value::as_str)
            .unwrap_or("")
            .to_string(),
    }
}

fn by_id(list: &mut [Value]) {
    list.sort_by_key(id_of);
}

/// The fields of `actual` that `expected` names, in the shape of `expected`.
fn project(actual: &Value, expected: &Value, in_order: &BTreeSet<String>, key: &str) -> Value {
    match expected {
        Value::Array(want) => {
            let Value::Array(have) = actual else {
                return actual.clone();
            };
            let mut list = have.clone();
            if !in_order.contains(key) {
                by_id(&mut list);
            }
            Value::Array(
                list.iter()
                    .enumerate()
                    .map(|(i, entry)| {
                        project(
                            entry,
                            want.get(i).unwrap_or(&json!({"id": ""})),
                            in_order,
                            "",
                        )
                    })
                    .collect(),
            )
        }
        Value::Object(want) => {
            if !actual.is_object() {
                return actual.clone();
            }
            Value::Object(
                want.iter()
                    .map(|(field, value)| {
                        (
                            field.clone(),
                            project(&actual[field], value, in_order, field),
                        )
                    })
                    .collect(),
            )
        }
        _ => {
            if absent(actual) {
                Value::Null
            } else {
                actual.clone()
            }
        }
    }
}

/// `expected` with each list that has no checked order sorted by id; a class named by its entity is
/// named by its class IRI.
fn canonical(expected: &Value, in_order: &BTreeSet<String>, key: &str) -> Value {
    if key == "__subjectClass" {
        return json!(class(expected.as_str().unwrap()));
    }
    match expected {
        Value::Array(list) => {
            let mut entries: Vec<Value> = list.iter().map(|e| canonical(e, in_order, "")).collect();
            if !in_order.contains(key) {
                by_id(&mut entries);
            }
            Value::Array(entries)
        }
        Value::Object(map) => Value::Object(
            map.iter()
                .map(|(k, v)| (k.clone(), canonical(v, in_order, k)))
                .collect(),
        ),
        other => other.clone(),
    }
}

fn check_rows(rows: &[Value], expectation: &Value) -> Result<(), String> {
    if let Some(count) = expectation.get("count").and_then(Value::as_u64) {
        let ids: Vec<String> = rows.iter().map(id_of).collect();
        if ids.len() as u64 != count {
            return Err(format!("expected {count} rows, got {ids:?}"));
        }
        for wanted in expectation["contains"].as_array().into_iter().flatten() {
            if !ids.contains(&id_of(wanted)) {
                return Err(format!("{wanted} is not among {ids:?}"));
            }
        }
        return Ok(());
    }
    let in_order: BTreeSet<String> = expectation["inOrder"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|v| v.as_str().map(str::to_string))
        .collect();
    let mut wanted: Vec<Value> = expectation["rows"]
        .as_array()
        .unwrap()
        .iter()
        .map(|r| canonical(r, &in_order, ""))
        .collect();
    let mut actual: Vec<Value> = rows.to_vec();
    if expectation["ordered"] != json!(true) {
        by_id(&mut wanted);
        by_id(&mut actual);
    }
    if actual.len() != wanted.len() {
        return Err(format!(
            "expected {} rows, got {}: {}",
            wanted.len(),
            actual.len(),
            Value::Array(actual)
        ));
    }
    let seen: Vec<Value> = actual
        .iter()
        .zip(&wanted)
        .map(|(row, want)| project(row, want, &in_order, ""))
        .collect();
    if seen != wanted {
        return Err(format!(
            "expected {}\n     got {}",
            Value::Array(wanted),
            Value::Array(seen)
        ));
    }
    Ok(())
}

fn run_case(model: &Model, file: &Value, case: &Value, signer: TestSigner) -> Result<(), String> {
    let mut world = world(model, signer, file);
    let shapes = read_shapes(&model.roots, &model.resolver, None, &[]);
    let classes: Vec<Arc<ReadShape>> = case["entities"]
        .as_array()
        .unwrap()
        .iter()
        .map(|e| {
            shapes
                .get(&class(e.as_str().unwrap()))
                .expect("a class")
                .clone()
        })
        .collect();
    let query = serde_json::from_value(case["query"].clone()).map_err(|e| format!("query: {e}"))?;
    let read_now = |world: &World| -> Result<Vec<Value>, String> {
        let view = world.store.as_sole_private_owner();
        read(&EvalStop::none(), &view, &classes, &query, &shapes)
            .map(|found| found.instances)
            .map_err(|e| format!("read: {e:#}"))
    };
    let rows = read_now(&world)?;
    check_rows(&rows, &case["expect"])?;
    let Some(then) = case.get("then") else {
        return Ok(());
    };
    for change in then["writes"].as_array().unwrap() {
        world.write(change);
    }
    let after = if case["live"] == json!(true) {
        read_now(&world)?
    } else {
        rows
    };
    check_rows(&after, &then["expect"]).map_err(|e| format!("after the writes: {e}"))
}

#[test]
fn the_query_vectors_give_their_rows() {
    let did = TestSigner::from_seed(SEED).did;
    let file: Value = serde_json::from_str(&FIXTURE.replace(
        "\"did:example:invoker\"",
        &serde_json::to_string(&did).unwrap(),
    ))
    .expect("the vector file");
    let cases = file["cases"].as_array().unwrap();
    assert!(cases.len() > 90, "the vector file holds its cases");
    assert_eq!(
        cases.iter().filter(|c| c["level"] == "live").count(),
        10,
        "the live vectors"
    );
    let model = model();
    let mut failures: Vec<String> = Vec::new();
    for case in cases {
        // One author for the whole file: the invoker of a vector is this DID.
        if let Err(why) = run_case(&model, &file, case, TestSigner::from_seed(SEED)) {
            failures.push(format!("{}: {why}", case["id"].as_str().unwrap()));
        }
    }
    assert!(
        failures.is_empty(),
        "{} of {} vectors fail:\n{}",
        failures.len(),
        cases.len(),
        failures.join("\n")
    );
}

#[test]
fn the_comparison_tells_rows_apart() {
    let rows = vec![json!({"id": "a", "title": "A", "items": [{"id": "x"}, {"id": "y"}]})];
    assert!(check_rows(&rows, &json!({"rows": [{"id": "a", "title": "A"}]})).is_ok());
    assert!(check_rows(&rows, &json!({"rows": [{"id": "a", "title": "B"}]})).is_err());
    assert!(check_rows(&rows, &json!({"rows": [{"id": "b"}]})).is_err());
    assert!(check_rows(&rows, &json!({"rows": []})).is_err());
    assert!(check_rows(&rows, &json!({"count": 2})).is_err());
    assert!(check_rows(&rows, &json!({"count": 1, "contains": ["a"]})).is_ok());
    let flipped =
        json!({"rows": [{"id": "a", "items": [{"id": "y"}, {"id": "x"}]}], "inOrder": ["items"]});
    assert!(check_rows(&rows, &flipped).is_err());
}

#[test]
fn a_vector_that_expects_the_wrong_rows_fails() {
    let did = TestSigner::from_seed(SEED).did;
    let file: Value = serde_json::from_str(&FIXTURE.replace(
        "\"did:example:invoker\"",
        &serde_json::to_string(&did).unwrap(),
    ))
    .unwrap();
    let mut case = file["cases"]
        .as_array()
        .unwrap()
        .iter()
        .find(|c| c["id"] == "query.core.where-equal")
        .unwrap()
        .clone();
    let model = model();
    run_case(&model, &file, &case, TestSigner::from_seed(SEED)).expect("the vector as written");
    case["expect"] = json!({"rows": [{"id": "urn:example:dune"}]});
    assert!(run_case(&model, &file, &case, TestSigner::from_seed(SEED)).is_err());
}
