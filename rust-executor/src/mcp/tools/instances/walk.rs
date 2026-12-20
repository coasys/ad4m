//! What `instance_query` and `get_children` share to walk a graph (#1804):
//! the sort keys of `order`, the short `outline` row of `fields`, and the
//! rows whose declared forward relation points to a node (`via`).
//!
//! Everything here reads the SHACL of the perspective: a relation is in the
//! walk when a class declares it as a forward relation with a target class.
//! No class name and no predicate is known in advance.

use super::run_model_query;
use crate::perspectives::model_query::types::ModelShape;
use crate::perspectives::model_query::{ACTIVITY_META_ORDER_KEY, ACTIVITY_ORDER_KEY};
use crate::perspectives::perspective_instance::PerspectiveInstance;
use serde_json::{json, Map, Value};
use std::sync::Arc;

/// Timestamp keys. They sort newest first even when a property shares the name.
const TIMESTAMP_KEYS: [&str; 2] = ["createdAt", "updatedAt"];

/// A non-collection property the shape declares under `key`.
fn declared_scalar(shape: &ModelShape, key: &str) -> bool {
    shape
        .properties
        .iter()
        .any(|p| p.name == key && !p.is_collection && !p.predicate.is_empty())
}

/// The model-query `order` for the tool's `order` argument.
///
/// `@activity` is always last-activity metadata, newest first. `activity` is
/// that same metadata only when the class has no scalar property of that name;
/// otherwise it is the property, ascending, like any other property.
/// `createdAt` / `updatedAt` are newest first. An unknown key is an error
/// that names the valid ones.
pub(crate) fn order_json(shape: &ModelShape, key: &str) -> Result<Value, String> {
    let key = key.trim();
    let metadata_desc = key == ACTIVITY_META_ORDER_KEY
        || TIMESTAMP_KEYS.contains(&key)
        || (key == ACTIVITY_ORDER_KEY && !declared_scalar(shape, key));
    if metadata_desc {
        let mut order = Map::new();
        order.insert(key.to_string(), json!("DESC"));
        return Ok(Value::Object(order));
    }
    if declared_scalar(shape, key) {
        let mut order = Map::new();
        order.insert(key.to_string(), json!("ASC"));
        return Ok(Value::Object(order));
    }
    let mut valid = vec![
        ACTIVITY_META_ORDER_KEY.to_string(),
        ACTIVITY_ORDER_KEY.to_string(),
        "createdAt".to_string(),
        "updatedAt".to_string(),
    ];
    valid.extend(
        shape
            .properties
            .iter()
            .filter(|p| !p.is_collection && !p.predicate.is_empty() && !p.is_flag)
            .map(|p| p.name.clone()),
    );
    valid.sort();
    valid.dedup();
    Err(format!(
        "Unknown order key '{key}'. Valid keys: {}.",
        valid.join(", ")
    ))
}

/// How much of each row a read returns.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Fields {
    /// Every property, as `instance_get` gives it.
    Full,
    /// One short row: `id`, `title` (the identity value) and the forward
    /// relation values (the way up to a parent).
    Outline,
}

impl Fields {
    pub(crate) fn parse(value: Option<&str>, default: Fields) -> Result<Fields, String> {
        match value.map(str::trim) {
            None | Some("") => Ok(default),
            Some("full") => Ok(Fields::Full),
            Some("outline") => Ok(Fields::Outline),
            Some(other) => Err(format!(
                "Unknown fields '{other}'. Use 'outline' (id, title, parent links) or 'full'."
            )),
        }
    }
}

/// The name of the class's identity property (its title), if it declares one.
pub(crate) fn identity_name(shape: &ModelShape) -> Option<&str> {
    shape
        .properties
        .iter()
        .find(|p| p.identity)
        .map(|p| p.name.as_str())
}

/// The class's forward relations with a target class: (relation name,
/// target class name).
pub(crate) fn forward_relations(shape: &ModelShape) -> Vec<(&str, &str)> {
    shape
        .include_relations
        .iter()
        .filter(|r| r.direction == "forward" && !r.target_class_name.is_empty())
        .map(|r| (r.name.as_str(), r.target_class_name.as_str()))
        .collect()
}

/// The property names an outline row reads: the identity property and the
/// forward relations.
pub(crate) fn outline_properties(shape: &ModelShape) -> Vec<String> {
    let mut names: Vec<String> = identity_name(shape)
        .map(str::to_string)
        .into_iter()
        .collect();
    names.extend(
        forward_relations(shape)
            .into_iter()
            .map(|(name, _)| name.to_string()),
    );
    names
}

/// Outline keys the row owns. A forward relation of the same name is written
/// as `relation:{name}` so it cannot replace the instance id or its title.
const OUTLINE_RESERVED: [&str; 2] = ["id", "title"];

fn outline_relation_key(name: &str) -> String {
    if OUTLINE_RESERVED.contains(&name) {
        format!("relation:{name}")
    } else {
        name.to_string()
    }
}

/// One outline row from a hydrated instance: `id`, `title` when the class has
/// an identity value, and each forward relation that has a value.
pub(crate) fn outline_row(shape: &ModelShape, instance: &Value) -> Value {
    let mut row = Map::new();
    row.insert("id".into(), instance["id"].clone());
    if let Some(title) = identity_name(shape).and_then(|name| instance.get(name)) {
        if !title.is_null() {
            row.insert("title".into(), title.clone());
        }
    }
    for (name, _) in forward_relations(shape) {
        match instance.get(name) {
            None | Some(Value::Null) => {}
            Some(Value::Array(items)) if items.is_empty() => {}
            Some(value) => {
                row.insert(outline_relation_key(name), value.clone());
            }
        }
    }
    Value::Object(row)
}

/// Each registered class with its shape. A class whose shape does not load is
/// left out.
pub(crate) async fn class_shapes(
    perspective: &PerspectiveInstance,
) -> Vec<(String, Arc<ModelShape>)> {
    let mut names = perspective
        .get_subject_classes_from_shacl()
        .await
        .unwrap_or_default();
    names.sort();
    names.dedup();
    names
        .into_iter()
        .filter_map(|name| {
            let shape = perspective.get_shape(&name).ok()?;
            Some((name, shape))
        })
        .collect()
}

/// A row that points to a node through a declared relation, or that a node
/// holds.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Neighbour {
    pub id: String,
    pub class: Option<String>,
    pub title: Option<Value>,
    /// The relation that points to the node; `None` for a containment child.
    pub relation: Option<String>,
    pub timestamp: Value,
    pub author: Value,
}

impl Neighbour {
    pub(crate) fn to_json(&self) -> Value {
        let mut row = Map::new();
        row.insert("id".into(), json!(self.id));
        if let Some(class) = &self.class {
            row.insert("class".into(), json!(class));
        }
        if let Some(title) = &self.title {
            row.insert("title".into(), title.clone());
        }
        row.insert(
            "via".into(),
            json!(self.relation.as_deref().unwrap_or("containment")),
        );
        row.insert("timestamp".into(), self.timestamp.clone());
        row.insert("author".into(), self.author.clone());
        Value::Object(row)
    }
}

/// The rows whose declared forward relation points to `node`, in each class
/// of `classes`: one model query per (class, relation), filtered on the
/// relation value, as `instance_query(filter: {relation: node})` does.
pub(crate) async fn rows_pointing_to(
    perspective: &PerspectiveInstance,
    classes: &[(String, Arc<ModelShape>)],
    node: &str,
) -> Result<Vec<Neighbour>, String> {
    let mut out = Vec::new();
    for (class_name, shape) in classes {
        let title = identity_name(shape);
        for (relation, _) in forward_relations(shape) {
            let mut properties: Vec<String> = title.map(str::to_string).into_iter().collect();
            // The row metadata (`timestamp`, `author`) is read only when asked for.
            properties.extend(["createdAt", "timestamp", "author"].map(String::from));
            // The relation's links too: a row's timestamp and author are those of
            // the link that points it at `node`, not of the instance.
            let query = json!({
                "where": { relation: node },
                "properties": properties,
                "links": [relation],
            });
            let (rows, _) = run_model_query(perspective, class_name, &query).await?;
            for row in rows {
                let Some(id) = row["id"].as_str() else {
                    continue;
                };
                // The earliest link of the relation that names `node`; the instance's
                // own metadata only when the read returned none.
                let link = row["__links"][relation]
                    .as_array()
                    .into_iter()
                    .flatten()
                    .filter(|l| l["data"]["target"].as_str() == Some(node))
                    .min_by_key(|l| millis(&l["timestamp"]));
                out.push(Neighbour {
                    id: id.to_string(),
                    class: Some(class_name.clone()),
                    title: title.and_then(|t| row.get(t)).cloned(),
                    relation: Some(relation.to_string()),
                    timestamp: link
                        .map(|l| l["timestamp"].clone())
                        .unwrap_or_else(|| row["timestamp"].clone()),
                    author: link
                        .map(|l| l["author"].clone())
                        .unwrap_or_else(|| row["author"].clone()),
                });
            }
        }
    }
    Ok(out)
}

/// Fill in the class and title of the containment children in `rows` that
/// have none: the first class (by name) that has an instance at the id.
pub(crate) async fn name_children(
    perspective: &PerspectiveInstance,
    classes: &[(String, Arc<ModelShape>)],
    rows: &mut [Neighbour],
) -> Result<(), String> {
    let ids: Vec<String> = rows
        .iter()
        .filter(|r| r.class.is_none())
        .map(|r| r.id.clone())
        .collect();
    if ids.is_empty() {
        return Ok(());
    }
    for (class_name, shape) in classes {
        let title = identity_name(shape);
        let properties: Vec<String> = title.map(str::to_string).into_iter().collect();
        let query = json!({
            "where": { "id": ids },
            "properties": properties,
        });
        let (found, _) = run_model_query(perspective, class_name, &query).await?;
        for instance in found {
            let Some(id) = instance["id"].as_str() else {
                continue;
            };
            for row in rows.iter_mut().filter(|r| r.id == id && r.class.is_none()) {
                row.class = Some(class_name.clone());
                row.title = title.and_then(|t| instance.get(t)).cloned();
            }
        }
    }
    Ok(())
}

/// Milliseconds since the epoch of a timestamp a read returns (a number, a
/// string of digits, or RFC 3339); 0 when it is none of them.
pub(crate) fn millis(value: &Value) -> i64 {
    match value {
        Value::Number(n) => n.as_i64().unwrap_or(0),
        Value::String(s) => s.parse::<i64>().ok().unwrap_or_else(|| {
            chrono::DateTime::parse_from_rfc3339(s)
                .map(|t| t.timestamp_millis())
                .unwrap_or(0)
        }),
        _ => 0,
    }
}

#[cfg(test)]
mod order_tests {
    use super::{order_json, outline_row};
    use crate::perspectives::model_query::types::{ModelShape, ShapeProperty, ShapeRelation};
    use crate::perspectives::model_query::{ACTIVITY_META_ORDER_KEY, ACTIVITY_ORDER_KEY};
    use serde_json::json;

    fn scalar(name: &str) -> ShapeProperty {
        ShapeProperty {
            name: name.to_string(),
            predicate: format!("pt://{name}"),
            is_collection: false,
            is_flag: false,
            is_required: false,
            initial_value: None,
            resolve_language: None,
            datatype: None,
            direction: None,
            is_scalar_relation: false,
            getter: None,
            where_filter: None,
            where_predicates: None,
            transform: None,
            interpretation_hint: None,
            identity: false,
            in_values: None,
            local: false,
            ordering: None,
        }
    }

    fn shape(properties: Vec<ShapeProperty>) -> ModelShape {
        ModelShape {
            target_class: "Topic".into(),
            shape_uri: "TopicShape".into(),
            properties,
            include_relations: Vec::new(),
            interpretation_hint: None,
        }
    }

    #[test]
    fn activity_is_metadata_desc_until_the_class_declares_it() {
        let plain = shape(vec![scalar("title")]);
        assert_eq!(
            order_json(&plain, ACTIVITY_ORDER_KEY).unwrap(),
            json!({"activity": "DESC"})
        );
        assert_eq!(
            order_json(&plain, ACTIVITY_META_ORDER_KEY).unwrap(),
            json!({"@activity": "DESC"})
        );

        let declared = shape(vec![scalar("activity"), scalar("title")]);
        assert_eq!(
            order_json(&declared, "activity").unwrap(),
            json!({"activity": "ASC"}),
            "an explicit order on the declared property stays ascending"
        );
        assert_eq!(
            order_json(&declared, ACTIVITY_META_ORDER_KEY).unwrap(),
            json!({"@activity": "DESC"}),
            "the harness metadata key stays last-activity, newest first"
        );
    }

    fn forward(name: &str) -> ShapeRelation {
        ShapeRelation {
            name: name.to_string(),
            predicate: format!("pt://{name}"),
            direction: "forward".into(),
            kind: "hasOne".into(),
            max_count: Some(1),
            target_class_name: "Parent".into(),
            target_class_uri: "pt://Parent".into(),
        }
    }

    #[test]
    fn a_relation_named_title_does_not_replace_the_outline_title() {
        let mut name = scalar("name");
        name.identity = true;
        let shape = ModelShape {
            target_class: "Budget".into(),
            shape_uri: "BudgetShape".into(),
            properties: vec![name],
            include_relations: vec![forward("title"), forward("about")],
            interpretation_hint: None,
        };
        let instance = json!({
            "id": "pt://budget/1",
            "name": "Budget",
            "title": "app://parent",
            "about": "pt://topic/1",
        });
        let row = outline_row(&shape, &instance);
        assert_eq!(row["id"], "pt://budget/1");
        assert_eq!(row["title"], "Budget");
        assert_eq!(row["relation:title"], "app://parent");
        assert_eq!(row["about"], "pt://topic/1");
        assert!(row.get("relation:about").is_none());
    }
}
