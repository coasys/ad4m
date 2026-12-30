//! What a `query-subscription-update` says changed.

use serde_json::{json, Map, Value};
use std::collections::HashMap;

/// Parse a stored result string as JSON; a string that is not JSON stays a
/// JSON string.
pub(super) fn result_json(result: &str) -> Value {
    serde_json::from_str(result).unwrap_or_else(|_| Value::String(result.to_string()))
}

/// The change of a result graph, which is a set of triples (each held as JSON).
pub(super) fn triples_delta<'a>(
    added: impl Iterator<Item = &'a String>,
    removed: impl Iterator<Item = &'a String>,
) -> Map<String, Value> {
    let triples = |held: &mut dyn Iterator<Item = &'a String>| {
        Value::Array(held.map(|t| result_json(t)).collect())
    };
    let (mut added, mut removed) = (added, removed);
    Map::from_iter([
        ("added".into(), triples(&mut added)),
        ("removed".into(), triples(&mut removed)),
    ])
}

/// The change from `old` to `new`.
///
/// - Model results (`{ instances, totalCount }`): `ids` (the new order, which
///   also defines membership), `upsert` (instances that are new or differ) and,
///   when the query asked for it, `totalCount`.
/// - Query results (a JSON array of rows): a row has no id, so rows are a
///   multiset: `added` and `removed` rows, or `result` when applying them
///   would not give the new row order.
/// - Anything else: `result`, which replaces the old result.
///
/// A result graph changes by `added` and `removed` triples ([`triples_delta`]).
pub(super) fn result_delta(old: &str, new: &str, is_model: bool) -> Map<String, Value> {
    let (old, new) = (result_json(old), result_json(new));
    let delta = if is_model {
        model_delta(&old, &new)
    } else {
        rows_delta(&old, &new)
    };
    delta.unwrap_or_else(|| Map::from_iter([("result".into(), new)]))
}

fn model_delta(old: &Value, new: &Value) -> Option<Map<String, Value>> {
    let instances = |v: &Value| -> Option<Vec<(String, Value)>> {
        v.get("instances")?
            .as_array()?
            .iter()
            .map(|i| Some((i.get("id")?.as_str()?.to_string(), i.clone())))
            .collect()
    };
    let old: HashMap<String, Value> = instances(old)?.into_iter().collect();
    let (ids, upsert): (Vec<String>, Vec<Option<Value>>) = instances(new)?
        .into_iter()
        .map(|(id, v)| {
            let changed = old.get(&id) != Some(&v);
            (id, changed.then_some(v))
        })
        .unzip();
    let mut delta = Map::from_iter([
        ("ids".into(), json!(ids)),
        (
            "upsert".into(),
            json!(upsert.into_iter().flatten().collect::<Vec<_>>()),
        ),
    ]);
    // Present only when the subscription asked for it (`count: true`).
    if let Some(total) = new.get("totalCount") {
        delta.insert("totalCount".into(), total.clone());
    }
    Some(delta)
}

fn rows_delta(old: &Value, new: &Value) -> Option<Map<String, Value>> {
    let (old, new) = (old.as_array()?, new.as_array()?);
    // Count each old row once by its serialised form; new rows consume counts.
    let mut unmatched: HashMap<String, (usize, &Value)> = HashMap::new();
    for row in old {
        unmatched.entry(row.to_string()).or_insert((0, row)).0 += 1;
    }
    let mut added = vec![];
    for row in new {
        match unmatched.get_mut(&row.to_string()) {
            Some((n, _)) if *n > 0 => *n -= 1,
            _ => added.push(row),
        }
    }
    let removed: Vec<&Value> = unmatched
        .into_values()
        .flat_map(|(n, row)| std::iter::repeat_n(row, n))
        .collect();
    // The client drops the first match of each removed row, then appends the
    // added rows. When that does not give `new` in order (an `ORDER BY`
    // put a row mid-list), send the whole result instead.
    let mut expected: Vec<&Value> = old.iter().collect();
    for row in &removed {
        if let Some(i) = expected.iter().position(|v| v == row) {
            expected.remove(i);
        }
    }
    expected.extend(added.iter().copied());
    if !expected.into_iter().eq(new.iter()) {
        return None;
    }
    Some(Map::from_iter([
        ("added".into(), json!(added)),
        ("removed".into(), json!(removed)),
    ]))
}

#[cfg(test)]
mod tests {
    use super::result_delta;
    use serde_json::{json, Value};

    #[test]
    fn model_delta_sends_the_new_order_and_changed_instances() {
        let old = json!({ "instances": [
            { "id": "a", "title": "A" }, { "id": "b", "title": "B" }, { "id": "c", "title": "C" }
        ], "totalCount": 3 });
        let new = json!({ "instances": [
            { "id": "c", "title": "C" }, { "id": "b", "title": "B2" }, { "id": "d", "title": "D" }
        ], "totalCount": 3 });
        let d = Value::Object(result_delta(&old.to_string(), &new.to_string(), true));
        assert_eq!(
            d,
            json!({
                "ids": ["c", "b", "d"],
                "upsert": [{ "id": "b", "title": "B2" }, { "id": "d", "title": "D" }],
                "totalCount": 3
            })
        );
    }

    #[test]
    fn query_delta_is_a_row_multiset() {
        let old = json!([{ "s": "x" }, { "s": "x" }, { "s": "y" }]);
        let new = json!([{ "s": "x" }, { "s": "z" }]);
        let d = result_delta(&old.to_string(), &new.to_string(), false);
        assert_eq!(d["added"], json!([{ "s": "z" }]));
        let mut removed = d["removed"].as_array().unwrap().clone();
        removed.sort_by_key(|r| r.to_string());
        assert_eq!(removed, vec![json!({ "s": "x" }), json!({ "s": "y" })]);
    }

    #[test]
    fn ordered_insertion_mid_list_sends_the_whole_result() {
        let old = json!([{ "s": "a" }, { "s": "c" }]);
        let new = json!([{ "s": "a" }, { "s": "b" }, { "s": "c" }]);
        let d = Value::Object(result_delta(&old.to_string(), &new.to_string(), false));
        assert_eq!(d, json!({ "result": new }));
    }

    #[test]
    fn appended_rows_stay_a_delta() {
        let old = json!([{ "s": "a" }, { "s": "b" }, { "s": "c" }]);
        let new = json!([{ "s": "a" }, { "s": "c" }, { "s": "d" }]);
        let d = Value::Object(result_delta(&old.to_string(), &new.to_string(), false));
        assert_eq!(
            d,
            json!({ "added": [{ "s": "d" }], "removed": [{ "s": "b" }] })
        );
    }

    #[test]
    fn unkeyable_results_are_replaced() {
        let d = Value::Object(result_delta("true", "false", false));
        assert_eq!(d, json!({ "result": false }));
        let d = Value::Object(result_delta("[]", "not json", true));
        assert_eq!(d, json!({ "result": "not json" }));
    }
}
