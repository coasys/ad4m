//! Reads the rows of a compiled query ([`super::compile::compile`]) back into instances.
//!
//! A row has a side (`?_side`): `f` a forward link of a node, `r` a reverse link, `l` a Local
//! link, `t` and `u` the classes of a forward or reverse member, `k` a class of the node, `m` the
//! node is a member of its parent, `n` a count. A node is the id (`?_n`) under a parent (`?_u`)
//! at an include path (`?_path`, `""` for the page).

use super::compile::{IncludePlan, RowPlan};
use super::ir::IncludeSpec;
use super::read_shape::{ReadField, ReadShape, Shapes};
use super::utils::parse_literal_value;
use crate::perspectives::ordering::{
    create_strategy, parse_ordering_entries, COLLECTION_ORDER_PREDICATE,
};
use crate::perspectives::sparql_store::target_string;
use serde_json::{Map, Value};
use std::collections::HashMap;
use std::sync::Arc;

/// The key of a polymorphic member's class.
pub const SUBJECT_CLASS_KEY: &str = "__subjectClass";

/// The key of every class that a polymorphic member is of, the one it is read as first.
pub const SUBJECT_CLASSES_KEY: &str = "__subjectClasses";

/// The instances of a read, and the number of instances before the page when it was asked.
#[derive(Debug, Default)]
pub struct Instances {
    pub instances: Vec<Value>,
    pub total: Option<usize>,
}

#[derive(Debug, Clone)]
struct Link {
    predicate: String,
    target: String,
    time: String,
    author: String,
}

#[derive(Debug, Default)]
struct Node {
    forward: Vec<Link>,
    reverse: Vec<Link>,
    local: Vec<Link>,
    /// `(predicate, member, class)` of the members of forward and reverse relations.
    typed_forward: Vec<(String, String, String)>,
    typed_reverse: Vec<(String, String, String)>,
    /// `(field, value)` of the getters.
    getters: Vec<(String, String)>,
    classes: Vec<String>,
    member: bool,
    rank: Option<usize>,
}

type Key = (String, String, String);

struct Answer<'a> {
    plan: &'a RowPlan,
    shapes: &'a Shapes,
    nodes: HashMap<Key, Node>,
    /// The ids under one path and parent, in the order of the rows.
    children: HashMap<(String, String), Vec<String>>,
    counts: HashMap<(String, String), HashMap<String, usize>>,
}

fn text<'a>(row: &'a Value, key: &str) -> Option<&'a str> {
    row.get(key).and_then(Value::as_str)
}

/// The instances that the rows of `plan` hold.
pub fn instances(plan: &RowPlan, shapes: &Shapes, rows: &[Value]) -> Instances {
    let mut answer = Answer {
        plan,
        shapes,
        nodes: HashMap::new(),
        children: HashMap::new(),
        counts: HashMap::new(),
    };
    let mut total = None;
    for row in rows {
        if let Some(n) = text(row, "_total") {
            total = n.parse::<usize>().ok();
            continue;
        }
        answer.take(row);
    }
    let roots = answer
        .children
        .get(&(String::new(), String::new()))
        .cloned()
        .unwrap_or_default();
    let mut out = Vec::new();
    for id in roots {
        let node = &answer.nodes[&(String::new(), String::new(), id.clone())];
        if !node.member {
            continue;
        }
        let shape = match plan.classes.as_slice() {
            [one] => one.clone(),
            many => many[node.rank.unwrap_or(0).min(many.len() - 1)].clone(),
        };
        let mut value = answer.instance(
            "",
            "",
            &id,
            &shape,
            None,
            &plan.query.select,
            plan.query.aggregate.len(),
        );
        if plan.ranked {
            value.insert(
                SUBJECT_CLASS_KEY.to_string(),
                Value::String(shape.class_iri.clone()),
            );
        }
        out.push(Value::Object(value));
    }
    Instances {
        instances: out,
        total,
    }
}

impl<'a> Answer<'a> {
    fn take(&mut self, row: &Value) {
        let (Some(side), Some(id)) = (text(row, "_side"), text(row, "_n")) else {
            return;
        };
        let path = text(row, "_path").unwrap_or("").to_string();
        if side == "n" {
            if let (Some(alias), Some(n)) = (text(row, "_alias"), text(row, "_cnt")) {
                self.counts
                    .entry((path, id.to_string()))
                    .or_default()
                    .insert(alias.to_string(), n.parse().unwrap_or(0));
            }
            return;
        }
        let parent = text(row, "_u").unwrap_or("").to_string();
        let key = (path.clone(), parent.clone(), id.to_string());
        if !self.nodes.contains_key(&key) {
            self.children
                .entry((path, parent))
                .or_default()
                .push(id.to_string());
        }
        let node = self.nodes.entry(key).or_default();
        if let Some(rank) = text(row, "_class").and_then(|r| r.parse().ok()) {
            node.rank = Some(rank);
        }
        let predicate = text(row, "p").unwrap_or("").to_string();
        let target = || {
            let lexical = text(row, "o").unwrap_or("");
            target_string(
                lexical,
                text(row, "dt").unwrap_or(""),
                text(row, "iri") == Some("true"),
            )
        };
        let link = |target: String| Link {
            predicate: predicate.clone(),
            target,
            time: text(row, "t").unwrap_or("").to_string(),
            author: text(row, "a").unwrap_or("").to_string(),
        };
        match side {
            "f" => node.forward.push(link(target())),
            "r" => node.reverse.push(Link {
                // The other end of a reverse link is the member.
                target: text(row, "o").unwrap_or("").to_string(),
                ..link(String::new())
            }),
            "l" => node.local.push(link(target())),
            "g" => node.getters.push((predicate.clone(), target())),
            "t" | "u" => {
                let typed = (
                    predicate.clone(),
                    text(row, "o").unwrap_or("").to_string(),
                    text(row, "_c").unwrap_or("").to_string(),
                );
                if side == "t" {
                    node.typed_forward.push(typed);
                } else {
                    node.typed_reverse.push(typed);
                }
            }
            "k" => {
                // A class with two values of a required property gives one row per value.
                if let Some(c) = text(row, "_c").filter(|c| !node.classes.iter().any(|k| k == c)) {
                    node.classes.push(c.to_string());
                }
            }
            "m" => node.member = true,
            _ => {}
        }
    }

    /// The classes of a member that the relation does not name, the most specific first.
    fn classify(&self, node: &Node) -> Vec<Arc<ReadShape>> {
        let mut known: Vec<Arc<ReadShape>> = node
            .classes
            .iter()
            .filter_map(|c| self.shapes.get(c).cloned())
            .collect();
        known.sort_by(|a, b| {
            a.is_abstract
                .cmp(&b.is_abstract)
                .then(b.required.cmp(&a.required))
                .then(a.class_iri.cmp(&b.class_iri))
        });
        known.dedup_by(|a, b| a.class_iri == b.class_iri);
        known
    }

    /// The class to read a member as: the first that the caller prefers (by IRI or by name), else
    /// the most specific.
    fn chosen(known: &[Arc<ReadShape>], prefer: &[String]) -> Option<Arc<ReadShape>> {
        prefer
            .iter()
            .find_map(|want| {
                known.iter().find(|shape| {
                    shape.class_iri == *want
                        || crate::perspectives::shacl_parser::class_name_of(&shape.class_iri)
                            == *want
                })
            })
            .or_else(|| known.first())
            .cloned()
    }

    fn plans_at(&self, path: &str, shape: &ReadShape) -> Vec<&'a IncludePlan> {
        let mut out: Vec<&IncludePlan> = Vec::new();
        for p in self.plan.includes.iter().filter(|p| p.parent == path) {
            let fits = p
                .holder
                .as_ref()
                .is_none_or(|h| h.class_iri == shape.class_iri);
            if fits && !out.iter().any(|q| q.key == p.key) {
                out.push(p);
            }
        }
        out
    }

    #[allow(clippy::too_many_arguments)]
    fn instance(
        &self,
        path: &str,
        parent: &str,
        id: &str,
        shape: &ReadShape,
        spec: Option<&IncludeSpec>,
        select: &Option<Vec<String>>,
        aggregates: usize,
    ) -> Map<String, Value> {
        let _ = aggregates;
        let empty = Node::default();
        let node = self
            .nodes
            .get(&(path.to_string(), parent.to_string(), id.to_string()))
            .unwrap_or(&empty);
        let mut obj = Map::new();
        obj.insert("id".into(), Value::String(id.to_string()));
        obj.insert("baseExpression".into(), Value::String(id.to_string()));
        for field in &shape.fields {
            if field.getter.is_some() {
                Self::getter(&mut obj, node, field);
                continue;
            }
            if field.predicate.is_empty() {
                continue;
            }
            if field.relation {
                self.relation(&mut obj, node, field);
            } else if let Some(value) = self.value(node, field) {
                obj.insert(field.name.clone(), parse_literal_value(&value));
            }
        }
        self.times(&mut obj, node);

        // Read before an include replaces the ids of a relation by its members.
        let includes: Vec<(&IncludePlan, Option<Vec<String>>)> = self
            .plans_at(path, shape)
            .into_iter()
            .map(|plan| (plan, Self::crdt_order(&obj, plan)))
            .collect();
        for (plan, order) in includes {
            let child = if path.is_empty() {
                plan.key.clone()
            } else {
                format!("{path}/{}", plan.key)
            };
            let members = self.members(plan, &child, id, order.as_deref());
            obj.insert(plan.key.clone(), members);
        }
        for count in self.plan.counts.iter().filter(|c| c.path == path) {
            let found = self
                .counts
                .get(&(path.to_string(), id.to_string()))
                .and_then(|m| m.get(&count.alias));
            // A class without the relation has nothing to count: the key is absent.
            let value = match found {
                Some(n) => Value::from(*n),
                None if shape.field(&count.over).is_some_and(|f| f.projectable()) => Value::from(0),
                None => continue,
            };
            obj.insert(count.alias.clone(), value);
        }

        let keep = select
            .as_ref()
            .or_else(|| spec.and_then(|s| s.select.as_ref()));
        if let Some(keep) = keep {
            let wanted: Vec<String> = {
                let mut names = keep.clone();
                if let Some(s) = spec {
                    names.extend(s.include.keys().cloned());
                    names.extend(s.aggregate.iter().map(|a| a.r#as.clone()));
                } else {
                    names.extend(self.plan.query.include.keys().cloned());
                    names.extend(self.plan.query.aggregate.iter().map(|a| a.r#as.clone()));
                }
                names
            };
            obj.retain(|k, _| {
                matches!(
                    k.as_str(),
                    "id" | "baseExpression" | "__links" | SUBJECT_CLASS_KEY | SUBJECT_CLASSES_KEY
                ) || wanted.iter().any(|w| w == k)
            });
        }
        obj
    }

    /// The value of a getter field: an `ASK` gives a boolean, a scalar relation its first value or
    /// `null`, a list its values in the order of the relation, a scalar its first value.
    fn getter(obj: &mut Map<String, Value>, node: &Node, field: &ReadField) {
        let ask = field
            .getter
            .as_deref()
            .is_some_and(|g| g.trim().to_uppercase().starts_with("ASK"));
        let found: Vec<&str> = node
            .getters
            .iter()
            .filter(|(name, _)| name == &field.name)
            .map(|(_, v)| v.as_str())
            .collect();
        if ask {
            obj.insert(field.name.clone(), Value::Bool(found.contains(&"true")));
            return;
        }
        let targets: Vec<&str> = found
            .into_iter()
            .filter(|s| !s.is_empty() && *s != "None")
            .collect();
        if field.relation && !field.collection {
            let value = targets
                .first()
                .map(|t| Self::decode(field, t))
                .unwrap_or(Value::Null);
            obj.insert(field.name.clone(), value);
        } else if field.collection {
            let ordered = field.ordering.as_deref().and_then(|strategy| {
                let members: Vec<(String, String)> = targets
                    .iter()
                    .enumerate()
                    .map(|(i, t)| (t.to_string(), format!("{i:016}")))
                    .collect();
                let entries: Vec<String> = node
                    .forward
                    .iter()
                    .filter(|l| l.predicate == COLLECTION_ORDER_PREDICATE)
                    .map(|l| l.target.clone())
                    .collect();
                reorder_members(strategy, &members, &entries, &field.predicate)
            });
            let items = match ordered {
                Some(items) => items.iter().map(|t| Self::decode(field, t)).collect(),
                None => targets.iter().map(|t| Self::decode(field, t)).collect(),
            };
            obj.insert(field.name.clone(), Value::Array(items));
        } else if let Some(first) = targets.first() {
            obj.insert(field.name.clone(), Self::decode(field, first));
        }
    }

    /// The value of a field that holds one: the target of its latest link ([`supersedes`]).
    fn value(&self, node: &Node, field: &ReadField) -> Option<String> {
        let links = Self::links(node, field);
        let mut best: Option<&Link> = None;
        for l in links.iter().filter(|l| l.predicate == field.predicate) {
            if best.is_none_or(|b| supersedes((&l.time, &l.target), (&b.time, &b.target))) {
                best = Some(l);
            }
        }
        best.map(|l| l.target.clone())
    }

    fn links<'n>(node: &'n Node, field: &ReadField) -> &'n [Link] {
        if field.local {
            &node.local
        } else if field.reverse {
            &node.reverse
        } else {
            &node.forward
        }
    }

    fn decode(field: &ReadField, target: &str) -> Value {
        if field.scalar && target.starts_with("literal:") {
            parse_literal_value(target)
        } else {
            Value::String(target.to_string())
        }
    }

    fn relation(&self, obj: &mut Map<String, Value>, node: &Node, field: &ReadField) {
        let mut members: Vec<(&str, &str)> = Self::links(node, field)
            .iter()
            .filter(|l| l.predicate == field.predicate)
            .map(|l| (l.target.as_str(), l.time.as_str()))
            .collect();
        members.sort_by(|a, b| (a.1, a.0).cmp(&(b.1, b.0)));
        if let Some(class) = self.shapes.member_class(field) {
            let typed = if field.reverse {
                &node.typed_reverse
            } else {
                &node.typed_forward
            };
            members.retain(|(t, _)| {
                typed
                    .iter()
                    .any(|(p, o, c)| p == &field.predicate && o == t && c == class)
            });
        }
        if !field.collection {
            let winner = if field.reverse {
                members.first().map(|(t, _)| *t)
            } else {
                members.last().map(|(t, _)| *t)
            };
            match winner {
                Some(t) => {
                    obj.insert(field.name.clone(), Self::decode(field, t));
                }
                None if field.reverse => {
                    obj.insert(field.name.clone(), Value::Null);
                }
                None => {}
            }
            return;
        }
        let mut seen = std::collections::HashSet::new();
        members.retain(|(t, _)| seen.insert(*t));
        let ordered = field.ordering.as_deref().and_then(|strategy| {
            let entries: Vec<String> = node
                .forward
                .iter()
                .filter(|l| l.predicate == COLLECTION_ORDER_PREDICATE)
                .map(|l| l.target.clone())
                .collect();
            let pairs: Vec<(String, String)> = members
                .iter()
                .map(|(t, ts)| (t.to_string(), ts.to_string()))
                .collect();
            reorder_members(strategy, &pairs, &entries, &field.predicate)
        });
        let items: Vec<Value> = match ordered {
            Some(items) => items.iter().map(|t| Self::decode(field, t)).collect(),
            None => members
                .iter()
                .map(|(t, _)| Self::decode(field, t))
                .collect(),
        };
        if items.is_empty() && !field.reverse {
            return;
        }
        obj.insert(field.name.clone(), Value::Array(items));
    }

    /// The times of an instance and its author: those of its first and its last link. Of several
    /// authors of a link at the first instant, the lowest DID is the author.
    fn times(&self, obj: &mut Map<String, Value>, node: &Node) {
        let own = &node.forward;
        let first = |a: &&Link, b: &&Link| (&a.time, &a.author).cmp(&(&b.time, &b.author));
        let Some(created) = own.iter().min_by(first).cloned() else {
            return;
        };
        let updated = own.iter().map(|l| l.time.as_str()).max().unwrap_or("");
        obj.insert("createdAt".into(), Value::String(created.time.clone()));
        obj.insert("updatedAt".into(), Value::String(updated.to_string()));
        obj.insert("author".into(), Value::String(created.author.clone()));
        obj.insert("timestamp".into(), Value::String(created.time));
    }

    /// The order that an include of a CRDT-ordered relation shows its members in: that of the
    /// ids the relation itself reads in `obj`. The rows of the include come in the order of the
    /// links, which is not that order. `None` for an include with an `order` of its own, and for
    /// a relation with no ordering.
    fn crdt_order(obj: &Map<String, Value>, plan: &IncludePlan) -> Option<Vec<String>> {
        if !plan.spec.sort.is_empty() || plan.field.ordering.is_none() {
            return None;
        }
        let ids = obj.get(&plan.field.name)?.as_array()?;
        Some(
            ids.iter()
                .filter_map(|id| id.as_str().map(str::to_string))
                .collect(),
        )
    }

    /// The value of one include of the node `parent`.
    fn members(
        &self,
        plan: &IncludePlan,
        path: &str,
        parent: &str,
        order: Option<&[String]>,
    ) -> Value {
        let spec = &plan.spec;
        let mut ids = self
            .children
            .get(&(path.to_string(), parent.to_string()))
            .cloned()
            .unwrap_or_default();
        if let Some(order) = order {
            let place: std::collections::HashMap<&str, usize> = order
                .iter()
                .enumerate()
                .map(|(i, id)| (id.as_str(), i))
                .collect();
            ids.sort_by_key(|id| place.get(id.as_str()).copied().unwrap_or(usize::MAX));
        }
        let prefer: Vec<String> = spec
            .prefer_classes
            .iter()
            .chain(self.plan.query.prefer_classes.iter())
            .cloned()
            .collect();
        let mut out: Vec<Value> = Vec::new();
        for id in ids {
            let key = (path.to_string(), parent.to_string(), id.clone());
            let Some(node) = self.nodes.get(&key).filter(|n| n.member) else {
                continue;
            };
            if spec.ids {
                out.push(Value::String(id));
                continue;
            }
            let classes = if plan.polymorphic {
                self.classify(node)
            } else {
                plan.target.iter().cloned().collect()
            };
            let head = if plan.polymorphic {
                Self::chosen(&classes, &prefer)
            } else {
                classes.first().cloned()
            };
            match head.as_ref() {
                Some(shape) => {
                    let mut value = self.instance(path, parent, &id, shape, Some(spec), &None, 0);
                    if plan.polymorphic {
                        value.insert(
                            SUBJECT_CLASS_KEY.to_string(),
                            Value::String(shape.class_iri.clone()),
                        );
                        value.insert(
                            SUBJECT_CLASSES_KEY.to_string(),
                            Value::Array(
                                classes
                                    .iter()
                                    .map(|c| Value::String(c.class_iri.clone()))
                                    .collect(),
                            ),
                        );
                    }
                    out.push(Value::Object(value));
                }
                None => out.push(Value::String(id)),
            }
        }
        if spec.first || (!plan.field.collection && spec.over.is_none()) {
            out.into_iter().next().unwrap_or(Value::Null)
        } else {
            Value::Array(out)
        }
    }
}

/// Reorder `members` — `(target, timestamp)` — from the parent's ordering
/// entries.
///
/// `None` when there is nothing to apply: an unknown strategy, or no entries for
/// this relation. The caller's existing order stands, so a collection whose
/// ordering links have not synced yet, or whose strategy this executor does not
/// know, reads as an ordinary unordered relation rather than failing.
fn reorder_members(
    strategy_name: &str,
    members: &[(String, String)],
    ordering_targets: &[String],
    relation_predicate: &str,
) -> Option<Vec<String>> {
    let entries = parse_ordering_entries(ordering_targets, relation_predicate);
    if entries.is_empty() {
        return None;
    }
    let strategy = match create_strategy(strategy_name) {
        Ok(s) => s,
        Err(e) => {
            // `debug`, not `warn`: this fires once per instance per ordered
            // collection per query, so a `findAll` over 200 rows whose shape
            // names an unknown strategy would log 200 times for one stable
            // fact — the shape does not change between rows. The write side
            // warns once per save in `apply_collection_ordering`, which is the
            // actionable place.
            log::debug!("ordering: {e}");
            return None;
        }
    };
    Some(strategy.reconstruct(members, &entries))
}

/// Whether the link `(timestamp, target)` replaces `held` as the value of a single-valued
/// property: it is later, or as late and its target sorts after. A time that is no RFC 3339
/// instant sorts before every instant, and by its text among such times. The compiler writes
/// the same order as SPARQL (`compile::links`, `latest`), so a sort key is the value shown.
pub(crate) fn supersedes(link: (&str, &str), held: (&str, &str)) -> bool {
    order(link) > order(held)
}

fn order<'a>(
    (timestamp, target): (&'a str, &'a str),
) -> (
    Option<chrono::DateTime<chrono::FixedOffset>>,
    &'a str,
    &'a str,
) {
    match chrono::DateTime::parse_from_rfc3339(timestamp) {
        Ok(instant) => (Some(instant), "", target),
        Err(_) => (None, timestamp, target),
    }
}
