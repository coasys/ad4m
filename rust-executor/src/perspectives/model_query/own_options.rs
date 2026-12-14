//! Includes that set their own `linkStatus`.
//!
//! One query reads one set of links, so such an include is not part of the query around it. That
//! query gives the ids that the relation holds, under its own status; the members are then read
//! under the include's status (with its `where`, `order`, fields and includes) and put in place of
//! the ids. An include that sets no status, or the one it would inherit, stays in the query.

use super::read::read_model;
use super::read_shape::{ReadShape, Shapes};
use super::rows::{SUBJECT_CLASSES_KEY, SUBJECT_CLASS_KEY};
use super::types::{IncludeValue, ModelQueryInput, ShapeResolver, WhereCondition};
use super::union::read_union;
use super::{abstract_classes::AbstractIndex, containment::ContainmentEdge};
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::perspectives::subject_classes_of::concrete_subject_classes;
use anyhow::Error;
use serde_json::Value;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::sync::Arc;

/// One include with a status of its own: where it is, and the query of its members.
pub(super) struct OwnOptions {
    /// The include keys from a root instance down to the parents of the members.
    path: Vec<String>,
    key: String,
    /// The sub-query, with the status it inherits filled in.
    query: ModelQueryInput,
}

/// `input` without the includes that have a status of their own, and those includes.
pub(super) fn split(input: &ModelQueryInput) -> (ModelQueryInput, Vec<OwnOptions>) {
    let mut out = Vec::new();
    let mut kept = input.clone();
    strip(&mut kept, &mut Vec::new(), &mut out);
    (kept, out)
}

fn strip(query: &mut ModelQueryInput, path: &mut Vec<String>, out: &mut Vec<OwnOptions>) {
    let status = query.link_status.clone();
    let Some(include) = query.include.as_mut() else {
        return;
    };
    let mut own: Vec<String> = Vec::new();
    for (key, value) in include.iter_mut() {
        let IncludeValue::SubQuery(sub) = value else {
            continue;
        };
        let sub_status = sub.link_status.clone().or_else(|| status.clone());
        let differs = sub_status != status;
        sub.link_status = sub_status;
        if differs {
            own.push(key.clone());
        } else {
            path.push(key.clone());
            strip(sub, path, out);
            path.pop();
        }
    }
    own.sort();
    for key in own {
        if let Some(IncludeValue::SubQuery(sub)) = include.remove(&key) {
            // The parents must still say which members they hold.
            if let Some(selected) = query.properties.as_mut() {
                if !selected.contains(&key) {
                    selected.push(key.clone());
                }
            }
            out.push(OwnOptions {
                path: path.clone(),
                key,
                query: *sub,
            });
        }
    }
}

/// What the read of the members needs besides the include.
pub(super) struct Members<'a> {
    pub stop: &'a EvalStop,
    /// The handle the query was given, before its `linkStatus` selected the links.
    pub store: &'a SparqlStore,
    pub shapes: &'a Shapes,
    pub resolver: &'a dyn ShapeResolver,
    pub abstracts: Option<&'a AbstractIndex>,
    pub containment: &'a [ContainmentEdge],
}

/// The values at `path` under `instances`, each with the class it was read as.
fn parents<'v>(
    shapes: &Shapes,
    instances: &'v mut [Value],
    roots: &[Arc<ReadShape>],
    path: &[String],
) -> Vec<(&'v mut Value, Arc<ReadShape>)> {
    let read_as = |value: &Value, declared: Option<&Arc<ReadShape>>| {
        value[SUBJECT_CLASS_KEY]
            .as_str()
            .and_then(|iri| shapes.get(iri))
            .or(declared)
            .cloned()
    };
    let only_root = roots.first().filter(|_| roots.len() == 1);
    let mut level: Vec<(&'v mut Value, Arc<ReadShape>)> = instances
        .iter_mut()
        .filter_map(|v| read_as(v, only_root).map(|c| (v, c)))
        .collect();
    for key in path {
        let mut next = Vec::new();
        for (value, class) in level {
            let target = class
                .field(key)
                .and_then(|f| f.target.as_deref())
                .and_then(|t| shapes.get(t));
            let children: Vec<&'v mut Value> = match value.get_mut(key) {
                Some(Value::Array(items)) => items.iter_mut().collect(),
                Some(one) => vec![one],
                None => Vec::new(),
            };
            next.extend(
                children
                    .into_iter()
                    .filter(|c| c.is_object())
                    .filter_map(|c| read_as(c, target).map(|class| (c, class))),
            );
        }
        level = next;
    }
    level
}

/// The ids a relation value holds, before the members are put in.
fn held(value: &Value) -> Vec<String> {
    match value {
        Value::Array(items) => items
            .iter()
            .filter_map(|v| v.as_str().map(str::to_string))
            .collect(),
        Value::String(s) => vec![s.clone()],
        _ => Vec::new(),
    }
}

/// The condition `id` is one of `ids`.
fn id_in(ids: Vec<String>) -> BTreeMap<String, WhereCondition> {
    BTreeMap::from([("id".to_string(), WhereCondition::StringArray(ids))])
}

impl Members<'_> {
    /// Put the members of one include into `instances`, which are instances of `roots`.
    pub(super) async fn put(
        &self,
        instances: &mut [Value],
        roots: &[Arc<ReadShape>],
        include: &OwnOptions,
    ) -> Result<(), Error> {
        let key = &include.key;
        // One read for each class that a parent's relation names; `None` reads each member as the
        // class it is.
        let mut groups: HashMap<Option<String>, HashSet<String>> = HashMap::new();
        let mut found = parents(self.shapes, instances, roots, &include.path);
        let mut wanted: Vec<Option<Option<String>>> = Vec::with_capacity(found.len());
        for (parent, class) in &found {
            let Some(field) = class.field(key).filter(|f| f.relation) else {
                wanted.push(None);
                continue;
            };
            let target = field.target.as_deref().and_then(|t| self.shapes.get(t));
            let polymorphic = include.query.polymorphic.unwrap_or(field.polymorphic);
            let group = target
                .filter(|t| !t.is_abstract && !polymorphic)
                .map(|t| t.class_iri.clone());
            groups
                .entry(group.clone())
                .or_default()
                .extend(held(&parent[key.as_str()]));
            wanted.push(Some(group));
        }

        let mut members: HashMap<Option<String>, Vec<Value>> = HashMap::new();
        for (group, ids) in groups {
            let mut ids: Vec<String> = ids.into_iter().collect();
            ids.sort();
            let read = if ids.is_empty() {
                Vec::new()
            } else {
                self.read(group.as_deref(), ids, &include.query).await?
            };
            members.insert(group, read);
        }

        let offset = include.query.offset.unwrap_or(0);
        let limit = include.query.limit.unwrap_or(usize::MAX);
        for ((parent, class), group) in found.iter_mut().zip(wanted) {
            let Some(group) = group else { continue };
            let ids = held(&parent[key.as_str()]);
            let read = &members[&group];
            let id_of = |v: &Value| v["id"].as_str().map(str::to_string);
            let mut mine: Vec<Value> = if include.query.order.is_some() {
                read.iter()
                    .filter(|m| id_of(m).is_some_and(|id| ids.contains(&id)))
                    .cloned()
                    .collect()
            } else {
                ids.iter()
                    .filter_map(|id| {
                        read.iter()
                            .find(|m| id_of(m).as_ref() == Some(id))
                            .cloned()
                            // A member of no class stays its id, as in any polymorphic include.
                            .or_else(|| group.is_none().then(|| Value::String(id.clone())))
                    })
                    .collect()
            };
            mine = mine.into_iter().skip(offset).take(limit).collect();
            let many = class.field(key).is_some_and(|f| f.collection);
            parent[key.as_str()] = if many {
                Value::Array(mine)
            } else {
                mine.into_iter().next().unwrap_or(Value::Null)
            };
        }
        Ok(())
    }

    /// The instances of `class` (of any class, when `None`) among `ids` that `query` matches.
    async fn read(
        &self,
        class: Option<&str>,
        ids: Vec<String>,
        query: &ModelQueryInput,
    ) -> Result<Vec<Value>, Error> {
        let mut members = query.clone();
        members.limit = None;
        members.offset = None;
        members.count = None;
        members.polymorphic = None;
        members.where_clause = Some(match members.where_clause.take() {
            None => id_in(ids),
            Some(own) => BTreeMap::from([(
                "AND".to_string(),
                WhereCondition::SubClauses(vec![id_in(ids), own]),
            )]),
        });
        let result = match class {
            Some(class) => {
                let root = self.resolver.get_shape(class)?;
                Box::pin(read_model(
                    self.stop,
                    self.store,
                    std::slice::from_ref(&root),
                    &members,
                    self.resolver,
                    self.abstracts,
                    self.containment,
                ))
                .await?
            }
            None => {
                let requested = concrete_subject_classes(self.stop, self.store)?
                    .into_iter()
                    .filter_map(|name| self.resolver.get_shape(&name).ok())
                    .map(|shape| (shape.target_class.clone(), shape))
                    .collect::<Vec<_>>();
                if requested.is_empty() {
                    return Ok(Vec::new());
                }
                Box::pin(read_union(
                    self.stop,
                    self.store,
                    &requested,
                    &members,
                    self.resolver,
                    self.abstracts,
                    self.containment,
                ))
                .await?
            }
        };
        let mut instances = result.instances;
        if class.is_some() {
            for instance in &mut instances {
                if let Some(object) = instance.as_object_mut() {
                    object.remove(SUBJECT_CLASS_KEY);
                    object.remove(SUBJECT_CLASSES_KEY);
                }
            }
        }
        Ok(instances)
    }
}
