//! One model query over several classes: a union (`classNames`), or the concrete classes of an
//! abstract class.
//!
//! The union is one read of its classes ([`super::read::read_roots`]), so the store filters,
//! orders and pages it as it does one class. What a union adds is here: which class a record of
//! two of them is read as, and the class keys on each row.
//!
//! - `where` on a property a class does not declare excludes that class's rows, the same answer a
//!   per-class query gives. A record of several requested classes is kept when any of its readings
//!   passes, and is read as one that does.
//! - `order` sorts rows without the value last in both directions, then by id. It may name
//!   `__subjectClass` / `__subjectClasses`, which sort on the values below.
//! - `limit` / `offset` apply once over the union; `totalCount` is the union after `where`.
//! - Every row carries `__subjectClass` (the class it was read as: the key it was asked for by)
//!   and `__subjectClasses` (every class it conforms to, by target class IRI, read from its links
//!   by [`subject_class_iris_of_with_pending`]), as polymorphic members do.

use super::abstract_classes::AbstractIndex;
use super::containment::ContainmentEdge;
use super::late::{compare_values, extract_sort_value};
use super::read::{ids_at, read_roots};
use super::rows::{SUBJECT_CLASSES_KEY, SUBJECT_CLASS_KEY};
use super::types::{
    ModelQueryInput, ModelQueryResult, ModelShape, OrderDirection, Scope, ShapeResolver,
    WhereCondition,
};
use crate::perspectives::shacl_parser::class_name_of;
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::perspectives::subject_classes_of::{
    membership_triples, subject_class_iris_of_with_pending,
};
use anyhow::{anyhow, Error};
use serde_json::Value;
use std::cmp::{Ordering, Reverse};
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

/// The classes a model query reads: one, or a union.
///
/// A one-element union is still a union: its rows carry `__subjectClass`, which
/// a single-class query's rows do not.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum QueryClasses {
    One(String),
    Union(Vec<String>),
}

impl From<&str> for QueryClasses {
    fn from(name: &str) -> Self {
        QueryClasses::One(name.to_string())
    }
}

impl From<String> for QueryClasses {
    fn from(name: String) -> Self {
        QueryClasses::One(name)
    }
}

impl QueryClasses {
    /// A union over `names`, sorted and without duplicates, so that two
    /// subscriptions naming the same classes in another order share one entry.
    pub fn union(mut names: Vec<String>) -> Self {
        names.sort();
        names.dedup();
        QueryClasses::Union(names)
    }

    pub fn names(&self) -> &[String] {
        match self {
            QueryClasses::One(name) => std::slice::from_ref(name),
            QueryClasses::Union(names) => names,
        }
    }
}

/// The reads a union cannot answer, whatever its classes. A query over an
/// abstract class checks these before it resolves its classes, so whether it is
/// refused does not depend on what happens to be installed.
pub(crate) fn refuse_union_reads(query: &ModelQueryInput) -> Result<(), Error> {
    // A per-anchor limit and a walk pick their rows inside the store, once per
    // class, so `limitPerAnchor: 5` would keep five per anchor *per class*.
    if let Some(Scope::Traverse {
        limit_per_anchor,
        levels,
        ..
    }) = &query.parent
    {
        if limit_per_anchor.is_some() || levels.is_some() {
            return Err(anyhow!(
                "classNames / abstract class: a parent scope with `limitPerAnchor` or `levels` \
                 is not supported over several classes — each class would slice its own rows \
                 per anchor. Page the union with `limit`/`offset`, or query one class at a time."
            ));
        }
    }
    // A dotted key sorts on a related record, which needs every class to
    // declare that relation.
    if let Some(order) = &query.order {
        if let Some((key, _)) = order.iter().find(|(k, _)| k.contains('.')) {
            return Err(anyhow!(
                "classNames / abstract class: order key '{key}' sorts on a relation, which is \
                 not supported over several classes. Order by a property, a timestamp or a `$` \
                 projection count."
            ));
        }
    }
    Ok(())
}

/// A read over several classes, each paired with the name or IRI it was asked by: a union, or the
/// concrete classes of an abstract class. Each row carries `__subjectClass` (that name) and
/// `__subjectClasses` (every class the record conforms to, by class IRI). A record of several of
/// the classes is read as the first that `preferClasses` names, else as the most specific, among
/// those that it passes the query as.
pub async fn read_union(
    stop: &EvalStop,
    store: &SparqlStore,
    requested: &[(String, Arc<ModelShape>)],
    input: &ModelQueryInput,
    resolver: &dyn ShapeResolver,
    abstracts: Option<&AbstractIndex>,
    containment: &[ContainmentEdge],
) -> Result<ModelQueryResult, Error> {
    if requested.is_empty() {
        return Err(anyhow!("classNames: name at least one class"));
    }
    refuse_union_reads(input)?;
    let preferred = input.prefer_classes.as_deref().unwrap_or(&[]);
    let mut classes: Vec<(String, Arc<ModelShape>)> = requested.to_vec();
    classes.sort_by_cached_key(|(name, shape)| {
        let iri = &shape.target_class;
        let preference = preferred
            .iter()
            .position(|want| want == name || want == iri || *want == class_name_of(iri))
            .unwrap_or(preferred.len());
        let weight = Reverse(membership_triples(shape).len());
        (preference, weight, class_name_of(iri), iri.clone())
    });
    let mut seen = HashSet::new();
    classes.retain(|(_, shape)| seen.insert(shape.target_class.clone()));
    let union = Union {
        stop,
        store,
        classes,
        resolver,
        abstracts,
        containment,
    };
    let by_class = input
        .order
        .iter()
        .flatten()
        .any(|(key, _)| key == SUBJECT_CLASS_KEY || key == SUBJECT_CLASSES_KEY);
    if by_class {
        union.ordered_by_class(input).await
    } else {
        union.read(input).await
    }
}

/// The classes of a union, in the order in which one claims a record of two of them.
struct Union<'a> {
    stop: &'a EvalStop,
    store: &'a SparqlStore,
    classes: Vec<(String, Arc<ModelShape>)>,
    resolver: &'a dyn ShapeResolver,
    abstracts: Option<&'a AbstractIndex>,
    containment: &'a [ContainmentEdge],
}

impl Union<'_> {
    /// The rows of `input`, each with its classes.
    async fn read(&self, input: &ModelQueryInput) -> Result<ModelQueryResult, Error> {
        let roots: Vec<Arc<ModelShape>> = self.classes.iter().map(|(_, s)| s.clone()).collect();
        let mut result = read_roots(
            self.stop,
            self.store,
            &roots,
            true,
            input,
            self.resolver,
            self.abstracts,
            self.containment,
        )
        .await?;
        let ids = ids_at(&result.instances, &[]);
        let dataset = self.store.for_query(input.link_status.as_ref());
        let conforms =
            subject_class_iris_of_with_pending(self.stop, &dataset, self.resolver, &ids, &[])?;
        for row in &mut result.instances {
            // One class alone is read without a rank, so its rows name no class yet.
            let read_as = row[SUBJECT_CLASS_KEY]
                .as_str()
                .unwrap_or(&roots[0].target_class)
                .to_string();
            let Some((name, _)) = self.classes.iter().find(|(_, s)| s.target_class == read_as)
            else {
                continue;
            };
            let all = row["id"]
                .as_str()
                .and_then(|id| conforms.get(id))
                .cloned()
                .unwrap_or_else(|| vec![read_as.clone()]);
            row[SUBJECT_CLASS_KEY] = Value::String(name.clone());
            row[SUBJECT_CLASSES_KEY] = Value::from(all);
        }
        Ok(result)
    }

    /// An order on `__subjectClass` or `__subjectClasses` sorts on what the rows carry, which the
    /// store does not hold: every record is read, sorted and cut here, then the page is read.
    async fn ordered_by_class(&self, input: &ModelQueryInput) -> Result<ModelQueryResult, Error> {
        let order = input.order.clone().unwrap_or_default();
        let all = ModelQueryInput {
            order: None,
            limit: None,
            offset: None,
            count: None,
            include: None,
            links: None,
            ..input.clone()
        };
        let mut members: Vec<(Vec<Value>, String)> = self
            .read(&all)
            .await?
            .instances
            .iter()
            .filter_map(|row| {
                let keys = order
                    .iter()
                    .map(|(key, _)| extract_sort_value(row, key))
                    .collect();
                Some((keys, row["id"].as_str()?.to_string()))
            })
            .collect();
        members.sort_by(|a, b| compare_union((&a.0, &a.1), (&b.0, &b.1), &order));
        let total_count = input.count.unwrap_or(false).then_some(members.len());
        let ids: Vec<String> = members
            .into_iter()
            .skip(input.offset.unwrap_or(0))
            .take(input.limit.unwrap_or(usize::MAX))
            .map(|(_, id)| id)
            .collect();
        if ids.is_empty() {
            return Ok(ModelQueryResult {
                instances: Vec::new(),
                total_count,
            });
        }
        let mut where_clause = input.where_clause.clone().unwrap_or_default();
        where_clause.insert("id".to_string(), WhereCondition::StringArray(ids.clone()));
        let page = ModelQueryInput {
            where_clause: Some(where_clause),
            order: None,
            limit: None,
            offset: None,
            count: None,
            ..input.clone()
        };
        let mut rows: HashMap<String, Value> = self
            .read(&page)
            .await?
            .instances
            .into_iter()
            .filter_map(|row| Some((row["id"].as_str()?.to_string(), row)))
            .collect();
        Ok(ModelQueryResult {
            instances: ids.iter().filter_map(|id| rows.remove(id)).collect(),
            total_count,
        })
    }
}

/// The order of two records of a union, each its values for the keys of `order` and its id.
///
/// Rows without a value are last in both directions, then the id breaks ties, as the store's
/// `ORDER BY` does: in a union "no value" is the common case (a class that does not declare the
/// key). [`super::late::sort_instances`] reverses the whole comparison, nulls included.
fn compare_union(
    a: (&[Value], &str),
    b: (&[Value], &str),
    order: &[(String, OrderDirection)],
) -> Ordering {
    for (i, (_, dir)) in order.iter().enumerate() {
        let av = a.0.get(i).unwrap_or(&Value::Null);
        let bv = b.0.get(i).unwrap_or(&Value::Null);
        let cmp = match (av.is_null(), bv.is_null()) {
            (true, true) => Ordering::Equal,
            (true, false) => Ordering::Greater,
            (false, true) => Ordering::Less,
            (false, false) => {
                let c = compare_values(av, bv);
                if *dir == OrderDirection::DESC {
                    c.reverse()
                } else {
                    c
                }
            }
        };
        if cmp != Ordering::Equal {
            return cmp;
        }
    }
    a.1.cmp(b.1)
}

#[cfg(test)]
#[path = "union_tests.rs"]
mod tests;
