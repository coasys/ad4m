//! Runs a read of the compiler: the walks that one query cannot express, the query, the rows.
//!
//! A walk that keeps a number of instances for each anchor (`levels`, `limit_per_anchor`) or stops
//! at a depth (`max_depth`) takes one query for each depth. The instances that it reaches are then
//! read by id.

use super::abstract_classes::AbstractIndex;
use super::compile::{compile, iri, per_anchor, refuse, steps, total};
use super::containment::{has_child_only, ContainmentEdge};
use super::ir::{Filter, ReadQuery, Walk};
use super::late::{
    matches_where, read_before_window, resolve_language_transforms, returned, sort_instances,
    split_where, SplitWhere,
};
use super::links::{attach_links, resolve_link_keys};
use super::lower::{read_shapes, Lowering};
use super::own_options::{self, Members};
use super::read_shape::{ReadField, ReadShape, Shapes};
use super::rows::{self, Instances, SUBJECT_CLASS_KEY};
use super::shape::MissingShape;
use super::types::{IncludeValue, ModelQueryInput, ModelShape, ProjectionInput};
use super::types::{ModelQueryResult, Scope, ShapeResolver};
use super::union::refuse_union_reads;
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::perspectives::subject_classes_of::concrete_subject_classes;
use anyhow::Error;
use serde_json::Value;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::future::Future;
use std::pin::Pin;
use std::sync::Arc;

/// The ids that a filter requires, so the query can start from them.
fn required_ids(filter: &Filter) -> Option<Vec<String>> {
    match filter {
        Filter::And { and } => and.iter().find_map(required_ids),
        Filter::Leaf {
            field,
            op: super::ir::Op::Eq | super::ir::Op::In,
            value,
            ..
        } if field == "id" => {
            let items: Vec<&Value> = match value {
                Value::Array(a) => a.iter().collect(),
                one => vec![one],
            };
            items
                .iter()
                .map(|v| v.as_str().map(str::to_string))
                .collect()
        }
        _ => None,
    }
}

/// Refuse the walk options that cannot go together, because to ignore one gives a wrong answer.
fn check_walk(walk: &Walk) -> Result<(), Error> {
    if walk.levels.is_some() && walk.transitive {
        return refuse("`levels` and `transitive` are mutually exclusive");
    }
    if walk.levels.is_some() && walk.limit_per_anchor.is_some() {
        return refuse("`levels` and `limitPerAnchor` are mutually exclusive");
    }
    if walk.transitive && walk.limit_per_anchor.is_some() {
        return refuse("`limitPerAnchor` and `transitive` are mutually exclusive");
    }
    if walk.max_depth.is_some() && !walk.transitive {
        return refuse("`maxDepth` without `transitive`");
    }
    Ok(())
}

/// A relation that the includes of a query read as a class that is not stored here.
struct Unstored {
    /// The included relations that lead from the root instances to its holders.
    path: Vec<String>,
    predicate: String,
    reverse: bool,
    error: Error,
}

/// The relations that the includes of `holder` read whose class is not stored: [`MissingShape`].
/// An include that reads each member as the class it is does not need its target.
fn unstored_includes(
    holder: &ModelShape,
    include: Option<&BTreeMap<String, IncludeValue>>,
    resolver: &dyn ShapeResolver,
    path: &mut Vec<String>,
    out: &mut Vec<Unstored>,
) {
    for (key, value) in include.into_iter().flatten() {
        let (nested, polymorphic) = match value {
            IncludeValue::Bool(false) => continue,
            IncludeValue::Bool(true) => (None, None),
            IncludeValue::SubQuery(sub) => (sub.include.as_ref(), sub.polymorphic),
        };
        let Some(relation) = holder.include_relations.iter().find(|r| &r.name == key) else {
            continue;
        };
        let target = relation.target();
        if target.is_empty() || polymorphic.unwrap_or(relation.polymorphic) {
            continue;
        }
        match resolver.get_shape(target) {
            Ok(shape) => {
                path.push(key.clone());
                unstored_includes(&shape, nested, resolver, path, out);
                path.pop();
            }
            Err(error) if error.downcast_ref::<MissingShape>().is_some() => out.push(Unstored {
                path: path.clone(),
                predicate: relation.predicate.clone(),
                reverse: relation.direction == "reverse",
                error,
            }),
            Err(_) => {}
        }
    }
}

/// The ids of the instances that `path` leads to from `instances`.
pub(super) fn ids_at(instances: &[Value], path: &[String]) -> Vec<String> {
    let mut nodes: Vec<&Value> = instances.iter().collect();
    for key in path {
        nodes = nodes
            .into_iter()
            .flat_map(|node| match node.get(key) {
                Some(Value::Array(members)) => members.iter().collect(),
                Some(member) => vec![member],
                None => Vec::new(),
            })
            .collect();
    }
    nodes
        .into_iter()
        .filter_map(|node| node["id"].as_str().map(str::to_string))
        .collect()
}

/// An include reads a class that is not stored only when an instance that was read has a member to
/// read as it: then the query fails with [`MissingShape`], so the caller can wait for the class to
/// arrive.
fn require_include_shapes(
    stop: &EvalStop,
    dataset: &SparqlStore,
    instances: &[Value],
    unstored: Vec<Unstored>,
) -> Result<(), Error> {
    for missing in unstored {
        let holders: Vec<String> = ids_at(instances, &missing.path)
            .iter()
            .filter_map(|id| iri(id).ok())
            .collect();
        if holders.is_empty() {
            continue;
        }
        let predicate = iri(&missing.predicate)?;
        let link = if missing.reverse {
            format!("?member {predicate} ?holder")
        } else {
            format!("?holder {predicate} ?member")
        };
        let sparql = format!(
            "SELECT ?member WHERE {{ VALUES ?holder {{ {} }} {link} . }} LIMIT 1",
            holders.join(" ")
        );
        let found: Vec<Value> = serde_json::from_str(&dataset.query_arbitrary(stop, &sparql)?)?;
        if !found.is_empty() {
            return Err(missing.error);
        }
    }
    Ok(())
}

/// The class names that the projections of a query name, at any depth.
fn projection_targets(
    include: Option<&BTreeMap<String, IncludeValue>>,
    projections: Option<&BTreeMap<String, ProjectionInput>>,
    out: &mut Vec<String>,
) {
    for p in projections.into_iter().flatten().map(|(_, p)| p) {
        if let Some(name) = p.target_class_name.as_deref().filter(|n| !n.is_empty()) {
            if !out.iter().any(|o| o == name) {
                out.push(name.to_string());
            }
        }
    }
    for value in include.into_iter().flatten().map(|(_, v)| v) {
        if let IncludeValue::SubQuery(sub) = value {
            projection_targets(sub.include.as_ref(), sub.projections.as_ref(), out);
        }
    }
}

/// Refuse a scope that combines options with no single meaning.
///
/// The scope's documentation promises these combinations are mutually
/// exclusive; honouring only one of them silently would be a wrong answer
/// that looks like a right one, so they are refused up front.
fn refuse_unanswerable_scope(query_input: &ModelQueryInput) -> Result<(), Error> {
    let Some(Scope::Traverse {
        predicate,
        transitive,
        limit_per_anchor,
        levels,
        max_depth,
        ..
    }) = &query_input.parent
    else {
        return Ok(());
    };
    if levels.is_some() && *transitive {
        return Err(Error::msg(
            "Traverse scope: `levels` and `transitive` are mutually exclusive — a bounded \
             walk names its depths, a transitive path reaches everything. Use one.",
        ));
    }
    if levels.is_some() && limit_per_anchor.is_some() {
        return Err(Error::msg(
            "Traverse scope: `levels` and `limitPerAnchor` are mutually exclusive — the walk \
             applies its own per-anchor limit at every depth, so a separate one has no place \
             to act. Put the first level's breadth in `levels[0]`.",
        ));
    }
    if max_depth.is_some() && !*transitive {
        return Err(Error::msg(
            "Traverse scope: `maxDepth` bounds a transitive walk. Set `transitive: true`, or \
             leave it out for one step.",
        ));
    }
    // A containment walk is made in the executor over every edge, with no
    // per-level breadth.
    if predicate.is_none() && levels.is_some() {
        return Err(Error::msg(
            "Traverse scope: `levels` needs a `predicate`. A containment walk (no predicate) \
             takes `transitive` and `maxDepth`.",
        ));
    }
    if predicate.is_none() && *transitive && limit_per_anchor.is_some() {
        return Err(Error::msg(
            "Traverse scope: `limitPerAnchor` is not supported on a transitive containment \
             walk. Bound it with `maxDepth`, or page the result with `limit`.",
        ));
    }
    Ok(())
}

/// The instances that the model query `input` asks of the classes `roots`: the lowered query, then
/// what the store query does not give. That is the values of the language-backed properties and
/// the signed links that `input.links` names, for the root instances. One root is a class read on
/// its own; several are a union or the concrete classes of an abstract class (each read through its
/// view), and their rows carry `__subjectClass`.
pub async fn read_model(
    stop: &EvalStop,
    store: &SparqlStore,
    roots: &[Arc<ModelShape>],
    input: &ModelQueryInput,
    resolver: &dyn ShapeResolver,
    abstracts: Option<&AbstractIndex>,
    containment: &[ContainmentEdge],
) -> Result<ModelQueryResult, Error> {
    let union = roots.len() > 1;
    read_roots(
        stop,
        store,
        roots,
        union,
        input,
        resolver,
        abstracts,
        containment,
    )
    .await
}

/// [`read_model`], with `union` set when the read is over a union (also of one class).
#[allow(clippy::too_many_arguments)]
pub(super) async fn read_roots(
    stop: &EvalStop,
    store: &SparqlStore,
    roots: &[Arc<ModelShape>],
    union: bool,
    input: &ModelQueryInput,
    resolver: &dyn ShapeResolver,
    abstracts: Option<&AbstractIndex>,
    containment: &[ContainmentEdge],
) -> Result<ModelQueryResult, Error> {
    // A perspective that resolved no containment reads it as `has_child` alone.
    let default_edges = has_child_only();
    let containment = if containment.is_empty() {
        default_edges.as_slice()
    } else {
        containment
    };
    refuse_unanswerable_scope(input)?;
    let (kept, own_options) = own_options::split(input);
    let whole = input;
    let input = &kept;
    let mut unstored = Vec::new();
    for root in roots {
        let include = input.include.as_ref();
        unstored_includes(root, include, resolver, &mut Vec::new(), &mut unstored);
    }
    let dataset = store.for_query(input.link_status.as_ref());
    // A projection that names a class reads its members as that class.
    let mut named: Vec<String> = Vec::new();
    projection_targets(
        input.include.as_ref(),
        input.projections.as_ref(),
        &mut named,
    );
    let mut shapes = read_shapes(roots, resolver, abstracts, &named);
    // Members of a polymorphic relation are read as any class that the perspective holds.
    if shapes.all().any(|s| {
        s.fields
            .iter()
            .any(|f| f.relation && (f.polymorphic || f.untyped))
    }) {
        let mut registered = concrete_subject_classes(stop, store)?;
        registered.extend(named);
        shapes = read_shapes(roots, resolver, abstracts, &registered);
    }
    let classes: Vec<Arc<ReadShape>> = roots
        .iter()
        .filter_map(|r| shapes.get(&r.target_class).cloned())
        .collect();
    if union {
        refuse_union_reads(input)?;
    }
    let lowering = Lowering {
        classes: &classes,
        shapes: &shapes,
        containment,
    };
    // The includes that are read on their own are refused or accepted with the rest.
    if !own_options.is_empty() {
        lowering.query(whole)?;
    }
    let mut query = lowering.query(input)?;
    query.union = union;
    let (mut found, decoded) = match &late_reads(roots, input)? {
        Some(late) => {
            // The candidates keep the conditions that the store answers.
            if let Some(split) = &late.filter {
                let stored = ModelQueryInput {
                    where_clause: Some(split.store.clone()).filter(|c| !c.is_empty()),
                    ..input.clone()
                };
                query.filter = lowering.query(&stored)?.filter;
            }
            read_late(
                stop, &dataset, roots, &classes, &shapes, input, &query, late,
            )
            .await?
        }
        None => (
            read(stop, &dataset, &classes, &query, &shapes)?,
            HashSet::new(),
        ),
    };
    require_include_shapes(stop, &dataset, &found.instances, unstored)?;
    let requested = input.links.as_deref().unwrap_or_default();
    let returned = returned(input);
    let finish = Finish {
        stop,
        dataset: &dataset,
        shapes: &shapes,
    };
    for root in roots {
        let own: Vec<usize> = (0..found.instances.len())
            .filter(|&i| {
                roots.len() == 1
                    || found.instances[i][SUBJECT_CLASS_KEY].as_str() == Some(&root.target_class)
            })
            .collect();
        // A class read on its own refuses a `links` key it cannot resolve whatever it finds: no
        // rows must not read as "no such links".
        if own.is_empty() && roots.len() > 1 {
            continue;
        }
        let mut mine: Vec<Value> = own.iter().map(|&i| found.instances[i].clone()).collect();
        let link_keys = resolve_link_keys(root, requested)?;
        attach_links(stop, &dataset, root, &link_keys, &mut mine).await?;
        resolve_language_transforms(root, &mut mine, |name| {
            !decoded.contains(name)
                && returned
                    .as_ref()
                    .is_none_or(|r| r.iter().any(|k| k == name))
        })
        .await?;
        if let Some(holder) = shapes.get(&root.target_class) {
            finish.included(holder, input, &mut mine).await?;
        }
        for (i, value) in own.into_iter().zip(mine) {
            found.instances[i] = value;
        }
    }
    let members = Members {
        stop,
        store,
        shapes: &shapes,
        resolver,
        abstracts,
        containment,
    };
    for include in &own_options {
        members.put(&mut found.instances, &classes, include).await?;
    }
    Ok(ModelQueryResult {
        instances: found.instances,
        total_count: found.total,
    })
}

/// What the `where` and the `order` of a query read of the properties that a language holds: the
/// store has the address of each value, not the value.
struct Late {
    filter: Option<SplitWhere>,
    sort: bool,
}

/// The late reads of `input`, if it has any: a `where` that names a property that a language
/// holds, or a sort on a field inside one (`file.name`).
fn late_reads(roots: &[Arc<ModelShape>], input: &ModelQueryInput) -> Result<Option<Late>, Error> {
    let held = |name: &str| {
        roots.iter().flat_map(|r| &r.properties).any(|p| {
            p.name == name
                && p.direction.as_deref() != Some("reverse")
                && p.resolve_language
                    .as_deref()
                    .is_some_and(|l| l != "literal")
        })
    };
    let filter = match &input.where_clause {
        Some(clause) => Some(split_where(clause, held)?).filter(|s| !s.late.is_empty()),
        None => None,
    };
    let sort = input
        .order
        .iter()
        .flatten()
        .any(|(key, _)| key.split_once('.').is_some_and(|(first, _)| held(first)));
    if !(filter.is_some() || sort) {
        return Ok(None);
    }
    // A per-anchor bound chooses each anchor's instances in the store, before a language value
    // is read: it would choose by values the late filter and order never saw.
    if let Some(Scope::Traverse {
        limit_per_anchor,
        levels,
        ..
    }) = &input.parent
    {
        if limit_per_anchor.is_some() || levels.is_some() {
            return Err(Error::msg(
                "Traverse scope: `limitPerAnchor` and `levels` choose each anchor's instances \
                 before a value that a Language resolves is read, so `where` and `order` \
                 cannot name such a property with them.",
            ));
        }
    }
    Ok(Some(Late { filter, sort }))
}

/// The instances of a read that has late reads. The store gives the candidates that agree with
/// `query`'s filter, which holds only what the store answers, in its order, with no window; the properties that the `where` and the `order` read are decoded for each; the
/// filter, the sort and the window then apply to the decoded values; the rest of the query is read
/// for the page alone. Returns the properties that are decoded already.
#[allow(clippy::too_many_arguments)]
async fn read_late(
    stop: &EvalStop,
    dataset: &SparqlStore,
    roots: &[Arc<ModelShape>],
    classes: &[Arc<ReadShape>],
    shapes: &Shapes,
    input: &ModelQueryInput,
    query: &ReadQuery,
    late: &Late,
) -> Result<(Instances, HashSet<String>), Error> {
    let candidates = ReadQuery {
        sort: if late.sort {
            Vec::new()
        } else {
            query.sort.clone()
        },
        limit: None,
        offset: None,
        select: None,
        include: Default::default(),
        count: false,
        ..query.clone()
    };
    let mut found = read(stop, dataset, classes, &candidates, shapes)?.instances;
    let before = read_before_window(input);
    // Each instance is decoded and tested as the class that it is read as.
    let mut kept = vec![true; found.len()];
    for root in roots {
        let own: Vec<usize> = (0..found.len())
            .filter(|&i| {
                roots.len() == 1 || found[i][SUBJECT_CLASS_KEY].as_str() == Some(&root.target_class)
            })
            .collect();
        let mut mine: Vec<Value> = own.iter().map(|&i| found[i].clone()).collect();
        resolve_language_transforms(root, &mut mine, |name| before.contains(name)).await?;
        for (i, value) in own.into_iter().zip(mine) {
            if let Some(split) = &late.filter {
                kept[i] = matches_where(&value, &split.late, root);
            }
            found[i] = value;
        }
    }
    let mut kept = kept.into_iter();
    found.retain(|_| kept.next().unwrap_or(true));
    if let (true, Some(order)) = (late.sort, &input.order) {
        sort_instances(&mut found, order);
    }
    let total = found.len();
    let page: Vec<Value> = found
        .into_iter()
        .skip(query.offset.unwrap_or(0))
        .take(query.limit.unwrap_or(usize::MAX))
        .collect();
    let ids: Vec<String> = page
        .iter()
        .filter_map(|i| i["id"].as_str().map(str::to_string))
        .collect();
    let mut rows: HashMap<String, Value> = if ids.is_empty() {
        HashMap::new()
    } else {
        let wanted = ReadQuery {
            filter: None,
            walk: None,
            ids: Some(ids),
            sort: Vec::new(),
            limit: None,
            offset: None,
            count: false,
            ..query.clone()
        };
        read(stop, dataset, classes, &wanted, shapes)?
            .instances
            .into_iter()
            .filter_map(|v| Some((v["id"].as_str()?.to_string(), v)))
            .collect()
    };
    let returned = returned(input);
    let mut instances: Vec<Value> = Vec::new();
    for decoded in page {
        let Some(mut row) = decoded["id"].as_str().and_then(|id| rows.remove(id)) else {
            continue;
        };
        for name in &before {
            let kept = returned.as_ref().is_none_or(|r| r.contains(name));
            if let (true, Some(value)) = (kept, decoded.get(name)) {
                row[name] = value.clone();
            }
        }
        instances.push(row);
    }
    Ok((
        Instances {
            instances,
            total: query.count.then_some(total),
        },
        before,
    ))
}

/// What the store query does not give the instances that an include reads: their signed links and
/// the values of their language-backed properties.
struct Finish<'a> {
    stop: &'a EvalStop,
    dataset: &'a SparqlStore,
    shapes: &'a Shapes,
}

impl Finish<'_> {
    /// The included instances of `instances`, which are of the class `holder` and were asked as
    /// `input` asks.
    fn included<'s>(
        &'s self,
        holder: &'s ReadShape,
        input: &'s ModelQueryInput,
        instances: &'s mut [Value],
    ) -> Pin<Box<dyn Future<Output = Result<(), Error>> + Send + 's>> {
        Box::pin(async move {
            let mut asks: Vec<(String, ModelQueryInput)> = Vec::new();
            for (key, value) in input.include.iter().flatten() {
                match value {
                    IncludeValue::Bool(true) => {
                        asks.push((key.clone(), ModelQueryInput::default()))
                    }
                    IncludeValue::SubQuery(sub) => asks.push((key.clone(), (**sub).clone())),
                    IncludeValue::Bool(false) => {}
                }
            }
            for (key, projection) in input.projections.iter().flatten() {
                if !projection.count {
                    asks.push((key.clone(), ModelQueryInput::default()));
                }
            }
            for (key, sub) in asks {
                let projection = input.projections.as_ref().and_then(|p| p.get(&key));
                let relation = projection.map_or(key.as_str(), |p| p.from.as_str());
                let Some(field) = holder.field(relation) else {
                    continue;
                };
                let mut field = field.clone();
                // A projection can name the class of members that the relation does not.
                field.target = field.target.or_else(|| {
                    let name = projection?.target_class_name.as_deref()?;
                    self.shapes.named(name).map(|s| s.class_iri.clone())
                });
                self.members(&field, &key, &sub, instances).await?;
            }
            Ok(())
        })
    }

    /// The members under `key` of each of `instances`, grouped by class.
    async fn members(
        &self,
        field: &ReadField,
        key: &str,
        sub: &ModelQueryInput,
        instances: &mut [Value],
    ) -> Result<(), Error> {
        let mut members: Vec<Value> = Vec::new();
        let mut slots: Vec<(usize, Option<usize>)> = Vec::new();
        for (i, instance) in instances.iter_mut().enumerate() {
            match instance.get_mut(key) {
                Some(Value::Array(list)) => {
                    for (j, member) in list.iter_mut().enumerate() {
                        if member.is_object() {
                            members.push(member.take());
                            slots.push((i, Some(j)));
                        }
                    }
                }
                Some(member @ Value::Object(_)) => {
                    members.push(member.take());
                    slots.push((i, None));
                }
                _ => {}
            }
        }
        let mut classes: BTreeMap<String, Vec<usize>> = BTreeMap::new();
        for (k, member) in members.iter().enumerate() {
            let class = member[SUBJECT_CLASS_KEY]
                .as_str()
                .map(str::to_string)
                .or_else(|| field.target.clone());
            if let Some(class) = class {
                classes.entry(class).or_default().push(k);
            }
        }
        let requested = sub.links.as_deref().unwrap_or_default();
        let returned = returned(sub);
        for (class, indices) in classes {
            let Some(shape) = self.shapes.get(&class) else {
                continue;
            };
            let Some(model) = shape.model.as_ref() else {
                continue;
            };
            let mut group: Vec<Value> = indices.iter().map(|&k| members[k].take()).collect();
            let link_keys = resolve_link_keys(model, requested)?;
            attach_links(self.stop, self.dataset, model, &link_keys, &mut group).await?;
            resolve_language_transforms(model, &mut group, |name| {
                returned
                    .as_ref()
                    .is_none_or(|r| r.iter().any(|k| k == name))
            })
            .await?;
            self.included(shape, sub, &mut group).await?;
            for (&k, value) in indices.iter().zip(group) {
                members[k] = value;
            }
        }
        for ((i, j), member) in slots.into_iter().zip(members) {
            match (j, instances[i].get_mut(key)) {
                (Some(j), Some(Value::Array(list))) => list[j] = member,
                (None, Some(slot)) => *slot = member,
                _ => {}
            }
        }
        Ok(())
    }
}

struct Reader<'a> {
    stop: &'a EvalStop,
    store: &'a SparqlStore,
    classes: &'a [Arc<ReadShape>],
    shapes: &'a Shapes,
}

/// The instances that `query` asks of `classes`.
pub fn read(
    stop: &EvalStop,
    store: &SparqlStore,
    classes: &[Arc<ReadShape>],
    query: &ReadQuery,
    shapes: &Shapes,
) -> Result<Instances, Error> {
    Reader {
        stop,
        store,
        classes,
        shapes,
    }
    .read(query)
}

impl Reader<'_> {
    fn rows(&self, sparql: &str) -> Result<Vec<Value>, Error> {
        let json = self.store.query_arbitrary(self.stop, sparql)?;
        Ok(serde_json::from_str(&json)?)
    }

    /// One query of `query`. With a page, the total is the length of a short page, else one count
    /// query of its own.
    fn run(&self, query: &ReadQuery) -> Result<Instances, Error> {
        let (Some(limit), true) = (query.limit, query.count) else {
            return self.page(query);
        };
        let mut found = self.page(&ReadQuery {
            count: false,
            ..query.clone()
        })?;
        let offset = query.offset.unwrap_or(0);
        let rows = found.instances.len();
        found.total = Some(if rows < limit && (rows > 0 || offset == 0) {
            offset + rows
        } else {
            self.total(query)?
        });
        Ok(found)
    }

    fn page(&self, query: &ReadQuery) -> Result<Instances, Error> {
        let unadmitted = self.store.reads_unadmitted();
        let compiled = compile(self.classes, query, self.shapes, unadmitted)?;
        let rows = self.rows(&compiled.sparql)?;
        Ok(rows::instances(&compiled.plan, self.shapes, &rows))
    }

    /// How many instances `query` matches, whatever its page.
    fn total(&self, query: &ReadQuery) -> Result<usize, Error> {
        let unadmitted = self.store.reads_unadmitted();
        let rows = self.rows(&total(self.classes, query, self.shapes, unadmitted)?)?;
        Ok(rows
            .first()
            .and_then(|row| row.get("cnt"))
            .and_then(Value::as_str)
            .and_then(|n| n.parse().ok())
            .unwrap_or(0))
    }

    fn nothing(query: &ReadQuery) -> Instances {
        Instances {
            instances: Vec::new(),
            total: query.count.then_some(0),
        }
    }

    fn read(&self, query: &ReadQuery) -> Result<Instances, Error> {
        if let Some(walk) = &query.walk {
            check_walk(walk)?;
        }
        let mut query = query.clone();
        if query.walk.as_ref().is_some_and(|w| w.ids.is_empty()) {
            return Ok(Self::nothing(&query));
        }
        if query.ids.is_none() {
            query.ids = query.filter.as_ref().and_then(required_ids);
        }
        if query.ids.as_ref().is_some_and(Vec::is_empty) {
            return Ok(Self::nothing(&query));
        }
        let Some(walk) = query.walk.clone() else {
            return self.run(&query);
        };
        let bounds = walk
            .levels
            .clone()
            .or_else(|| walk.limit_per_anchor.map(|n| vec![n]));
        if bounds.is_some() && query.sort.len() > 1 {
            return refuse(
                "a per-anchor limit or `levels` selects its results by one order key: `order` \
                 must be one key, not several",
            );
        }
        let in_steps = bounds.is_some()
            || (walk.transitive && (!super::compile::is_path(&walk) || walk.max_depth.is_some()));
        if !in_steps {
            return self.run(&query);
        }

        // The walk chooses among all the instances that it reaches. The filter, the order and the
        // page then apply to what was reached.
        let reached = match &bounds {
            Some(bounds) => {
                let skip = if walk.levels.is_some() {
                    walk.ids.clone()
                } else {
                    Vec::new()
                };
                self.bounded(&query, bounds, skip)?
            }
            None => self.reachable(&walk)?,
        };
        let among: Vec<String> = match &query.ids {
            Some(ids) => reached.into_iter().filter(|r| ids.contains(r)).collect(),
            None => reached,
        };
        // A limit per anchor chooses what is read, not how many the walk matches; a limit of 0
        // reads nothing and still counts them.
        let whole_total = if query.count && walk.levels.is_none() && walk.limit_per_anchor.is_some()
        {
            Some(self.total(&ReadQuery {
                walk: Some(Walk {
                    limit_per_anchor: None,
                    ..walk.clone()
                }),
                ..query.clone()
            })?)
        } else {
            None
        };
        if among.is_empty() {
            return Ok(Instances {
                instances: Vec::new(),
                total: whole_total.or(query.count.then_some(0)),
            });
        }
        let mut chosen = ReadQuery {
            walk: None,
            ids: Some(among.clone()),
            ..query.clone()
        };
        // The order of a `levels` walk chooses the instances of each level; the instances then
        // come nearest first.
        if !query.sort.is_empty() && walk.levels.is_none() {
            let mut found = self.run(&chosen)?;
            if whole_total.is_some() {
                found.total = whole_total;
            }
            return Ok(found);
        }
        // With no order, the instances come nearest first.
        chosen.limit = None;
        chosen.offset = None;
        chosen.count = false;
        let found = self.run(&chosen)?;
        let mut by_id: std::collections::HashMap<String, Value> = found
            .instances
            .into_iter()
            .filter_map(|v| Some((v.get("id")?.as_str()?.to_string(), v)))
            .collect();
        let all: Vec<Value> = among.iter().filter_map(|id| by_id.remove(id)).collect();
        let from = query.offset.unwrap_or(0);
        let total = whole_total.or(query.count.then_some(all.len()));
        let page = all
            .into_iter()
            .skip(from)
            .take(query.limit.unwrap_or(usize::MAX))
            .collect();
        Ok(Instances {
            instances: page,
            total,
        })
    }

    /// The instances that a bounded walk reaches, breadth first. Each depth keeps the first
    /// `bound` instances of each anchor that agree with the filter, in the order of the query. The
    /// next depth starts from those. No id of `skip` is answered, and no instance twice.
    fn bounded(
        &self,
        query: &ReadQuery,
        levels: &[usize],
        skip: Vec<String>,
    ) -> Result<Vec<String>, Error> {
        let walk = query.walk.as_ref().expect("a walk");
        let mut seen: HashSet<String> = skip.into_iter().collect();
        let mut out: Vec<String> = Vec::new();
        let mut frontier = walk.ids.clone();
        for &bound in levels {
            if frontier.is_empty() || bound == 0 {
                break;
            }
            // Two anchors can reach one instance, so each anchor gives enough to fill its bound.
            let mut excluded: Vec<String> = seen.iter().cloned().collect();
            excluded.sort();
            let sparql = per_anchor(
                self.classes,
                query,
                self.shapes,
                &frontier,
                bound * frontier.len(),
                &excluded,
                self.store.reads_unadmitted(),
            )?;
            let rows = self.rows(&sparql)?;
            let mut next: Vec<String> = Vec::new();
            for anchor in &frontier {
                let mut kept = 0;
                for row in &rows {
                    if kept == bound {
                        break;
                    }
                    let (Some(a), Some(s)) = (
                        row.get("_a").and_then(Value::as_str),
                        row.get("s").and_then(Value::as_str),
                    ) else {
                        continue;
                    };
                    if a != anchor || seen.contains(s) {
                        continue;
                    }
                    seen.insert(s.to_string());
                    out.push(s.to_string());
                    next.push(s.to_string());
                    kept += 1;
                }
            }
            frontier = next;
        }
        Ok(out)
    }

    /// The nodes that a walk reaches through any node, nearest first: one query for each depth.
    fn reachable(&self, walk: &Walk) -> Result<Vec<String>, Error> {
        let mut seen: HashSet<String> = walk.ids.iter().cloned().collect();
        let mut out: Vec<String> = Vec::new();
        let mut frontier = walk.ids.clone();
        let mut depth = 0;
        while !frontier.is_empty() && depth < walk.max_depth.unwrap_or(usize::MAX) {
            let rows = self.rows(&steps(walk, &frontier)?)?;
            let mut next: Vec<String> = Vec::new();
            for row in &rows {
                let Some(s) = row.get("s").and_then(Value::as_str) else {
                    continue;
                };
                if seen.insert(s.to_string()) {
                    next.push(s.to_string());
                }
            }
            out.extend(next.iter().cloned());
            frontier = next;
            depth += 1;
        }
        Ok(out)
    }
}
