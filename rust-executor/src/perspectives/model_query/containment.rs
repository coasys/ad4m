//! Containment through the built-in `Container` (#1446).
//!
//! `contains(P, X)` holds when at least one of these does:
//!
//! - **(a)** `P ad4m://has_child X` exists, whatever P is: an instance of any
//!   class, or no instance at all (`ad4m://self`, a neighbourhood root, a
//!   plain-string id). `has_child` is `Container`'s own predicate and means
//!   nothing else.
//! - **(b)** P is an instance of an installed class that conforms to
//!   `Container`, and `P p X` exists for `p` the predicate of that class's
//!   relation answering to `children` (its own name, or an alias
//!   `{ Container: "children" }`). On any other node `p` may mean something
//!   else, so it counts only on instances of that class.
//!
//! The child's class never decides containment: `children` is untyped, and a
//! query's own class filters the children it reads.
//!
//! The executor resolves the installed classes once per shapes generation into
//! an **edge set** E ([`edges`]): rule (a) is one edge with no holder check,
//! each conforming class whose `children` is not `has_child` adds one edge with
//! its class as the holder check. A class whose `children` is `has_child` adds
//! nothing, because (a) covers it. Every containment read is one `UNION`
//! branch per edge ([`contains_patterns`]): a `parent: { id }` scope, a
//! `Traverse` with no predicate (a step, or a walk one depth at a time), the
//! `children` of a `Container` row ([`fill_container_rows`]), and a `where`
//! on them ([`resolve_children_where`]).

use super::builtin_classes::CONTAINER_URI;
use super::links::{decorated_link, sort_link_rows, LINKS_KEY};
use super::sparql_builder::{class_member, has_marker};
use super::types::{IncludeValue, ModelQueryInput, ModelShape, Scope, WhereCondition};
use super::utils::{validate_iri, values_or_str_filter};
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use anyhow::{anyhow, Error};
use serde_json::Value;
use std::collections::BTreeMap;
use std::sync::Arc;

/// `Container`'s own predicate: containment on any node (rule a).
pub const HAS_CHILD: &str = "ad4m://has_child";

/// One way a node holds another: a link on `predicate`, from a holder that
/// must be an instance of `holder` when that is set.
#[derive(Debug, Clone)]
pub struct ContainmentEdge {
    pub predicate: String,
    /// The class whose instances hold through `predicate`; `None` for
    /// `has_child`, which holds on any node.
    pub holder: Option<Holder>,
}

/// The class a holder must be an instance of, with the shape that says so.
#[derive(Debug, Clone)]
pub struct Holder {
    pub class: String,
    pub shape: Arc<ModelShape>,
}

/// The edge set E, shared by every query of one shapes generation.
pub type ContainmentEdges = Arc<Vec<ContainmentEdge>>;

impl ContainmentEdge {
    /// Rule (a): `has_child`, on any node.
    pub fn has_child() -> Self {
        ContainmentEdge {
            predicate: HAS_CHILD.to_string(),
            holder: None,
        }
    }
}

/// E from the classes `Container` reads, each with its view (its `children`
/// under that name). The `has_child` edge comes first; then one edge per
/// class, sorted by class name, whose forward `children` relation is another
/// predicate.
///
/// A class with nothing that tells its instances apart (no required property,
/// flag or initial value) adds no edge: its holder check would be empty, and
/// its predicate would then count on every node, which is rule 2's whole
/// point to prevent. It is logged; its `has_child` links still count.
pub fn edges(
    classes: &[String],
    views: &std::collections::HashMap<String, Arc<ModelShape>>,
) -> Vec<ContainmentEdge> {
    let mut out = vec![ContainmentEdge::has_child()];
    let mut sorted: Vec<&String> = classes.iter().collect();
    sorted.sort();
    for class in sorted {
        if class == CONTAINER_URI {
            continue;
        }
        let Some(view) = views.get(class) else {
            continue;
        };
        let Some(children) = view
            .include_relations
            .iter()
            .find(|r| r.name == "children" && r.direction == "forward")
        else {
            continue;
        };
        if children.predicate == HAS_CHILD || validate_iri(&children.predicate).is_err() {
            continue;
        }
        if !has_marker(view) {
            log::warn!(
                "Container: class '{class}' holds its children through '{}', but nothing marks \
                 its instances (no required property, flag or initial value); those links are \
                 not read as containment. Its has_child links still are.",
                children.predicate
            );
            continue;
        }
        out.push(ContainmentEdge {
            predicate: children.predicate.clone(),
            holder: Some(Holder {
                class: class.clone(),
                shape: view.clone(),
            }),
        });
    }
    out
}

/// One edge's patterns: `holder <p> child`, and when the edge has a holder class, that class's
/// conformance on `holder`. `holder` and `child` are terms (`<iri>` or a variable). `local_read`:
/// the read is of `linkStatus: local` ([`class_member`]).
pub(super) fn edge_patterns(
    edge: &ContainmentEdge,
    holder: &str,
    child: &str,
    local_read: bool,
) -> String {
    let pred = format!("<{}>", edge.predicate);
    format!(
        "{holder} {pred} {child} .{}",
        holder_check(edge, holder, local_read)
    )
}

/// The edge's holder class's membership of `holder`; empty for an edge any node holds through.
/// An existence test, so a holder with two values of a required property still holds each
/// child once.
fn holder_check(edge: &ContainmentEdge, holder: &str, local_read: bool) -> String {
    let Some(h) = &edge.holder else {
        return String::new();
    };
    let member = class_member(&h.shape, holder, false, local_read);
    match member.trim() {
        "" => String::new(),
        member => format!(" FILTER EXISTS {{ {member} }}"),
    }
}

/// "`holder` contains `child`" over every edge of `edges`: one `UNION` branch
/// per edge, or the one edge's patterns alone.
pub(super) fn contains_patterns(
    edges: &[ContainmentEdge],
    holder: &str,
    child: &str,
    local_read: bool,
) -> String {
    let branches: Vec<String> = edges
        .iter()
        .map(|e| edge_patterns(e, holder, child, local_read))
        .collect();
    match branches.as_slice() {
        [one] => format!("    {one}"),
        _ => format!("    {{ {} }}", branches.join(" } UNION { ")),
    }
}

/// Whether `scope` reads containment: `{ id }`, or a `Traverse` that names no
/// predicate.
pub fn is_containment_scope(scope: &Scope) -> bool {
    matches!(
        scope,
        Scope::Contained(_)
            | Scope::Traverse {
                predicate: None,
                ..
            }
    )
}

/// Whether `query`, or an `include` sub-query of it, reads containment.
pub fn reads_containment(query: &ModelQueryInput) -> bool {
    query.parent.as_ref().is_some_and(is_containment_scope)
        || query.include.iter().flatten().any(|(_, v)| match v {
            IncludeValue::SubQuery(sub) => reads_containment(sub),
            IncludeValue::Bool(_) => false,
        })
}

/// Hand `edges` to `query` and every `include` sub-query: the builder reads
/// containment from them (see `ModelQueryInput::containment`).
pub fn set_containment(query: &mut ModelQueryInput, edges: &ContainmentEdges) {
    query.containment = Some(edges.clone());
    for value in query.include.iter_mut().flat_map(|m| m.values_mut()) {
        if let IncludeValue::SubQuery(sub) = value {
            set_containment(sub, edges);
        }
    }
}

/// E with no class installed: rule (a) alone. What a query gets when no
/// perspective resolved E for it (a caller running the pipeline on a bare
/// store), so a containment read never matches less than `has_child` does.
pub fn has_child_only() -> ContainmentEdges {
    Arc::new(vec![ContainmentEdge::has_child()])
}

/// Every predicate a containment read follows, and the predicates the holder
/// classes are recognised by: a node that becomes a holder turns its existing
/// links into containment, so those writes change the read too.
pub fn watched_predicates(edges: &[ContainmentEdge]) -> Vec<String> {
    let mut out: Vec<String> = Vec::new();
    for edge in edges {
        out.push(edge.predicate.clone());
        if let Some(h) = &edge.holder {
            out.extend(h.recognised_by());
        }
    }
    out.sort();
    out.dedup();
    out
}

impl Holder {
    /// The predicates the holder check reads: its class's required
    /// properties, flags and initial values.
    pub fn recognised_by(&self) -> impl Iterator<Item = String> + '_ {
        self.shape
            .properties
            .iter()
            .filter(|p| p.is_required || p.is_flag || p.initial_value.is_some())
            .filter(|p| !p.predicate.is_empty())
            .map(|p| p.predicate.clone())
    }
}

/// What one `children` condition of a `Container` `where` asks of a row.
enum Holds {
    /// It holds one of these.
    AnyOf(Vec<String>),
    /// It holds something (`some: {}`), or nothing (`none: {}`).
    Anything { negated: bool },
}

impl Holds {
    /// `condition` on `children`, or the error naming what is answered.
    fn of(condition: &WhereCondition) -> Result<Holds, Error> {
        let refused = |what: &str| {
            anyhow!(
                "Container: `where` on `children` does not support {what}. A Container's \
                 children come from several relations (`has_child`, and each class's own \
                 `children`), and a condition on them is answered over all of them: a node \
                 id, a list of ids (holds any of them), `{{ eq }}`, `{{ contains: id }}`, \
                 `{{ some: {{}} }}` (holds something) or `{{ none: {{}} }}` (holds nothing), \
                 combined with AND, OR and NOT. Children have no class, so a clause on their \
                 properties has nothing to read: query their class with `parent: {{ id }}` \
                 instead."
            )
        };
        let ops = match condition.eq_normalized() {
            WhereCondition::String(id) => return Ok(Holds::AnyOf(vec![id.clone()])),
            WhereCondition::StringArray(ids) => return Ok(Holds::AnyOf(ids.clone())),
            WhereCondition::Ops(ops) => ops,
            _ => return Err(refused("a number, a boolean or a nested clause")),
        };
        let named = [
            (ops.not.is_some(), "`not`"),
            (ops.between.is_some(), "`between`"),
            (ops.lt.is_some(), "`lt`"),
            (ops.lte.is_some(), "`lte`"),
            (ops.gt.is_some(), "`gt`"),
            (ops.gte.is_some(), "`gte`"),
            (ops.contains.is_some(), "`contains`"),
            (ops.some.is_some(), "`some`"),
            (ops.none.is_some(), "`none`"),
            (ops.eq.is_some(), "`eq`"),
            (ops.author.is_some(), "`author`"),
        ];
        let set: Vec<&str> = named.iter().filter(|(s, _)| *s).map(|(_, n)| *n).collect();
        match (&ops.contains, &ops.some, &ops.none, set.as_slice()) {
            (Some(Value::String(id)), _, _, [_]) => Ok(Holds::AnyOf(vec![id.clone()])),
            (_, Some(clause), _, [_]) if clause.is_empty() => {
                Ok(Holds::Anything { negated: false })
            }
            (_, _, Some(clause), [_]) if clause.is_empty() => Ok(Holds::Anything { negated: true }),
            (_, Some(_), _, [_]) | (_, _, Some(_), [_]) => {
                Err(refused("`some` / `none` with a clause"))
            }
            (Some(_), _, _, [_]) => Err(refused("`contains` with anything but one id")),
            _ => Err(refused(&set.join(" + "))),
        }
    }
}

/// One `where` clause: property (or `AND` / `OR` / `NOT`) → condition.
type Clause = BTreeMap<String, WhereCondition>;

/// Visit every `children` condition of `clause`, at the top and under
/// `AND`, `OR` and `NOT`, in one fixed order. `answer` sees each and may
/// return the clause that replaces it: the condition is removed, and the
/// clause joins the same level's `AND`.
fn visit_children(
    clause: &mut Clause,
    answer: &mut dyn FnMut(&WhereCondition) -> Result<Option<Clause>, Error>,
) -> Result<(), Error> {
    if let Some(key) = clause.keys().find(|k| k.starts_with("children.")) {
        return Err(anyhow!(
            "Container: `where` key '{key}' reads a property of the children. Children have \
             no class, so there is nothing to read it from: query their class with \
             `parent: {{ id }}` instead."
        ));
    }
    for (key, condition) in clause.iter_mut() {
        match (key.as_str(), condition) {
            ("AND" | "OR", WhereCondition::SubClauses(branches)) => {
                for branch in branches {
                    visit_children(branch, answer)?;
                }
            }
            ("NOT", WhereCondition::SubClause(branch)) => visit_children(branch, answer)?,
            _ => {}
        }
    }
    let Some(condition) = clause.get("children") else {
        return Ok(());
    };
    let Some(replacement) = answer(condition)? else {
        return Ok(());
    };
    clause.remove("children");
    match clause
        .entry("AND".to_string())
        .or_insert_with(|| WhereCondition::SubClauses(vec![]))
    {
        WhereCondition::SubClauses(branches) => branches.push(replacement),
        _ => return Err(anyhow!("where: `AND` takes a list of clauses")),
    }
    Ok(())
}

/// The nodes that hold one of `children` (anything, when `None`) over
/// `edges`, in the dataset of `store`.
async fn holders_of(
    stop: &EvalStop,
    store: &SparqlStore,
    edges: &[ContainmentEdge],
    children: Option<&[String]>,
) -> Result<Vec<String>, Error> {
    if children.is_some_and(|c| c.is_empty()) {
        return Ok(vec![]);
    }
    let sparql = format!(
        "SELECT DISTINCT ?_holder WHERE {{\n{}\n    {}\n}}",
        contains_patterns(edges, "?_holder", "?_held", store.reads_private_only()),
        children
            .map(|c| values_or_str_filter("_held", c))
            .unwrap_or_default(),
    );
    let rows: Vec<Value> = serde_json::from_str(&store.query_async(stop, &sparql).await?)?;
    Ok(rows
        .iter()
        .filter_map(|r| r["_holder"].as_str().map(str::to_string))
        .collect())
}

/// Answer the `children` conditions of a `Container` query's `where` over
/// `edges`, before the query runs.
///
/// A `Container` query reads each row through each class it is an instance
/// of, and each reading's `children` is that class's relation alone: a Block
/// holding `a` by `we://child` and `b` by `has_child` is two readings, one
/// with `[a]`, one with `[b]`. Left to the readings, a `where` on `children`
/// filtered each on its own before [`fill_container_rows`] merged them, so
/// `NOT contains a` passed through the `has_child` reading, an `AND` over `a`
/// and `b` passed through neither, and the count and page were cut on those
/// rows (#1461 review).
///
/// So each condition becomes an `id` condition on the nodes that satisfy it
/// over every edge: "holds one of S" is `id` in the holders of S, "holds
/// something" `id` in all holders, "holds nothing" `NOT` that. The query then
/// filters, counts, orders and pages on it like on any `id` condition, in
/// every reading alike. What has no meaning over untyped children (a clause
/// on their properties, a per-link author, a comparison, a dotted key) is
/// refused rather than handed to one reading, and so are a projection and an
/// `include` over `children`, which would count or hydrate one reading's, and
/// an `order` on it, which would sort and page on one reading's (#1461
/// review).
pub async fn resolve_children_where(
    stop: &EvalStop,
    store: &SparqlStore,
    query: &mut ModelQueryInput,
    edges: &[ContainmentEdge],
) -> Result<(), Error> {
    if let Some(key) = query
        .projections
        .iter()
        .flatten()
        .find(|(_, p)| p.from == "children")
        .map(|(k, _)| k)
    {
        return Err(anyhow!(
            "Container: projection '{key}' over `children` is not supported: it would count \
             the children of one of a row's readings, not everything the row holds. Read \
             `children` itself, or count with `parent: {{ id }}` and `limit: 0`."
        ));
    }
    if query.include.iter().flatten().any(|(k, _)| k == "children") {
        return Err(anyhow!(
            "Container: `include` on `children` is not supported: children have no class to \
             hydrate them as. Query them with `parent: {{ id }}` on their class."
        ));
    }
    if query
        .order
        .iter()
        .flatten()
        .any(|(key, _)| key == "children")
    {
        return Err(anyhow!(
            "Container: `order` on `children` is not supported: rows would be sorted and paged \
             on the children of one of a row's readings, before everything the row holds is \
             merged. Order by `id` or leave `order` out, and sort the returned `children` \
             yourself."
        ));
    }
    let Some(clause) = query.where_clause.as_mut() else {
        return Ok(());
    };
    let mut asked: Vec<Holds> = Vec::new();
    visit_children(clause, &mut |condition| {
        asked.push(Holds::of(condition)?);
        Ok(None)
    })?;
    if asked.is_empty() {
        return Ok(());
    }
    let mut replacements: Vec<Clause> = Vec::new();
    for holds in &asked {
        let (children, negated) = match holds {
            Holds::AnyOf(ids) => (Some(ids.as_slice()), false),
            Holds::Anything { negated } => (None, *negated),
        };
        let ids = WhereCondition::StringArray(holders_of(stop, store, edges, children).await?);
        let in_holders = BTreeMap::from([("id".to_string(), ids)]);
        replacements.push(if negated {
            BTreeMap::from([("NOT".to_string(), WhereCondition::SubClause(in_holders))])
        } else {
            in_holders
        });
    }
    let mut replacements = replacements.into_iter();
    let clause = query.where_clause.as_mut().expect("checked above");
    visit_children(clause, &mut |_| Ok(replacements.next()))
}

/// The `children` of `Container` rows, and their `__links` rows when asked
/// for: everything E says each row holds, merged across the classes it is an
/// instance of. A row read as one class carries only that class's `children`;
/// a `Block` that also holds through `has_child` holds both, so `children`,
/// `links: ["children"]` and `parent: { id }` agree (rule 9).
///
/// `selected` says whether the query returns `children` at all (no
/// `properties` selection, or one naming it). A row without the key gets it
/// when it holds something: hydration leaves an empty relation out, and a
/// Block holding only through `has_child` has an empty reading (#1461
/// review). `__links` is replaced only where it has a `children` entry.
/// `children` is ordered by each child's first link, then by id.
pub async fn fill_container_rows(
    stop: &EvalStop,
    store: &SparqlStore,
    rows: &mut [Value],
    edges: &[ContainmentEdge],
    selected: bool,
) -> Result<(), Error> {
    let wants = |row: &Value| {
        selected || row.get("children").is_some() || row[LINKS_KEY].get("children").is_some()
    };
    let ids: Vec<String> = rows
        .iter()
        .filter(|r| wants(r))
        .filter_map(|r| r["id"].as_str().map(str::to_string))
        .collect();
    if ids.is_empty() {
        return Ok(());
    }
    let branches: Vec<String> = edges
        .iter()
        .map(|edge| {
            format!(
                "VALUES ?predicate {{ <{}> }} ?source ?predicate ?target .{}",
                edge.predicate,
                holder_check(edge, "?source", store.reads_private_only())
            )
        })
        .collect();
    // Required patterns before the first OPTIONAL (see `links::attach_links`): after it,
    // oxigraph leaves the joins before the OPTIONALs unkeyed, a cartesian product.
    let sparql = format!(
        r#"SELECT ?source ?predicate ?target ?wireTarget ?author ?timestamp ?wireTimestamp ?proofKey ?proofSig ?proofAnchor ?proofValid ?person ?byBot WHERE {{
    {{ {} }}
    {}
    ?_reifier <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?source ?predicate ?target )>> .
    ?_reifier <ad4m://ontology/author> ?author .
    ?_reifier <ad4m://ontology/timestamp> ?timestamp .
    OPTIONAL {{ ?_reifier <ad4m://ontology/proofKey> ?proofKey . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/proofSignature> ?proofSig . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/proofAnchor> ?proofAnchor . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/proofValid> ?proofValid . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/wireTarget> ?wireTarget . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/wireTimestamp> ?wireTimestamp . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/person> ?person . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/byBot> ?byBot . }}
}}"#,
        branches.join(" } UNION { "),
        values_or_str_filter("source", &ids),
    );
    let found: Vec<Value> = serde_json::from_str(&store.query_async(stop, &sparql).await?)?;
    // source -> (children by first timestamp, link rows)
    let mut by_source: BTreeMap<String, (BTreeMap<String, String>, Vec<Value>)> = BTreeMap::new();
    for row in &found {
        let (Some(source), Some(target), Some(timestamp)) = (
            row["source"].as_str(),
            row["target"].as_str(),
            row["timestamp"].as_str(),
        ) else {
            continue;
        };
        let entry = by_source.entry(source.to_string()).or_default();
        let first = entry
            .0
            .entry(target.to_string())
            .or_insert_with(|| timestamp.to_string());
        if timestamp < first.as_str() {
            *first = timestamp.to_string();
        }
        entry.1.push(decorated_link(row));
    }
    for row in rows.iter_mut() {
        let Some(id) = row["id"].as_str().map(str::to_string) else {
            continue;
        };
        let (children, mut links) = by_source.remove(&id).unwrap_or_default();
        let mut children: Vec<(String, String)> =
            children.into_iter().map(|(t, ts)| (ts, t)).collect();
        children.sort();
        sort_link_rows(&mut links);
        let Value::Object(obj) = row else {
            continue;
        };
        if obj.contains_key("children") || (selected && !children.is_empty()) {
            obj.insert(
                "children".to_string(),
                Value::Array(
                    children
                        .into_iter()
                        .map(|(_, t)| Value::String(t))
                        .collect(),
                ),
            );
        }
        if let Some(Value::Object(row_links)) = obj.get_mut(LINKS_KEY) {
            if row_links.contains_key("children") {
                row_links.insert("children".to_string(), Value::Array(links));
            }
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::types::LinkStatus;

    /// The `children` read of `Container` rows stays keyed on a large
    /// perspective, under each dataset a query can select.
    #[tokio::test]
    async fn container_children_stay_fast_on_a_large_perspective() {
        use super::super::test_helpers::{flag, shape};
        use crate::agent::signatures::TestSigner;
        use crate::types::{Link, LinkExpression};
        use serde_json::json;

        let signer = TestSigner::generate();
        let store = SparqlStore::new(None).unwrap();
        let add = |source: &str, predicate: &str, target: &str| {
            let e = signer.sign(
                Link {
                    source: source.into(),
                    predicate: Some(predicate.into()),
                    target: target.into(),
                }
                .normalize(),
            );
            store
                .add_link(&LinkExpression {
                    author: e.author,
                    timestamp: e.timestamp,
                    data: e.data,
                    proof: e.proof,
                    status: Some(LinkStatus::Shared),
                })
                .unwrap();
        };
        // 400 nodes with 10 links each over 40 distinct predicates, then a
        // Block (we://s7) holding we://c1 through has_child and we://c2 through
        // its own relation, and a non-Block (we://s8) whose we://items link
        // holds nothing.
        for i in 0..4000 {
            add(
                &format!("we://s{}", i / 10),
                &format!("we://p{}", i % 40),
                &format!("we://v{i}"),
            );
        }
        add("we://s7", "ad4m://type", "we://Block");
        add("we://s7", HAS_CHILD, "we://c1");
        add("we://s7", "we://items", "we://c2");
        add("we://s8", "we://items", "we://c3");

        let edges = vec![
            ContainmentEdge::has_child(),
            ContainmentEdge {
                predicate: "we://items".into(),
                holder: Some(Holder {
                    class: "Block".into(),
                    shape: Arc::new(shape(
                        "Block",
                        vec![flag("type", "ad4m://type", "we://Block")],
                    )),
                }),
            },
        ];
        for status in [None, Some(LinkStatus::Shared)] {
            let store = store.for_query(status.as_ref());
            let mut rows = vec![
                json!({ "id": "we://s7", LINKS_KEY: { "children": [] } }),
                json!({ "id": "we://s8", "children": [] }),
            ];
            let started = web_time::Instant::now();
            fill_container_rows(
                &crate::perspectives::sparql_store::EvalStop::none(),
                &store,
                &mut rows,
                &edges,
                true,
            )
            .await
            .unwrap();
            let elapsed = started.elapsed();
            assert!(
                elapsed < std::time::Duration::from_millis(500),
                "Container children took {elapsed:?} (status {status:?})"
            );

            assert_eq!(
                rows[0]["children"],
                json!(["we://c1", "we://c2"]),
                "{rows:?}"
            );
            assert_eq!(rows[1]["children"], json!([]), "{rows:?}");
            let links = rows[0][LINKS_KEY]["children"].as_array().unwrap();
            let mut found: Vec<(&str, &str)> = links
                .iter()
                .map(|r| {
                    assert_eq!(r["data"]["source"], "we://s7");
                    assert_eq!(r["author"], signer.did.as_str());
                    assert_eq!(r["proof"]["valid"], true);
                    (
                        r["data"]["predicate"].as_str().unwrap(),
                        r["data"]["target"].as_str().unwrap(),
                    )
                })
                .collect();
            found.sort();
            assert_eq!(
                found,
                vec![(HAS_CHILD, "we://c1"), ("we://items", "we://c2")]
            );
        }
    }

    /// A holder with two values of a required property of its class still holds each child
    /// once: the holder check tests membership, it does not join one row per value.
    #[tokio::test]
    async fn a_holder_with_two_required_values_lists_each_child_link_once() {
        use super::super::test_helpers::{flag, prop, shape, signed_link};
        use serde_json::json;

        let store = SparqlStore::new(None).unwrap();
        for (p, t) in [
            ("ad4m://type", "we://Block"),
            ("we://title", "literal:string:a"),
            ("we://title", "literal:string:b"),
            ("we://items", "we://c1"),
        ] {
            store.add_link(&signed_link("we://s1", p, t, "1")).unwrap();
        }
        let mut title = prop("title", "we://title");
        title.is_required = true;
        let edges = vec![ContainmentEdge {
            predicate: "we://items".into(),
            holder: Some(Holder {
                class: "Block".into(),
                shape: Arc::new(shape(
                    "we://Block",
                    vec![flag("type", "ad4m://type", "we://Block"), title],
                )),
            }),
        }];
        let mut rows = vec![json!({ "id": "we://s1", LINKS_KEY: { "children": [] } })];
        fill_container_rows(&EvalStop::none(), &store, &mut rows, &edges, true)
            .await
            .unwrap();
        assert_eq!(rows[0]["children"], json!(["we://c1"]), "{rows:?}");
        let links = rows[0][LINKS_KEY]["children"].as_array().unwrap();
        assert_eq!(links.len(), 1, "{links:?}");
    }

    /// Two classes whose IRIs differ in punctuation alone (`A-B`, `A_B`) are two membership
    /// tests on one subject. An inward step with no predicate tests the holder class and the
    /// class read, both on `?source`, so a node that is an instance of both is returned.
    #[tokio::test]
    async fn a_holder_class_and_the_read_class_keep_their_own_flags() {
        use super::super::test_helpers::{flag, shape, signed_link, StaticShapeResolver};
        use serde_json::json;

        let store = SparqlStore::new(None).unwrap();
        for (p, t) in [
            ("ns://kind", "ns://dash"),
            ("ns://kind", "ns://underscore"),
            ("ns://items", "ns://child/1"),
        ] {
            store.add_link(&signed_link("ns://n/1", p, t, "1")).unwrap();
        }
        let holder = Arc::new(shape(
            "ns://models/A-B",
            vec![flag("kind", "ns://kind", "ns://dash")],
        ));
        let read = shape(
            "ns://models/A_B",
            vec![flag("kind", "ns://kind", "ns://underscore")],
        );
        let mut query: ModelQueryInput = serde_json::from_value(json!({
            "parent": { "ids": ["ns://child/1"], "direction": "in" }
        }))
        .unwrap();
        query.containment = Some(Arc::new(vec![
            ContainmentEdge::has_child(),
            ContainmentEdge {
                predicate: "ns://items".into(),
                holder: Some(Holder {
                    class: "ns://models/A-B".into(),
                    shape: holder,
                }),
            },
        ]));
        let result = super::super::query::execute_model_query(
            &store,
            &read,
            &query,
            &StaticShapeResolver::new(),
        )
        .await
        .unwrap();
        let ids: Vec<&str> = result
            .instances
            .iter()
            .filter_map(|r| r["id"].as_str())
            .collect();
        assert_eq!(ids, vec!["ns://n/1"], "{:?}", result.instances);
    }
}
