//! The compiler: a [`ReadQuery`] and the classes it reads become one SPARQL 1.2 query.
//!
//! The query asks the dataset of the caller. Its default graph holds the admitted links only, so
//! the text adds no guard. The type index (`derived:all`) holds one `?s a <Class>` for each
//! instance and the current-value graph the winning value of each single-valued field.
//!
//! A query has two parts. The page is a sub-select of the instance ids (membership, walk, filter,
//! order, `LIMIT`); its shape is the one the ordered index answers when the order is the time of
//! creation. The rows are one `LATERAL` branch for the fields of the page, one for each include
//! (itself a `LATERAL` sub-select that keeps the members of each parent), one for each count.
//! [`super::rows`] reads the rows back into instances.
//!
//! `page` builds the page and the total, `filter` a `where`, `fields` the field rows, `includes`
//! the includes and the counts, and `links` the patterns over links that they share.

mod fields;
mod filter;
mod includes;
mod links;
mod page;

use filter::{filter_fields, is_universal, only_ids};
#[cfg(test)]
pub(crate) use links::since_pattern;

use super::getter_query::{
    conformance_predicates, getter_pattern, is_generated_relation_getter, is_readable_getter,
    keeps_wire_form,
};
use super::ir::*;
use super::read_shape::{Membership, ReadField, ReadShape, Shapes};
use anyhow::{anyhow, Error};
use regex::Regex;
use serde_json::Value;
use std::sync::{Arc, OnceLock};

/// The prefixes of the text the compiler writes.
pub const PREFIX_LINES: &str = "PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#>\n\
PREFIX xsd: <http://www.w3.org/2001/XMLSchema#>\n\
PREFIX ad4m: <ad4m://ontology/>\n\
PREFIX derived: <ad4m://derived/>\n";

pub const LOCAL_LINKS: &str = "ad4m://graph/local";
pub const COLLECTION_ORDER: &str = "ad4m://collection_order";
const EXPRESSION_DATA: &str = "<ad4m://fn/expression_data>";

/// A read that SPARQL cannot answer correctly.
pub fn refuse<T>(reason: impl AsRef<str>) -> Result<T, Error> {
    Err(anyhow!("ad4m query: {}", reason.as_ref()))
}

/// Whether `value` can stand inside `<...>`. An id that cannot is a store term of its own (the
/// store writes subjects without parsing them), so it is compared by its text instead.
fn is_iri_text(value: &str) -> bool {
    super::utils::emittable_iri(value)
}

pub fn iri(value: &str) -> Result<String, Error> {
    if is_iri_text(value) {
        Ok(format!("<{value}>"))
    } else {
        refuse(format!("\"{value}\" cannot be written as an IRI"))
    }
}

/// The pattern that keeps `node` to the instances of `class` in the type index. A class whose
/// name cannot be written as an IRI is compared by its text.
fn typed(node: &str, class: &str) -> String {
    if is_iri_text(class) {
        return format!("GRAPH derived:all {{ {node} a <{class}> }}");
    }
    use std::hash::{Hash, Hasher};
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    (node, class).hash(&mut hasher);
    let var = format!("?_ty{:x}", hasher.finish());
    format!(
        "GRAPH derived:all {{ {node} a {var} }} FILTER(STR({var}) = {})",
        text(class)
    )
}

pub fn text(value: &str) -> String {
    format!(
        "\"{}\"",
        value
            .replace('\\', "\\\\")
            .replace('"', "\\\"")
            .replace('\n', "\\n")
            .replace('\r', "\\r")
    )
}

fn number(value: f64) -> Result<String, Error> {
    if !value.is_finite() {
        return refuse("a number that is not finite");
    }
    Ok(if value.fract() == 0.0 && value.abs() < 1e15 {
        format!("{}", value as i64)
    } else {
        format!("\"{value}\"^^xsd:double")
    })
}

fn date_time(iso: &str) -> String {
    format!("{}^^xsd:dateTime", text(iso))
}

/// `VALUES ?v { <a> <b> }`. A value that cannot be an IRI names no predicate, so it is left out.
fn values(variable: &str, ids: &[String]) -> String {
    let list: Vec<String> = ids
        .iter()
        .filter(|id| is_iri_text(id))
        .map(|id| format!("<{id}>"))
        .collect();
    format!("VALUES {variable} {{ {} }}", list.join(" "))
}

fn full_date_time(value: &str) -> bool {
    static RE: OnceLock<Regex> = OnceLock::new();
    RE.get_or_init(|| {
        Regex::new(r"^\d{4}-\d{2}-\d{2}T[\d:.]+(Z|[+-]\d{2}:\d{2})$").expect("a valid pattern")
    })
    .is_match(value)
}

/// An instant (a JSON number in milliseconds, or an ISO text) as `xsd:dateTime` text.
fn instant(value: &Value) -> Option<String> {
    let millis = match value {
        Value::Number(n) => n.as_f64()? as i64,
        Value::String(s) if full_date_time(s) => chrono::DateTime::parse_from_rfc3339(s)
            .ok()?
            .timestamp_millis(),
        _ => return None,
    };
    let at = chrono::DateTime::from_timestamp_millis(millis)?;
    Some(at.format("%Y-%m-%dT%H:%M:%S%.3fZ").to_string())
}

/// The names that stand for the time and author of an instance when no field has the name.
fn is_time_field(name: &str) -> bool {
    matches!(name, "createdAt" | "updatedAt" | "author" | "timestamp")
}

fn any(tests: Vec<String>) -> String {
    if tests.is_empty() {
        "false".to_string()
    } else {
        format!("({})", tests.join(" || "))
    }
}

fn sign(op: Op) -> &'static str {
    match op {
        Op::Lt => "<",
        Op::Lte => "<=",
        Op::Gt => ">",
        _ => ">=",
    }
}

/// What the read asks of the store besides the links: where the winning values are.
#[derive(Debug, Clone, Copy)]
pub struct Dataset {
    /// The read holds the Shared links only: a Local field has no value.
    pub shared_only: bool,
    /// The read holds the Local links only: no winner is kept.
    pub local_only: bool,
    /// The read holds the links that are not admitted: the derived graphs do not cover them.
    pub unadmitted: bool,
}

impl Dataset {
    pub fn of(status: Option<LinkStatusOnly>, unadmitted: bool) -> Self {
        Dataset {
            unadmitted,
            shared_only: status == Some(LinkStatusOnly::Shared),
            local_only: status == Some(LinkStatusOnly::Local),
        }
    }
}

/// How `rows` finds one include or count in the answer.
#[derive(Debug, Clone)]
pub struct IncludePlan {
    /// The path of the parent (`""` for the root).
    pub parent: String,
    pub key: String,
    pub spec: IncludeSpec,
    pub field: ReadField,
    /// The class of the members when the relation declares one.
    pub target: Option<Arc<ReadShape>>,
    pub polymorphic: bool,
    /// The class of the parents, when one.
    pub holder: Option<Arc<ReadShape>>,
}

/// One count of a node.
#[derive(Debug, Clone)]
pub struct CountPlan {
    pub path: String,
    pub alias: String,
    /// The relation that is counted.
    pub over: String,
}

/// What [`super::rows`] needs to read the answer.
#[derive(Debug, Clone)]
pub struct RowPlan {
    pub classes: Vec<Arc<ReadShape>>,
    pub query: ReadQuery,
    pub includes: Vec<IncludePlan>,
    pub counts: Vec<CountPlan>,
    /// The page query holds a class rank (`?_class`).
    pub ranked: bool,
}

pub struct Compiled {
    pub sparql: String,
    pub plan: RowPlan,
}

/// The query of a read. `classes` come in the order in which one claims an instance of two of
/// them. `unadmitted` says that the dataset holds the links that are not admitted too
/// ([`SparqlStore::with_unadmitted`](crate::perspectives::sparql_store::SparqlStore::with_unadmitted)):
/// the derived graphs, which hold the admitted links alone, answer nothing about them.
pub fn compile(
    classes: &[Arc<ReadShape>],
    query: &ReadQuery,
    shapes: &Shapes,
    unadmitted: bool,
) -> Result<Compiled, Error> {
    if classes.is_empty() {
        return refuse("a read of no class");
    }
    let mut c = Compiler {
        shapes,
        dataset: Dataset::of(query.link_status, unadmitted),
        union: query.union,
        counter: 0,
    };
    c.read(classes, query)
}

/// The instances that each of `frontier` reaches in one step, at most `limit` of each, never one
/// of `exclude`. `?_a` is the anchor, `?s` the instance (and `?_class` its class rank when
/// `classes` are several). The filter and the order of `query` apply before the limit.
pub fn per_anchor(
    classes: &[Arc<ReadShape>],
    query: &ReadQuery,
    shapes: &Shapes,
    frontier: &[String],
    limit: usize,
    exclude: &[String],
    unadmitted: bool,
) -> Result<String, Error> {
    let Some(walk) = &query.walk else {
        return refuse("a step of no walk");
    };
    let mut c = Compiler {
        shapes,
        dataset: Dataset::of(query.link_status, unadmitted),
        union: query.union,
        counter: 0,
    };
    let step = Walk {
        ids: frontier.to_vec(),
        transitive: false,
        ..walk.clone()
    };
    let sort: Vec<SortKey> = if query.sort.is_empty() {
        vec![SortKey {
            by: "createdAt".into(),
            dir: Dir::Asc,
            nulls: None,
        }]
    } else {
        query.sort.clone()
    };
    let parts = c.parts(
        classes,
        query.ids.as_deref(),
        Some(&step),
        query.filter.as_ref(),
        &sort,
        &query.aggregate,
        Some("?_a"),
        "",
    )?;
    let skip = if exclude.is_empty() {
        String::new()
    } else {
        format!(
            "\n  {}",
            super::utils::not_in_filter("s", exclude).unwrap_or_default()
        )
    };
    Ok(format!(
        "{PREFIX_LINES}SELECT ?_a ?s {} WHERE {{\n  {}\n  LATERAL {{ SELECT ?_a ?s {} WHERE {{\n  {}{skip}\n}}\nGROUP BY ?_a ?s\n{}ORDER BY {} LIMIT {limit} }}\n}}",
        if classes.len() > 1 { "?_class" } else { "" },
        super::utils::binding_values_or_str_filter("_a", frontier),
        parts.select,
        parts.where_,
        parts.having,
        parts.order,
    ))
}

/// The number of instances that `query` matches, with no page: `?cnt` of one row.
pub fn total(
    classes: &[Arc<ReadShape>],
    query: &ReadQuery,
    shapes: &Shapes,
    unadmitted: bool,
) -> Result<String, Error> {
    if classes.is_empty() {
        return refuse("a count of no class");
    }
    let mut c = Compiler {
        shapes,
        dataset: Dataset::of(query.link_status, unadmitted),
        union: query.union,
        counter: 0,
    };
    let counted = c.parts(
        classes,
        query.ids.as_deref(),
        query.walk.as_ref(),
        query.filter.as_ref(),
        &[],
        &query.aggregate,
        None,
        "",
    )?;
    Ok(format!(
        "{PREFIX_LINES}SELECT (COUNT(DISTINCT ?s) AS ?cnt) WHERE {{\n  {}\n}}",
        counted.where_
    ))
}

/// The nodes one step from each of `frontier`, of any class: `?_a` is the anchor, `?s` the node.
pub fn steps(walk: &Walk, frontier: &[String]) -> Result<String, Error> {
    let c = Compiler {
        shapes: &Shapes::default(),
        dataset: Dataset::of(None, false),
        union: false,
        counter: 0,
    };
    let one = Walk {
        ids: frontier.to_vec(),
        transitive: false,
        ..walk.clone()
    };
    Ok(format!(
        "{PREFIX_LINES}SELECT DISTINCT ?_a ?s WHERE {{\n  {}\n  {}\n}}",
        super::utils::binding_values_or_str_filter("_a", frontier),
        c.step(&one, "?_a")?
    ))
}

struct Compiler<'a> {
    shapes: &'a Shapes,
    dataset: Dataset,
    /// [`ReadQuery::union`].
    union: bool,
    counter: usize,
}

/// The parts of the id query of one read.
struct Parts {
    select: String,
    where_: String,
    having: String,
    order: String,
}

struct Chain {
    /// The `LATERAL` blocks that bind the node.
    lines: String,
    node: String,
}

impl<'a> Compiler<'a> {
    fn fresh(&mut self, base: &str) -> String {
        self.counter += 1;
        format!("?_{base}{}", self.counter)
    }
}

/// Whether one link pattern can walk the edges of `walk`.
pub(crate) fn is_path(walk: &Walk) -> bool {
    walk.edges.len() == 1 && walk.edges[0].holder.is_none()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::types::prefixes::sparql_parser;

    fn field(name: &str, predicate: &str) -> ReadField {
        ReadField {
            name: name.into(),
            predicate: predicate.into(),
            ..Default::default()
        }
    }

    fn shape(name: &str, iri: &str, fields: Vec<ReadField>) -> Arc<ReadShape> {
        Arc::new(ReadShape {
            name: name.into(),
            class_iri: iri.into(),
            is_abstract: false,
            required: 1,
            member: Membership::Type,
            flag: Some(("ad4m://type".into(), Some(iri.into()))),
            probe: None,
            fields,
            model: None,
        })
    }

    fn compiled(json: &str) -> String {
        let book = shape(
            "Book",
            "test://Book",
            vec![field("title", "test://title"), {
                let mut f = field("pages", "test://pages");
                f.relation = true;
                f.target = Some("test://Page".into());
                f
            }],
        );
        let page = shape("Page", "test://Page", vec![field("text", "test://text")]);
        let shapes = Shapes::new([book.clone(), page]);
        let query: ReadQuery = serde_json::from_str(json).expect("a query");
        compile(&[book], &query, &shapes, false)
            .expect("compiles")
            .sparql
    }

    #[test]
    fn a_page_with_an_include_is_valid_sparql() {
        let sparql = compiled(
            r#"{"filter":{"field":"title","op":"contains","value":"x"},"limit":5,"count":true,
                "include":{"pages":{"sort":[{"by":"text","dir":"asc"}],"page":{"limit":2}}},
                "aggregate":[{"as":"n","over":"pages"}]}"#,
        );
        sparql_parser()
            .parse_query(&sparql)
            .unwrap_or_else(|e| panic!("{e}\n{sparql}"));
    }
}
