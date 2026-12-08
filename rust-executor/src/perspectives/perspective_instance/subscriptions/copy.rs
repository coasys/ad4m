//! A `CONSTRUCT` that copies the dataset: `CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o }`,
//! or the same inside `GRAPH <ad4m://graph/local>`. Its result is the links of the
//! caller's dataset, so the executor neither runs the query nor holds its result: the
//! reply reads the links from a snapshot of the stores, part by part, and a write is sent
//! as the triples of its link.

use std::collections::{HashMap, HashSet};

use anyhow::Error as AnyError;
use oxigraph::model::{GraphName, NamedNode, Term, Triple};
use serde_json::{Map, Value};
use spargebra::algebra::GraphPattern;
use spargebra::term::{NamedNodePattern, TermPattern, TriplePattern};
use spargebra::Query;

use super::registry::Items;
use crate::perspectives::sparql_store::reads::Written;
use crate::perspectives::sparql_store::terms::{SparqlTerm, SparqlTriple};
use crate::perspectives::sparql_store::{SparqlStore, LOCAL_LINKS_GRAPH};

/// `Some(local)` when `query` copies the dataset (`local`: its `Local` links alone).
pub(super) fn dataset_copy(query: &Query) -> Option<bool> {
    let Query::Construct {
        template,
        dataset: None,
        pattern,
        ..
    } = query
    else {
        return None;
    };
    let [triple] = template.as_slice() else {
        return None;
    };
    if !all_variables_differ(triple) {
        return None;
    }
    let copies = |pattern: &GraphPattern| matches!(pattern, GraphPattern::Bgp { patterns } if patterns == template);
    // The parser projects every variable of the `WHERE` clause.
    let pattern = match pattern {
        GraphPattern::Project { inner, .. } => inner,
        pattern => pattern,
    };
    match pattern {
        GraphPattern::Graph {
            name: NamedNodePattern::NamedNode(graph),
            inner,
        } if graph.as_str() == LOCAL_LINKS_GRAPH && copies(inner) => Some(true),
        _ if copies(pattern) => Some(false),
        _ => None,
    }
}

fn all_variables_differ(triple: &TriplePattern) -> bool {
    match (&triple.subject, &triple.predicate, &triple.object) {
        (TermPattern::Variable(s), NamedNodePattern::Variable(p), TermPattern::Variable(o)) => {
            s != p && p != o && s != o
        }
        _ => false,
    }
}

/// The result, as `view` holds it now.
pub(super) fn items(view: &SparqlStore, local: bool) -> Items {
    Box::new(view.dataset_triples(local).map(|triple| json(&triple?)))
}

/// The change `writes` made, as `view` reads the store now: the triples of each link's
/// reifier are replaced, and the triple the link asserts is added while the dataset holds it
/// (another link may assert it too). Only a removal takes a triple out, so a link that never
/// entered the dataset, as one that is not admitted, is not named.
pub(super) fn delta(
    view: &SparqlStore,
    local: bool,
    writes: &[Written],
) -> Result<Map<String, Value>, AnyError> {
    let reifiers: HashSet<&NamedNode> = writes.iter().map(|w| &w.reifier).collect();
    let mut asserted: HashMap<Triple, bool> = HashMap::new();
    for write in writes {
        for quad in &write.quads {
            if quad.graph_name == GraphName::DefaultGraph {
                *asserted.entry(Triple::from(quad.clone())).or_default() |= write.removal;
            }
        }
    }
    let (mut added, mut removed) = (HashSet::new(), Vec::new());
    for (triple, may_have_left) in asserted {
        if view.dataset_has(local, &triple)? {
            added.insert(triple);
        } else if may_have_left {
            removed.push(json(&triple)?);
        }
    }
    let mut subjects = Vec::new();
    for reifier in reifiers {
        added.extend(view.dataset_triples_of(local, reifier)?);
        let subject = SparqlTerm::from(&Term::NamedNode(reifier.clone()));
        subjects.push(serde_json::to_value(subject)?);
    }
    let added = added.iter().map(json).collect::<Result<Vec<_>, _>>()?;
    Ok(Map::from_iter([
        ("removedSubjects".into(), Value::Array(subjects)),
        ("added".into(), Value::Array(added)),
        ("removed".into(), Value::Array(removed)),
    ]))
}

/// A triple as a result graph holds it.
fn json(triple: &Triple) -> Result<Value, AnyError> {
    Ok(serde_json::to_value(SparqlTriple::from(triple))?)
}
