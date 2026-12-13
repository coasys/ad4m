//! A single logical SPARQL dataset over a base store and one owner's overlay.
//!
//! The evaluator joins over this dataset directly. Evaluating the stores apart
//! and merging their rows would miss joins whose patterns match in different
//! stores.

use oxigraph::model::{
    GraphName, GraphNameRef, NamedNode, NamedNodeRef, NamedOrBlankNode, NamedOrBlankNodeRef, Quad,
    Term,
};
use oxigraph::store::{StorageError, Store};
use spareval::{InternalQuad, QueryableDataset};
use std::collections::{HashMap, HashSet};
use std::sync::{Arc, Mutex};

/// The default graphs and named graphs of several stores, without named-graph
/// overlay semantics. Only one owner's overlay store belongs in a view.
const RDF_REIFIES: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies";

#[derive(Clone)]
pub(crate) struct UnionDataset {
    stores: Vec<Arc<Store>>,
    /// Base reifiers superseded by the same signed link in the overlay. Their
    /// whole annotation sets disappear, so every SPARQL read sees one copy:
    /// the owner's overlay copy, with its status and verdict.
    ///
    /// Resolved lazily, per candidate base reifier a pattern meets, by one
    /// point lookup in the overlay. Building the dataset scans nothing, so a
    /// point query never enumerates the overlay, and all work happens inside
    /// the evaluator, which observes the eval's stop.
    shadows: Arc<Mutex<HashMap<NamedNode, bool>>>,
}

impl UnionDataset {
    pub(crate) fn new(stores: Vec<Arc<Store>>) -> Result<Self, StorageError> {
        Ok(Self {
            stores,
            shadows: Arc::new(Mutex::new(HashMap::new())),
        })
    }
}

/// Whether base reifier `reifier` is superseded by the overlay copy of the
/// same link (`link:<digest>` → `link-overlay:<digest>`). Memoised per dataset.
fn superseded(
    overlay: &Store,
    shadows: &Mutex<HashMap<NamedNode, bool>>,
    reifier: &NamedNode,
) -> Result<bool, StorageError> {
    let Some(digest) = reifier.as_str().strip_prefix("link:") else {
        return Ok(false);
    };
    if let Some(known) = shadows
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .get(reifier)
    {
        return Ok(*known);
    }
    let shadow = NamedNode::new_unchecked(format!("link-overlay:{digest}"));
    let found = overlay
        .quads_for_pattern(
            Some(shadow.as_ref().into()),
            Some(NamedNodeRef::new_unchecked(RDF_REIFIES)),
            None,
            Some(GraphNameRef::DefaultGraph),
        )
        .next()
        .transpose()?
        .is_some();
    shadows
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .insert(reifier.clone(), found);
    Ok(found)
}

fn internal_quad(quad: Quad) -> InternalQuad<Term> {
    InternalQuad {
        subject: match quad.subject {
            NamedOrBlankNode::NamedNode(node) => Term::NamedNode(node),
            NamedOrBlankNode::BlankNode(node) => Term::BlankNode(node),
        },
        predicate: Term::NamedNode(quad.predicate),
        object: quad.object,
        graph_name: match quad.graph_name {
            GraphName::NamedNode(node) => Some(Term::NamedNode(node)),
            GraphName::BlankNode(node) => Some(Term::BlankNode(node)),
            GraphName::DefaultGraph => None,
        },
    }
}

impl<'a> QueryableDataset<'a> for UnionDataset {
    type InternalTerm = Term;
    type Error = StorageError;

    fn internal_quads_for_pattern(
        &self,
        subject: Option<&Self::InternalTerm>,
        predicate: Option<&Self::InternalTerm>,
        object: Option<&Self::InternalTerm>,
        graph_name: Option<Option<&Self::InternalTerm>>,
    ) -> impl Iterator<Item = Result<InternalQuad<Term>, StorageError>> + use<'a> {
        type Matches = Box<dyn Iterator<Item = Result<InternalQuad<Term>, StorageError>>>;
        let empty = || Box::new(std::iter::empty()) as Matches;

        let subject: Option<NamedOrBlankNodeRef> = match subject {
            None => None,
            Some(Term::NamedNode(node)) => Some(node.as_ref().into()),
            Some(Term::BlankNode(node)) => Some(node.as_ref().into()),
            Some(_) => return empty(),
        };
        let predicate: Option<NamedNodeRef> = match predicate {
            None => None,
            Some(Term::NamedNode(node)) => Some(node.as_ref()),
            Some(_) => return empty(),
        };
        let object = object.map(Term::as_ref);
        let (graph, named_graphs_only) = match graph_name {
            Some(None) => (Some(GraphNameRef::DefaultGraph), false),
            Some(Some(Term::NamedNode(node))) => {
                (Some(GraphNameRef::NamedNode(node.as_ref())), false)
            }
            Some(Some(Term::BlankNode(node))) => {
                (Some(GraphNameRef::BlankNode(node.as_ref())), false)
            }
            Some(Some(_)) => return empty(),
            // QueryableDataset's `None` means every named graph, excluding the
            // default graph. Store's `None` includes it, so filter below.
            None => (None, true),
        };

        // Materialise the snapshot iterators, not borrows of the store list
        // or pattern terms. Each returned QuadIter owns its snapshot.
        let scans: Vec<_> = self
            .stores
            .iter()
            .map(|store| store.quads_for_pattern(subject, predicate, object, graph))
            .collect();
        let overlay = match &self.stores[..] {
            [_, overlay] => Some(overlay.clone()),
            _ => None,
        };
        let shadows = self.shadows.clone();
        let quads = scans.into_iter().flatten().filter_map(move |result| {
            let quad = match result {
                Ok(quad) => quad,
                Err(error) => return Some(Err(error)),
            };
            if named_graphs_only && quad.graph_name.is_default_graph() {
                return None;
            }
            let candidate = match (&overlay, &quad.subject) {
                (Some(overlay), NamedOrBlankNode::NamedNode(subject))
                    if quad.predicate.as_str() == RDF_REIFIES
                        || quad.predicate.as_str().starts_with("ad4m://ontology/") =>
                {
                    Some((overlay, subject))
                }
                _ => None,
            };
            match candidate.map(|(overlay, subject)| superseded(overlay, &shadows, subject)) {
                Some(Ok(true)) => None,
                Some(Err(error)) => Some(Err(error)),
                _ => Some(Ok(quad)),
            }
        });
        let mut seen = HashSet::new();
        Box::new(quads.filter_map(move |result| match result {
            Ok(quad) if seen.insert(quad.clone()) => Some(Ok(internal_quad(quad))),
            Ok(_) => None,
            Err(error) => Some(Err(error)),
        }))
    }

    fn internalize_term(&self, term: Term) -> Result<Self::InternalTerm, Self::Error> {
        Ok(term)
    }

    fn externalize_term(&self, term: Self::InternalTerm) -> Result<Term, Self::Error> {
        Ok(term)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxigraph::model::{GraphName, Literal, NamedNode, Quad};
    use oxigraph::sparql::{QueryResults, SparqlEvaluator};

    fn store() -> Arc<Store> {
        Arc::new(Store::new().unwrap())
    }

    fn link(store: &Store, source: &str, predicate: &str, target: Term) {
        store
            .insert(&Quad::new(
                NamedNode::new_unchecked(source),
                NamedNode::new_unchecked(predicate),
                target,
                GraphName::DefaultGraph,
            ))
            .unwrap();
    }

    fn joined_titles(stores: Vec<Arc<Store>>) -> Vec<String> {
        let results = SparqlEvaluator::new()
            .parse_query(
                "SELECT ?title WHERE {
                    ?message <test://type> <test://Message> .
                    ?message <test://title> ?title .
                }",
            )
            .unwrap()
            .on_queryable_dataset(UnionDataset::new(stores).unwrap())
            .execute()
            .unwrap();
        let QueryResults::Solutions(solutions) = results else {
            panic!("SELECT must return solutions")
        };
        solutions
            .map(|solution| {
                let solution = solution.unwrap();
                match solution.get("title").unwrap() {
                    Term::Literal(title) => title.value().to_string(),
                    other => panic!("unexpected title term {other:?}"),
                }
            })
            .collect()
    }

    #[test]
    fn union_gate_joins_base_and_overlay_and_isolates_other_owners() {
        let base = store();
        let alice = store();
        let bob = store();
        link(
            &base,
            "test://message/1",
            "test://type",
            NamedNode::new_unchecked("test://Message").into(),
        );
        for (overlay, title) in [(&alice, "Alice only"), (&bob, "Bob only")] {
            link(
                overlay,
                "test://message/1",
                "test://title",
                Literal::new_simple_literal(title).into(),
            );
        }

        assert!(joined_titles(vec![base.clone()]).is_empty());
        assert!(joined_titles(vec![alice.clone()]).is_empty());
        assert!(joined_titles(vec![bob.clone()]).is_empty());
        assert_eq!(
            joined_titles(vec![base.clone(), alice.clone()]),
            vec!["Alice only"],
            "the type comes from base and the title from Alice's overlay"
        );
        assert_eq!(
            joined_titles(vec![base, bob]),
            vec!["Bob only"],
            "Bob's view joins his title, never Alice's"
        );
    }

    #[test]
    fn union_gate_deduplicates_an_identical_quad() {
        let base = store();
        let overlay = store();
        let quad = Quad::new(
            NamedNode::new_unchecked("test://message/1"),
            NamedNode::new_unchecked("test://title"),
            Literal::new_simple_literal("same"),
            GraphName::DefaultGraph,
        );
        base.insert(&quad).unwrap();
        overlay.insert(&quad).unwrap();
        let union = UnionDataset::new(vec![base, overlay]).unwrap();
        let count = union
            .internal_quads_for_pattern(None, None, None, Some(None))
            .count();
        assert_eq!(count, 1);
    }

    #[test]
    fn overlay_copy_supersedes_base_reifier_lazily() {
        let base = store();
        let overlay = store();
        let reifies = "http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies";
        let status = "ad4m://ontology/status";
        let text = |v: &str| Term::Literal(Literal::new_simple_literal(v));
        link(&base, "link:abc", reifies, text("t"));
        link(&base, "link:abc", status, text("base"));
        link(&base, "link:other", status, text("kept"));
        link(&overlay, "link-overlay:abc", reifies, text("t"));
        link(&overlay, "link-overlay:abc", status, text("overlay"));
        let dataset = UnionDataset::new(vec![base, overlay]).unwrap();
        // Building the dataset resolves nothing.
        assert!(dataset.shadows.lock().unwrap().is_empty());

        let status_term = Term::NamedNode(NamedNode::new_unchecked(status));
        let mut values: Vec<String> = dataset
            .internal_quads_for_pattern(None, Some(&status_term), None, Some(None))
            .map(|quad| match quad.unwrap().object {
                Term::Literal(l) => l.value().to_string(),
                other => panic!("unexpected {other:?}"),
            })
            .collect();
        values.sort();
        assert_eq!(values, vec!["kept", "overlay"]);

        // A point lookup resolves only the reifier it meets.
        let point = UnionDataset::new(dataset.stores.clone()).unwrap();
        let other = Term::NamedNode(NamedNode::new_unchecked("link:other"));
        assert_eq!(
            point
                .internal_quads_for_pattern(Some(&other), Some(&status_term), None, Some(None))
                .count(),
            1
        );
        let shadows = point.shadows.lock().unwrap();
        assert_eq!(shadows.len(), 1);
        assert_eq!(
            shadows.get(&NamedNode::new_unchecked("link:other")),
            Some(&false)
        );
    }
}
