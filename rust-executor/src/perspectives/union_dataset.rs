//! A single logical SPARQL dataset over a base store and one owner's overlay.
//!
//! The evaluator joins over this dataset directly. Evaluating the stores apart
//! and merging their rows would miss joins whose patterns match in different
//! stores.

use oxigraph::model::{
    GraphName, GraphNameRef, NamedNodeRef, NamedOrBlankNode, NamedOrBlankNodeRef, Quad, Term,
};
use spareval::{InternalQuad, QueryableDataset};
use oxigraph::store::{StorageError, Store};
use std::collections::HashSet;
use std::sync::Arc;

/// The default graphs and named graphs of several stores, without named-graph
/// overlay semantics. Only one owner's overlay store belongs in a view.
#[derive(Clone)]
pub(crate) struct UnionDataset {
    stores: Vec<Arc<Store>>,
    /// Base reifiers superseded by the same signed link in the overlay. Their
    /// whole annotation sets disappear, so every SPARQL read sees one copy:
    /// the owner's overlay copy, with its status and verdict.
    superseded_base_reifiers: Arc<HashSet<oxigraph::model::NamedNode>>,
}

impl UnionDataset {
    pub(crate) fn new(stores: Vec<Arc<Store>>) -> Result<Self, StorageError> {
        fn reifiers(store: &Store) -> Result<HashSet<oxigraph::model::NamedNode>, StorageError> {
            store
                .quads_for_pattern(
                    None,
                    Some(oxigraph::model::NamedNodeRef::new_unchecked(
                        "http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies",
                    )),
                    None,
                    Some(GraphNameRef::DefaultGraph),
                )
                .map(|quad| {
                    quad.map(|quad| match quad.subject {
                        NamedOrBlankNode::NamedNode(reifier) => Some(reifier),
                        NamedOrBlankNode::BlankNode(_) => None,
                    })
                })
                .filter_map(|reifier| reifier.transpose())
                .collect()
        }

        let mut superseded_base_reifiers = HashSet::new();
        if let [base, overlay] = &stores[..] {
            let overlay_digests: HashSet<String> = reifiers(overlay)?
                .into_iter()
                .filter_map(|reifier| {
                    reifier
                        .as_str()
                        .strip_prefix("link-overlay:")
                        .map(str::to_string)
                })
                .collect();
            superseded_base_reifiers = reifiers(base)?
                .into_iter()
                .filter(|base_reifier| {
                    overlay_digests.contains(base_reifier.as_str().trim_start_matches("link:"))
                })
                .collect();
        }
        Ok(Self {
            stores,
            superseded_base_reifiers: Arc::new(superseded_base_reifiers),
        })
    }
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
        let superseded = self.superseded_base_reifiers.clone();
        let quads = scans.into_iter().flatten().filter(move |result| {
            let named_graph_matches = !named_graphs_only
                || result
                    .as_ref()
                    .map_or(true, |quad| !quad.graph_name.is_default_graph());
            let superseded_base_copy = result.as_ref().is_ok_and(|quad| {
                let NamedOrBlankNode::NamedNode(subject) = &quad.subject else {
                    return false;
                };
                superseded.contains(subject)
                    && (quad.predicate.as_str()
                        == "http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies"
                        || quad.predicate.as_str().starts_with("ad4m://ontology/"))
            });
            named_graph_matches && !superseded_base_copy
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
}
