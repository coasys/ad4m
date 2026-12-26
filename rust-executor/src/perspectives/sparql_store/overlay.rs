//! The dataset of a caller: a perspective's shared store and the caller's private store, read as
//! one, with the links that are not admitted left out of the default graph.
//!
//! [`Overlay`] gives the evaluator the quads of both stores for every pattern, so a query joins
//! across them with no change to its text: a class whose instance has links in both stores
//! still matches, `OPTIONAL` and `FILTER NOT EXISTS` see both, and a named graph (a derived
//! graph, the receipts) is the union of the graph of each store. A quad both stores hold is
//! given once. A read of `linkStatus: local` has the private store alone (`shared` is `None`).
//!
//! **Admission.** A store keeps the quads of a link whose proof does not hold in
//! [`UNADMITTED_GRAPH`], so its default graph holds admitted links only. The overlay never
//! gives that graph out under its name. A read with `unadmitted` set
//! ([`SparqlStore::with_unadmitted`](super::SparqlStore::with_unadmitted)) gets its
//! quads as part of the default graph too: the default graph of that dataset is the union of
//! the two graphs of each store, a triple both hold given once.
//!
//! **Local links.** The graph [`LOCAL_LINKS_GRAPH`] is the default graph of the private store
//! alone: a pattern inside `GRAPH <ad4m://graph/local>` reads the links of the caller's `Local`
//! status and nothing a peer gossiped. A property that must come only from `Local` links reads
//! its values there.
//!
//! The current-value graph is the one graph where the union is not the answer. A private store
//! holds the current value of a subject it has links a class reads of, worked out from its links and the
//! shared ones ([`current`](super::current)). That value replaces the shared store's value of
//! the same subject and property: the overlay drops a shared quad of the graph when the private
//! store holds a value for its subject and predicate.
//!
//! The private store of one agent is the only private store an overlay is built from, so the
//! privacy of a `Local` link does not depend on the query.

use super::{current, type_index, HeldStore, LOCAL_LINKS_GRAPH, RECEIPTS_GRAPH, UNADMITTED_GRAPH};
use oxigraph::model::*;
use oxigraph::sparql::QueryDataset;
use oxigraph::store::{StorageError, Store};
use spareval::{InternalQuad, QueryableDataset};
use std::collections::HashSet;
use std::sync::Arc;

use super::type_index::{WIDE_CURRENT, WIDE_TYPES};
fn hidden(g: &GraphName) -> bool {
    matches!(g,GraphName::NamedNode(n) if matches!(n.as_str(),WIDE_TYPES|WIDE_CURRENT))
}
fn translate(g: &mut GraphName, wide: bool) -> bool {
    if let GraphName::NamedNode(n) = g {
        let name = match (wide, n.as_str()) {
            (true, WIDE_TYPES) | (false, type_index::ALL_GRAPH) => type_index::ALL_GRAPH,
            (true, WIDE_CURRENT) | (false, current::ALL_GRAPH) => current::ALL_GRAPH,
            (_, WIDE_TYPES | WIDE_CURRENT | type_index::ALL_GRAPH | current::ALL_GRAPH) => {
                return false
            }
            _ => return true,
        };
        *n = NamedNode::new_unchecked(name);
    }
    true
}
/// Sets on a query the dataset of a read that needs no [`Overlay`] (the shared store's admitted
/// links): the store without [`UNADMITTED_GRAPH`]. The graph is left out of what a `FROM` or
/// `FROM NAMED` clause asks for, and a query with no `FROM NAMED` gets the named graphs a store
/// has besides it, so neither a `GRAPH` name nor a `GRAPH` variable reaches it.
pub(super) fn admitted_only(dataset: &mut QueryDataset) {
    if let Some(asked) = dataset.default_graph_graphs() {
        let unadmitted = GraphName::NamedNode(NamedNode::new_unchecked(UNADMITTED_GRAPH));
        let kept = asked
            .iter()
            .filter(|g| **g != unadmitted && !hidden(g))
            .cloned()
            .collect();
        dataset.set_default_graph(kept);
    }
    let named = match dataset.available_named_graphs() {
        Some(asked) => asked
            .iter()
            .filter(
                |g| !matches!(g, NamedOrBlankNode::NamedNode(n) if matches!(n.as_str(),UNADMITTED_GRAPH|WIDE_TYPES|WIDE_CURRENT)),
            )
            .cloned()
            .collect(),
        None => [type_index::ALL_GRAPH, current::ALL_GRAPH, RECEIPTS_GRAPH]
            .map(|g| NamedOrBlankNode::NamedNode(NamedNode::new_unchecked(g)))
            .to_vec(),
    };
    dataset.set_available_named_graphs(named);
}

/// The stores a caller's read covers, and whether it reads the links that are not admitted.
#[derive(Clone)]
pub(super) struct Overlay {
    /// The perspective's shared store; `None` for a read of the private store alone.
    pub(super) shared: Option<Arc<HeldStore>>,
    /// The caller's private store, when it has one.
    pub(super) private: Option<Arc<HeldStore>>,
    /// The default graph includes [`UNADMITTED_GRAPH`].
    pub(super) unadmitted: bool,
}

/// A pattern of the evaluator, as the owned terms a store takes. `None` in a position: any term.
struct Pattern {
    subject: Option<NamedOrBlankNode>,
    predicate: Option<NamedNode>,
    object: Option<Term>,
    /// `Some(DefaultGraph)`, one named graph, or `None` for every graph.
    graph: Option<GraphName>,
    /// The evaluator asked for every *named* graph: the default graph is left out.
    any_named: bool,
}

impl Pattern {
    /// `None` when no quad can match (a literal as subject, a triple term as a graph name).
    fn new(
        subject: Option<&Term>,
        predicate: Option<&Term>,
        object: Option<&Term>,
        graph: Option<Option<&Term>>,
    ) -> Option<Self> {
        let subject = match subject {
            None => None,
            Some(Term::NamedNode(n)) => Some(NamedOrBlankNode::NamedNode(n.clone())),
            Some(Term::BlankNode(b)) => Some(NamedOrBlankNode::BlankNode(b.clone())),
            Some(_) => return None,
        };
        let predicate = match predicate {
            None => None,
            Some(Term::NamedNode(n)) => Some(n.clone()),
            Some(_) => return None,
        };
        let (graph, any_named) = match graph {
            None => (None, true),
            Some(None) => (Some(GraphName::DefaultGraph), false),
            Some(Some(Term::NamedNode(n))) => (Some(GraphName::NamedNode(n.clone())), false),
            Some(Some(Term::BlankNode(b))) => (Some(GraphName::BlankNode(b.clone())), false),
            Some(Some(_)) => return None,
        };
        Some(Pattern {
            subject,
            predicate,
            object: object.cloned(),
            graph,
            any_named,
        })
    }

    /// The quads of `store` in `graph` (every graph for `None`) that match the subject,
    /// predicate and object. The evaluator's "any named graph" leaves the default graph out, and
    /// the unadmitted graph is never a graph a dataset gives out under its name.
    fn matches(
        &self,
        store: &Store,
        graph: Option<&GraphName>,
    ) -> impl Iterator<Item = Result<Quad, StorageError>> + use<> {
        let any_named = self.any_named;
        let unadmitted = GraphName::NamedNode(NamedNode::new_unchecked(UNADMITTED_GRAPH));
        store
            .quads_for_pattern(
                self.subject.as_ref().map(NamedOrBlankNode::as_ref),
                self.predicate.as_ref().map(NamedNode::as_ref),
                self.object.as_ref().map(Term::as_ref),
                graph.map(GraphName::as_ref),
            )
            .filter(move |quad| match quad {
                Ok(quad) => {
                    !(any_named && quad.graph_name.is_default_graph())
                        && quad.graph_name != unadmitted
                }
                Err(_) => true,
            })
    }

    /// The quads of the unadmitted graph of `store` that match the subject, predicate and
    /// object, as quads of the default graph. A triple the default graph holds too is left out:
    /// the default graph of a dataset is a merge, and a merge has each triple once.
    fn unadmitted(
        &self,
        store: &Arc<HeldStore>,
    ) -> impl Iterator<Item = Result<Quad, StorageError>> + use<> {
        let held = store.clone();
        store
            .quads_for_pattern(
                self.subject.as_ref().map(NamedOrBlankNode::as_ref),
                self.predicate.as_ref().map(NamedNode::as_ref),
                self.object.as_ref().map(Term::as_ref),
                Some(GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(
                    UNADMITTED_GRAPH,
                ))),
            )
            .filter_map(move |quad| match quad {
                Ok(mut quad) => {
                    quad.graph_name = GraphName::DefaultGraph;
                    (!held.contains(&quad).unwrap_or(false)).then_some(Ok(quad))
                }
                Err(e) => Some(Err(e)),
            })
    }
}

fn internal(quad: Quad) -> InternalQuad<Term> {
    InternalQuad {
        subject: quad.subject.into(),
        predicate: quad.predicate.into(),
        object: quad.object,
        graph_name: match quad.graph_name {
            GraphName::DefaultGraph => None,
            GraphName::NamedNode(n) => Some(n.into()),
            GraphName::BlankNode(b) => Some(b.into()),
        },
    }
}

type Quads = Box<dyn Iterator<Item = Result<Quad, StorageError>>>;

impl Overlay {
    /// The quads of `store` the pattern matches in the graph it names, in a dataset that reads
    /// the unadmitted links as part of the default graph or not.
    fn quads_of(&self, pattern: &Pattern, store: &Arc<HeldStore>) -> Quads {
        match &pattern.graph {
            Some(GraphName::DefaultGraph) if self.unadmitted => Box::new(
                pattern
                    .matches(store, Some(&GraphName::DefaultGraph))
                    .chain(pattern.unadmitted(store)),
            ),
            graph => Box::new(pattern.matches(store, graph.as_ref())),
        }
    }
}

impl QueryableDataset<'static> for Overlay {
    type InternalTerm = Term;
    type Error = StorageError;

    fn internal_quads_for_pattern(
        &self,
        subject: Option<&Term>,
        predicate: Option<&Term>,
        object: Option<&Term>,
        graph_name: Option<Option<&Term>>,
    ) -> impl Iterator<Item = Result<InternalQuad<Term>, StorageError>> + use<> {
        let Some(mut pattern) = Pattern::new(subject, predicate, object, graph_name) else {
            return Box::new(std::iter::empty())
                as Box<dyn Iterator<Item = Result<InternalQuad<Term>, StorageError>>>;
        };
        let local = GraphName::NamedNode(NamedNode::new_unchecked(LOCAL_LINKS_GRAPH));
        let unadmitted = GraphName::NamedNode(NamedNode::new_unchecked(UNADMITTED_GRAPH));
        if pattern.graph.as_ref() == Some(&unadmitted) {
            // The unadmitted graph is no graph of the dataset.
            return Box::new(std::iter::empty());
        }
        if pattern.graph.as_ref() == Some(&local) {
            // The caller's `Local` links: the default graph of the private store, under this name.
            let Some(private) = self.private.clone() else {
                return Box::new(std::iter::empty());
            };
            pattern.graph = Some(GraphName::DefaultGraph);
            return Box::new(self.quads_of(&pattern, &private).map(move |quad| {
                quad.map(|mut quad| {
                    quad.graph_name = local.clone();
                    internal(quad)
                })
            }));
        }

        let wide = self.unadmitted;
        if pattern.graph.as_ref().is_some_and(hidden) {
            return Box::new(std::iter::empty());
        }
        if wide {
            if let Some(GraphName::NamedNode(n)) = &mut pattern.graph {
                match n.as_str() {
                    type_index::ALL_GRAPH => *n = NamedNode::new_unchecked(WIDE_TYPES),
                    current::ALL_GRAPH => *n = NamedNode::new_unchecked(WIDE_CURRENT),
                    _ => (),
                }
            }
        }
        let shared_current = GraphName::NamedNode(NamedNode::new_unchecked(if wide {
            WIDE_CURRENT
        } else {
            current::ALL_GRAPH
        }));
        let current_graph = shared_current.clone();
        let from_shared: Quads = match &self.shared {
            None => Box::new(std::iter::empty()),
            Some(shared) => {
                let private_for_shared = self.private.clone();
                Box::new(
                    self.quads_of(&pattern, shared)
                        .filter(move |quad| match quad {
                            // The private value of a subject and property replaces the shared one.
                            Ok(quad) if quad.graph_name == shared_current => {
                                private_for_shared.as_ref().is_none_or(|private| {
                                    private
                                        .quads_for_pattern(
                                            Some(quad.subject.as_ref()),
                                            Some(quad.predicate.as_ref()),
                                            None,
                                            Some(quad.graph_name.as_ref()),
                                        )
                                        .next()
                                        .is_none()
                                })
                            }
                            _ => true,
                        }),
                )
            }
        };

        let from_private: Quads = match &self.private {
            None => Box::new(std::iter::empty()),
            Some(private) => {
                let shared_for_private = self.shared.clone();
                Box::new(self.quads_of(&pattern, private).filter(move |quad| {
                    match quad {
                        // A current value is always the private store's: the shared copy of
                        // it, equal or not, was left out above. Any other quad the shared
                        // store holds too is already given.
                        Ok(quad) => {
                            quad.graph_name == current_graph
                                || !shared_for_private
                                    .as_ref()
                                    .is_some_and(|shared| shared.contains(quad).unwrap_or(false))
                        }
                        Err(_) => true,
                    }
                }))
            }
        };
        Box::new(from_shared.chain(from_private).filter_map(move |mut quad| {
            if let Ok(q) = &mut quad {
                if !translate(&mut q.graph_name, wide) {
                    return None;
                }
            }
            Some(quad.map(internal))
        }))
    }

    fn internal_named_graphs(&self) -> impl Iterator<Item = Result<Term, StorageError>> + use<> {
        let unadmitted = GraphName::NamedNode(NamedNode::new_unchecked(UNADMITTED_GRAPH));
        let mut seen = HashSet::new();
        let mut out = Vec::new();
        for store in [&self.shared, &self.private].into_iter().flatten() {
            for graph in store.named_graphs() {
                match graph {
                    Ok(graph) => {
                        if GraphName::from(graph.clone()) == unadmitted {
                            continue;
                        }
                        let mut g = GraphName::from(graph);
                        if !translate(&mut g, self.unadmitted) {
                            continue;
                        }
                        let term = match g {
                            GraphName::NamedNode(n) => Term::NamedNode(n),
                            GraphName::BlankNode(n) => Term::BlankNode(n),
                            _ => continue,
                        };
                        if seen.insert(term.clone()) {
                            out.push(Ok(term));
                        }
                    }
                    Err(e) => out.push(Err(e)),
                }
            }
        }
        out.into_iter()
    }

    fn internalize_term(&self, term: Term) -> Result<Term, StorageError> {
        Ok(term)
    }

    fn externalize_term(&self, term: Term) -> Result<Term, StorageError> {
        Ok(term)
    }
}
