//! The dataset of a caller: a perspective's shared store and the caller's private store, read as
//! one, with the links that are not admitted left out of the default graph.
//!
//! [`Overlay`] gives the evaluator the quads of both stores for every pattern, so a query joins
//! across them with no change to its text: a class whose instance has links in both stores
//! still matches, `OPTIONAL` and `FILTER NOT EXISTS` see both, and a named graph (the
//! receipts) is the union of the graph of each store. A quad both stores hold is
//! given once. A read of `linkStatus: local` has the private store alone (`private_only`) as
//! its default graph; its membership test reads both (**Membership** below).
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
//! **Membership.** The graph [`VIEW_LINKS_GRAPH`] is the default graph of both stores, in a read
//! of `linkStatus: local` too: a class's membership test under that status reads its links
//! there, so the shared links count towards which instances the read returns and not towards
//! their values.
//!
//! The private store of one agent is the only private store an overlay is built from, so the
//! privacy of a `Local` link does not depend on the query.

use super::{HeldStore, LOCAL_LINKS_GRAPH, RECEIPTS_GRAPH, UNADMITTED_GRAPH, VIEW_LINKS_GRAPH};
use oxigraph::model::*;
use oxigraph::sparql::QueryDataset;
use oxigraph::store::{StorageError, Store};
use spareval::{InternalQuad, QueryableDataset};
use std::collections::HashSet;
use std::sync::Arc;

/// Sets on a query the dataset of a read that needs no [`Overlay`] (the shared store's admitted
/// links): the store without [`UNADMITTED_GRAPH`]. The graph is left out of what a `FROM` or
/// `FROM NAMED` clause asks for, and a query with no `FROM NAMED` gets the named graphs a store
/// has besides it, so neither a `GRAPH` name nor a `GRAPH` variable reaches it.
pub(super) fn admitted_only(dataset: &mut QueryDataset) {
    if let Some(asked) = dataset.default_graph_graphs() {
        let unadmitted = GraphName::NamedNode(NamedNode::new_unchecked(UNADMITTED_GRAPH));
        let kept = asked
            .iter()
            .filter(|g| **g != unadmitted)
            .cloned()
            .collect();
        dataset.set_default_graph(kept);
    }
    let named = match dataset.available_named_graphs() {
        Some(asked) => asked
            .iter()
            .filter(
                |g| !matches!(g, NamedOrBlankNode::NamedNode(n) if n.as_str() == UNADMITTED_GRAPH),
            )
            .cloned()
            .collect(),
        None => vec![NamedOrBlankNode::NamedNode(NamedNode::new_unchecked(
            RECEIPTS_GRAPH,
        ))],
    };
    dataset.set_available_named_graphs(named);
}

/// The stores a caller's read covers, and whether it reads the links that are not admitted.
#[derive(Clone)]
pub(super) struct Overlay {
    /// The perspective's shared store.
    pub(super) shared: Arc<HeldStore>,
    /// The default graph and the named graphs leave the shared store out: a read of
    /// `linkStatus: local`. [`VIEW_LINKS_GRAPH`] still reads it.
    pub(super) private_only: bool,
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

    /// The quads of `shared` (when given) and of the private store the pattern matches, a quad
    /// both hold given once.
    fn union_of(&self, pattern: &Pattern, shared: Option<&Arc<HeldStore>>) -> Quads {
        let from_shared: Quads = match shared {
            None => Box::new(std::iter::empty()),
            Some(shared) => self.quads_of(pattern, shared),
        };
        let from_private: Quads = match &self.private {
            None => Box::new(std::iter::empty()),
            Some(private) => {
                let shared_for_private = shared.cloned();
                Box::new(self.quads_of(pattern, private).filter(move |quad| {
                    match quad {
                        // A quad the shared store holds too is already given.
                        Ok(quad) => !shared_for_private
                            .as_ref()
                            .is_some_and(|shared| shared.contains(quad).unwrap_or(false)),
                        Err(_) => true,
                    }
                }))
            }
        };
        Box::new(from_shared.chain(from_private))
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

        let view = GraphName::NamedNode(NamedNode::new_unchecked(VIEW_LINKS_GRAPH));
        if pattern.graph.as_ref() == Some(&view) {
            // The default graph of both stores, under this name, whatever the read's status.
            pattern.graph = Some(GraphName::DefaultGraph);
            return Box::new(
                self.union_of(&pattern, Some(&self.shared))
                    .map(move |quad| {
                        quad.map(|mut quad| {
                            quad.graph_name = view.clone();
                            internal(quad)
                        })
                    }),
            );
        }

        let shared = (!self.private_only).then_some(&self.shared);
        Box::new(
            self.union_of(&pattern, shared)
                .map(|quad| quad.map(internal)),
        )
    }

    fn internal_named_graphs(&self) -> impl Iterator<Item = Result<Term, StorageError>> + use<> {
        let unadmitted = GraphName::NamedNode(NamedNode::new_unchecked(UNADMITTED_GRAPH));
        let mut seen = HashSet::new();
        let mut out = Vec::new();
        let shared = (!self.private_only).then_some(&self.shared);
        for store in [shared, self.private.as_ref()].into_iter().flatten() {
            for graph in store.named_graphs() {
                match graph {
                    Ok(graph) => {
                        if GraphName::from(graph.clone()) == unadmitted {
                            continue;
                        }
                        let term = match GraphName::from(graph) {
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
