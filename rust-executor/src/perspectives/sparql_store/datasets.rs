//! Datasets: ADAM's read rules, applied once, as the graphs a query reads.
//!
//! **Placement.** The store puts every link quad in one of three named graphs, when it writes
//! the link:
//! - [`SHARED_LINKS`]: the reifiers of admitted `Shared` links.
//! - [`LOCAL_LINKS`]: the reifiers of admitted `Local` links.
//! - [`UNADMITTED_LINKS`]: the reifiers of links that do not count (the proof is not valid).
//!
//! A link is *admitted* when its reifier holds `proofValid true`. The direct triple of a
//! link is stored exactly once, in the best graph of its reifiers (shared, then local, then
//! unadmitted). So a union of these graphs never gives a duplicate row, and a link costs no
//! extra quad.
//!
//! **Views.** A [`View`] is the dataset of a query: which graphs are its default graph. A
//! query on an admitted view needs no guard pattern: an unverified link is not in its default
//! graph, as a direct triple or as a reifier.
//!
//! **Viewer.** `Local` means private to this executor. On a perspective that two or more
//! agents own, it also means private to its author: [`ViewerDataset`] then shows an agent only
//! the `Local` links it wrote.

use super::{
    annotation_values, current, fact_text, is_link_metadata, status_str, type_index, ONT_AUTHOR,
    ONT_PROOF_VALID, ONT_STATUS, ONT_TIMESTAMP, RDF_REIFIES,
};
use crate::perspectives::scope_index::links;
use crate::types::LinkStatus;
use anyhow::Error;
use oxigraph::model::*;
use oxigraph::sparql::QueryDatasetSpecification;
use oxigraph::store::{StorageError, Store, Transaction};
use spareval::{InternalQuad, QueryableDataset};
use std::sync::Arc;

/// Admitted `Shared` links.
pub const SHARED_LINKS: &str = "ad4m://graph/shared";
/// Admitted `Local` links.
pub const LOCAL_LINKS: &str = "ad4m://graph/local";
/// Links whose proof does not count. No client query reads this graph.
pub const UNADMITTED_LINKS: &str = "ad4m://graph/unadmitted";

/// The graph of one link. The order is the priority for the direct triple.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum LinkGraph {
    Shared,
    Local,
    Unadmitted,
}

impl LinkGraph {
    pub(super) const ALL: [LinkGraph; 3] =
        [LinkGraph::Shared, LinkGraph::Local, LinkGraph::Unadmitted];

    /// The graph of a link that is `admitted` or not, with `status`.
    pub(super) fn of(admitted: bool, local: bool) -> Self {
        match (admitted, local) {
            (false, _) => LinkGraph::Unadmitted,
            (true, true) => LinkGraph::Local,
            (true, false) => LinkGraph::Shared,
        }
    }

    pub(super) fn iri(self) -> &'static str {
        match self {
            LinkGraph::Shared => SHARED_LINKS,
            LinkGraph::Local => LOCAL_LINKS,
            LinkGraph::Unadmitted => UNADMITTED_LINKS,
        }
    }

    pub(super) fn graph_ref(self) -> GraphNameRef<'static> {
        GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(self.iri()))
    }

    pub(super) fn graph_name(self) -> GraphName {
        GraphName::NamedNode(NamedNode::new_unchecked(self.iri()))
    }

    /// The link graph `name` is, if it is one.
    pub(super) fn from_graph(name: &GraphName) -> Option<Self> {
        let GraphName::NamedNode(node) = name else {
            return None;
        };
        Self::ALL.into_iter().find(|g| g.iri() == node.as_str())
    }
}

/// Whether `quad` is in one of the link graphs: not a receipt, a derived triple or the
/// store's bookkeeping.
pub(super) fn is_link_quad<E>(quad: &Result<Quad, E>) -> bool {
    match quad {
        Ok(quad) => LinkGraph::from_graph(&quad.graph_name).is_some(),
        // An error must reach the caller.
        Err(_) => true,
    }
}

/// The link quads of `store` that match the pattern, in any link graph.
pub(super) fn store_link_quads<'a>(
    store: &'a Store,
    subject: Option<NamedOrBlankNodeRef<'_>>,
    predicate: Option<NamedNodeRef<'_>>,
    object: Option<TermRef<'_>>,
) -> impl Iterator<Item = Result<Quad, StorageError>> + 'a {
    store
        .quads_for_pattern(subject, predicate, object, None)
        .filter(is_link_quad)
}

/// The link quads that match the pattern, in any link graph, as `tx` reads them.
pub(super) fn tx_link_quads(
    tx: &Transaction<'_>,
    subject: Option<NamedOrBlankNodeRef<'_>>,
    predicate: Option<NamedNodeRef<'_>>,
    object: Option<TermRef<'_>>,
) -> Result<Vec<Quad>, Error> {
    Ok(tx
        .quads_for_pattern(subject, predicate, object, None)
        .filter(is_link_quad)
        .collect::<Result<_, _>>()?)
}

/// The graph `reifier` belongs in, from its annotations.
fn graph_of(tx: &Transaction<'_>, reifier: &NamedNode) -> Result<LinkGraph, Error> {
    let admitted = annotation_values(tx, reifier, ONT_PROOF_VALID)?
        .iter()
        .any(|v| v == "true");
    let local = annotation_values(tx, reifier, ONT_STATUS)?
        .iter()
        .any(|v| v == status_str(&LinkStatus::Local));
    Ok(LinkGraph::of(admitted, local))
}

/// Put the link triple `triple` and the facts of its reifiers in the graphs they belong in.
/// Call it in the transaction of every write that adds, judges or removes a reifier of the
/// triple. With no reifier left, the direct triple is removed.
pub(super) fn place(tx: &mut Transaction<'_>, triple: &Triple) -> Result<(), Error> {
    let reifies = NamedNodeRef::new_unchecked(RDF_REIFIES);
    let term = Term::Triple(Box::new(triple.clone()));
    let mut best: Option<LinkGraph> = None;
    for quad in tx_link_quads(tx, None, Some(reifies), Some(term.as_ref()))? {
        let NamedOrBlankNode::NamedNode(reifier) = &quad.subject else {
            continue;
        };
        let target = graph_of(tx, reifier)?;
        index_reifier(tx, triple, reifier, Some(target))?;
        best = Some(best.map_or(target, |b| b.min(target)));
        // The facts of the reifier move with it. A link whose source is this reifier is a
        // link of its own: its predicate is not link metadata.
        for fact in tx_link_quads(tx, Some(reifier.as_ref().into()), None, None)? {
            if is_link_metadata(fact.predicate.as_str())
                && LinkGraph::from_graph(&fact.graph_name) != Some(target)
            {
                tx.remove(&fact);
                tx.insert(
                    Quad::new(
                        fact.subject,
                        fact.predicate,
                        fact.object,
                        target.graph_name(),
                    )
                    .as_ref(),
                );
            }
        }
    }
    for graph in LinkGraph::ALL {
        let direct = QuadRef::new(
            triple.subject.as_ref(),
            triple.predicate.as_ref(),
            triple.object.as_ref(),
            graph.graph_ref(),
        );
        if best == Some(graph) {
            tx.insert(direct);
        } else {
            tx.remove(direct);
        }
    }
    Ok(())
}

/// Put `reifier`, of the link triple `triple`, in the link scope of the graph it is in
/// ([`links`]). `None`: the reifier goes, so it has no entry. Call it while `tx` holds the
/// time of the reifier.
pub(super) fn index_reifier(
    tx: &mut Transaction<'_>,
    triple: &Triple,
    reifier: &NamedNode,
    graph: Option<LinkGraph>,
) -> Result<(), Error> {
    let NamedOrBlankNode::NamedNode(source) = &triple.subject else {
        return Ok(());
    };
    let local = match graph {
        Some(LinkGraph::Shared) => Some(false),
        Some(LinkGraph::Local) => Some(true),
        Some(LinkGraph::Unadmitted) | None => None,
    };
    for timestamp in annotation_values(tx, reifier, ONT_TIMESTAMP)? {
        links::set(
            tx,
            source.as_str(),
            triple.predicate.as_str(),
            reifier.as_str(),
            &timestamp,
            local,
        )?;
    }
    Ok(())
}

/// [`index_reifier`] for every reifier `tx` holds: the build of the link scopes.
pub(super) fn index_all_reifiers(tx: &mut Transaction<'_>) -> Result<(), Error> {
    let reifies = NamedNodeRef::new_unchecked(RDF_REIFIES);
    for quad in tx_link_quads(tx, None, Some(reifies), None)? {
        let (NamedOrBlankNode::NamedNode(reifier), Term::Triple(triple)) =
            (&quad.subject, &quad.object)
        else {
            continue;
        };
        index_reifier(tx, triple, reifier, LinkGraph::from_graph(&quad.graph_name))?;
    }
    Ok(())
}

/// The dataset a query reads.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum View {
    /// Every stored link, admitted or not. The link-level reads of the executor use it.
    #[default]
    Links,
    /// Admitted links, `Shared` and `Local`.
    Admitted,
    /// Admitted `Shared` links.
    Shared,
}

impl View {
    /// The graphs that make the default graph.
    pub(super) fn default_graphs(self) -> &'static [LinkGraph] {
        match self {
            View::Links => &LinkGraph::ALL,
            View::Admitted => &[LinkGraph::Shared, LinkGraph::Local],
            View::Shared => &[LinkGraph::Shared],
        }
    }

    /// The named graphs a query on an admitted view can name: its link graphs, and the type
    /// index and current values of the same evidence.
    fn readable_graphs(self) -> &'static [&'static str] {
        match self {
            View::Links => &[],
            View::Admitted => &[
                SHARED_LINKS,
                LOCAL_LINKS,
                type_index::SHARED_GRAPH,
                type_index::ALL_GRAPH,
                current::SHARED_GRAPH,
                current::ALL_GRAPH,
            ],
            View::Shared => &[
                SHARED_LINKS,
                type_index::SHARED_GRAPH,
                current::SHARED_GRAPH,
            ],
        }
    }

    /// Set `dataset`, as parsed from a query, to this view. On an admitted view, the
    /// `FROM` and `FROM NAMED` of a query narrow the view and never widen it.
    pub(super) fn apply(self, dataset: &mut QueryDatasetSpecification) {
        let graphs: Vec<GraphName> = self
            .default_graphs()
            .iter()
            .map(|g| g.graph_name())
            .collect();
        if self == View::Links {
            if dataset.is_default_dataset() {
                dataset.set_default_graph(graphs);
            }
            return;
        }
        restrict(dataset, graphs, self.readable_graphs());
    }
}

/// Restrict `dataset` to the `readable` graphs. A query without `FROM` gets `default` as its
/// default graph.
fn restrict(dataset: &mut QueryDatasetSpecification, default: Vec<GraphName>, readable: &[&str]) {
    let allowed = |iri: &str| readable.contains(&iri);
    let named: Vec<NamedOrBlankNode> = readable
        .iter()
        .map(|g| NamedNode::new_unchecked(*g).into())
        .collect();
    if dataset.is_default_dataset() {
        dataset.set_default_graph(default);
        dataset.set_available_named_graphs(named);
        return;
    }
    let from: Vec<GraphName> = dataset
        .default_graph_graphs()
        .unwrap_or_default()
        .iter()
        .filter(|g| matches!(g, GraphName::NamedNode(n) if allowed(n.as_str())))
        .cloned()
        .collect();
    let from_named: Vec<NamedOrBlankNode> = match dataset.available_named_graphs() {
        Some(graphs) => graphs
            .iter()
            .filter(|g| matches!(g, NamedOrBlankNode::NamedNode(n) if allowed(n.as_str())))
            .cloned()
            .collect(),
        None => named,
    };
    dataset.set_default_graph(from);
    dataset.set_available_named_graphs(from_named);
}

/// The graphs [`ViewerDataset`] shows. The derived graphs of `Local` evidence are not among
/// them: their triples do not say which agent gave the evidence.
const VIEWER_GRAPHS: &[&str] = &[
    SHARED_LINKS,
    LOCAL_LINKS,
    type_index::SHARED_GRAPH,
    current::SHARED_GRAPH,
];

/// Set `dataset`, as parsed from a query, for a [`ViewerDataset`].
pub(super) fn apply_viewer(dataset: &mut QueryDatasetSpecification) {
    let graphs = View::Admitted
        .default_graphs()
        .iter()
        .map(|g| g.graph_name())
        .collect();
    restrict(dataset, graphs, VIEWER_GRAPHS);
}

/// The store as one agent reads it on a perspective that other agents own too: the admitted
/// graphs, with only the `Local` links that `viewer` wrote. It reads one transaction, so a
/// query sees one state of the store.
pub(super) struct ViewerDataset<'t> {
    tx: &'t Transaction<'t>,
    viewer: Arc<str>,
}

impl<'t> ViewerDataset<'t> {
    pub(super) fn new(tx: &'t Transaction<'t>, viewer: &str) -> Self {
        Self {
            tx,
            viewer: viewer.into(),
        }
    }
}

/// Whether `viewer` wrote the `Local` reifier `reifier`.
fn wrote(
    tx: &Transaction<'_>,
    viewer: &str,
    reifier: &NamedOrBlankNode,
) -> Result<bool, StorageError> {
    for quad in tx.quads_for_pattern(
        Some(reifier.as_ref()),
        Some(NamedNodeRef::new_unchecked(ONT_AUTHOR)),
        None,
        Some(LinkGraph::Local.graph_ref()),
    ) {
        if fact_text(&quad?.object).as_deref() == Some(viewer) {
            return Ok(true);
        }
    }
    Ok(false)
}

/// Whether `viewer` sees `quad`.
fn viewer_sees(tx: &Transaction<'_>, viewer: &str, quad: &Quad) -> Result<bool, StorageError> {
    let GraphName::NamedNode(graph) = &quad.graph_name else {
        return Ok(false);
    };
    if graph.as_str() != LOCAL_LINKS {
        return Ok(VIEWER_GRAPHS.contains(&graph.as_str()));
    }
    // A fact of a reifier: its own author decides.
    if is_link_metadata(quad.predicate.as_str()) {
        return wrote(tx, viewer, &quad.subject);
    }
    // A direct triple: the viewer sees it when one of its `Local` reifiers is the viewer's.
    let triple = Term::Triple(Box::new(Triple::new(
        quad.subject.clone(),
        quad.predicate.clone(),
        quad.object.clone(),
    )));
    for reifier in tx.quads_for_pattern(
        None,
        Some(NamedNodeRef::new_unchecked(RDF_REIFIES)),
        Some(triple.as_ref()),
        Some(LinkGraph::Local.graph_ref()),
    ) {
        if wrote(tx, viewer, &reifier?.subject)? {
            return Ok(true);
        }
    }
    Ok(false)
}

impl<'t> QueryableDataset<'t> for ViewerDataset<'t> {
    type InternalTerm = Term;
    type Error = StorageError;

    fn internal_quads_for_pattern(
        &self,
        subject: Option<&Term>,
        predicate: Option<&Term>,
        object: Option<&Term>,
        graph_name: Option<Option<&Term>>,
    ) -> impl Iterator<Item = Result<InternalQuad<Term>, StorageError>> + use<'t> {
        let tx = self.tx;
        let viewer = Arc::clone(&self.viewer);
        // A term that cannot stand at a position matches nothing.
        let mut possible = true;
        let subject = subject.and_then(|term| match term {
            Term::NamedNode(n) => Some(NamedOrBlankNodeRef::from(n.as_ref())),
            Term::BlankNode(b) => Some(NamedOrBlankNodeRef::from(b.as_ref())),
            _ => {
                possible = false;
                None
            }
        });
        let predicate = predicate.and_then(|term| match term {
            Term::NamedNode(n) => Some(n.as_ref()),
            _ => {
                possible = false;
                None
            }
        });
        let graph = match graph_name {
            None => None,
            Some(None) => Some(GraphNameRef::DefaultGraph),
            Some(Some(Term::NamedNode(n))) => Some(GraphNameRef::NamedNode(n.as_ref())),
            Some(Some(_)) => {
                possible = false;
                None
            }
        };
        possible
            .then(|| tx.quads_for_pattern(subject, predicate, object.map(Term::as_ref), graph))
            .into_iter()
            .flatten()
            .filter_map(move |quad| {
                let seen = quad.and_then(|q| Ok(viewer_sees(tx, &viewer, &q)?.then_some(q)));
                match seen {
                    Ok(None) => None,
                    Ok(Some(q)) => Some(Ok(InternalQuad {
                        subject: q.subject.into(),
                        predicate: q.predicate.into(),
                        object: q.object,
                        graph_name: match q.graph_name {
                            GraphName::NamedNode(n) => Some(n.into()),
                            GraphName::BlankNode(b) => Some(b.into()),
                            GraphName::DefaultGraph => None,
                        },
                    })),
                    Err(e) => Some(Err(e)),
                }
            })
    }

    fn internal_named_graphs(&self) -> impl Iterator<Item = Result<Term, StorageError>> + use<'t> {
        VIEWER_GRAPHS
            .iter()
            .map(|g| Ok(NamedNode::new_unchecked(*g).into()))
    }

    fn contains_internal_graph_name(&self, graph_name: &Term) -> Result<bool, StorageError> {
        Ok(matches!(graph_name, Term::NamedNode(n) if VIEWER_GRAPHS.contains(&n.as_str())))
    }

    fn internalize_term(&self, term: Term) -> Result<Term, StorageError> {
        Ok(term)
    }

    fn externalize_term(&self, term: Term) -> Result<Term, StorageError> {
        Ok(term)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::signatures::TestSigner;
    use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
    use crate::types::{Link, LinkExpression, LinkStatus};
    use serde_json::Value;

    fn link(
        signer: &TestSigner,
        source: &str,
        predicate: &str,
        target: &str,
        status: LinkStatus,
    ) -> LinkExpression {
        let signed = signer.sign(
            Link {
                source: source.into(),
                predicate: Some(predicate.into()),
                target: target.into(),
            }
            .normalize(),
        );
        LinkExpression {
            author: signed.author,
            timestamp: signed.timestamp,
            data: signed.data,
            proof: signed.proof,
            status: Some(status),
        }
    }

    /// A chain `n://a -> b -> c -> d -> e` over `p://next`: `b` is `Shared`, `c` is a `Local`
    /// link of `me`, `d` is `Shared`, and `e` claims an author who did not sign it. `theirs`
    /// is a `Local` link of another agent on `n://a`.
    fn chain() -> (SparqlStore, TestSigner, TestSigner) {
        let (me, other) = (TestSigner::generate(), TestSigner::generate());
        let store = SparqlStore::new(None).unwrap();
        let next = |from: &str, to: &str, signer: &TestSigner, status: LinkStatus| {
            link(
                signer,
                &format!("n://{from}"),
                "p://next",
                &format!("n://{to}"),
                status,
            )
        };
        let mut forged = next("d", "e", &other, LinkStatus::Shared);
        forged.author = me.did.clone();
        for link in [
            next("a", "b", &other, LinkStatus::Shared),
            next("b", "c", &me, LinkStatus::Local),
            next("c", "d", &other, LinkStatus::Shared),
            forged,
            next("a", "theirs", &other, LinkStatus::Local),
        ] {
            store.add_link(&link).unwrap();
        }
        (store, me, other)
    }

    fn column(json: String) -> Vec<String> {
        let rows: Vec<Value> = serde_json::from_str(&json).unwrap();
        let mut values: Vec<String> = rows
            .iter()
            .map(|row| row["o"].as_str().unwrap().trim_start_matches("n://").into())
            .collect();
        values.sort();
        values
    }

    fn client(store: &SparqlStore, query: &str, viewer: Option<&str>) -> Vec<String> {
        column(
            store
                .query_client(&EvalStop::none(), query, viewer)
                .unwrap(),
        )
    }

    const FROM_A: &str = "SELECT ?o WHERE { <n://a> <p://next> ?o }";
    const FROM_D: &str = "SELECT ?o WHERE { <n://d> <p://next> ?o }";
    const WALK: &str = "SELECT ?o WHERE { <n://a> <p://next>+ ?o }";

    #[test]
    fn a_client_query_reads_only_admitted_links_the_viewer_may_see() {
        let (store, me, other) = chain();
        assert_eq!(client(&store, FROM_A, None), ["b", "theirs"]);
        assert_eq!(client(&store, FROM_A, Some(&me.did)), ["b"]);
        assert_eq!(client(&store, FROM_A, Some(&other.did)), ["b", "theirs"]);
        // The forged link is on the store, and no client reads it.
        assert_eq!(client(&store, FROM_D, None), Vec::<String>::new());
        assert_eq!(client(&store, FROM_D, Some(&me.did)), Vec::<String>::new());
        assert_eq!(
            column(store.query(&EvalStop::none(), FROM_D).unwrap()),
            ["e"]
        );
    }

    #[test]
    fn the_text_of_a_query_cannot_widen_its_dataset() {
        let (store, me, _) = chain();
        for query in [
            "SELECT ?o FROM <ad4m://graph/unadmitted> WHERE { <n://d> <p://next> ?o }",
            "SELECT ?o WHERE { GRAPH <ad4m://graph/unadmitted> { <n://d> <p://next> ?o } }",
            "SELECT ?o WHERE { GRAPH ?g { <n://d> <p://next> ?o } }",
            "SELECT ?o FROM NAMED <ad4m://graph/unadmitted> \
             WHERE { GRAPH ?g { <n://d> <p://next> ?o } }",
        ] {
            for viewer in [None, Some(me.did.as_str())] {
                assert_eq!(
                    client(&store, query, viewer),
                    Vec::<String>::new(),
                    "{query}"
                );
            }
        }
        for query in [
            "SELECT ?o WHERE { GRAPH <ad4m://graph/local> { <n://a> <p://next> ?o } }",
            "SELECT ?o FROM <ad4m://graph/local> WHERE { <n://a> <p://next> ?o }",
        ] {
            assert_eq!(client(&store, query, None), ["theirs"], "{query}");
            assert_eq!(
                client(&store, query, Some(&me.did)),
                Vec::<String>::new(),
                "{query}"
            );
        }
        // The type index of `Local` evidence does not say who gave it.
        let derived = "SELECT ?o WHERE { GRAPH ?g { <n://a> <p://next> ?o } }";
        assert_eq!(client(&store, derived, Some(&me.did)), ["b"]);
    }

    #[test]
    fn a_property_path_walks_admitted_links_across_the_link_graphs() {
        let (store, me, other) = chain();
        // Shared, then `me`'s Local link, then Shared; never the forged step.
        assert_eq!(client(&store, WALK, None), ["b", "c", "d", "theirs"]);
        assert_eq!(client(&store, WALK, Some(&me.did)), ["b", "c", "d"]);
        // Without `me`'s Local link the walk ends before it.
        assert_eq!(client(&store, WALK, Some(&other.did)), ["b", "theirs"]);
        let shared = store.viewing(View::Shared);
        assert_eq!(
            column(shared.query(&EvalStop::none(), WALK).unwrap()),
            ["b"]
        );
    }

    /// The first row of each node: SPARQL 1.2 `LATERAL`, on the standard and the per-viewer
    /// dataset.
    #[test]
    fn a_lateral_subquery_reads_the_dataset_of_the_viewer() {
        let (store, me, other) = chain();
        let first = "SELECT ?o WHERE { VALUES ?s { <n://a> <n://b> <n://c> <n://d> } \
                     LATERAL { SELECT ?s ?o WHERE { ?s <p://next> ?o } ORDER BY ?o LIMIT 1 } }";
        assert_eq!(client(&store, first, None), ["b", "c", "d"]);
        assert_eq!(client(&store, first, Some(&me.did)), ["b", "c", "d"]);
        // `me`'s Local step from `b` is not in the dataset of another owner.
        assert_eq!(client(&store, first, Some(&other.did)), ["b", "d"]);
    }

    #[test]
    fn the_reifiers_of_admitted_links_answer_provenance_queries() {
        let (store, me, other) = chain();
        let by = |author: &str| {
            format!(
                "SELECT ?o WHERE {{ ?r <{RDF_REIFIES}> <<( ?s <p://next> ?o )>> . \
                 ?r <{ONT_AUTHOR}> <{author}> }}"
            )
        };
        // The forged link claims `me` as its author: it is not among `me`'s.
        assert_eq!(client(&store, &by(&me.did), None), ["c"]);
        assert_eq!(client(&store, &by(&other.did), None), ["b", "d", "theirs"]);
        assert_eq!(client(&store, &by(&other.did), Some(&me.did)), ["b", "d"]);
    }
}
