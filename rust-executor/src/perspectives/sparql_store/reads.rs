//! What a query reads, in the terms of this store, for the wake of live queries.
//!
//! [`sparql_reads`] gives the patterns of a parsed query. A write of this store is one link, so
//! the patterns are rewritten to patterns over the direct triples of links:
//!
//! - `?r rdf:reifies <<( s p o )>>` reads the link `s p o`. The facts about a link
//!   (`ad4m://ontology/*` on its reifier) change only with the link, so the pattern of the link
//!   covers them.
//! - The type index (`GRAPH <ad4m://derived/all>`) reads the flags and required predicates of
//!   the classes asked for ([`TypeRules`]).
//! - The current values (`GRAPH <ad4m://derived/current>`) read the links of the property, and
//!   the membership links of the classes that declare it single-valued.
//! - `GRAPH <ad4m://graph/local>` reads the viewer's `Local` links alone.
//!
//! A read that none of these covers is open: every write matches it.

use super::type_index::{self, ClassRule, TypeRules};
use super::{
    current, facts::fact_term, is_link_metadata, make_direct_triple, reifier_with_key,
    target_to_storage_term, SparqlStore, LOCAL_LINKS_GRAPH, ONT_AUTHOR, ONT_PREFIX, RDF_REIFIES,
};
use crate::types::{prefixes, LinkExpression, LinkStatus};
use anyhow::Error;
use oxigraph::model::{
    GraphName, GraphNameRef, NamedNode, NamedNodeRef, NamedOrBlankNodeRef, Quad, Term, Triple,
};
use oxigraph::store::Store;
use sparql_reads::{
    extract_with, Facts, Guard, Position, QuotedTemplate, ReadPattern, ReadSet, ReadTemplate, Slot,
};
use std::collections::BTreeSet;
use std::sync::{Arc, Mutex};

/// A guard looks at no more neighbours than this; past it the guard holds.
const NEIGHBOUR_LIMIT: usize = 64;

/// The queries a handle from [`SparqlStore::recording`] ran.
#[derive(Debug, Clone, Default)]
pub(crate) struct QueryRecord(Arc<Mutex<BTreeSet<String>>>);

impl QueryRecord {
    pub(super) fn note(&self, query: &str) {
        let mut queries = self.0.lock().unwrap_or_else(|e| e.into_inner());
        if !queries.contains(query) {
            queries.insert(query.to_string());
        }
    }

    /// The queries run so far, each once.
    pub(crate) fn queries(&self) -> Vec<String> {
        let queries = self.0.lock().unwrap_or_else(|e| e.into_inner());
        queries.iter().cloned().collect()
    }
}

/// One link a commit added or removed, as live queries see it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Written {
    /// The quads the write changes, as the read patterns see them: the triple of the link, and
    /// the author fact on its reifier, the one fact whose value is an IRI. A `Local` link is also
    /// in the virtual graph of `Local` links.
    pub(crate) quads: Vec<Quad>,
    /// The reifier of the link: the subject of the facts about it.
    pub(crate) reifier: NamedNode,
    /// The only agent that reads a `Local` link: the agent that stores it, whoever signed it
    /// ([`SparqlStore::local_owner`]).
    pub(crate) only: Option<String>,
    /// The commit took the link out of the admitted links: it removed the link, and the verdict
    /// that the removal carries is `valid`. [`Written::new`] leaves it unset.
    pub(crate) left: bool,
}

impl Written {
    /// `link` as `store`, the handle that wrote it, filed it.
    pub(crate) fn new(link: &LinkExpression, store: &SparqlStore) -> Self {
        let local = link.status == Some(LinkStatus::Local);
        let (s, p, o) = make_direct_triple(link);
        let reifier = reifier_with_key(link).0;
        let author = Triple::new(
            reifier.clone(),
            NamedNode::new_unchecked(ONT_AUTHOR),
            fact_term(ONT_AUTHOR, &link.author),
        );
        let triples = [Triple::new(s, p, o), author];
        let mut graphs = vec![GraphName::DefaultGraph];
        if local {
            graphs.push(local_graph());
        }
        let quads = graphs
            .iter()
            .flat_map(|g| triples.iter().map(|t| t.clone().in_graph(g.clone())))
            .collect();
        Written {
            quads,
            reifier,
            only: local.then(|| store.local_owner(&link.author)),
            left: false,
        }
    }

    /// Whether a handle of `viewer` reads the link.
    pub(crate) fn seen_by(&self, viewer: Option<&str>) -> bool {
        self.only
            .as_deref()
            .is_none_or(|owner| viewer == Some(owner))
    }
}

/// What `queries` read under `rules`. A text that does not parse reads everything.
pub(crate) fn read_set<S: AsRef<str>>(queries: &[S], rules: &TypeRules) -> ReadSet {
    let mut reads = ReadSet::default();
    for query in queries {
        let Ok(query) = prefixes::sparql_parser().parse_query(query.as_ref()) else {
            reads.insert(ReadPattern::open());
            continue;
        };
        for template in &extract_with(&query, &may_guard).templates {
            rewrite(template, rules, &mut reads);
        }
    }
    reads
}

/// Whether a guard can ask the store for the links over `predicate` in `graph`.
fn may_guard(predicate: &NamedNode, graph: &GraphName) -> bool {
    let known = match graph {
        GraphName::DefaultGraph => true,
        GraphName::NamedNode(g) => {
            g.as_str() == LOCAL_LINKS_GRAPH || g.as_str() == type_index::ALL_GRAPH
        }
        GraphName::BlankNode(_) => false,
    };
    known && !is_link_metadata(predicate.as_str())
}

fn local_graph() -> GraphName {
    GraphName::NamedNode(NamedNode::new_unchecked(LOCAL_LINKS_GRAPH))
}

/// Add the link patterns of one template to `reads`.
fn rewrite(template: &ReadTemplate, rules: &TypeRules, reads: &mut ReadSet) {
    match &template.g {
        Slot::Is(GraphName::DefaultGraph) => links(template, GraphName::DefaultGraph, reads),
        Slot::Is(GraphName::NamedNode(g)) if g.as_str() == LOCAL_LINKS_GRAPH => {
            links(template, local_graph(), reads)
        }
        Slot::Is(GraphName::NamedNode(g)) if g.as_str() == type_index::ALL_GRAPH => {
            types(template, rules, reads)
        }
        Slot::Is(GraphName::NamedNode(g)) if g.as_str() == current::ALL_GRAPH => {
            current_values(template, rules, reads)
        }
        _ => reads.insert(ReadPattern::open()),
    }
}

/// A read of the links of `graph`: the default graph, or the viewer's `Local` links.
fn links(template: &ReadTemplate, graph: GraphName, reads: &mut ReadSet) {
    let of_a_link = template
        .subject_requires
        .iter()
        .any(|p| p.as_str() == RDF_REIFIES);
    match &template.p {
        Slot::Is(Term::NamedNode(p)) if p.as_str() == RDF_REIFIES => {
            match (&template.quoted, &template.o) {
                (Some(quoted), _) => reads.insert(quoted_link(quoted, graph)),
                (None, Slot::Is(Term::Triple(triple))) => reads.insert(ReadPattern {
                    s: Some(triple.subject.clone().into()),
                    p: Some(triple.predicate.clone()),
                    o: Some(triple.object.clone()),
                    g: Some(graph),
                    guards: Vec::new(),
                }),
                _ => reads.insert(ReadPattern::open()),
            }
        }
        Slot::Is(Term::NamedNode(p)) if is_link_metadata(p.as_str()) => {
            if !(of_a_link && p.as_str().starts_with(ONT_PREFIX)) {
                reads.insert(ReadPattern::open());
            }
        }
        Slot::Is(_) => insert_in(template, graph, reads),
        // A variable predicate also matches the facts about links. On a reifier they come with
        // its link. On a node the query names as a reifier IRI, or with `VALUES` over the fact
        // vocabulary, no link pattern covers them. A write carries the author fact alone
        // ([`Written`]), so an object that may be a literal can match a fact it does not carry.
        Slot::Var(_) | Slot::Any => {
            if of_a_link {
                return;
            }
            let names_a_fact = template.guards.iter().any(|(position, guard)| {
                matches!((position, guard), (Position::Predicate, Guard::OneOf(terms))
                    if terms.iter().any(|t| is_link_metadata(t.trim_matches(['<', '>']))))
            });
            let names_a_reifier = matches!(&template.s, Slot::Is(Term::NamedNode(s))
                if s.as_str().starts_with("link:"));
            let names_a_literal = match &template.o {
                Slot::Is(object) => object.is_literal(),
                Slot::Var(_) | Slot::Any => template
                    .guards
                    .iter()
                    .any(|(position, _)| matches!(position, Position::Object)),
            };
            let reads_a_fact = !matches!(&template.s, Slot::Is(_));
            if names_a_fact || names_a_reifier || (reads_a_fact && names_a_literal) {
                reads.insert(ReadPattern::open());
            } else {
                insert_in(template, graph, reads);
            }
        }
    }
}

fn insert_in(template: &ReadTemplate, graph: GraphName, reads: &mut ReadSet) {
    let mut pattern = template.resolve(&[]);
    pattern.g = Some(graph);
    reads.insert(pattern);
}

/// The link a quoted triple pattern reads.
fn quoted_link(quoted: &QuotedTemplate, graph: GraphName) -> ReadPattern {
    ReadTemplate {
        s: quoted.s.clone(),
        p: quoted.p.clone(),
        o: quoted.o.clone(),
        g: Slot::Is(graph),
        subject_requires: BTreeSet::new(),
        quoted: None,
        guards: quoted.guards.clone(),
    }
    .resolve(&[])
}

/// A read of `?s rdf:type ?class` in the type index.
fn types(template: &ReadTemplate, rules: &TypeRules, reads: &mut ReadSet) {
    let class = match &template.p {
        Slot::Is(Term::NamedNode(p)) if p.as_str() == type_index::RDF_TYPE => match &template.o {
            Slot::Is(Term::NamedNode(class)) => Some(class.as_str()),
            _ => None,
        },
        // `rdfs:subClassOf` comes from the shapes, and new shapes wake every query that reads.
        Slot::Is(_) => return,
        Slot::Var(_) | Slot::Any => None,
    };
    let asked: Vec<&ClassRule> = match class {
        None => rules.classes.iter().collect(),
        Some(class) => {
            let concrete: Vec<&str> = rules
                .abstracts
                .iter()
                .filter(|(a, _)| a == class)
                .flat_map(|(_, concrete)| concrete.iter().map(String::as_str))
                .collect();
            rules
                .classes
                .iter()
                .filter(|r| r.class == class || concrete.contains(&r.class.as_str()))
                .collect()
        }
    };
    for rule in asked {
        membership(template, rule, reads);
    }
}

/// The links that decide whether the subject of `template` is an instance of `rule`.
fn membership(template: &ReadTemplate, rule: &ClassRule, reads: &mut ReadSet) {
    for (predicate, target) in &rule.flags {
        reads.insert(of_subject(
            template,
            predicate,
            Some(target_to_storage_term(target)),
        ));
    }
    for predicate in &rule.required {
        reads.insert(of_subject(template, predicate, None));
    }
}

/// `subject-of-template predicate object` in the default graph, with the subject guards of the
/// template.
fn of_subject(template: &ReadTemplate, predicate: &str, object: Option<Term>) -> ReadPattern {
    let resolved = template.resolve(&[]);
    ReadPattern {
        s: resolved.s,
        p: Some(NamedNode::new_unchecked(predicate)),
        o: object,
        g: Some(GraphName::DefaultGraph),
        guards: resolved
            .guards
            .into_iter()
            .filter(|(position, _)| *position == Position::Subject)
            .collect(),
    }
}

/// A read of the current value of a single-valued property. A newer link with another value
/// changes the answer, so the object of the template narrows nothing.
fn current_values(template: &ReadTemplate, rules: &TypeRules, reads: &mut ReadSet) {
    let predicate = match &template.p {
        Slot::Is(Term::NamedNode(p)) => Some(p.as_str()),
        _ => None,
    };
    for rule in &rules.classes {
        let singles: Vec<&str> = rule
            .single
            .iter()
            .map(|s| s.predicate.as_str())
            .filter(|s| predicate.is_none_or(|p| p == *s))
            .collect();
        if singles.is_empty() {
            continue;
        }
        for single in singles {
            reads.insert(of_subject(template, single, None));
        }
        membership(template, rule, reads);
    }
}

/// The links the guards of a read set ask about, as this handle reads them.
impl Facts for SparqlStore {
    fn neighbours(
        &self,
        term: &Term,
        predicate: &NamedNode,
        outgoing: bool,
        graph: &GraphName,
    ) -> Option<Vec<Term>> {
        let (stores, graphs) = match graph {
            GraphName::DefaultGraph => (self.read_stores(), self.read_graphs()),
            GraphName::NamedNode(g) if g.as_str() == LOCAL_LINKS_GRAPH => (
                self.view_private().map(|p| p.store).into_iter().collect(),
                self.read_graphs(),
            ),
            GraphName::NamedNode(g) if g.as_str() == type_index::ALL_GRAPH => (
                self.read_stores(),
                vec![GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(
                    type_index::ALL_GRAPH,
                ))],
            ),
            _ => return None,
        };
        let subject: Option<NamedOrBlankNodeRef<'_>> = match term {
            Term::NamedNode(n) => Some(n.into()),
            Term::BlankNode(n) => Some(n.into()),
            _ => None,
        };
        let mut found = Vec::new();
        if outgoing && subject.is_none() {
            return Some(found);
        }
        for store in &stores {
            for graph in &graphs {
                let quads = if outgoing {
                    store.quads_for_pattern(subject, Some(predicate.into()), None, Some(*graph))
                } else {
                    store.quads_for_pattern(
                        None,
                        Some(predicate.into()),
                        Some(term.into()),
                        Some(*graph),
                    )
                };
                for quad in quads {
                    let quad = quad.ok()?;
                    found.push(if outgoing {
                        quad.object
                    } else {
                        quad.subject.into()
                    });
                    if found.len() > NEIGHBOUR_LIMIT {
                        return None;
                    }
                }
            }
        }
        Some(found)
    }
}

/// The default graph of a handle's dataset, or with `local` of its viewer's `Local` links, read
/// quad by quad.
impl SparqlStore {
    fn link_stores(&self, local: bool) -> Vec<Arc<Store>> {
        if local {
            self.view_private().map(|p| p.store).into_iter().collect()
        } else {
            self.read_stores()
        }
    }

    /// Every triple of the dataset, each once, from a snapshot of the stores taken now: the
    /// iterator reads them as they are asked for.
    pub(crate) fn dataset_triples(
        &self,
        local: bool,
    ) -> impl Iterator<Item = Result<Triple, Error>> + Send {
        let mut read: Vec<(Arc<Store>, GraphNameRef<'static>)> = Vec::new();
        let mut parts = Vec::new();
        for store in self.link_stores(local) {
            for graph in self.read_graphs() {
                let quads = store.quads_for_pattern(None, None, None, Some(graph));
                // A triple of a part read before this one is not given again.
                let before = read.clone();
                parts.push(quads.filter_map(move |quad| {
                    let triple = match quad {
                        Ok(quad) => Triple::from(quad),
                        Err(e) => return Some(Err(e.into())),
                    };
                    for (store, graph) in &before {
                        match store.contains(triple.as_ref().in_graph(*graph)) {
                            Ok(false) => {}
                            Ok(true) => return None,
                            Err(e) => return Some(Err(e.into())),
                        }
                    }
                    Some(Ok(triple))
                }));
                read.push((store.clone(), graph));
            }
        }
        parts.into_iter().flatten()
    }

    /// Whether the dataset holds `triple`.
    pub(crate) fn dataset_has(&self, local: bool, triple: &Triple) -> Result<bool, Error> {
        for store in self.link_stores(local) {
            for graph in self.read_graphs() {
                if store.contains(triple.as_ref().in_graph(graph))? {
                    return Ok(true);
                }
            }
        }
        Ok(false)
    }

    /// The triples of the dataset with `subject`.
    pub(crate) fn dataset_triples_of(
        &self,
        local: bool,
        subject: &NamedNode,
    ) -> Result<Vec<Triple>, Error> {
        let mut triples = Vec::new();
        for store in self.link_stores(local) {
            for graph in self.read_graphs() {
                for quad in store.quads_for_pattern(Some(subject.into()), None, None, Some(graph)) {
                    triples.push(Triple::from(quad?));
                }
            }
        }
        Ok(triples)
    }
}

#[cfg(test)]
mod tests;
