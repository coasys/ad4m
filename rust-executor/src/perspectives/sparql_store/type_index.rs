//! The type index: `rdf:type` as a derived, materialised view of structural membership.
//!
//! Membership stays what it is in `subject_classes_of`: a subject is an instance of a class
//! when it carries the class's flags and its required predicates. Several classes per subject
//! are allowed. This module only keeps the answer in the store, so a reader asks one triple
//! `?s rdf:type <Class>` and not a join over the shape.
//!
//! **Never written by apps.** The triples live in named graphs: [`ALL_GRAPH`] (the admitted
//! view) and the wide one. No link read, no export, no gossip and no link query reads a named
//! graph, so a derived triple is never signed or sent. The executor writes them, in the same
//! transaction as the link that changed them (a rebuild from the committed links excepted, see
//! below).
//!
//! **Evidence.** Only links that count (valid proof) give evidence. Each store has the graph for
//! the links it holds:
//! - The shared store holds `Shared` links only, so its graph is the classes of the shared
//!   evidence. Every reader sees it.
//! - A private store holds the `Local` links of one agent. For a subject it holds a flag or
//!   required-property link of, its graph is worked out from its links *and the shared ones*
//!   (`peer` below): a class whose properties are some `Shared` and some `Local` still classifies. Only that agent's reads
//!   include the private store, so the facts that rest on a `Local` link stay with its author.
//!   A write of the shared store works the subjects it touched out again in every private store.
//!
//! **Two views.** The admitted view ([`ALL_GRAPH`], `current::ALL_GRAPH`) counts the admitted
//! links. The wide view (`ad4m://internal/types` and `ad4m://internal/current`) counts the links
//! that are not admitted too, for a reader that asks for them. One `derive` works out both
//! views of a subject from one read of its evidence, for either kind of store.
//!
//! **Abstract classes** stay structural, with aliases. The caller resolves each abstract class
//! to the concrete classes that conform (`model_query::abstract_classes::resolve`). A subject
//! of one of those concrete classes also gets `rdf:type <Abstract>`. `rdfs:subClassOf`
//! statements are written for standard tools, and are not the source of membership.
//!
//! **Current values.** The same refresh writes the current value of each single-valued
//! property of a member ([`current`](super::current)).
//!
//! **When it changes.**
//! - A link is added or removed, or judged again: [`refresh`] recomputes the subjects of the
//!   links, in the same transaction. A link whose predicate no rule names costs nothing.
//! - A shape is added or changed: the perspective gives each store (the shared store and every
//!   private store) the new [`TypeRules`], and the store rebuilds only the classes the change
//!   names ([`rules_diff`], [`rebuild_classes`]): the changed classes' `rdf:type` rows, the
//!   abstracts that read them, and the current values of the single-valued properties they
//!   declare, in the admitted and the wide view. While it runs, only those classes are
//!   `types_dirty`, so a reader of another class keeps the index path and a reader of a
//!   changed one tests its links. Its chunks write straight into the derived graphs — one
//!   transaction per chunk of subjects — so a raw read of them can cross a partial set of
//!   the changed classes' rows, the same window the import rebuild gives. A private store
//!   works out every subject it holds again, the rows of the changed classes and no others.
//!   [`rebuild`] — every subject again, in one transaction — stays
//!   for the callers that write inside their own transaction.
//! - A bulk import: the store is `types_dirty` from before the load commits until the rebuild
//!   that follows it succeeds, so readers use structural membership. That rebuild is
//!   [`rebuild_committed`]: it reads the committed links and writes the derived quads in one
//!   small transaction per chunk of subjects, each chunk derived on one thread per core. In
//!   one transaction, the write batch would slow every read of the rebuild and its commit,
//!   both growing faster than the number of subjects. A private store rebuilds this way
//!   after its own import.
//! - The executor starts: the store holds no rules, so the perspective gives them when it
//!   opens a stored store (`initialize_from_db`), after the start-up sweep and migrations,
//!   which do not refresh the index themselves.

use super::current::{self, SingleProperty};
use super::{
    annotation_values, status_str, target_to_storage_term, QuadSource, ONT_STATUS, ONT_TIMESTAMP,
    RDF_REIFIES,
};
use crate::types::LinkStatus;
use anyhow::Error;
use oxigraph::model::*;
use oxigraph::store::{Store, Transaction};
use std::collections::{BTreeMap, BTreeSet, HashMap};

/// The classes of the subjects of a store.
pub const ALL_GRAPH: &str = "ad4m://derived/all";
pub const RDF_TYPE: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type";
pub const RDFS_SUBCLASS_OF: &str = "http://www.w3.org/2000/01/rdf-schema#subClassOf";

/// What a subject must carry to be an instance of `class`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ClassRule {
    pub class: String,
    /// `(predicate, target)` pairs: a flag matches one fixed pair.
    pub flags: Vec<(String, String)>,
    /// Predicates that must be present, with any target.
    pub required: Vec<String>,
    /// The single-valued properties: a member gets a current value for each.
    pub single: Vec<SingleProperty>,
}

/// The rules of one perspective: its concrete classes, and which concrete classes make a
/// subject a member of an abstract class.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct TypeRules {
    pub classes: Vec<ClassRule>,
    /// `(abstract class, concrete classes that conform to it)`.
    pub abstracts: Vec<(String, Vec<String>)>,
    /// Set only on a bare fixture store (`model_query::test_helpers::ensure_type_rules`), whose
    /// rules grow with each class it is queried for.
    #[cfg(test)]
    pub fixture: bool,
}

impl TypeRules {
    /// Every predicate a rule reads.
    fn predicates(&self) -> BTreeSet<&str> {
        let mut out = BTreeSet::new();
        for rule in &self.classes {
            out.extend(rule.flags.iter().map(|(p, _)| p.as_str()));
            out.extend(rule.required.iter().map(String::as_str));
        }
        out
    }

    /// Whether a link with `predicate` can change a subject's classes or current values.
    pub fn reads(&self, predicate: &str) -> bool {
        self.classes.iter().any(|rule| {
            rule.required.iter().any(|p| p == predicate)
                || rule.flags.iter().any(|(p, _)| p == predicate)
                || rule.single.iter().any(|s| s.predicate == predicate)
        })
    }

    /// The single-valued properties of the classes in `types`. A predicate that one of the
    /// classes declares `local` is local.
    fn singles(&self, types: &BTreeSet<String>) -> Vec<SingleProperty> {
        let mut out: BTreeMap<&str, bool> = BTreeMap::new();
        for rule in self.classes.iter().filter(|r| types.contains(&r.class)) {
            for property in &rule.single {
                *out.entry(property.predicate.as_str()).or_default() |= property.local;
            }
        }
        out.into_iter()
            .map(|(predicate, local)| SingleProperty {
                predicate: predicate.to_string(),
                local,
            })
            .collect()
    }

    /// The classes a subject with `facts` is an instance of, abstract ones included.
    fn classify(&self, facts: &HashMap<String, Vec<Term>>) -> BTreeSet<String> {
        let mut types = BTreeSet::new();
        for rule in &self.classes {
            if rule_matches(rule, facts) {
                types.insert(rule.class.clone());
            }
        }
        for (abstract_class, concrete) in &self.abstracts {
            if concrete.iter().any(|c| types.contains(c)) {
                types.insert(abstract_class.clone());
            }
        }
        types
    }

    /// The rule of `class`, when the set holds one.
    pub fn rule(&self, class: &str) -> Option<&ClassRule> {
        self.classes.iter().find(|rule| rule.class == class)
    }

    /// The concrete classes `abstract_class` reads, when the set holds the list.
    pub fn resolution(&self, abstract_class: &str) -> Option<&[String]> {
        self.abstracts
            .iter()
            .find(|(name, _)| name == abstract_class)
            .map(|(_, concrete)| concrete.as_slice())
    }
}

/// Whether a subject carrying `facts` is an instance of `rule`'s class.
fn rule_matches(rule: &ClassRule, facts: &HashMap<String, Vec<Term>>) -> bool {
    if rule.flags.is_empty() && rule.required.is_empty() {
        return false;
    }
    let flags = rule.flags.iter().all(|(p, v)| {
        let want = target_to_storage_term(v);
        facts.get(p).is_some_and(|have| have.contains(&want))
    });
    let required = rule
        .required
        .iter()
        .all(|p| facts.get(p).is_some_and(|have| !have.is_empty()));
    flags && required
}

/// One counting reifier of a subject and a predicate.
pub(super) struct Evidence {
    pub(super) target: Term,
    pub(super) timestamp: String,
    /// The link is `Local`: it sits in a private store.
    pub(super) local: bool,
    /// The link is admitted. The wide view counts the links that are not admitted too.
    pub(super) admitted: bool,
}

pub(super) const WIDE_TYPES: &str = "ad4m://internal/types";
pub(super) const WIDE_CURRENT: &str = "ad4m://internal/current";
/// The graphs of the classes and of the current values of a view: the admitted one (what a
/// reader sees by default) or the wide one (every counting link, admitted or not).
fn outputs(wide: bool) -> (&'static str, &'static str) {
    if wide {
        (WIDE_TYPES, WIDE_CURRENT)
    } else {
        (ALL_GRAPH, current::ALL_GRAPH)
    }
}

/// The counting reifiers of `subject` and `predicate` in `reader`, and in `peer` when the store
/// is a private store reading the shared links of the subject too. Both link graphs are read,
/// and each piece of evidence says whether it is admitted, so one read serves both views.
fn evidence<R: QuadSource + ?Sized>(
    reader: &R,
    peer: Option<&Store>,
    subject: &NamedNode,
    predicate: &str,
) -> Result<Vec<Evidence>, Error> {
    let mut out = Vec::new();
    evidence_in(reader, subject, predicate, &mut out)?;
    if let Some(peer) = peer {
        evidence_in(peer, subject, predicate, &mut out)?;
    }
    Ok(out)
}

fn evidence_in<Q: QuadSource + ?Sized>(
    src: &Q,
    subject: &NamedNode,
    predicate: &str,
    out: &mut Vec<Evidence>,
) -> Result<(), Error> {
    let p = NamedNode::new_unchecked(predicate);
    // The admitted graph comes first.
    for (index, g) in super::link_graphs().into_iter().enumerate() {
        for quad in src.find(
            Some(subject.as_ref().into()),
            Some(p.as_ref()),
            None,
            Some(g),
        ) {
            let target = quad?.object;
            let triple = Triple::new(subject.clone(), p.clone(), target.clone());
            for reifier in src.find(
                None,
                Some(NamedNodeRef::new_unchecked(RDF_REIFIES)),
                Some(Term::Triple(Box::new(triple)).as_ref()),
                Some(g),
            ) {
                let NamedOrBlankNode::NamedNode(reifier) = reifier?.subject else {
                    continue;
                };
                let status = annotation_values(src, &reifier, ONT_STATUS)?;
                out.push(Evidence {
                    target: target.clone(),
                    timestamp: annotation_values(src, &reifier, ONT_TIMESTAMP)?
                        .into_iter()
                        .max()
                        .unwrap_or_default(),
                    local: status.iter().any(|v| v == status_str(&LinkStatus::Local)),
                    admitted: index == 0,
                });
            }
        }
    }
    Ok(())
}

/// The counting evidence of one subject, by predicate.
type EvidenceOf = HashMap<String, Vec<Evidence>>;

/// The counting evidence of `subject` on the predicates the rules read.
fn evidence_of<R: QuadSource + ?Sized>(
    reader: &R,
    peer: Option<&Store>,
    rules: &TypeRules,
    subject: &NamedNode,
) -> Result<EvidenceOf, Error> {
    let mut out = EvidenceOf::new();
    for predicate in rules.predicates() {
        out.insert(
            predicate.to_string(),
            evidence(reader, peer, subject, predicate)?,
        );
    }
    Ok(out)
}

/// The facts of a subject on the predicates the rules read: for each predicate the targets of
/// its counting links, the admitted ones or (`wide`) all.
fn facts(evidence: &EvidenceOf, wide: bool) -> HashMap<String, Vec<Term>> {
    evidence
        .iter()
        .map(|(predicate, links)| {
            let targets = links
                .iter()
                .filter(|link| wide || link.admitted)
                .map(|link| link.target.clone())
                .collect();
            (predicate.clone(), targets)
        })
        .collect()
}

fn graph(name: &str) -> GraphNameRef<'_> {
    GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(name))
}

/// What a private store holds of `subject` in a view: whether it holds a link with a predicate
/// the rules read, and whether such a link is a flag or a required property of a class.
fn held_by<R: QuadSource + ?Sized>(
    reader: &R,
    rules: &TypeRules,
    subject: &NamedNode,
    wide: bool,
) -> Result<(bool, bool), Error> {
    let membership = rules.predicates();
    let mut read = false;
    for g in super::link_graphs()
        .into_iter()
        .take(if wide { 2 } else { 1 })
    {
        for quad in reader.find(Some(subject.as_ref().into()), None, None, Some(g)) {
            let predicate = quad?.predicate;
            if membership.contains(predicate.as_str()) {
                return Ok((true, true));
            }
            read |= rules.reads(predicate.as_str());
        }
    }
    Ok((read, false))
}

/// The quads `subject` derives to in the four derived graphs, from what `reader` holds (and
/// `peer`, the shared store, when `reader` is a private store). It reads the links only: the
/// derived graphs are not an input. A private store keeps current values only for a subject it
/// holds a link of with a predicate the rules read, and classes only when such a link is a flag
/// or a required property: a `linkStatus: local` read selects a subject through such a link
/// alone.
fn derive<R: QuadSource + ?Sized>(
    reader: &R,
    peer: Option<&Store>,
    rules: &TypeRules,
    subject: &NamedNode,
    out: &mut Vec<Quad>,
) -> Result<(), Error> {
    // The views that hold something of the subject, and whether each keeps its classes.
    let mut views = Vec::with_capacity(2);
    for wide in [false, true] {
        let (read, keeps_classes) = match peer {
            None => (true, true),
            Some(_) => held_by(reader, rules, subject, wide)?,
        };
        if read {
            views.push((wide, keeps_classes));
        }
    }
    if views.is_empty() {
        return Ok(());
    }
    let mut held = evidence_of(reader, peer, rules, subject)?;
    for (wide, keeps_classes) in views {
        let (members, values) = outputs(wide);
        let types = rules.classify(&facts(&held, wide));
        if keeps_classes {
            for class in &types {
                out.push(Quad::new(
                    subject.clone(),
                    NamedNode::new_unchecked(RDF_TYPE),
                    NamedNode::new_unchecked(class),
                    NamedNode::new_unchecked(members),
                ));
            }
        }
        for property in rules.singles(&types) {
            // A single-valued property no rule requires is not in `held` yet.
            if !held.contains_key(&property.predicate) {
                let found = evidence(reader, peer, subject, &property.predicate)?;
                held.insert(property.predicate.clone(), found);
            }
            let links = held[&property.predicate]
                .iter()
                .filter(|link| wide || link.admitted);
            out.extend(current::value(values, subject, &property, links));
        }
    }
    Ok(())
}

/// Compute the classes and the current values of `subject` again and write them in the
/// derived graphs, reading its own transaction (and `peer`, the shared store, for a private
/// store).
fn refresh_one(
    tx: &mut Transaction<'_>,
    peer: Option<&Store>,
    rules: &TypeRules,
    subject: &NamedNode,
) -> Result<(), Error> {
    let mut derived = Vec::new();
    derive(&*tx, peer, rules, subject, &mut derived)?;
    let rdf_type = NamedNodeRef::new_unchecked(RDF_TYPE);
    for (name, predicate) in [
        (ALL_GRAPH, Some(rdf_type)),
        (WIDE_TYPES, Some(rdf_type)),
        (current::ALL_GRAPH, None),
        (WIDE_CURRENT, None),
    ] {
        let stale: Vec<Quad> = tx
            .quads_for_pattern(
                Some(subject.as_ref().into()),
                predicate,
                None,
                Some(graph(name)),
            )
            .collect::<Result<_, _>>()?;
        for quad in &stale {
            tx.remove(quad);
        }
    }
    for quad in &derived {
        tx.insert(quad);
    }
    Ok(())
}

/// Recompute the classes of the sources of the changed links. Call it before the commit of the
/// transaction that wrote or removed them. `changed` gives `(source, predicate)`. `peer` is the
/// shared store when `tx` is a transaction of a private store.
pub fn refresh<'a>(
    tx: &mut Transaction<'_>,
    peer: Option<&Store>,
    rules: &TypeRules,
    changed: impl IntoIterator<Item = (&'a str, &'a str)>,
) -> Result<(), Error> {
    let subjects: BTreeSet<&str> = changed
        .into_iter()
        .filter(|(_, predicate)| rules.reads(predicate))
        .map(|(source, _)| source)
        .collect();
    // `new_unchecked` as the store writes links: a legacy-spelled id (`literal://string:x`)
    // does not parse as an IRI and is a subject all the same.
    for source in subjects {
        refresh_one(tx, peer, rules, &NamedNode::new_unchecked(source))?;
    }
    Ok(())
}

/// The four derived graphs: admitted and wide, types and current values.
pub const DERIVED_GRAPHS: [&str; 4] = [ALL_GRAPH, WIDE_TYPES, current::ALL_GRAPH, WIDE_CURRENT];

/// How many subjects a rebuild derives before it hands their quads on.
const REBUILD_CHUNK: usize = 16384;

// When set, `rebuild_classes` fails after its chunk writes: for tests of the
// pending-diff carry in `SparqlStore::install_rules_locked`.
#[cfg(test)]
thread_local! {
    pub(crate) static FAIL_TYPE_REBUILD: std::cell::Cell<bool> =
        const { std::cell::Cell::new(false) };
}

#[cfg(test)]
thread_local! {
    /// A test's smaller [`REBUILD_CHUNK`], so a chunk boundary lands inside a
    /// handful of subjects. `None` keeps the real size.
    pub(crate) static REBUILD_CHUNK_OVERRIDE: std::cell::Cell<Option<usize>> =
        const { std::cell::Cell::new(None) };
    /// Fires in [`rebuild_classes`] after each chunk's transaction commits —
    /// between two chunks of a rebuild in flight. `Err` aborts the rebuild
    /// there: the committed chunks stay, and the caller keeps its dirt and
    /// pending diff.
    pub(crate) static BETWEEN_CHUNKS: std::cell::RefCell<
        Option<Box<dyn FnMut(&Store) -> Result<(), Error>>>,
    > = const { std::cell::RefCell::new(None) };
}

// Fires in `rebuild_committed` after the derived graphs are
// cleared, before the first chunk write: a test sees the empty window a
// reader can cross while the rebuild holds the writer lock.
#[cfg(test)]
type StoreMark = Option<Box<dyn Fn(&Store)>>;
#[cfg(test)]
thread_local! {
    pub(crate) static TYPE_COMMITTED_CLEARED: std::cell::RefCell<StoreMark> =
        const { std::cell::RefCell::new(None) };
}

// When set, `rebuild_committed` fails right after clearing the graphs: a
// test of the chunked rebuild's failure case.
#[cfg(test)]
thread_local! {
    pub(crate) static FAIL_COMMITTED_REBUILD: std::cell::Cell<bool> =
        const { std::cell::Cell::new(false) };
}

// Counts the current-value rows [`derive_partial`]'s stored-value scans
// iterate: a test proves they stay inside the visited subjects when a changed
// class's single-valued predicate is another's too. An atomic, not a cell: the
// scans run on the chunk's derive threads.
#[cfg(test)]
pub(crate) static CURRENT_ROWS_SCANNED: std::sync::atomic::AtomicUsize =
    std::sync::atomic::AtomicUsize::new(0);

/// The link a member of `rule` carries, chosen to list its candidates: the first flag's
/// `(predicate, target)` pair — a member carries every flag, so the first alone selects a
/// superset of the members — else the first required predicate's mere presence. `None` when
/// the rule pins nothing: it matches no subject, so it has no members to find.
fn selector(rule: &ClassRule) -> Option<(NamedNode, Option<Term>)> {
    if let Some((p, v)) = rule.flags.first() {
        Some((
            NamedNode::new_unchecked(p.clone()),
            Some(target_to_storage_term(v)),
        ))
    } else {
        rule.required
            .first()
            .map(|p| (NamedNode::new_unchecked(p.clone()), None))
    }
}

/// The subjects carrying `rule`'s selector, in either link graph: its candidate members.
fn candidates_of<R: QuadSource + ?Sized>(
    reader: &R,
    rule: &ClassRule,
) -> Result<Vec<NamedNode>, Error> {
    let Some((predicate, target)) = selector(rule) else {
        return Ok(Vec::new());
    };
    let mut subjects = Vec::new();
    for g in super::link_graphs() {
        for quad in reader.find(
            None,
            Some(predicate.as_ref()),
            target.as_ref().map(|t| t.as_ref()),
            Some(g),
        ) {
            if let NamedOrBlankNode::NamedNode(s) = quad?.subject {
                subjects.push(s);
            }
        }
    }
    Ok(subjects)
}

/// The subjects a rebuild computes, from both link graphs (the wide view reads both, and the
/// admitted view is a part of it). A subject of a class carries every predicate of the class,
/// so on the shared store one predicate per class finds all candidates. A private store has
/// links of a subject that carries only some of them, so it looks at every predicate a rule
/// reads, single-valued properties included.
fn candidates<R: QuadSource + ?Sized>(
    reader: &R,
    private: bool,
    rules: &TypeRules,
) -> Result<Vec<NamedNode>, Error> {
    // Classes often share their first predicate: scan each one once.
    let mut predicates: BTreeSet<&str> = BTreeSet::new();
    if private {
        predicates.extend(rules.predicates());
        predicates.extend(
            rules
                .classes
                .iter()
                .flat_map(|rule| rule.single.iter().map(|s| s.predicate.as_str())),
        );
    } else {
        predicates.extend(rules.classes.iter().filter_map(|rule| {
            rule.flags
                .first()
                .map(|(p, _)| p.as_str())
                .or_else(|| rule.required.first().map(String::as_str))
        }));
    }
    let mut subjects: BTreeSet<NamedNode> = BTreeSet::new();
    for p in predicates.into_iter().map(NamedNode::new_unchecked) {
        for g in super::link_graphs() {
            for quad in reader.find(None, Some(p.as_ref()), None, Some(g)) {
                if let NamedOrBlankNode::NamedNode(s) = quad?.subject {
                    subjects.insert(s);
                }
            }
        }
    }
    Ok(subjects.into_iter().collect())
}

/// The quads of `subjects`, and how many of them are `rdf:type` triples of the admitted graph.
fn derive_chunk<R: QuadSource + ?Sized>(
    reader: &R,
    peer: Option<&Store>,
    rules: &TypeRules,
    subjects: &[NamedNode],
) -> Result<(Vec<Quad>, usize), Error> {
    let mut quads = Vec::new();
    for subject in subjects {
        derive(reader, peer, rules, subject, &mut quads)?;
    }
    let held = quads
        .iter()
        .filter(|q| {
            q.predicate.as_str() == RDF_TYPE
                && q.graph_name == GraphName::NamedNode(NamedNode::new_unchecked(ALL_GRAPH))
        })
        .count();
    Ok((quads, held))
}

/// The `rdfs:subClassOf` statements of the abstract classes, in both type graphs. The shared
/// store writes them alone: an overlay gives them to every caller.
fn abstract_quads(rules: &TypeRules) -> Vec<Quad> {
    let mut out = Vec::new();
    for (abstract_class, concrete) in &rules.abstracts {
        let Ok(a) = NamedNode::new(abstract_class) else {
            continue;
        };
        for class in concrete {
            let Ok(c) = NamedNode::new(class) else {
                continue;
            };
            for name in [ALL_GRAPH, WIDE_TYPES] {
                out.push(Quad::new(
                    c.clone(),
                    NamedNode::new_unchecked(RDFS_SUBCLASS_OF),
                    a.clone(),
                    NamedNode::new_unchecked(name),
                ));
            }
        }
    }
    out
}

/// Throw the derived graphs away and compute every subject again with `rules`, reading and
/// writing `tx`, so readers see the old graphs until it commits. The `rdfs:subClassOf`
/// statements of the abstract classes are written by the shared store only (`peer` is `None`).
/// Returns how many `rdf:type` triples the admitted graph holds.
pub fn rebuild(
    tx: &mut Transaction<'_>,
    peer: Option<&Store>,
    rules: &TypeRules,
) -> Result<usize, Error> {
    for name in DERIVED_GRAPHS {
        let old: Vec<Quad> = tx
            .quads_for_pattern(None, None, None, Some(graph(name)))
            .collect::<Result<_, _>>()?;
        for quad in &old {
            tx.remove(quad);
        }
    }
    let mut held = 0;
    for chunk in candidates(&*tx, peer.is_some(), rules)?.chunks(REBUILD_CHUNK) {
        let (quads, count) = derive_chunk(&*tx, peer, rules, chunk)?;
        held += count;
        for quad in &quads {
            tx.insert(quad);
        }
    }
    if peer.is_none() {
        for quad in &abstract_quads(rules) {
            tx.insert(quad);
        }
    }
    Ok(held)
}

/// [`rebuild`] for links the store already committed, the case after a bulk import. The links
/// are read from the store, so no read merges with a write batch. The derived quads go in one
/// small transaction per chunk of subjects, so no transaction and no commit grows with the
/// number of subjects. Each chunk is derived on one thread per core. The graphs are cleared
/// first, so **readers see no full index until the last chunk commits**: the caller holds the
/// writer lock and has the store `types_dirty` (after a bulk import), which sends readers to
/// the structural membership meanwhile.
/// `store` is the shared store, or a private store with the shared store as `peer`.
pub fn rebuild_committed(
    store: &Store,
    peer: Option<&Store>,
    rules: &TypeRules,
) -> Result<usize, Error> {
    for name in DERIVED_GRAPHS {
        store.clear_graph(graph(name))?;
    }
    #[cfg(test)]
    TYPE_COMMITTED_CLEARED.with(|mark| {
        if let Some(observe) = mark.borrow_mut().take() {
            observe(store);
        }
    });
    #[cfg(test)]
    if FAIL_COMMITTED_REBUILD.with(|fail| fail.replace(false)) {
        return Err(Error::msg("type index: injected committed rebuild failure"));
    }
    let mut held = 0;
    let cands = candidates(store, peer.is_some(), rules)?;
    for chunk in cands.chunks(REBUILD_CHUNK) {
        let (quads, count) = derive_parallel(store, peer, rules, chunk)?;
        held += count;
        // One transaction for the chunk: its size is bounded by the chunk, not by the store.
        let mut tx = store.start_transaction()?;
        for quad in &quads {
            tx.insert(quad);
        }
        tx.commit()?;
    }
    if peer.is_none() {
        let mut tx = store.start_transaction()?;
        for quad in &abstract_quads(rules) {
            tx.insert(quad);
        }
        tx.commit()?;
    }
    Ok(held)
}

/// [`derive_chunk`] for `subjects`, split into one share for each core. The reads of a subject
/// do not depend on another's.
fn derive_parallel(
    store: &Store,
    peer: Option<&Store>,
    rules: &TypeRules,
    subjects: &[NamedNode],
) -> Result<(Vec<Quad>, usize), Error> {
    // The wasm32 build has no threads.
    #[cfg(target_arch = "wasm32")]
    let parts = vec![derive_chunk(store, peer, rules, subjects)];
    #[cfg(not(target_arch = "wasm32"))]
    let parts: Vec<Result<(Vec<Quad>, usize), Error>> = {
        let threads = std::thread::available_parallelism().map_or(1, |n| n.get());
        let share = subjects.len().div_ceil(threads).max(1);
        std::thread::scope(|scope| {
            let handles: Vec<_> = subjects
                .chunks(share)
                .map(|part| scope.spawn(move || derive_chunk(store, peer, rules, part)))
                .collect();
            handles
                .into_iter()
                .map(|handle| {
                    handle.join().unwrap_or_else(|_| {
                        Err(anyhow::anyhow!("type index rebuild: a worker panicked"))
                    })
                })
                .collect()
        })
    };
    let mut quads = Vec::new();
    let mut held = 0;
    for part in parts {
        let (mut part_quads, count) = part?;
        held += count;
        quads.append(&mut part_quads);
    }
    Ok((quads, held))
}

/// The classes and abstracts whose index rows a rule change can move: the names `old` and
/// `rules` do not carry with the same value — a class added, dropped or re-shaped, an
/// abstract whose resolution list changed.
#[derive(Debug, Default)]
pub struct RulesDiff {
    pub classes: BTreeSet<String>,
    pub abstracts: BTreeSet<String>,
}

impl RulesDiff {
    /// No class and no abstract named.
    pub fn is_empty(&self) -> bool {
        self.classes.is_empty() && self.abstracts.is_empty()
    }

    /// The abstracts whose `?s rdf:type` rows a rebuild of this diff can move: the ones it
    /// names, plus every abstract that reads a class it names — their rows follow their
    /// members'.
    pub fn touched_abstracts(&self, old: &TypeRules, rules: &TypeRules) -> BTreeSet<String> {
        let mut abstracts = self.abstracts.clone();
        for (name, classes) in old.abstracts.iter().chain(rules.abstracts.iter()) {
            if classes.iter().any(|c| self.classes.contains(c)) {
                abstracts.insert(name.clone());
            }
        }
        abstracts
    }
}

/// What the shape write that produced `rules` changed, against `old`, the rules the index
/// was built under.
pub fn rules_diff(old: &TypeRules, rules: &TypeRules) -> RulesDiff {
    let classes = old
        .classes
        .iter()
        .chain(rules.classes.iter())
        .map(|rule| rule.class.clone())
        .filter(|class| {
            // The test fixture's evidence flag decides membership for every class.
            #[cfg(test)]
            if old.fixture != rules.fixture {
                return true;
            }
            old.rule(class) != rules.rule(class)
        })
        .collect();
    let abstracts = old
        .abstracts
        .iter()
        .chain(rules.abstracts.iter())
        .map(|(name, _)| name.clone())
        .filter(|name| old.resolution(name) != rules.resolution(name))
        .collect();
    RulesDiff { classes, abstracts }
}

/// What a partial rebuild needs once, not per subject.
struct Partial<'a> {
    /// The rules the rebuild installs: its rules and resolutions are the wanted end state.
    rules: &'a TypeRules,
    /// The concrete classes whose rule moved — `diff.classes`.
    changed: &'a BTreeSet<String>,
    /// Concrete class names that keep a rule in `old` or `rules`, minus the changed ones: a
    /// stored `rdf:type` row naming one is a membership the rebuild trusts and keeps.
    kept: BTreeSet<String>,
    /// Abstract classes whose `?s rdf:type` rows can move: the changed ones plus every
    /// abstract that reads a changed class.
    abstracts: BTreeSet<String>,
    /// Single-valued properties a changed class declares, either side: a current-value row
    /// in another predicate cannot change, so it is neither read nor written.
    affected: BTreeSet<String>,
    /// The evidence predicates of the changed classes' new rules.
    predicates: BTreeSet<String>,
}

/// The subjects a partial rebuild must visit: the candidates of each changed class's new
/// rule (a new member it does not know yet), the stored members of each changed class (an
/// old member that may lose it), and the stored members of every class a touched abstract
/// reads (its `?s rdf:type <abstract>` row may join or leave).
fn partial_candidates(
    store: &Store,
    peer: Option<&Store>,
    old: &TypeRules,
    rules: &TypeRules,
    diff: &RulesDiff,
    abstracts: &BTreeSet<String>,
) -> Result<Vec<NamedNode>, Error> {
    fn members_of(
        store: &Store,
        class: &str,
        subjects: &mut BTreeSet<NamedNode>,
    ) -> Result<(), Error> {
        for name in [ALL_GRAPH, WIDE_TYPES] {
            for quad in store.quads_for_pattern(
                None,
                Some(NamedNodeRef::new_unchecked(RDF_TYPE)),
                Some(NamedNodeRef::new_unchecked(class).into()),
                Some(graph(name)),
            ) {
                if let NamedOrBlankNode::NamedNode(s) = quad?.subject {
                    subjects.insert(s);
                }
            }
        }
        Ok(())
    }
    let mut subjects: BTreeSet<NamedNode> = BTreeSet::new();
    if peer.is_some() {
        // A private store holds few subjects, and what it derives for a subject depends on
        // the shared links too: it works every subject it holds a link of again, under the
        // old rules (rows the new rules drop) and the new ones (rows they add).
        subjects.extend(candidates(store, true, old)?);
        subjects.extend(candidates(store, true, rules)?);
        return Ok(subjects.into_iter().collect());
    }
    for class in &diff.classes {
        if let Some(rule) = rules.rule(class) {
            for s in candidates_of(store, rule)? {
                subjects.insert(s);
            }
        }
        members_of(store, class, &mut subjects)?;
    }
    for abstract_class in abstracts {
        for class in old
            .resolution(abstract_class)
            .into_iter()
            .chain(rules.resolution(abstract_class))
            .flatten()
        {
            members_of(store, class, &mut subjects)?;
        }
    }
    Ok(subjects.into_iter().collect())
}

/// The rows `subject` loses and gains under `rules`, limited to what `ctx` says can change.
/// Rows no diff could move — an unchanged class, an untouched abstract, a current value of
/// an unaffected predicate — are neither read nor written; the stored `rdf:type` rows of
/// kept classes are trusted as the index last computed them.
fn derive_partial(
    store: &Store,
    ctx: &Partial<'_>,
    subject: &NamedNode,
    removes: &mut Vec<Quad>,
    inserts: &mut Vec<Quad>,
) -> Result<(), Error> {
    let mut held: EvidenceOf = EvidenceOf::new();
    for predicate in &ctx.predicates {
        let found = evidence(store, None, subject, predicate)?;
        if !found.is_empty() {
            held.insert(predicate.clone(), found);
        }
    }
    for wide in [false, true] {
        let (types_graph, values_graph) = outputs(wide);
        // The stored types name the subject's classes as the index last computed them:
        // classes the diff does not name are trusted as they are, the changed ones are
        // tested again under the new rules.
        let mut stored: BTreeSet<String> = BTreeSet::new();
        for quad in store.quads_for_pattern(
            Some(subject.as_ref().into()),
            Some(NamedNodeRef::new_unchecked(RDF_TYPE)),
            None,
            Some(graph(types_graph)),
        ) {
            if let Term::NamedNode(t) = quad?.object {
                stored.insert(t.into_string());
            }
        }
        let facts = facts(&held, wide);
        let mut concrete: BTreeSet<String> = stored.intersection(&ctx.kept).cloned().collect();
        for class in ctx.changed {
            if ctx
                .rules
                .rule(class)
                .is_some_and(|rule| rule_matches(rule, &facts))
            {
                concrete.insert(class.clone());
            }
        }
        // Wanted rows among the ones the diff can move: the changed classes the subject
        // belongs to, and the touched abstracts a remaining concrete type feeds.
        let mut wanted: BTreeSet<String> = ctx
            .abstracts
            .iter()
            .filter(|a| {
                ctx.rules
                    .resolution(a)
                    .is_some_and(|classes| classes.iter().any(|c| concrete.contains(c)))
            })
            .cloned()
            .collect();
        wanted.extend(concrete.intersection(ctx.changed).cloned());
        for class in &stored {
            if (ctx.changed.contains(class) || ctx.abstracts.contains(class))
                && !wanted.contains(class)
            {
                removes.push(Quad::new(
                    subject.clone(),
                    NamedNode::new_unchecked(RDF_TYPE),
                    NamedNode::new_unchecked(class),
                    NamedNode::new_unchecked(types_graph),
                ));
            }
        }
        for class in &wanted {
            if !stored.contains(class) {
                inserts.push(Quad::new(
                    subject.clone(),
                    NamedNode::new_unchecked(RDF_TYPE),
                    NamedNode::new_unchecked(class),
                    NamedNode::new_unchecked(types_graph),
                ));
            }
        }
        // Current values: only the predicates a changed class declares on either side can
        // move, and only when a still-held type declares them.
        let held_values: Vec<Quad> = store
            .quads_for_pattern(
                Some(subject.as_ref().into()),
                None,
                None,
                Some(graph(values_graph)),
            )
            .inspect(|_| {
                #[cfg(test)]
                CURRENT_ROWS_SCANNED.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            })
            .collect::<Result<_, _>>()?;
        for quad in held_values
            .into_iter()
            .filter(|quad| ctx.affected.contains(quad.predicate.as_str()))
        {
            removes.push(quad);
        }
        let singles = ctx.rules.singles(&concrete);
        for predicate in &ctx.affected {
            let Some(property) = singles.iter().find(|p| &p.predicate == predicate) else {
                continue;
            };
            if !held.contains_key(predicate) {
                let found = evidence(store, None, subject, predicate)?;
                held.insert(predicate.clone(), found);
            }
            inserts.extend(current::value(
                values_graph,
                subject,
                property,
                held[predicate].iter().filter(|link| wide || link.admitted),
            ));
        }
    }
    Ok(())
}

/// The rows a private store has to change for `subject`: what [`derive`] gives against what the
/// store holds of the subject in the four derived graphs. A private store holds few subjects,
/// so it works the whole subject out again; its rows then equal those of a full rebuild.
fn derive_replace(
    store: &Store,
    peer: &Store,
    rules: &TypeRules,
    subject: &NamedNode,
    removes: &mut Vec<Quad>,
    inserts: &mut Vec<Quad>,
) -> Result<(), Error> {
    let mut wanted = Vec::new();
    derive(store, Some(peer), rules, subject, &mut wanted)?;
    let mut stored: Vec<Quad> = Vec::new();
    for name in DERIVED_GRAPHS {
        for quad in
            store.quads_for_pattern(Some(subject.as_ref().into()), None, None, Some(graph(name)))
        {
            stored.push(quad?);
        }
    }
    removes.extend(stored.iter().filter(|q| !wanted.contains(q)).cloned());
    inserts.extend(wanted.into_iter().filter(|q| !stored.contains(q)));
    Ok(())
}

/// [`rebuild_committed`] for a shape write, which moves only the rows the rules diff names:
/// [`rebuild`] and [`rebuild_committed`] clear the derived graphs and compute every subject
/// again — the answer to "everything may have changed" that a bulk import is — while here the
/// diff says exactly which classes' membership moved, so the other classes' rows stay and,
/// just as important, stay *readable*: the caller holds the writer lock and marks only the
/// diff's classes dirty, so a query on an unchanged class keeps the index path while the
/// changed ones' reads test the links.
///
/// Chunked like `rebuild_committed`: candidate subjects are derived in parallel and written
/// in one small transaction per chunk. A raw read of the derived graphs — a `querySparql`
/// that names them — can cross a partial set of the changed classes' rows, the same window
/// the import rebuild gives; the dirt keeps a model query or `subjectClassesOf` on those
/// classes on the links meanwhile. The changed abstracts' `rdfs:subClassOf` rows are
/// rewritten whole — few, and not per-subject rows — in the first chunk's transaction, so
/// a rebuild of at most [`REBUILD_CHUNK`] subjects is one transaction.
///
/// A failure between chunk commits leaves the changed classes' rows mixed: the subjects of
/// the committed chunks hold the new rows, the rest still hold the old ones. The caller keeps
/// those classes dirty and their diff pending, so the next install retries their rebuild
/// before the index is trusted again.
pub fn rebuild_classes(
    store: &Store,
    peer: Option<&Store>,
    old: &TypeRules,
    rules: &TypeRules,
    diff: &RulesDiff,
) -> Result<usize, Error> {
    // The abstracts the diff reaches: the ones it names, and every abstract reading a
    // changed class — their `?s rdf:type` rows may follow their members'.
    let abstracts: BTreeSet<String> = diff.touched_abstracts(old, rules);

    let mut kept: BTreeSet<String> = old
        .classes
        .iter()
        .chain(rules.classes.iter())
        .map(|rule| rule.class.clone())
        .collect();
    kept.retain(|class| !diff.classes.contains(class));
    let mut affected = BTreeSet::new();
    let mut predicates = BTreeSet::new();
    for class in &diff.classes {
        for rule in [old.rule(class), rules.rule(class)].into_iter().flatten() {
            affected.extend(rule.single.iter().map(|s| s.predicate.clone()));
        }
        if let Some(rule) = rules.rule(class) {
            predicates.extend(rule.flags.iter().map(|(p, _)| p.clone()));
            predicates.extend(rule.required.iter().cloned());
        }
    }
    let ctx = Partial {
        rules,
        changed: &diff.classes,
        kept,
        abstracts,
        affected,
        predicates,
    };
    let subjects = partial_candidates(store, peer, old, rules, diff, &ctx.abstracts)?;
    #[cfg(test)]
    let chunk_size = REBUILD_CHUNK_OVERRIDE
        .with(|o| o.get())
        .unwrap_or(REBUILD_CHUNK);
    #[cfg(not(test))]
    let chunk_size = REBUILD_CHUNK;
    let mut held = 0;
    let mut first = true;
    for chunk in subjects.chunks(chunk_size) {
        #[cfg(not(target_arch = "wasm32"))]
        let parts: Vec<_> = {
            let ctx = &ctx;
            let cores = std::thread::available_parallelism().map_or(1, |n| n.get());
            std::thread::scope(|scope| {
                let shares: Vec<_> = chunk
                    .chunks(chunk.len().div_ceil(cores))
                    .map(|share| {
                        scope.spawn(move || {
                            let (mut removes, mut inserts) = (Vec::new(), Vec::new());
                            for subject in share {
                                derive_scoped(
                                    store,
                                    peer,
                                    ctx,
                                    subject,
                                    &mut removes,
                                    &mut inserts,
                                )?;
                            }
                            Ok::<_, Error>((removes, inserts))
                        })
                    })
                    .collect();
                shares
                    .into_iter()
                    .map(|share| share.join().expect("type index: a derive thread panicked"))
                    .collect()
            })
        };
        #[cfg(target_arch = "wasm32")]
        let parts = vec![{
            let (mut removes, mut inserts) = (Vec::new(), Vec::new());
            for subject in chunk {
                derive_scoped(store, peer, &ctx, subject, &mut removes, &mut inserts)?;
            }
            Ok::<_, Error>((removes, inserts))
        }];
        let mut tx = store.start_transaction()?;
        if first {
            first = false;
            if peer.is_none() {
                rewrite_abstract_rows(&mut tx, rules, diff)?;
            }
        }
        for part in parts {
            let (removes, inserts) = part?;
            for quad in &removes {
                tx.remove(quad);
            }
            for quad in &inserts {
                tx.insert(quad);
            }
            held += inserts
                .iter()
                .filter(|q| {
                    q.predicate.as_str() == RDF_TYPE
                        && q.graph_name == GraphName::NamedNode(NamedNode::new_unchecked(ALL_GRAPH))
                })
                .count();
        }
        tx.commit()?;
        #[cfg(test)]
        BETWEEN_CHUNKS.with(|hook| match hook.borrow_mut().as_mut() {
            Some(hook) => hook(store),
            None => Ok(()),
        })?;
    }
    if first && peer.is_none() && !diff.abstracts.is_empty() {
        // No subject to visit: the rewrite still runs, in a transaction of its own.
        let mut tx = store.start_transaction()?;
        rewrite_abstract_rows(&mut tx, rules, diff)?;
        tx.commit()?;
    }
    #[cfg(test)]
    if FAIL_TYPE_REBUILD.with(|fail| fail.replace(false)) {
        return Err(Error::msg("type index: injected scoped rebuild failure"));
    }
    Ok(held)
}

/// The rows `subject` loses and gains in a scoped rebuild: the shared store's partial work, or
/// a private store's whole-subject work.
fn derive_scoped(
    store: &Store,
    peer: Option<&Store>,
    ctx: &Partial<'_>,
    subject: &NamedNode,
    removes: &mut Vec<Quad>,
    inserts: &mut Vec<Quad>,
) -> Result<(), Error> {
    match peer {
        None => derive_partial(store, ctx, subject, removes, inserts),
        Some(peer) => derive_replace(store, peer, ctx.rules, subject, removes, inserts),
    }
}

/// The `rdfs:subClassOf` rows of the abstracts the diff names, removed and written again
/// from `rules`: the resolutions the diff keeps no longer hold. Runs inside the first
/// chunk's transaction.
fn rewrite_abstract_rows(
    tx: &mut Transaction<'_>,
    rules: &TypeRules,
    diff: &RulesDiff,
) -> Result<(), Error> {
    let subclass_of = NamedNodeRef::new_unchecked(RDFS_SUBCLASS_OF);
    for abstract_class in &diff.abstracts {
        let Some(object) = NamedNode::new(abstract_class).ok() else {
            continue;
        };
        for name in [ALL_GRAPH, WIDE_TYPES] {
            let stale: Vec<Quad> = tx
                .quads_for_pattern(
                    None,
                    Some(subclass_of),
                    Some(object.as_ref().into()),
                    Some(graph(name)),
                )
                .collect::<Result<_, _>>()?;
            for quad in &stale {
                tx.remove(quad);
            }
            let Some(concrete) = rules.resolution(abstract_class) else {
                continue;
            };
            for class in concrete {
                let Ok(class) = NamedNode::new(class) else {
                    continue;
                };
                tx.insert(&Quad::new(
                    class,
                    subclass_of,
                    object.clone(),
                    NamedNode::new_unchecked(name),
                ));
            }
        }
    }
    Ok(())
}

/// The classes of `subject` in the derived graph `graph_name`, as the viewer of `store` reads
/// them: the shared store's, and the viewer's private store's.
pub(crate) fn types_of(store: &super::SparqlStore, graph_name: &str, subject: &str) -> Vec<String> {
    let graph_name = if store.reads_unadmitted() && graph_name == ALL_GRAPH {
        WIDE_TYPES
    } else {
        graph_name
    };
    let private = store.view_private();
    let mut out: Vec<String> = std::iter::once(&store.store)
        .chain(private.as_ref().map(|p| &p.store))
        .flat_map(|s| {
            s.quads_for_pattern(
                Some(NamedNodeRef::new_unchecked(subject).into()),
                Some(NamedNodeRef::new_unchecked(RDF_TYPE)),
                None,
                Some(graph(graph_name)),
            )
        })
        .filter_map(|q| match q.ok()?.object {
            Term::NamedNode(n) => Some(n.into_string()),
            _ => None,
        })
        .collect();
    out.sort();
    out.dedup();
    out
}

/// [`types_of`] without the abstract classes: the classes an instance is, not what it has.
pub(crate) fn concrete_types_of(
    store: &super::SparqlStore,
    graph_name: &str,
    subject: &str,
) -> Vec<String> {
    let rules = store.type_rules();
    let mut classes = types_of(store, graph_name, subject);
    classes.retain(|c| rules.classes.iter().any(|rule| &rule.class == c));
    classes
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::signatures::TestSigner;
    use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
    use crate::types::{Link, LinkExpression};

    /// `Post` is one of the concrete classes this abstract class reads.
    const TEXT_CONTENT: &str = "ad4m://TextContent";
    const FLAG: &str = "t://entry_type";
    const HAS_TEXT: &str = "t://has_text";
    const HAS_IMAGE: &str = "t://has_image";
    const TEXT_BLOCK: &str = "t://TextBlock";
    const POST: &str = "t://Post";
    const IMAGE_POST: &str = "t://ImagePost";
    const MESSAGE: &str = "t://Message";

    fn link(
        signer: &TestSigner,
        source: &str,
        predicate: &str,
        target: &str,
        status: LinkStatus,
    ) -> LinkExpression {
        let data = Link {
            source: source.to_string(),
            predicate: Some(predicate.to_string()),
            target: target.to_string(),
        };
        let signed = signer.sign(data.normalize());
        LinkExpression {
            author: signed.author,
            timestamp: signed.timestamp,
            data: signed.data,
            proof: signed.proof,
            status: Some(status),
        }
    }

    /// The same link with a target the signature does not cover: the proof does not hold.
    fn forged(l: &LinkExpression, target: &str) -> LinkExpression {
        let mut f = l.clone();
        f.data.target = target.to_string();
        f
    }

    fn rules() -> TypeRules {
        TypeRules {
            classes: vec![
                ClassRule {
                    class: TEXT_BLOCK.into(),
                    flags: vec![(FLAG.into(), "t://text_block".into())],
                    required: vec![HAS_TEXT.into()],
                    single: vec![],
                },
                ClassRule {
                    class: POST.into(),
                    flags: vec![],
                    required: vec![HAS_TEXT.into()],
                    single: vec![],
                },
                ClassRule {
                    class: IMAGE_POST.into(),
                    flags: vec![],
                    required: vec![HAS_TEXT.into(), HAS_IMAGE.into()],
                    single: vec![],
                },
                ClassRule {
                    class: MESSAGE.into(),
                    flags: vec![],
                    required: vec!["t://body".into()],
                    single: vec![],
                },
            ],
            abstracts: vec![(
                "ad4m://TextContent".into(),
                vec![MESSAGE.into(), POST.into()],
            )],
            ..TypeRules::default()
        }
    }

    fn types(store: &SparqlStore, graph_name: &str, subject: &str) -> Vec<String> {
        types_of(store, graph_name, subject)
    }

    fn all(store: &SparqlStore, s: &str) -> Vec<String> {
        types(store, ALL_GRAPH, s)
    }

    fn store_with_rules() -> (SparqlStore, TestSigner) {
        let store = SparqlStore::new(None).unwrap();
        store.set_type_rules(rules()).unwrap();
        (store, TestSigner::generate())
    }

    /// A flag without the required property is not an instance; the property makes it one.
    #[test]
    fn a_flag_without_its_required_predicate_is_not_an_instance() {
        let (store, signer) = store_with_rules();
        let s = "t://a";
        store
            .add_link(&link(
                &signer,
                s,
                FLAG,
                "t://text_block",
                LinkStatus::Shared,
            ))
            .unwrap();
        assert!(all(&store, s).is_empty());
        store
            .add_link(&link(
                &signer,
                s,
                HAS_TEXT,
                "literal:string:hi",
                LinkStatus::Shared,
            ))
            .unwrap();
        assert_eq!(all(&store, s), vec![TEXT_CONTENT, POST, TEXT_BLOCK]);
    }

    /// Removing a required predicate removes the type; the stored triple does not go stale.
    #[test]
    fn removing_a_required_predicate_removes_the_type() {
        let (store, signer) = store_with_rules();
        let s = "t://a";
        let flag = link(&signer, s, FLAG, "t://text_block", LinkStatus::Shared);
        let text = link(
            &signer,
            s,
            HAS_TEXT,
            "literal:string:hi",
            LinkStatus::Shared,
        );
        store.add_link(&flag).unwrap();
        store.add_link(&text).unwrap();
        assert_eq!(all(&store, s), vec![TEXT_CONTENT, POST, TEXT_BLOCK]);
        store.remove_link(&text).unwrap();
        assert!(all(&store, s).is_empty());
        store.add_link(&text).unwrap();
        store.remove_link(&flag).unwrap();
        assert_eq!(all(&store, s), vec![TEXT_CONTENT, POST]);
    }

    /// One subject, several classes: an ImagePost is also a Post.
    #[test]
    fn a_subject_has_every_class_it_conforms_to() {
        let (store, signer) = store_with_rules();
        let s = "t://img";
        for (p, o) in [(HAS_TEXT, "literal:string:x"), (HAS_IMAGE, "t://i.png")] {
            store
                .add_link(&link(&signer, s, p, o, LinkStatus::Shared))
                .unwrap();
        }
        assert_eq!(all(&store, s), vec![TEXT_CONTENT, IMAGE_POST, POST]);
    }

    /// A link whose signature does not hold gives no evidence.
    #[test]
    fn a_forged_flag_does_not_classify() {
        let (store, signer) = store_with_rules();
        let s = "t://f";
        let real = link(&signer, s, FLAG, "t://other", LinkStatus::Shared);
        store.add_link(&forged(&real, "t://text_block")).unwrap();
        store
            .add_link(&link(
                &signer,
                s,
                HAS_TEXT,
                "literal:string:x",
                LinkStatus::Shared,
            ))
            .unwrap();
        assert_eq!(all(&store, s), vec![TEXT_CONTENT, POST]);
    }

    /// A Local flag classifies in the derived graph of its author's private store and not in
    /// the shared store's; the class of the subject there still counts the shared properties.
    #[test]
    fn local_evidence_classifies_in_the_private_store_only() {
        let (store, signer) = store_with_rules();
        let s = "t://l";
        let flag = link(&signer, s, FLAG, "t://text_block", LinkStatus::Local);
        store.view_for(&flag.author).add_link(&flag).unwrap();
        store
            .add_link(&link(
                &signer,
                s,
                HAS_TEXT,
                "literal:string:x",
                LinkStatus::Shared,
            ))
            .unwrap();
        assert_eq!(all(&store, s), vec![TEXT_CONTENT, POST]);
        let private = store
            .private
            .get(&flag.author)
            .expect("the author's private store");
        assert_eq!(
            types(&private, ALL_GRAPH, s),
            vec![TEXT_CONTENT, POST, TEXT_BLOCK]
        );
    }

    /// A new shape (new rules) classifies the subjects that already exist; a changed shape
    /// takes the type from the ones that no longer conform.
    #[test]
    fn a_shape_change_reclassifies_existing_subjects() {
        let store = SparqlStore::new(None).unwrap();
        let signer = TestSigner::generate();
        let s = "t://s";
        store
            .add_link(&link(
                &signer,
                s,
                HAS_TEXT,
                "literal:string:x",
                LinkStatus::Shared,
            ))
            .unwrap();
        assert!(all(&store, s).is_empty(), "no rule yet");
        assert_eq!(store.set_type_rules(rules()).unwrap(), 2);
        assert_eq!(all(&store, s), vec![TEXT_CONTENT, POST]);
        let mut changed = rules();
        changed.classes[1].required.push(HAS_IMAGE.into());
        store.set_type_rules(changed).unwrap();
        assert!(all(&store, s).is_empty());
    }

    fn derived_quads(store: &SparqlStore) -> Vec<String> {
        let mut out: Vec<String> = DERIVED_GRAPHS
            .iter()
            .flat_map(|name| {
                store
                    .store
                    .quads_for_pattern(None, None, None, Some(graph(name)))
                    .map(|q| q.unwrap().to_string())
                    .collect::<Vec<_>>()
            })
            .collect();
        out.sort();
        out
    }

    /// The rebuild after a bulk import reads the committed store and writes the derived quads
    /// one chunk per transaction; it derives what the incremental refresh and the rebuild in a
    /// transaction derive.
    #[test]
    fn a_committed_rebuild_derives_what_the_other_paths_derive() {
        let (store, signer) = store_with_rules();
        for i in 0..20 {
            let s = format!("t://s{i}");
            let status = if i % 5 == 0 {
                LinkStatus::Local
            } else {
                LinkStatus::Shared
            };
            store
                .add_link(&link(
                    &signer,
                    &s,
                    HAS_TEXT,
                    "literal:string:x",
                    status.clone(),
                ))
                .unwrap();
            if i % 2 == 0 {
                store
                    .add_link(&link(&signer, &s, FLAG, "t://text_block", status))
                    .unwrap();
            }
        }
        let incremental = derived_quads(&store);
        assert!(incremental.len() > 40, "{}", incremental.len());
        let mut tx = store.store.start_transaction().unwrap();
        let held_tx = rebuild(&mut tx, None, &rules()).unwrap();
        tx.commit().unwrap();
        assert_eq!(derived_quads(&store), incremental);
        let held = rebuild_committed(&store.store, None, &rules()).unwrap();
        assert_eq!(held, held_tx);
        assert_eq!(derived_quads(&store), incremental);
    }

    const TITLE: &str = "t://title";

    /// `rules()` with a single-valued `title` on `Post`.
    fn rules_with_title() -> TypeRules {
        let mut with = rules();
        with.classes[1].single.push(current::SingleProperty {
            predicate: TITLE.into(),
            local: false,
        });
        with
    }

    fn quads_in(store: &Store, name: &str) -> Vec<String> {
        let mut out: Vec<String> = store
            .quads_for_pattern(None, None, None, Some(graph(name)))
            .map(|q| q.unwrap().to_string())
            .collect();
        out.sort();
        out
    }

    /// A private store derives from its own links and the shared ones. The committed rebuild
    /// derives what the incremental refresh and the transaction rebuild derive: the shared
    /// links count as evidence, and a subject whose only own link is no flag or required
    /// predicate gets no class there.
    #[test]
    fn a_committed_rebuild_of_a_private_store_counts_the_peer_evidence() {
        let store = SparqlStore::new(None).unwrap();
        store.set_type_rules(rules_with_title()).unwrap();
        let signer = TestSigner::generate();
        let owner = link(&signer, "t://x", FLAG, "t://y", LinkStatus::Local).author;
        for i in 0..12 {
            let s = format!("t://p{i}");
            // The shared store holds the text; the owner's flag or title is Local.
            store
                .add_link(&link(
                    &signer,
                    &s,
                    HAS_TEXT,
                    "literal:string:x",
                    LinkStatus::Shared,
                ))
                .unwrap();
            if i % 3 == 0 {
                let flag = link(&signer, &s, FLAG, "t://text_block", LinkStatus::Local);
                store.view_for(&owner).add_link(&flag).unwrap();
            }
            if i % 3 == 1 {
                let title = link(&signer, &s, TITLE, "literal:string:mine", LinkStatus::Local);
                store.view_for(&owner).add_link(&title).unwrap();
            }
            // i % 3 == 2: no own link; the private store derives nothing for it.
        }
        let private = store
            .private
            .get(&owner)
            .expect("the owner's private store");
        let incremental = derived_quads(&private);
        assert!(
            incremental.iter().any(|q| q.contains(TEXT_BLOCK)),
            "the flag with the shared text classifies: {incremental:?}"
        );
        assert!(
            incremental.iter().any(|q| q.contains("\"mine\"")),
            "the own title is a current value: {incremental:?}"
        );
        assert!(
            !incremental.iter().any(|q| q.contains("t://p2>")),
            "a subject without an own link of a class gets nothing: {incremental:?}"
        );
        let peer: &Store = &store.store;
        let mut tx = private.store.start_transaction().unwrap();
        let held_tx = rebuild(&mut tx, Some(peer), &rules_with_title()).unwrap();
        tx.commit().unwrap();
        assert_eq!(derived_quads(&private), incremental);
        let held = rebuild_committed(&private.store, Some(peer), &rules_with_title()).unwrap();
        assert_eq!(held, held_tx);
        assert_eq!(derived_quads(&private), incremental);
    }

    /// An unadmitted link counts in the wide graphs only. Both rebuilds write the same
    /// admitted and wide graphs as the incremental refresh.
    #[test]
    fn a_rebuild_counts_unadmitted_evidence_in_the_wide_graphs_only() {
        let store = SparqlStore::new(None).unwrap();
        store.set_type_rules(rules_with_title()).unwrap();
        let signer = TestSigner::generate();
        let s = "t://w";
        let real = link(&signer, s, FLAG, "t://other", LinkStatus::Shared);
        store.add_link(&forged(&real, "t://text_block")).unwrap();
        store
            .add_link(&link(
                &signer,
                s,
                HAS_TEXT,
                "literal:string:x",
                LinkStatus::Shared,
            ))
            .unwrap();
        let real_title = link(&signer, s, TITLE, "literal:string:a", LinkStatus::Shared);
        store
            .add_link(&forged(&real_title, "literal:string:forged"))
            .unwrap();
        let incremental = derived_quads(&store);
        let wide = quads_in(&store.store, WIDE_TYPES);
        assert!(wide.iter().any(|q| q.contains(TEXT_BLOCK)), "{wide:?}");
        assert!(
            !quads_in(&store.store, ALL_GRAPH)
                .iter()
                .any(|q| q.contains(TEXT_BLOCK)),
            "the admitted graph does not count a forged flag"
        );
        let wide_current = quads_in(&store.store, WIDE_CURRENT);
        assert!(
            wide_current.iter().any(|q| q.contains("forged")),
            "{wide_current:?}"
        );
        assert!(quads_in(&store.store, current::ALL_GRAPH).is_empty());
        let mut tx = store.store.start_transaction().unwrap();
        rebuild(&mut tx, None, &rules_with_title()).unwrap();
        tx.commit().unwrap();
        assert_eq!(derived_quads(&store), incremental);
        rebuild_committed(&store.store, None, &rules_with_title()).unwrap();
        assert_eq!(derived_quads(&store), incremental);
    }

    /// Abstract membership comes from the conforming concrete classes, aliases already
    /// resolved by the caller; `rdfs:subClassOf` is written for standard tools.
    #[test]
    fn an_abstract_class_is_materialised_from_its_concrete_classes() {
        let (store, signer) = store_with_rules();
        let s = "t://m";
        store
            .add_link(&link(
                &signer,
                s,
                "t://body",
                "literal:string:x",
                LinkStatus::Shared,
            ))
            .unwrap();
        assert_eq!(all(&store, s), vec!["ad4m://TextContent", MESSAGE]);
        let sub = store
            .store
            .quads_for_pattern(
                Some(NamedNodeRef::new_unchecked(MESSAGE).into()),
                Some(NamedNodeRef::new_unchecked(RDFS_SUBCLASS_OF)),
                None,
                Some(graph(ALL_GRAPH)),
            )
            .count();
        assert_eq!(sub, 1);
    }

    /// A derived triple is no link: no link read, no export sees it.
    #[test]
    fn a_derived_triple_is_not_a_link() {
        let (store, signer) = store_with_rules();
        let s = "t://a";
        store
            .add_link(&link(
                &signer,
                s,
                HAS_TEXT,
                "literal:string:x",
                LinkStatus::Shared,
            ))
            .unwrap();
        assert_eq!(all(&store, s), vec![TEXT_CONTENT, POST]);
        let links = store.get_all_links(&EvalStop::none()).unwrap();
        assert!(links
            .iter()
            .all(|l| l.data.predicate.as_deref() != Some(RDF_TYPE)));
        assert_eq!(links.len(), 1);
    }

    /// A reload drops the classes of the links it removes and gives the new links theirs.
    #[test]
    fn reload_rebuilds_the_derived_triples() {
        let (store, signer) = store_with_rules();
        let text = |s: &str| link(&signer, s, HAS_TEXT, "literal:string:x", LinkStatus::Shared);
        store.add_link(&text("t://old")).unwrap();
        store.reload(vec![text("t://new")]).unwrap();
        assert!(all(&store, "t://old").is_empty());
        assert_eq!(all(&store, "t://new"), vec![TEXT_CONTENT, POST]);
    }

    /// The wipe takes the derived graphs too.
    #[test]
    fn clear_removes_the_derived_triples() {
        let (store, signer) = store_with_rules();
        store
            .add_link(&link(
                &signer,
                "t://a",
                HAS_TEXT,
                "literal:string:x",
                LinkStatus::Shared,
            ))
            .unwrap();
        store.clear().unwrap();
        assert!(all(&store, "t://a").is_empty());
    }

    /// One `apply_diff` that removes and adds recomputes once, in the same transaction.
    #[test]
    fn a_diff_reclassifies_in_one_write() {
        let (store, signer) = store_with_rules();
        let s = "t://d";
        let old = link(
            &signer,
            s,
            HAS_TEXT,
            "literal:string:old",
            LinkStatus::Shared,
        );
        store.add_link(&old).unwrap();
        let new = link(
            &signer,
            s,
            "t://body",
            "literal:string:new",
            LinkStatus::Shared,
        );
        store.apply_diff(&[old], &[new], true).unwrap();
        assert_eq!(all(&store, s), vec!["ad4m://TextContent", MESSAGE]);
    }

    /// Write cost of the index: the same signed links go in with and without rules.
    /// Prints both times (`--nocapture`); the assertion checks the index is complete.
    #[test]
    fn write_cost_of_the_index() {
        let signer = TestSigner::generate();
        let n = 3000;
        let mut links = Vec::new();
        for i in 0..n {
            let s = format!("t://s{i}");
            links.push(link(
                &signer,
                &s,
                FLAG,
                "t://text_block",
                LinkStatus::Shared,
            ));
            links.push(link(
                &signer,
                &s,
                HAS_TEXT,
                "literal:string:x",
                LinkStatus::Shared,
            ));
            links.push(link(
                &signer,
                &s,
                "t://other",
                "literal:string:y",
                LinkStatus::Shared,
            ));
        }
        let timed = |with_rules: bool| {
            let store = SparqlStore::new(None).unwrap();
            if with_rules {
                store.set_type_rules(rules()).unwrap();
            }
            let start = std::time::Instant::now();
            for l in &links {
                store.add_link(l).unwrap();
            }
            (start.elapsed(), store)
        };
        let (plain, _) = timed(false);
        let (indexed, store) = timed(true);
        println!(
            "WRITE_COST links={} without_index={:?} with_index={:?}",
            links.len(),
            plain,
            indexed
        );
        assert_eq!(all(&store, "t://s0"), vec![TEXT_CONTENT, POST, TEXT_BLOCK]);
        assert_eq!(
            all(&store, &format!("t://s{}", n - 1)),
            vec![TEXT_CONTENT, POST, TEXT_BLOCK]
        );
    }

    /// A shape write rebuilds only the classes it changes, in the shared store and in each
    /// private store. Both stores then hold the rows a full rebuild gives: the admitted and the
    /// wide view, the classes, the abstract rows and the current values.
    #[test]
    fn a_scoped_rebuild_matches_a_full_rebuild_in_every_store() {
        let store = SparqlStore::new(None).unwrap();
        store.set_type_rules(rules()).unwrap();
        let signer = TestSigner::generate();
        let owner = link(&signer, "t://x", FLAG, "t://y", LinkStatus::Local).author;
        for i in 0..12 {
            let s = format!("t://p{i}");
            store
                .add_link(&link(
                    &signer,
                    &s,
                    HAS_TEXT,
                    "literal:string:x",
                    LinkStatus::Shared,
                ))
                .unwrap();
            if i % 2 == 0 {
                store
                    .add_link(&link(
                        &signer,
                        &s,
                        HAS_IMAGE,
                        "t://i.png",
                        LinkStatus::Shared,
                    ))
                    .unwrap();
            }
            if i % 3 == 0 {
                let flag = link(&signer, &s, FLAG, "t://text_block", LinkStatus::Local);
                store.view_for(&owner).add_link(&flag).unwrap();
            }
            if i % 3 != 2 {
                let title = link(&signer, &s, TITLE, "literal:string:mine", LinkStatus::Local);
                store.view_for(&owner).add_link(&title).unwrap();
            }
            if i % 4 == 0 {
                store
                    .add_link(&link(
                        &signer,
                        &s,
                        TITLE,
                        "literal:string:pub",
                        LinkStatus::Shared,
                    ))
                    .unwrap();
            }
        }
        // The change: TextBlock gets a single-valued title, `ImagePost` goes, and the abstract
        // class reads TextBlock too.
        let mut changed = rules();
        changed.classes[0].single.push(current::SingleProperty {
            predicate: TITLE.into(),
            local: false,
        });
        changed.classes.remove(2);
        changed.abstracts[0].1.push(TEXT_BLOCK.into());
        store.set_type_rules(changed.clone()).unwrap();

        let private = store
            .private
            .get(&owner)
            .expect("the owner's private store");
        let scoped = (derived_quads(&store), derived_quads(&private));
        assert!(
            scoped.1.iter().any(|q| q.contains("\"mine\"")),
            "the private store holds the own title as TextBlock's current value: {:?}",
            scoped.1
        );
        assert!(!scoped.0.iter().any(|q| q.contains(IMAGE_POST)));
        assert!(!scoped.1.iter().any(|q| q.contains(IMAGE_POST)));

        rebuild_committed(&store.store, None, &changed).unwrap();
        rebuild_committed(&private.store, Some(&store.store), &changed).unwrap();
        assert_eq!(scoped.0, derived_quads(&store), "the shared store");
        assert_eq!(scoped.1, derived_quads(&private), "the private store");
    }
}
