//! The type index: `rdf:type` as a derived, materialised view of structural membership.
//!
//! Membership stays what it is in `subject_classes_of`: a subject is an instance of a class
//! when it carries the class's flags and its required predicates. Several classes per subject
//! are allowed. This module only keeps the answer in the store, so a reader asks one triple
//! `?s rdf:type <Class>` and not a join over the shape.
//!
//! **Never written by apps.** The triples live in two named graphs. No link read, no export, no
//! gossip and no link query reads a named graph, so a derived triple is never signed or sent.
//! The executor writes them, in the same transaction as the link that changed them (a rebuild
//! from the committed links excepted, see below).
//!
//! **Evidence.** Only links that count (valid proof) give evidence. The two graphs differ by
//! status:
//! - [`SHARED_GRAPH`]: evidence from `Shared` links only. A read that must not see `Local` data
//!   uses it.
//! - [`ALL_GRAPH`]: evidence from `Shared` and `Local` links.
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
//! - A shape is added or changed: the perspective gives the store new [`TypeRules`], and the
//!   store rebuilds only the classes the change names ([`rules_diff`], [`rebuild_classes`]):
//!   the changed classes' `rdf:type` rows, the abstracts that read them, and the current
//!   values of the single-valued properties they declare. While it runs, only those classes
//!   are `types_dirty`, so a reader of another class keeps the index path and a reader of a
//!   changed one tests its links. The chunks write to shadow graphs and one transaction at
//!   the end swaps them in, so a raw read of the derived graphs sees the old complete set
//!   until the swap commits. A swap that would write more than [`SWAP_MAX_ROWS`] rows gives
//!   the atomic publish up instead — one transaction's write batch and commit would grow
//!   faster than the row count — and every class is marked dirty while [`rebuild_committed`]
//!   rewrites the graphs chunk-wise. The chunked path does not let link writes through
//!   either: they wait for the whole rebuild under the same lock, as they do on a first
//!   install — the bound is what keeps a small rebuild's publish short, not what frees
//!   writers.
//!   [`rebuild`] — every subject again, in one transaction — stays
//!   for the callers that write inside their own transaction.
//! - A bulk import: the store is `types_dirty` from before the load commits until the rebuild
//!   that follows it succeeds, so readers use structural membership. That rebuild is
//!   [`rebuild_committed`]: it reads the committed links and writes the derived quads in one
//!   small transaction per chunk of subjects. In one transaction, the write batch would slow
//!   every read of the rebuild and its commit, both growing faster than the number of
//!   subjects.
//! - The executor starts: the store holds no rules, so the perspective gives them when it
//!   opens a stored store (`initialize_from_db`), after the start-up sweep and migrations,
//!   which do not refresh the index themselves.

use super::super::scope_index::writer::QuadReader;
use super::current::{self, SingleProperty};
use super::{
    annotation_values, status_str, target_to_storage_term, ONT_PROOF_VALID, ONT_STATUS,
    ONT_TIMESTAMP, RDF_REIFIES,
};
use crate::types::LinkStatus;
use anyhow::Error;
use oxigraph::model::*;
use oxigraph::store::{Store, Transaction};
use std::collections::{BTreeMap, BTreeSet, HashMap};

/// Membership evidence from `Shared` links only.
pub const SHARED_GRAPH: &str = "ad4m://derived/shared";
/// Membership evidence from `Shared` and `Local` links.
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
    /// links carry placeholder proofs: whether an unverified link is evidence there.
    #[cfg(test)]
    pub fixture: Option<bool>,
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
    pub(super) shared: bool,
    pub(super) local: bool,
}

/// The counting reifiers of `subject` and `predicate`, as `reader` holds them.
fn evidence<R: QuadReader + ?Sized>(
    reader: &R,
    #[allow(unused_variables)] rules: &TypeRules,
    subject: &NamedNode,
    predicate: &str,
) -> Result<Vec<Evidence>, Error> {
    let p = NamedNode::new_unchecked(predicate);
    let mut out = Vec::new();
    for quad in reader.quads(Some(subject.as_ref().into()), Some(p.as_ref()), None) {
        let target = quad?.object;
        let triple = Triple::new(subject.clone(), p.clone(), target.clone());
        for reifier in reader.quads(
            None,
            Some(NamedNodeRef::new_unchecked(RDF_REIFIES)),
            Some(Term::Triple(Box::new(triple)).as_ref()),
        ) {
            let NamedOrBlankNode::NamedNode(reifier) = reifier?.subject else {
                continue;
            };
            let verified = annotation_values(reader, &reifier, ONT_PROOF_VALID)?
                .iter()
                .any(|v| v == "true");
            #[cfg(test)]
            let verified = verified || rules.fixture == Some(true);
            if !verified {
                continue;
            }
            let status = annotation_values(reader, &reifier, ONT_STATUS)?;
            let has = |wanted: LinkStatus| status.iter().any(|v| v == status_str(&wanted));
            out.push(Evidence {
                target: target.clone(),
                timestamp: annotation_values(reader, &reifier, ONT_TIMESTAMP)?
                    .into_iter()
                    .max()
                    .unwrap_or_default(),
                shared: has(LinkStatus::Shared),
                local: has(LinkStatus::Local),
            });
        }
    }
    Ok(out)
}

/// The counting evidence of one subject, by predicate.
type EvidenceOf = HashMap<String, Vec<Evidence>>;

/// The counting evidence of `subject` on the predicates the rules read.
fn evidence_of<R: QuadReader + ?Sized>(
    reader: &R,
    rules: &TypeRules,
    subject: &NamedNode,
) -> Result<EvidenceOf, Error> {
    let mut out = EvidenceOf::new();
    for predicate in rules.predicates() {
        let found = evidence(reader, rules, subject, predicate)?;
        if !found.is_empty() {
            out.insert(predicate.to_string(), found);
        }
    }
    Ok(out)
}

/// The counting facts of a subject on the predicates the rules read: for each predicate its
/// targets, from all counting links (`all`) or from the counting `Shared` ones.
fn facts(evidence: &EvidenceOf, shared_only: bool) -> HashMap<String, Vec<Term>> {
    evidence
        .iter()
        .map(|(predicate, links)| {
            let targets = links
                .iter()
                .filter(|link| link.shared || !shared_only)
                .map(|link| link.target.clone())
                .collect();
            (predicate.clone(), targets)
        })
        .collect()
}

fn graph(name: &str) -> GraphNameRef<'_> {
    GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(name))
}

/// The quads `subject` derives to in the four derived graphs, from what `reader` holds. It
/// reads the links only: the derived graphs are not an input.
fn derive<R: QuadReader + ?Sized>(
    reader: &R,
    rules: &TypeRules,
    subject: &NamedNode,
    out: &mut Vec<Quad>,
) -> Result<(), Error> {
    let mut held = evidence_of(reader, rules, subject)?;
    for (types_graph, values_graph, shared_only) in [
        (ALL_GRAPH, current::ALL_GRAPH, false),
        (SHARED_GRAPH, current::SHARED_GRAPH, true),
    ] {
        let types = rules.classify(&facts(&held, shared_only));
        for class in &types {
            out.push(Quad::new(
                subject.clone(),
                NamedNode::new_unchecked(RDF_TYPE),
                NamedNode::new_unchecked(class),
                NamedNode::new_unchecked(types_graph),
            ));
        }
        for property in rules.singles(&types) {
            // A single-valued property no rule requires is not in `held` yet.
            if !held.contains_key(&property.predicate) {
                let found = evidence(reader, rules, subject, &property.predicate)?;
                held.insert(property.predicate.clone(), found);
            }
            out.extend(current::value(
                values_graph,
                shared_only,
                subject,
                &property,
                &held[&property.predicate],
            ));
        }
    }
    Ok(())
}

/// Compute the classes and the current values of `subject` again and write them in the
/// derived graphs, reading its own transaction.
fn refresh_one(
    tx: &mut Transaction<'_>,
    rules: &TypeRules,
    subject: &NamedNode,
) -> Result<(), Error> {
    let mut derived = Vec::new();
    derive(&*tx, rules, subject, &mut derived)?;
    let rdf_type = NamedNodeRef::new_unchecked(RDF_TYPE);
    for (name, predicate) in [
        (SHARED_GRAPH, Some(rdf_type)),
        (ALL_GRAPH, Some(rdf_type)),
        (current::SHARED_GRAPH, None),
        (current::ALL_GRAPH, None),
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
/// transaction that wrote or removed them. `changed` gives `(source, predicate)`.
pub fn refresh<'a>(
    tx: &mut Transaction<'_>,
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
        refresh_one(tx, rules, &NamedNode::new_unchecked(source))?;
    }
    Ok(())
}

/// The four derived graphs.
pub const DERIVED_GRAPHS: [&str; 4] = [
    SHARED_GRAPH,
    ALL_GRAPH,
    current::SHARED_GRAPH,
    current::ALL_GRAPH,
];

/// The shadow graphs [`rebuild_classes`] writes into before its swap: the rows
/// a rebuild wants, under the shadow of the graph they are published to.
/// Nothing reads them: [`DERIVED_GRAPHS`] keeps the complete old state until
/// one transaction moves the shadow rows in.
const SHADOW_SHARED_GRAPH: &str = "ad4m://derived-shadow/shared";
const SHADOW_ALL_GRAPH: &str = "ad4m://derived-shadow/all";
const SHADOW_CURRENT_SHARED_GRAPH: &str = "ad4m://derived-shadow/current-shared";
const SHADOW_CURRENT_ALL_GRAPH: &str = "ad4m://derived-shadow/current";

/// The four shadow graphs, paired with the derived graph each one stands in for.
pub(crate) const SHADOW_GRAPHS: [(&str, &str); 4] = [
    (SHADOW_SHARED_GRAPH, SHARED_GRAPH),
    (SHADOW_ALL_GRAPH, ALL_GRAPH),
    (SHADOW_CURRENT_SHARED_GRAPH, current::SHARED_GRAPH),
    (SHADOW_CURRENT_ALL_GRAPH, current::ALL_GRAPH),
];

/// How many subjects a rebuild derives before it hands their quads on.
const REBUILD_CHUNK: usize = 16384;

// Fires in `rebuild_classes` after the last chunk's shadow write and before the
// swap, so a test sees the derived graphs as a raw reader would mid-rebuild.
#[cfg(test)]
thread_local! {
    pub(crate) static TYPE_BEFORE_SWAP: std::cell::RefCell<Option<Box<dyn Fn(&Store)>>> =
        const { std::cell::RefCell::new(None) };
}

// When set, `rebuild_classes` fails after its chunk writes, before the swap:
// for tests of the pending-diff carry in `SparqlStore::install_rules_locked`.
#[cfg(test)]
thread_local! {
    pub(crate) static FAIL_TYPE_REBUILD: std::cell::Cell<bool> =
        const { std::cell::Cell::new(false) };
}

/// The most rows [`swap_derived`] may write in its one transaction —
/// removals, shadow copies and `rdfs:subClassOf` rewrites counted together.
/// It commits under the caller's writer lock, so the bound is what keeps a
/// small rebuild's writer hold short: forty thousand rows is about a
/// second. Past the bound the publish takes the chunked path instead (see
/// [`rebuild_classes`]) — not to let link writes through: they wait for the
/// whole chunked rebuild under the same lock, as they do on a first
/// install. The chunked path exists because one transaction's write batch
/// and commit grow faster than the row count, not to free the writer.
/// Measured on a ~1M-member class: 5,000,014 rows in 127.5 s ≈ 39K rows/s.
const SWAP_MAX_ROWS: usize = 40_000;

// A test lowers `SWAP_MAX_ROWS` so a small rebuild takes the chunked
// publish path.
#[cfg(test)]
thread_local! {
    pub(crate) static SWAP_MAX_ROWS_TEST: std::cell::Cell<Option<usize>> =
        const { std::cell::Cell::new(None) };
}

fn swap_max_rows() -> usize {
    #[cfg(test)]
    if let Some(bound) = SWAP_MAX_ROWS_TEST.with(|b| b.get()) {
        return bound;
    }
    SWAP_MAX_ROWS
}

// Fires in `rebuild_committed` after the derived and shadow graphs are
// cleared, before the first chunk write: a test sees the empty window a
// reader can cross while the rebuild holds the writer lock.
#[cfg(test)]
thread_local! {
    pub(crate) static TYPE_COMMITTED_CLEARED: std::cell::RefCell<Option<Box<dyn Fn(&Store)>>> =
        const { std::cell::RefCell::new(None) };
}

// When set, `rebuild_committed` fails right after clearing the graphs: a
// test of the chunked publish's failure case.
#[cfg(test)]
thread_local! {
    pub(crate) static FAIL_COMMITTED_REBUILD: std::cell::Cell<bool> =
        const { std::cell::Cell::new(false) };
}

// Counts the current-value rows the publish's scans of [`swap_rows_over`]
// and [`swap_derived`] iterate: a test proves they stay inside the visited
// subjects when a changed class's single-valued predicate is another's too.
#[cfg(test)]
thread_local! {
    pub(crate) static CURRENT_ROWS_SCANNED: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
}

/// Drop guard for [`rebuild_classes`]: an aborted rebuild's staged shadow
/// rows are cleared — as the start of every rebuild already does — so a
/// failure leaves nothing a later swap could publish and nothing for a raw
/// reader of the store to find.
struct ClearShadowsOnAbort<'a> {
    store: &'a Store,
    armed: bool,
}

impl ClearShadowsOnAbort<'_> {
    /// The publish took the rows: nothing left to clear.
    fn disarm(&mut self) {
        self.armed = false;
    }
}

impl Drop for ClearShadowsOnAbort<'_> {
    fn drop(&mut self) {
        if self.armed {
            for (shadow, _) in SHADOW_GRAPHS {
                let _ = self.store.clear_graph(graph(shadow));
            }
        }
    }
}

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

/// The subjects carrying `rule`'s selector: its candidate members.
fn candidates_of<R: QuadReader + ?Sized>(
    reader: &R,
    rule: &ClassRule,
) -> Result<Vec<NamedNode>, Error> {
    let Some((predicate, target)) = selector(rule) else {
        return Ok(Vec::new());
    };
    let mut subjects = Vec::new();
    for quad in reader.quads(
        None,
        Some(predicate.as_ref()),
        target.as_ref().map(|t| t.as_ref()),
    ) {
        if let NamedOrBlankNode::NamedNode(s) = quad?.subject {
            subjects.push(s);
        }
    }
    Ok(subjects)
}

/// The subjects a rebuild computes: those that carry a class's selector. A subject of a class
/// carries every predicate of the class, so one selector per class finds all candidates.
fn candidates<R: QuadReader + ?Sized>(
    reader: &R,
    rules: &TypeRules,
) -> Result<Vec<NamedNode>, Error> {
    // Classes often share their selector: scan each one once.
    let mut subjects: BTreeSet<NamedNode> = BTreeSet::new();
    let mut scanned: BTreeSet<(String, Option<String>)> = BTreeSet::new();
    for rule in &rules.classes {
        let Some((predicate, target)) = selector(rule) else {
            continue;
        };
        let key = (
            predicate.as_str().to_string(),
            target.as_ref().map(|t| t.to_string()),
        );
        if !scanned.insert(key) {
            continue;
        }
        for quad in reader.quads(
            None,
            Some(predicate.as_ref()),
            target.as_ref().map(|t| t.as_ref()),
        ) {
            if let NamedOrBlankNode::NamedNode(s) = quad?.subject {
                subjects.insert(s);
            }
        }
    }
    Ok(subjects.into_iter().collect())
}

/// The quads of `subjects`, and how many of them are `rdf:type` triples of the all graph.
fn derive_chunk<R: QuadReader + ?Sized>(
    reader: &R,
    rules: &TypeRules,
    subjects: &[NamedNode],
) -> Result<(Vec<Quad>, usize), Error> {
    let mut quads = Vec::new();
    for subject in subjects {
        derive(reader, rules, subject, &mut quads)?;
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

/// The `rdfs:subClassOf` statements of the abstract classes, in both type graphs.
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
            for name in [SHARED_GRAPH, ALL_GRAPH] {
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
/// statements of the abstract classes are written in both graphs. Returns how many `rdf:type`
/// triples the shared-or-local graph holds.
pub fn rebuild(tx: &mut Transaction<'_>, rules: &TypeRules) -> Result<usize, Error> {
    for name in DERIVED_GRAPHS
        .iter()
        .copied()
        .chain(SHADOW_GRAPHS.iter().map(|(shadow, _)| *shadow))
    {
        let old: Vec<Quad> = tx
            .quads_for_pattern(None, None, None, Some(graph(name)))
            .collect::<Result<_, _>>()?;
        for quad in &old {
            tx.remove(quad);
        }
    }
    let mut held = 0;
    for chunk in candidates(&*tx, rules)?.chunks(REBUILD_CHUNK) {
        let (quads, count) = derive_chunk(&*tx, rules, chunk)?;
        held += count;
        for quad in &quads {
            tx.insert(quad);
        }
    }
    for quad in &abstract_quads(rules) {
        tx.insert(quad);
    }
    Ok(held)
}

/// [`rebuild`] for links the store already committed, the case after a bulk import. The links
/// are read from the store, so no read merges with a write batch. The derived quads go in one
/// small transaction per chunk of subjects, so no transaction and no commit grows with the
/// number of subjects. The graphs are cleared first, so **readers see no full index until the
/// last chunk commits**: the caller holds the writer lock and has the store `types_dirty`
/// (after a bulk import), which sends readers to the structural membership meanwhile.
pub fn rebuild_committed(store: &Store, rules: &TypeRules) -> Result<usize, Error> {
    for name in DERIVED_GRAPHS
        .iter()
        .copied()
        .chain(SHADOW_GRAPHS.iter().map(|(shadow, _)| *shadow))
    {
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
    for chunk in candidates(store, rules)?.chunks(REBUILD_CHUNK) {
        // The reads of a subject do not depend on another's: every core derives a share, on
        // threads of this call's own (not a shared pool that other work can hold).
        #[cfg(not(target_arch = "wasm32"))]
        let parts: Vec<_> = {
            let cores = std::thread::available_parallelism().map_or(1, |n| n.get());
            std::thread::scope(|scope| {
                let shares: Vec<_> = chunk
                    .chunks(chunk.len().div_ceil(cores))
                    .map(|share| scope.spawn(|| derive_chunk(store, rules, share)))
                    .collect();
                shares
                    .into_iter()
                    .map(|share| share.join().expect("type index: a derive thread panicked"))
                    .collect()
            })
        };
        #[cfg(target_arch = "wasm32")]
        let parts = vec![derive_chunk(store, rules, chunk)];
        let mut tx = store.start_transaction()?;
        for part in parts {
            let (quads, count) = part?;
            held += count;
            for quad in &quads {
                tx.insert(quad);
            }
        }
        tx.commit()?;
    }
    let mut tx = store.start_transaction()?;
    for quad in &abstract_quads(rules) {
        tx.insert(quad);
    }
    tx.commit()?;
    Ok(held)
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
        .filter(|class| old.rule(class) != rules.rule(class))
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
        for name in [SHARED_GRAPH, ALL_GRAPH] {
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

/// The rows `subject` holds under `rules` among the ones the diff can move — the ones
/// [`swap_derived`] deletes from the derived graphs — written into their shadow graphs.
/// Rows no diff could move — an unchanged class, an untouched abstract, a current value of
/// an unaffected predicate — are neither read nor written; the stored `rdf:type` rows of
/// kept classes are trusted as the index last computed them.
fn derive_partial(
    store: &Store,
    ctx: &Partial<'_>,
    subject: &NamedNode,
    out: &mut Vec<Quad>,
) -> Result<(), Error> {
    let mut held: EvidenceOf = EvidenceOf::new();
    for predicate in &ctx.predicates {
        let found = evidence(store, ctx.rules, subject, predicate)?;
        if !found.is_empty() {
            held.insert(predicate.clone(), found);
        }
    }
    for (types_graph, shadow_types, shadow_values, shared_only) in [
        (ALL_GRAPH, SHADOW_ALL_GRAPH, SHADOW_CURRENT_ALL_GRAPH, false),
        (
            SHARED_GRAPH,
            SHADOW_SHARED_GRAPH,
            SHADOW_CURRENT_SHARED_GRAPH,
            true,
        ),
    ] {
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
        let facts = facts(&held, shared_only);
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
        for class in &wanted {
            out.push(Quad::new(
                subject.clone(),
                NamedNode::new_unchecked(RDF_TYPE),
                NamedNode::new_unchecked(class),
                NamedNode::new_unchecked(shadow_types),
            ));
        }
        // Current values: only the predicates a changed class declares on either side can
        // move, and only when a still-held type declares them. The swap deletes the stored
        // rows of the visited subjects it does not shadow.
        let singles = ctx.rules.singles(&concrete);
        for predicate in &ctx.affected {
            let Some(property) = singles.iter().find(|p| &p.predicate == predicate) else {
                continue;
            };
            if !held.contains_key(predicate) {
                let found = evidence(store, ctx.rules, subject, predicate)?;
                held.insert(predicate.clone(), found);
            }
            out.extend(current::value(
                shadow_values,
                shared_only,
                subject,
                property,
                &held[predicate],
            ));
        }
    }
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
/// Chunked like `rebuild_committed`: candidate subjects are derived in parallel, one small
/// transaction per chunk — but the chunks write to the shadow graphs, and
/// [`swap_derived`] publishes them in one transaction at the end. A raw reader of the
/// derived graphs — a `querySparql` that names them — sees the old complete set until the
/// swap commits, the same boundary the merge base gave it; a failure before it leaves the
/// derived graphs whole, and the staged shadow rows are dropped (`ClearShadowsOnAbort`).
///
/// One bound on that swap: [`SWAP_MAX_ROWS`] keeps a small rebuild's publish — committed
/// under the caller's writer lock — to about a second. Past the bound the publish gives the
/// swap up and takes the chunked path instead — a ~1M-member swap's write batch and commit
/// would grow faster than the row count in one transaction. The chunked path is no release
/// for writers: link writes wait for the whole rebuild under the same lock, as they do on a
/// first install. `mark_all_dirty` (the caller marks every class dirty, so no index read
/// sees the graphs mid-rewrite) then [`rebuild_committed`] clears all the graphs, the
/// staged shadows included, and derives everything. The trade-off the fallback takes:
/// every class reads structurally for the rest of that rebuild, not only the changed
/// ones — cheap insurance, since it runs only where the atomic publish was already
/// expensive.
pub fn rebuild_classes(
    store: &Store,
    old: &TypeRules,
    rules: &TypeRules,
    diff: &RulesDiff,
    mark_all_dirty: impl FnOnce(),
) -> Result<usize, Error> {
    // The abstracts the diff reaches: the ones it names, and every abstract reading a
    // changed class — their `?s rdf:type` rows may follow their members'.
    let abstracts: BTreeSet<String> = diff.touched_abstracts(old, rules);

    // Shadow rows an aborted run left must not join this one's swap — and
    // this run's own staged rows outlive no failure of it either.
    for (shadow, _) in SHADOW_GRAPHS {
        store.clear_graph(graph(shadow))?;
    }
    let mut abort = ClearShadowsOnAbort { store, armed: true };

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
    let subjects = partial_candidates(store, old, rules, diff, &ctx.abstracts)?;
    for chunk in subjects.chunks(REBUILD_CHUNK) {
        #[cfg(not(target_arch = "wasm32"))]
        let parts: Vec<_> = {
            let ctx = &ctx;
            let cores = std::thread::available_parallelism().map_or(1, |n| n.get());
            std::thread::scope(|scope| {
                let shares: Vec<_> = chunk
                    .chunks(chunk.len().div_ceil(cores))
                    .map(|share| {
                        scope.spawn(move || {
                            let mut quads = Vec::new();
                            for subject in share {
                                derive_partial(store, ctx, subject, &mut quads)?;
                            }
                            Ok::<_, Error>(quads)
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
            let mut quads = Vec::new();
            for subject in chunk {
                derive_partial(store, &ctx, subject, &mut quads)?;
            }
            Ok::<_, Error>(quads)
        }];
        let mut tx = store.start_transaction()?;
        for part in parts {
            for quad in &part? {
                tx.insert(quad);
            }
        }
        tx.commit()?;
    }
    #[cfg(test)]
    TYPE_BEFORE_SWAP.with(|mark| {
        if let Some(observe) = mark.borrow_mut().take() {
            observe(store);
        }
    });
    #[cfg(test)]
    if FAIL_TYPE_REBUILD.with(|fail| fail.replace(false)) {
        return Err(Error::msg("type index: injected scoped rebuild failure"));
    }
    if swap_rows_over(store, rules, diff, &ctx, &subjects, swap_max_rows())? {
        // The publish is too big for one transaction under the writer: every
        // class is marked dirty before the chunked rebuild starts clearing
        // and rewriting the graphs — it clears the staged shadows first.
        mark_all_dirty();
        let held = rebuild_committed(store, rules)?;
        abort.disarm();
        return Ok(held);
    }
    let held = swap_derived(store, rules, diff, &ctx, &subjects)?;
    abort.disarm();
    Ok(held)
}

/// Publish a scoped rebuild: remove every row `diff` could have moved — the changed
/// classes' and touched abstracts' `rdf:type` rows, the changed abstracts'
/// `rdfs:subClassOf` rows, and the visited subjects' current values of the affected
/// predicates — then copy each shadow graph over its derived one. One transaction: a raw
/// reader of the derived graphs sees the whole state before it or after it, and a failed
/// swap leaves it all before. Returns how many `rdf:type` triples the swap wrote to the
/// all graph.
fn swap_derived(
    store: &Store,
    rules: &TypeRules,
    diff: &RulesDiff,
    ctx: &Partial<'_>,
    subjects: &[NamedNode],
) -> Result<usize, Error> {
    let rdf_type = NamedNodeRef::new_unchecked(RDF_TYPE);
    let subclass_of = NamedNodeRef::new_unchecked(RDFS_SUBCLASS_OF);
    let mut tx = store.start_transaction()?;
    for class in diff.classes.iter().chain(ctx.abstracts.iter()) {
        let object = Term::from(NamedNode::new_unchecked(class.clone()));
        for name in [SHARED_GRAPH, ALL_GRAPH] {
            for quad in store.quads_for_pattern(
                None,
                Some(rdf_type),
                Some(object.as_ref()),
                Some(graph(name)),
            ) {
                tx.remove(&quad?);
            }
        }
    }
    // Only the visited subjects' current values of the affected predicates
    // can move: bind subject and predicate, so a predicate other classes
    // share does not make the scan its whole row set.
    for predicate in &ctx.affected {
        let p = NamedNodeRef::new_unchecked(predicate.as_str());
        for subject in subjects {
            for name in [current::SHARED_GRAPH, current::ALL_GRAPH] {
                for quad in store.quads_for_pattern(
                    Some(subject.as_ref().into()),
                    Some(p),
                    None,
                    Some(graph(name)),
                ) {
                    #[cfg(test)]
                    CURRENT_ROWS_SCANNED.with(|c| c.set(c.get() + 1));
                    tx.remove(&quad?);
                }
            }
        }
    }
    for abstract_class in &diff.abstracts {
        let Some(object) = NamedNode::new(abstract_class).ok() else {
            continue;
        };
        for name in [SHARED_GRAPH, ALL_GRAPH] {
            for quad in store.quads_for_pattern(
                None,
                Some(subclass_of),
                Some(object.as_ref().into()),
                Some(graph(name)),
            ) {
                tx.remove(&quad?);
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
    let mut held = 0;
    for (shadow, real) in SHADOW_GRAPHS {
        for quad in store.quads_for_pattern(None, None, None, Some(graph(shadow))) {
            let quad = quad?;
            held += (real == ALL_GRAPH && quad.predicate.as_str() == RDF_TYPE) as usize;
            tx.insert(&Quad::new(
                quad.subject,
                quad.predicate,
                quad.object,
                NamedNode::new_unchecked(real),
            ));
        }
        tx.clear_graph(graph(shadow))?;
    }
    tx.commit()?;
    Ok(held)
}

/// Whether [`swap_derived`] would write more than `bound` rows, counted with
/// the same scans and stopped at the bound: the removals it would queue, the
/// `rdfs:subClassOf` rows it would rewrite, and every shadow row it would
/// copy. Runs before the swap so a rebuild whose publish is too large takes
/// the chunked path instead.
fn swap_rows_over(
    store: &Store,
    rules: &TypeRules,
    diff: &RulesDiff,
    ctx: &Partial<'_>,
    subjects: &[NamedNode],
    bound: usize,
) -> Result<bool, Error> {
    let rdf_type = NamedNodeRef::new_unchecked(RDF_TYPE);
    let subclass_of = NamedNodeRef::new_unchecked(RDFS_SUBCLASS_OF);
    let mut rows = 0usize;
    for class in diff.classes.iter().chain(ctx.abstracts.iter()) {
        let object = Term::from(NamedNode::new_unchecked(class.clone()));
        for name in [SHARED_GRAPH, ALL_GRAPH] {
            for quad in store.quads_for_pattern(
                None,
                Some(rdf_type),
                Some(object.as_ref()),
                Some(graph(name)),
            ) {
                quad?;
                rows += 1;
                if rows > bound {
                    return Ok(true);
                }
            }
        }
    }
    for predicate in &ctx.affected {
        let p = NamedNodeRef::new_unchecked(predicate.as_str());
        for subject in subjects {
            for name in [current::SHARED_GRAPH, current::ALL_GRAPH] {
                for quad in store.quads_for_pattern(
                    Some(subject.as_ref().into()),
                    Some(p),
                    None,
                    Some(graph(name)),
                ) {
                    quad?;
                    #[cfg(test)]
                    CURRENT_ROWS_SCANNED.with(|c| c.set(c.get() + 1));
                    rows += 1;
                    if rows > bound {
                        return Ok(true);
                    }
                }
            }
        }
    }
    for abstract_class in &diff.abstracts {
        let Some(object) = NamedNode::new(abstract_class).ok() else {
            continue;
        };
        for name in [SHARED_GRAPH, ALL_GRAPH] {
            for quad in store.quads_for_pattern(
                None,
                Some(subclass_of),
                Some(object.as_ref().into()),
                Some(graph(name)),
            ) {
                quad?;
                rows += 1;
                if rows > bound {
                    return Ok(true);
                }
            }
            rows += rules
                .resolution(abstract_class)
                .map_or(0, |concrete| concrete.len());
            if rows > bound {
                return Ok(true);
            }
        }
    }
    for (shadow, _) in SHADOW_GRAPHS {
        for quad in store.quads_for_pattern(None, None, None, Some(graph(shadow))) {
            quad?;
            rows += 1;
            if rows > bound {
                return Ok(true);
            }
        }
    }
    Ok(false)
}

pub(crate) fn types_of(store: &super::SparqlStore, graph_name: &str, subject: &str) -> Vec<String> {
    let mut out: Vec<String> = store
        .store
        .quads_for_pattern(
            Some(NamedNodeRef::new_unchecked(subject).into()),
            Some(NamedNodeRef::new_unchecked(RDF_TYPE)),
            None,
            Some(graph(graph_name)),
        )
        .filter_map(|q| match q.ok()?.object {
            Term::NamedNode(n) => Some(n.into_string()),
            _ => None,
        })
        .collect();
    out.sort();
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
        assert_eq!(types(&store, SHARED_GRAPH, s), vec![TEXT_CONTENT, POST]);
    }

    /// A Local flag classifies in the all graph and not in the shared graph.
    #[test]
    fn local_evidence_stays_out_of_the_shared_graph() {
        let (store, signer) = store_with_rules();
        let s = "t://l";
        store
            .add_link(&link(&signer, s, FLAG, "t://text_block", LinkStatus::Local))
            .unwrap();
        store
            .add_link(&link(
                &signer,
                s,
                HAS_TEXT,
                "literal:string:x",
                LinkStatus::Shared,
            ))
            .unwrap();
        assert_eq!(all(&store, s), vec![TEXT_CONTENT, POST, TEXT_BLOCK]);
        assert_eq!(types(&store, SHARED_GRAPH, s), vec![TEXT_CONTENT, POST]);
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

    /// The rebuild after a bulk import reads the committed store and loads the derived quads in
    /// bulk; it derives what the incremental refresh and the rebuild in a transaction derive.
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
        let held_tx = rebuild(&mut tx, &rules()).unwrap();
        tx.commit().unwrap();
        assert_eq!(derived_quads(&store), incremental);
        let held = rebuild_committed(&store.store, &rules()).unwrap();
        assert_eq!(held, held_tx);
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

    /// A scoped rebuild writes its rows to the shadow graphs and swaps them in one
    /// transaction: a raw read of the derived graphs sees the old complete set until
    /// the swap commits, never a half-rewritten one.
    #[test]
    fn a_scoped_rebuild_publishes_its_rows_in_one_swap() {
        let (store, signer) = store_with_rules();
        // s0 carries text only: a Post member now, not once Post also needs an
        // image. s1 carries both: a member on either side.
        store
            .add_link(&link(
                &signer,
                "t://s0",
                HAS_TEXT,
                "literal:string:x",
                LinkStatus::Shared,
            ))
            .unwrap();
        for (p, o) in [(HAS_TEXT, "literal:string:x"), (HAS_IMAGE, "t://i.png")] {
            store
                .add_link(&link(&signer, "t://s1", p, o, LinkStatus::Shared))
                .unwrap();
        }
        let before = derived_quads(&store);
        TYPE_BEFORE_SWAP.with(|m| {
            *m.borrow_mut() = Some(Box::new(move |raw: &Store| {
                // A raw reader mid-rebuild still sees the old complete set.
                let mut now: Vec<String> = DERIVED_GRAPHS
                    .iter()
                    .flat_map(|name| {
                        raw.quads_for_pattern(None, None, None, Some(graph(name)))
                            .map(|q| q.unwrap().to_string())
                            .collect::<Vec<_>>()
                    })
                    .collect();
                now.sort();
                assert_eq!(now, before, "the swap has not run yet");
                // and the shadow graphs already hold the swap candidates.
                let staged = raw
                    .quads_for_pattern(
                        Some(NamedNodeRef::new_unchecked("t://s1").into()),
                        Some(NamedNodeRef::new_unchecked(RDF_TYPE)),
                        Some(NamedNodeRef::new_unchecked(POST).into()),
                        Some(graph(SHADOW_ALL_GRAPH)),
                    )
                    .count();
                assert_eq!(staged, 1, "s1's new Post row waits in the shadow");
            }));
        });
        let mut changed = rules();
        changed.classes[1].required.push(HAS_IMAGE.into());
        store.set_type_rules(changed).unwrap();
        assert_eq!(all(&store, "t://s0"), Vec::<String>::new());
        assert_eq!(all(&store, "t://s1"), vec![TEXT_CONTENT, IMAGE_POST, POST]);
        // The swap cleared the shadow graphs behind it.
        for (shadow, _) in SHADOW_GRAPHS {
            assert_eq!(
                store
                    .store
                    .quads_for_pattern(None, None, None, Some(graph(shadow)))
                    .count(),
                0
            );
        }
    }

    /// A scoped rebuild stages its current-value rows under shadow names, but the
    /// shared graph's evidence rule is still shared-only: a `local: true`
    /// property's value is never published into `ad4m://derived/current-shared`.
    #[test]
    fn a_scoped_rebuild_keeps_a_local_value_out_of_current_shared() {
        const NOTE: &str = "t://note";
        const CARD: &str = "t://Card";
        let signer = TestSigner::generate();
        let store = SparqlStore::new(None).unwrap();
        let card = |required: &[&str]| ClassRule {
            class: CARD.into(),
            flags: vec![(FLAG.into(), "t://card".into())],
            required: required.iter().map(|r| r.to_string()).collect(),
            single: vec![SingleProperty {
                predicate: NOTE.into(),
                local: true,
            }],
        };
        store
            .set_type_rules(TypeRules {
                classes: vec![card(&[HAS_TEXT])],
                ..TypeRules::default()
            })
            .unwrap();
        // s is a Card on shared evidence — flag, text and image are Shared —
        // while its note is a Local link.
        for (p, o, status) in [
            (FLAG, "t://card", LinkStatus::Shared),
            (HAS_TEXT, "literal:string:x", LinkStatus::Shared),
            (HAS_IMAGE, "t://i.png", LinkStatus::Shared),
            (NOTE, "literal:string:secret", LinkStatus::Local),
        ] {
            store
                .add_link(&link(&signer, "t://s", p, o, status))
                .unwrap();
        }
        let held = |name: &str| -> usize {
            store
                .store
                .quads_for_pattern(
                    Some(NamedNodeRef::new_unchecked("t://s").into()),
                    Some(NamedNodeRef::new_unchecked(NOTE)),
                    None,
                    Some(graph(name)),
                )
                .count()
        };
        assert_eq!(held(current::SHARED_GRAPH), 0);
        assert_eq!(held(current::ALL_GRAPH), 1);

        // The shape change rebuilds Card: its current-value rows are derived
        // into the shadow graphs and swapped in.
        store
            .set_type_rules(TypeRules {
                classes: vec![card(&[HAS_TEXT, HAS_IMAGE])],
                ..TypeRules::default()
            })
            .unwrap();
        assert_eq!(
            held(current::SHARED_GRAPH),
            0,
            "the local-only value stayed out of the shared graph"
        );
        assert_eq!(held(current::ALL_GRAPH), 1);
    }
}
