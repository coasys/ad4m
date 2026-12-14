//! The type index: `rdf:type` as a derived, materialised view of structural membership.
//!
//! Membership stays what it is in `subject_classes_of`: a subject is an instance of a class
//! when it carries the class's fixed-value constraints and its required predicates. Several
//! classes per subject are allowed. This module only keeps the answer in the store, so a reader
//! asks one triple `?s rdf:type <Class>` and not a join over the shape.
//!
//! **Since.** Beside `rdf:type` each member gets `?s <ad4m://derived/since/Class> ?time`
//! ([`since_predicate`]): the latest, over the class's constraints (each fixed-value constraint
//! and each required predicate), of that constraint's earliest counting link. It is the one
//! definition of when a subject became a member. The scope index (its time key) and the SPARQL
//! time probe both read it, so both orders agree. A class with no constraint has no members here
//! and no `since`.
//!
//! **Never written by apps.** The triples live in a named graph, [`ALL_GRAPH`]. No link read, no
//! export, no gossip and no link query reads a named graph, so a derived triple is never signed
//! or sent. The executor writes them, in the same transaction as the link that changed them.
//!
//! **Evidence.** Only links that count (valid proof) give evidence. Each store has the graph for
//! the links it holds:
//! - The shared store holds `Shared` links only, so its graph is the classes of the shared
//!   evidence. Every reader sees it.
//! - A private store holds the `Local` links of one agent. For a subject it holds a
//!   fixed-value or required-property link of, its graph is worked out from its links *and the
//!   shared ones* (`peer` below): a class whose properties are some `Shared` and some `Local`
//!   still classifies. Only that agent's reads
//!   include the private store, so the facts that rest on a `Local` link stay with its author.
//!   A write of the shared store works the subjects it touched out again in every private store.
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
//! - A shape is added or changed: the perspective gives the store new [`TypeRules`], and
//!   [`rebuild`] computes every subject again.
//! - The executor starts: the store holds no rules in memory, so the perspective gives them
//!   when it opens a stored store (`initialize_from_db`), after the start-up sweep and
//!   migrations, which do not refresh the index themselves.
//!
//! **What it was built from.** [`rebuild`] records [`TypeRules::fingerprint`] in its own
//! transaction, and a store given rules with the recorded fingerprint is not rebuilt: writes
//! have kept the index up to date since. A write that does not (one before the store has rules,
//! a clear, a bulk load) removes the record, so the next install rebuilds.

use super::current::{self, SingleProperty};
use super::{
    annotation_values, status_str, target_to_storage_term, timestamp_literal, QuadSource,
    ONT_AUTHOR, ONT_STATUS, ONT_TIMESTAMP, RDF_REIFIES,
};
use crate::perspectives::scope_index::writer::{time_of, Record, Upkeep};
use crate::perspectives::scope_index::{BUILT_FROM_KEY, LAYOUT_VERSION};
use crate::types::LinkStatus;
use anyhow::Error;
use oxigraph::model::*;
use oxigraph::store::{Store, Transaction};
use std::collections::{BTreeMap, BTreeSet, HashMap};

/// The classes of the subjects of a store.
pub const ALL_GRAPH: &str = "ad4m://derived/all";
pub const RDF_TYPE: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type";
pub const RDFS_SUBCLASS_OF: &str = "http://www.w3.org/2000/01/rdf-schema#subClassOf";

/// The version of what [`rebuild`] writes. Raise it when a rebuild of the same links with the
/// same rules would write something else (another membership or current-value rule, another
/// derived triple or index key), so that every stored perspective is rebuilt once.
const DERIVATION: u32 = 2;

/// The predicate of the derived triple that dates a member of `class`: `<subject> <predicate>
/// "instant"^^xsd:dateTime`, written beside `rdf:type` in the graph of the type index.
pub fn since_predicate(class: &str) -> String {
    format!("{SINCE_PREFIX}{class}")
}

/// What every [`since_predicate`] starts with.
pub const SINCE_PREFIX: &str = "ad4m://derived/since/";

/// What a subject must carry to be an instance of `class`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ClassRule {
    pub class: String,
    /// `(predicate, target)` pairs: each is a fixed-value constraint, met by one fixed pair.
    pub flags: Vec<(String, String)>,
    /// Predicates that must be present, with any target.
    pub required: Vec<String>,
    /// The single-valued properties: a member gets a current value for each.
    pub single: Vec<SingleProperty>,
}

impl ClassRule {
    /// Whether the rule constrains anything: a rule with no fixed-value constraint and no
    /// required predicate has no members in the type index.
    pub fn constrains(&self) -> bool {
        !self.flags.is_empty() || !self.required.is_empty()
    }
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
    /// What a store records as the rules its derived state was built from: a hash of a canonical
    /// serialisation. The classes, their fixed-value and required constraints, their single-valued
    /// predicates and the abstract classes are sorted, so the order a caller lists them in changes
    /// nothing. [`DERIVATION`] and the key layout of the scope index are part of it.
    pub fn fingerprint(&self) -> [u8; 32] {
        let classes: BTreeSet<_> = self
            .classes
            .iter()
            .map(|rule| {
                let flags: BTreeSet<&(String, String)> = rule.flags.iter().collect();
                let required: BTreeSet<&String> = rule.required.iter().collect();
                let single: BTreeSet<(&String, bool)> = rule
                    .single
                    .iter()
                    .map(|s| (&s.predicate, s.local))
                    .collect();
                (&rule.class, flags, required, single)
            })
            .collect();
        let abstracts: BTreeSet<_> = self
            .abstracts
            .iter()
            .map(|(class, concrete)| (class, concrete.iter().collect::<BTreeSet<&String>>()))
            .collect();
        let canonical = serde_json::to_vec(&(DERIVATION, LAYOUT_VERSION, classes, abstracts))
            .expect("strings, numbers and booleans serialise");
        *blake3::hash(&canonical).as_bytes()
    }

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
            if !rule.constrains() {
                continue;
            }
            let flags = rule.flags.iter().all(|(p, v)| {
                let want = target_to_storage_term(v);
                facts.get(p).is_some_and(|have| have.contains(&want))
            });
            let required = rule
                .required
                .iter()
                .all(|p| facts.get(p).is_some_and(|have| !have.is_empty()));
            if flags && required {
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
}

/// One counting reifier of a subject and a predicate.
pub(super) struct Evidence {
    pub(super) target: Term,
    pub(super) timestamp: String,
    /// The link is `Local`: it sits in a private store.
    pub(super) local: bool,
    pub(super) author: String,
}

pub(super) const WIDE_TYPES: &str = "ad4m://internal/types";
pub(super) const WIDE_CURRENT: &str = "ad4m://internal/current";
fn outputs(wide: bool) -> (&'static str, &'static str) {
    if wide {
        (WIDE_TYPES, WIDE_CURRENT)
    } else {
        (ALL_GRAPH, current::ALL_GRAPH)
    }
}
fn inputs(wide: bool) -> impl Iterator<Item = GraphNameRef<'static>> {
    super::link_graphs()
        .into_iter()
        .take(if wide { 2 } else { 1 })
}
/// The counting reifiers of `subject` and `predicate` in `tx`, and in `peer` when the store is
/// a private store reading the shared links of the subject too.
fn evidence(
    wide: bool,
    tx: &Transaction<'_>,
    peer: Option<&Store>,
    subject: &NamedNode,
    predicate: &str,
) -> Result<Vec<Evidence>, Error> {
    let mut out = Vec::new();
    evidence_in(wide, tx, subject, predicate, &mut out)?;
    if let Some(peer) = peer {
        evidence_in(wide, peer, subject, predicate, &mut out)?;
    }
    Ok(out)
}

fn evidence_in<Q: QuadSource + ?Sized>(
    wide: bool,
    src: &Q,
    subject: &NamedNode,
    predicate: &str,
    out: &mut Vec<Evidence>,
) -> Result<(), Error> {
    let p = NamedNode::new_unchecked(predicate);
    for g in inputs(wide) {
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
                    author: annotation_values(src, &reifier, ONT_AUTHOR)?
                        .into_iter()
                        .min()
                        .unwrap_or_default(),
                });
            }
        }
    }
    Ok(())
}

/// The facts of `subject` the rules read: predicate to the targets of its counting links.
fn facts(
    wide: bool,
    tx: &Transaction<'_>,
    peer: Option<&Store>,
    rules: &TypeRules,
    subject: &NamedNode,
) -> Result<HashMap<String, Vec<Term>>, Error> {
    let mut all: HashMap<String, Vec<Term>> = HashMap::new();
    for predicate in rules.predicates() {
        for link in evidence(wide, tx, peer, subject, predicate)? {
            all.entry(predicate.to_string())
                .or_default()
                .push(link.target);
        }
    }
    Ok(all)
}

fn graph(name: &str) -> GraphNameRef<'_> {
    GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(name))
}

/// When a member first conformed to the class of `rule`, and by whom: the time and author of the
/// latest, over the constraints of the rule, of the constraint's earliest counting evidence. A
/// fixed-value constraint has the links of its predicate with its value as evidence, a required
/// predicate the links of the predicate. A time that is no instant is later than any instant.
/// The author is the smallest of those of the links at that time. `None` when a constraint has no
/// evidence (the subject is no member).
fn since_of(
    wide: bool,
    tx: &Transaction<'_>,
    peer: Option<&Store>,
    rule: &ClassRule,
    subject: &NamedNode,
) -> Result<Option<Since>, Error> {
    let fixed = rule
        .flags
        .iter()
        .map(|(p, v)| (p.as_str(), Some(target_to_storage_term(v))));
    let required = rule.required.iter().map(|p| (p.as_str(), None));
    let mut latest: Option<Since> = None;
    for (predicate, want) in fixed.chain(required) {
        let mut earliest: Option<Since> = None;
        for link in evidence(wide, tx, peer, subject, predicate)? {
            if want.as_ref().is_some_and(|want| &link.target != want) {
                continue;
            }
            let found = Since {
                timestamp: link.timestamp,
                author: link.author,
            };
            if earliest
                .as_ref()
                .is_none_or(|have| found.key() < have.key())
            {
                earliest = Some(found);
            }
        }
        let Some(earliest) = earliest else {
            return Ok(None);
        };
        let later = latest.as_ref().is_none_or(|have| {
            let (a, b) = (earliest.key(), have.key());
            (a.0, a.1) > (b.0, b.1) || (a.0, a.1) == (b.0, b.1) && a.2 < b.2
        });
        if later {
            latest = Some(earliest);
        }
    }
    Ok(latest)
}

/// The time and author of a member's `since` of a class.
struct Since {
    timestamp: String,
    author: String,
}

impl Since {
    /// The order of evidence: a time that is no instant after every instant, then the instant,
    /// then the author.
    fn key(&self) -> (bool, u64, &str) {
        let (time_ns, exact) = time_of(&self.timestamp);
        (!exact, time_ns, &self.author)
    }
}

/// Compute the classes and the current values of `subject` again and write them in the
/// derived graphs, and move its entries in the scope index to match. A private store (`peer` is
/// the shared store) works them out from its links and the shared ones. It keeps current values
/// only for a subject it holds a link of with a predicate the rules read, and classes (with their
/// index entries) only when such a link is a constraint of a class: a `linkStatus: local`
/// read selects a subject through such a link alone.
fn refresh_one(
    wide: bool,
    tx: &mut Transaction<'_>,
    up: &mut Upkeep,
    peer: Option<&Store>,
    rules: &TypeRules,
    subject: &NamedNode,
) -> Result<(), Error> {
    let (members, values) = outputs(wide);
    let rdf_type = NamedNodeRef::new_unchecked(RDF_TYPE);
    // The classes the admitted graph held: the scope index follows that graph only.
    let mut before: BTreeSet<String> = BTreeSet::new();
    for name in [members, values] {
        let stale: Vec<Quad> = tx
            .quads_for_pattern(Some(subject.as_ref().into()), None, None, Some(graph(name)))
            .collect::<Result<_, _>>()?;
        for quad in &stale {
            // The members graph holds the classes and the `since` of each; the values graph
            // the current values.
            let derived = name != members
                || quad.predicate.as_ref() == rdf_type
                || quad.predicate.as_str().starts_with(SINCE_PREFIX);
            if !derived {
                continue;
            }
            if name == ALL_GRAPH && quad.predicate.as_ref() == rdf_type {
                if let Term::NamedNode(class) = &quad.object {
                    before.insert(class.as_str().to_string());
                }
            }
            tx.remove(quad);
        }
    }
    // Whether the store holds a link of the subject that the rules read (current values), and
    // whether one of them is a constraint of a class (classes).
    let (read, keeps_classes) = match peer {
        None => (true, true),
        Some(_) => {
            let membership = rules.predicates();
            let (mut read, mut member) = (false, false);
            for g in inputs(wide) {
                for quad in tx.quads_for_pattern(Some(subject.as_ref().into()), None, None, Some(g))
                {
                    let predicate = quad?.predicate;
                    member = membership.contains(predicate.as_str());
                    read |= member || rules.reads(predicate.as_str());
                    if member {
                        break;
                    }
                }
                if member {
                    break;
                }
            }
            (read, member)
        }
    };
    let types = if read {
        rules.classify(&facts(wide, tx, peer, rules, subject)?)
    } else {
        BTreeSet::new()
    };
    // The `since` of each member class that has constraints (`None` for one of them that no
    // evidence supports: no member).
    let mut since: BTreeMap<&str, Since> = BTreeMap::new();
    if keeps_classes {
        for class in &types {
            tx.insert(QuadRef::new(
                subject.as_ref(),
                rdf_type,
                NamedNodeRef::new_unchecked(class),
                graph(members),
            ));
        }
        for rule in rules.classes.iter().filter(|r| r.constrains()) {
            if !types.contains(&rule.class) {
                continue;
            }
            if let Some(found) = since_of(wide, tx, peer, rule, subject)? {
                let predicate = NamedNode::new_unchecked(since_predicate(&rule.class));
                let literal = timestamp_literal(&found.timestamp);
                tx.insert(QuadRef::new(
                    subject.as_ref(),
                    predicate.as_ref(),
                    literal.as_ref(),
                    graph(members),
                ));
                since.insert(rule.class.as_str(), found);
            }
        }
    }
    for property in rules.singles(&types) {
        let evidence = evidence(wide, tx, peer, subject, &property.predicate)?;
        current::write(tx, values, subject, &property, &evidence);
    }
    // The index lists the members the derived graph holds, no others.
    if wide {
        return Ok(());
    }
    for rule in &rules.classes {
        let record = since.get(rule.class.as_str());
        if !rule.constrains() || !(record.is_some() || before.contains(&rule.class)) {
            continue;
        }
        up.set_member(
            tx,
            subject,
            &rule.class,
            record.map(|s| Record::of(&s.timestamp, &s.author)),
        )?;
    }
    Ok(())
}

/// Recompute the classes of the sources of the changed links. Call it before the commit of the
/// transaction that wrote or removed them, and after [`Upkeep::apply_links`] for the same
/// links. `changed` gives `(source, predicate)`. `peer` is the shared store when `tx` is a
/// transaction of a private store.
pub fn refresh<'a>(
    tx: &mut Transaction<'_>,
    up: &mut Upkeep,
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
        for wide in [false, true] {
            refresh_one(wide, tx, up, peer, rules, &NamedNode::new_unchecked(source))?;
        }
    }
    Ok(())
}

/// Throw the derived graphs and the scope index away and compute every subject again with
/// `rules`, and record their fingerprint in `tx`, so the record commits with what it describes.
/// `store` is the store `tx` belongs to, and `tx` has written no index entry yet: it may have
/// written links ([`SparqlStore::reload`]), which the rebuild reads. The
/// `rdfs:subClassOf` statements of the abstract classes are written by the shared store only
/// (`peer` is `None`): an overlay gives them to every caller. Returns how many `rdf:type`
/// triples the graph holds, and what the scope index did.
pub fn rebuild(
    tx: &mut Transaction<'_>,
    store: &Store,
    peer: Option<&Store>,
    rules: &TypeRules,
) -> Result<(usize, Upkeep), Error> {
    let mut up = Upkeep::default();
    crate::perspectives::scope_index::writer::wipe(store, tx)?;
    let held = rebuild_view(false, tx, &mut up, peer, rules)?;
    rebuild_view(true, tx, &mut up, peer, rules)?;
    up.fill_links(store, tx)?;
    tx.aux_put(&BUILT_FROM_KEY, &rules.fingerprint());
    Ok((held, up))
}

/// [`rebuild`] of one set of derived graphs: the admitted ones, or with `wide` the ones that
/// count all evidence. Returns how many `rdf:type` triples its graph holds.
fn rebuild_view(
    wide: bool,
    tx: &mut Transaction<'_>,
    up: &mut Upkeep,
    peer: Option<&Store>,
    rules: &TypeRules,
) -> Result<usize, Error> {
    let (members, values) = outputs(wide);
    for name in [members, values] {
        let old: Vec<Quad> = tx
            .quads_for_pattern(None, None, None, Some(graph(name)))
            .collect::<Result<_, _>>()?;
        for quad in &old {
            tx.remove(quad);
        }
    }
    // A subject of a class carries every predicate of the class, so one predicate per class
    // finds all candidates. A private store has links of a subject that carries only some of
    // them, so it looks at every predicate a rule reads, single-valued properties included.
    let mut subjects: BTreeSet<NamedNode> = BTreeSet::new();
    let mut predicates: BTreeSet<&str> = BTreeSet::new();
    if peer.is_some() {
        predicates.extend(rules.predicates());
        predicates.extend(
            rules
                .classes
                .iter()
                .flat_map(|rule| rule.single.iter().map(|s| s.predicate.as_str())),
        );
    } else {
        for rule in &rules.classes {
            let first = rule
                .flags
                .first()
                .map(|(p, _)| p.as_str())
                .or_else(|| rule.required.first().map(String::as_str));
            predicates.extend(first);
        }
    }
    for predicate in predicates {
        let p = NamedNode::new_unchecked(predicate);
        for g in inputs(wide) {
            for quad in tx.quads_for_pattern(None, Some(p.as_ref()), None, Some(g)) {
                if let NamedOrBlankNode::NamedNode(s) = quad?.subject {
                    subjects.insert(s);
                }
            }
        }
    }
    for subject in &subjects {
        refresh_one(wide, tx, up, peer, rules, subject)?;
    }
    if peer.is_none() {
        let sub = NamedNodeRef::new_unchecked(RDFS_SUBCLASS_OF);
        for (abstract_class, concrete) in &rules.abstracts {
            let Ok(a) = NamedNode::new(abstract_class) else {
                continue;
            };
            for class in concrete {
                let Ok(c) = NamedNode::new(class) else {
                    continue;
                };
                tx.insert(QuadRef::new(c.as_ref(), sub, a.as_ref(), graph(members)));
            }
        }
    }
    let rdf_type = NamedNodeRef::new_unchecked(RDF_TYPE);
    Ok(tx
        .quads_for_pattern(None, Some(rdf_type), None, Some(graph(members)))
        .count())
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
    use crate::perspectives::scope_index::Scope;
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
        store.set_type_rules(rules()).unwrap();
        assert_eq!(all(&store, s), vec![TEXT_CONTENT, POST]);
        let mut changed = rules();
        changed.classes[1].required.push(HAS_IMAGE.into());
        store.set_type_rules(changed).unwrap();
        assert!(all(&store, s).is_empty());
    }

    /// A private store that holds only a `Local` value of a single-valued property of a shared
    /// member lists no member: it classes none, so nothing would remove the entry when the shared
    /// links stop making one. Its caller's list is the shared one, on a write and on a rebuild.
    #[test]
    fn a_local_value_alone_puts_no_member_in_the_private_index() {
        const TITLE: &str = "t://title";
        let mut with_title = rules();
        with_title.classes[0].single = vec![SingleProperty {
            predicate: TITLE.into(),
            local: false,
        }];
        let store = SparqlStore::new(None).unwrap();
        store.set_type_rules(with_title.clone()).unwrap();
        let signer = TestSigner::generate();
        let s = "t://t";
        let flag = link(&signer, s, FLAG, "t://text_block", LinkStatus::Shared);
        let text = link(&signer, s, HAS_TEXT, "literal:string:x", LinkStatus::Shared);
        let title = link(&signer, s, TITLE, "literal:string:mine", LinkStatus::Local);
        for l in [&flag, &text, &title] {
            store.view_for(&signer.did).add_link(l).unwrap();
        }
        let class = Scope::Class {
            class: TEXT_BLOCK.into(),
        };
        let private = store.private.get(&title.author).expect("a private store");
        let listed = |store: &SparqlStore| store.scope_reader().count(&class).unwrap();
        assert_eq!((listed(&store), listed(&private)), (1, 0));

        with_title.classes[1].required.push(HAS_IMAGE.into());
        store.set_type_rules(with_title).unwrap();
        assert_eq!(
            (listed(&store), listed(&private)),
            (1, 0),
            "after a rebuild"
        );

        store.remove_link(&flag).unwrap();
        assert_eq!((listed(&store), listed(&private)), (0, 0));
    }

    /// Installing the rules the store already has does not rebuild its indexes (a shape change
    /// that leaves the rules as they are would otherwise rewrite every fact of the perspective);
    /// other rules do.
    #[test]
    fn the_rules_a_store_already_has_are_not_installed_again() {
        let (store, _) = store_with_rules();
        let before = store.rebuilds();
        store.set_type_rules(rules()).unwrap();
        assert_eq!(store.rebuilds(), before, "the same rules: no rebuild");
        assert!(store.scope_index.is_ready());
        let mut changed = rules();
        changed.classes[1].required.push(HAS_IMAGE.into());
        store.set_type_rules(changed.clone()).unwrap();
        assert_eq!(store.rebuilds(), before + 1, "other rules rebuild");
        store.set_type_rules(changed).unwrap();
        assert_eq!(store.rebuilds(), before + 1);
    }

    /// The fingerprint is of the rules, not of the order they are listed in; every part that
    /// changes what a rebuild writes changes it. The fixed-value constraints are a set: the
    /// `since` takes the latest of them whatever the order.
    #[test]
    fn the_fingerprint_is_of_the_rules_not_of_their_order() {
        let mut rules = rules();
        rules.classes[0]
            .flags
            .push((HAS_IMAGE.into(), "t://image".into()));
        rules
            .abstracts
            .push(("t://Other".into(), vec![POST.into()]));
        let of = rules.fingerprint();

        let mut reordered = rules.clone();
        reordered.classes.reverse();
        reordered.abstracts.reverse();
        for class in &mut reordered.classes {
            class.required.reverse();
            class.flags.reverse();
        }
        for (_, concrete) in &mut reordered.abstracts {
            concrete.reverse();
        }
        assert_eq!(reordered.fingerprint(), of);

        let changes: [fn(&mut TypeRules); 5] = [
            |r| r.classes[0].flags[0].1 = "t://else".into(),
            |r| r.classes[1].required.push(HAS_IMAGE.into()),
            |r| {
                r.classes[1].single.push(SingleProperty {
                    predicate: HAS_TEXT.into(),
                    local: false,
                })
            },
            |r| r.abstracts[0].1.truncate(1),
            |r| {
                r.classes.pop();
            },
        ];
        for (i, change) in changes.iter().enumerate() {
            let mut other = rules.clone();
            change(&mut other);
            assert_ne!(other.fingerprint(), of, "change {i}");
        }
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
}
