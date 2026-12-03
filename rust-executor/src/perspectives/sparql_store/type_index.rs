//! The type index: `rdf:type` as a derived, materialised view of structural membership.
//!
//! Membership stays what it is in `subject_classes_of`: a subject is an instance of a class
//! when it carries the class's flags and its required predicates. Several classes per subject
//! are allowed. This module only keeps the answer in the store, so a reader asks one triple
//! `?s rdf:type <Class>` and not a join over the shape.
//!
//! **Never written by apps.** The triples live in two named graphs. No link read, no export, no
//! gossip and no link query reads a named graph, so a derived triple is never signed or sent.
//! The executor writes them, in the same transaction as the link that changed them.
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
//!   links, in the same transaction. A link whose predicate no rule names costs nothing. A
//!   link that only gives a creation time (an abstract class) costs one index read when it is
//!   later than the creation time.
//! - A shape is added or changed: the perspective gives the store new [`TypeRules`], and
//!   [`rebuild`] computes every subject again.

use super::current::{self, SingleProperty};
use super::datasets::{index_all_reifiers, tx_link_quads};
use super::facts::{timestamp_literal, timestamp_text};
use super::{
    annotation_values, is_link_metadata, status_str, target_to_storage_term, ONT_PROOF_VALID,
    ONT_STATUS, ONT_TIMESTAMP, RDF_REIFIES,
};
use crate::perspectives::scope_index::writer::{Apply, ViewState};
use crate::perspectives::scope_index::{class_key, parse_timestamp, ClassId, ScopeIndex};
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

/// What a subject must carry to be an instance of `class`, and which of its links give its
/// creation time.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ClassRule {
    pub class: String,
    /// `(predicate, target)` pairs: a flag matches one fixed pair.
    pub flags: Vec<(String, String)>,
    /// Predicates that must be present, with any target.
    pub required: Vec<String>,
    /// The single-valued properties: a member gets a current value for each.
    pub single: Vec<SingleProperty>,
    /// The predicates of the links that hydration reads for an instance, sorted. The earliest
    /// of these links is the creation time of the instance. A query over an abstract class
    /// orders by it.
    pub hydrated: Vec<String>,
    /// The `local: true` predicates, sorted. Only `Local` links on them give a creation time.
    pub local: Vec<String>,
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

    /// Whether `class` is one of the concrete classes of an abstract class.
    fn in_abstract(&self, class: &str) -> bool {
        self.abstracts
            .iter()
            .any(|(_, concrete)| concrete.iter().any(|c| c == class))
    }

    /// Whether a link with `predicate` can change a member's key in an abstract class, which
    /// orders by creation time.
    fn orders(&self, predicate: &str) -> bool {
        self.classes.iter().any(|rule| {
            rule.hydrated.iter().any(|p| p == predicate) && self.in_abstract(&rule.class)
        })
    }

    /// The abstract class whose concrete classes are exactly `classes`. Two abstract classes
    /// with the same concrete classes have the same members with the same keys.
    pub fn abstract_over(&self, classes: &BTreeSet<&str>) -> Option<&str> {
        self.abstracts
            .iter()
            .find(|(_, concrete)| {
                concrete.iter().map(String::as_str).collect::<BTreeSet<_>>() == *classes
            })
            .map(|(abstract_class, _)| abstract_class.as_str())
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
            if rule.flags.is_empty() && rule.required.is_empty() {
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

/// One counting reifier of a link.
pub(super) struct Evidence {
    pub(super) target: Term,
    /// The time in the usual text of a link time ([`super::facts`]), so the order of the texts
    /// is the order of the instants. Empty when the reifier holds none.
    pub(super) timestamp: String,
    pub(super) shared: bool,
    pub(super) local: bool,
}

/// The counting reifiers of `triple`.
fn triple_evidence(
    tx: &Transaction<'_>,
    #[allow(unused_variables)] rules: &TypeRules,
    triple: Triple,
) -> Result<Vec<Evidence>, Error> {
    let target = triple.object.clone();
    let mut out = Vec::new();
    for reifier in tx_link_quads(
        tx,
        None,
        Some(NamedNodeRef::new_unchecked(RDF_REIFIES)),
        Some(Term::Triple(Box::new(triple)).as_ref()),
    )? {
        let NamedOrBlankNode::NamedNode(reifier) = reifier.subject else {
            continue;
        };
        let verified = annotation_values(tx, &reifier, ONT_PROOF_VALID)?
            .iter()
            .any(|v| v == "true");
        #[cfg(test)]
        let verified = verified || rules.fixture == Some(true);
        if !verified {
            continue;
        }
        let status = annotation_values(tx, &reifier, ONT_STATUS)?;
        let has = |wanted: LinkStatus| status.iter().any(|v| v == status_str(&wanted));
        out.push(Evidence {
            target: target.clone(),
            timestamp: annotation_values(tx, &reifier, ONT_TIMESTAMP)?
                .into_iter()
                .max()
                .unwrap_or_default(),
            shared: has(LinkStatus::Shared),
            local: has(LinkStatus::Local),
        });
    }
    Ok(out)
}

/// The counting reifiers of `subject` and `predicate`.
fn evidence(
    tx: &Transaction<'_>,
    rules: &TypeRules,
    subject: &NamedNode,
    predicate: &str,
) -> Result<Vec<Evidence>, Error> {
    let p = NamedNode::new_unchecked(predicate);
    let mut out = Vec::new();
    for quad in tx_link_quads(tx, Some(subject.as_ref().into()), Some(p.as_ref()), None)? {
        let triple = Triple::new(subject.clone(), p.clone(), quad.object);
        out.extend(triple_evidence(tx, rules, triple)?);
    }
    Ok(out)
}

/// What the counting links of one subject say in one view: for each predicate its targets, and
/// the earliest timestamp of the counting links.
#[derive(Default)]
struct Facts {
    terms: HashMap<String, Vec<Term>>,
    /// Earliest timestamp of the counting links of a predicate, any target.
    first_by_predicate: HashMap<String, String>,
    /// Earliest timestamp of the counting links of one `(predicate, target)` pair.
    first_by_triple: HashMap<(String, Term), String>,
}

fn earlier(slot: &mut Option<String>, ts: &str) {
    if slot.as_deref().is_none_or(|held| ts < held) {
        *slot = Some(ts.to_string());
    }
}

/// Keep the earliest time of `key`.
fn keep_earliest<K: std::hash::Hash + Eq>(map: &mut HashMap<K, String>, key: K, ts: &str) {
    let held = map.entry(key).or_insert_with(|| ts.to_string());
    if ts < held.as_str() {
        *held = ts.to_string();
    }
}

impl Facts {
    fn add(&mut self, predicate: &str, link: &Evidence) {
        self.terms
            .entry(predicate.to_string())
            .or_default()
            .push(link.target.clone());
        if !link.timestamp.is_empty() {
            keep_earliest(
                &mut self.first_by_predicate,
                predicate.to_string(),
                &link.timestamp,
            );
            keep_earliest(
                &mut self.first_by_triple,
                (predicate.to_string(), link.target.clone()),
                &link.timestamp,
            );
        }
    }
}

/// The time that orders the members of a class: the earliest counting link of its probe, the
/// first flag (that exact triple), else the first required predicate (any target). This is the
/// probe the model query reads (`sparql_builder::build_timestamp_probe`).
fn probe_time(rule: &ClassRule, facts: &Facts) -> Option<String> {
    if let Some((p, v)) = rule.flags.first() {
        facts
            .first_by_triple
            .get(&(p.clone(), target_to_storage_term(v)))
            .cloned()
    } else {
        let p = rule.required.first()?;
        facts.first_by_predicate.get(p).cloned()
    }
}

/// The counting facts of `subject` on the predicates the rules read, from all counting links and
/// from the counting `Shared` ones.
fn facts(
    tx: &Transaction<'_>,
    rules: &TypeRules,
    subject: &NamedNode,
) -> Result<(Facts, Facts), Error> {
    let mut all = Facts::default();
    let mut shared = Facts::default();
    for predicate in rules.predicates() {
        for link in evidence(tx, rules, subject, predicate)? {
            if link.shared {
                shared.add(predicate, &link);
            }
            all.add(predicate, &link);
        }
    }
    Ok((all, shared))
}

/// The `(parent, relation)` of every counting link `<parent> <relation> <member>`: from all
/// counting links, and from the counting `Shared` ones.
#[allow(clippy::type_complexity)]
fn parents(
    tx: &Transaction<'_>,
    rules: &TypeRules,
    member: &NamedNode,
) -> Result<(Vec<(String, String)>, Vec<(String, String)>), Error> {
    let mut all = Vec::new();
    let mut shared = Vec::new();
    let object: Term = member.clone().into();
    for quad in tx_link_quads(tx, None, None, Some(object.as_ref()))? {
        let NamedOrBlankNode::NamedNode(parent) = quad.subject.clone() else {
            continue;
        };
        if is_link_metadata(quad.predicate.as_str()) {
            continue;
        }
        let links = triple_evidence(
            tx,
            rules,
            Triple::new(parent.clone(), quad.predicate.clone(), object.clone()),
        )?;
        let pair = (parent.into_string(), quad.predicate.into_string());
        if links.iter().any(|r| r.shared) {
            shared.push(pair.clone());
        }
        if !links.is_empty() {
            all.push(pair);
        }
    }
    Ok((all, shared))
}

fn graph(name: &str) -> GraphNameRef<'_> {
    GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(name))
}

/// The creation time of `subject` as an instance of `rule`: the earliest counting link on the
/// predicates that hydration reads, in the view of all links and in the view of `Shared`
/// links. This is `sparql_builder::created_at_query`.
fn creation_times(
    tx: &Transaction<'_>,
    rules: &TypeRules,
    rule: &ClassRule,
    subject: &NamedNode,
) -> Result<(Option<String>, Option<String>), Error> {
    let mut all: Option<String> = None;
    let mut shared: Option<String> = None;
    for predicate in &rule.hydrated {
        let local_only = rule.local.contains(predicate);
        for link in evidence(tx, rules, subject, predicate)? {
            if link.timestamp.is_empty() || (local_only && !link.local) {
                continue;
            }
            earlier(&mut all, &link.timestamp);
            if link.shared {
                earlier(&mut shared, &link.timestamp);
            }
        }
    }
    Ok((all, shared))
}

/// The classes of a subject in one view with their times. For a concrete class, the probe
/// time. For an abstract class, the creation time of its concrete classes the subject is in:
/// `None` when they do not give one same time (then the key cannot be exact, because the
/// query chooses which class it reads the record as).
fn class_times(
    rules: &TypeRules,
    types: &BTreeSet<String>,
    facts: &Facts,
    created: &HashMap<&str, Option<String>>,
) -> Vec<(String, Option<String>)> {
    let mut out = Vec::new();
    for class in types {
        if let Some(rule) = rules.classes.iter().find(|r| r.class == *class) {
            out.push((class.clone(), probe_time(rule, facts)));
            continue;
        }
        let mut times = rules
            .abstracts
            .iter()
            .filter(|(abstract_class, _)| abstract_class == class)
            .flat_map(|(_, concrete)| concrete)
            .filter(|c| types.contains(*c))
            .map(|c| created.get(c.as_str()).cloned().flatten());
        let first = times.next().flatten();
        let same = times.all(|t| t == first);
        out.push((class.clone(), first.filter(|_| same)));
    }
    out
}

/// Compute the classes of `subject` again. When `rewrite`, write them and the current values in
/// the derived graphs. Give the scope index the state of the subject: its classes with their
/// times and its parents.
fn refresh_member(
    aux: &mut Apply<'_, '_>,
    rules: &TypeRules,
    subject: &NamedNode,
    rewrite: bool,
) -> Result<(), Error> {
    let rdf_type = NamedNodeRef::new_unchecked(RDF_TYPE);
    let (all, shared, parents_all, parents_shared) = {
        let tx = &*aux.tx();
        let (all, shared) = facts(tx, rules, subject)?;
        let (pa, ps) = parents(tx, rules, subject)?;
        (all, shared, pa, ps)
    };
    let types_all = rules.classify(&all.terms);
    let types_shared = rules.classify(&shared.terms);
    let mut created_all: HashMap<&str, Option<String>> = HashMap::new();
    let mut created_shared: HashMap<&str, Option<String>> = HashMap::new();
    for rule in &rules.classes {
        if !types_all.contains(&rule.class) || !rules.in_abstract(&rule.class) {
            continue;
        }
        let (a, s) = creation_times(aux.tx(), rules, rule, subject)?;
        created_all.insert(&rule.class, a);
        created_shared.insert(&rule.class, s);
    }
    if rewrite {
        let tx = aux.tx();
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
        for (types_graph, values_graph, types) in [
            (ALL_GRAPH, current::ALL_GRAPH, &types_all),
            (SHARED_GRAPH, current::SHARED_GRAPH, &types_shared),
        ] {
            for class in types {
                tx.insert(QuadRef::new(
                    subject.as_ref(),
                    rdf_type,
                    NamedNodeRef::new_unchecked(class),
                    graph(types_graph),
                ));
            }
            for property in rules.singles(types) {
                let values = evidence(tx, rules, subject, &property.predicate)?;
                current::write(tx, values_graph, subject, &property, &values);
            }
        }
    }
    aux.set_member(
        subject.as_str(),
        &[
            ViewState {
                graph: ALL_GRAPH,
                classes: class_times(rules, &types_all, &all, &created_all),
                parents: parents_all,
            },
            ViewState {
                graph: SHARED_GRAPH,
                classes: class_times(rules, &types_shared, &shared, &created_shared),
                parents: parents_shared,
            },
        ],
    )
}

/// Recompute the classes of the sources of the changed links, and the scopes of their targets.
/// Call it before the commit of the transaction that wrote or removed the links. `changed`
/// gives `(source, predicate, target, timestamp)`.
pub fn refresh<'a>(
    aux: &mut Apply<'_, '_>,
    rules: &TypeRules,
    changed: impl IntoIterator<Item = (&'a str, &'a str, &'a str, &'a str)>,
) -> Result<(), Error> {
    if rules.classes.is_empty() {
        return Ok(());
    }
    let mut sources: BTreeSet<String> = BTreeSet::new();
    let mut members: BTreeSet<String> = BTreeSet::new();
    // Sources whose links give a creation time and no class, with the earliest changed link.
    let mut reordered: HashMap<&str, String> = HashMap::new();
    for (source, predicate, target, timestamp) in changed {
        if rules.reads(predicate) {
            sources.insert(source.to_string());
            members.insert(source.to_string());
        } else if rules.orders(predicate) {
            // The text the store gives back for the instant, so the texts sort as the instants.
            let stored = timestamp_text(&timestamp_literal(timestamp));
            keep_earliest(&mut reordered, source, &stored);
        }
        if !is_link_metadata(predicate) {
            if let Term::NamedNode(object) = target_to_storage_term(target) {
                members.insert(object.into_string());
            }
        }
    }
    // A link later than every creation time a member has does not move its key, so a large
    // collection is not read again for each link that goes into it.
    let abstract_ids: Vec<ClassId> = rules
        .abstracts
        .iter()
        .flat_map(|(abstract_class, _)| {
            [ALL_GRAPH, SHARED_GRAPH].map(|name| ClassId::of(&class_key(name, abstract_class)))
        })
        .collect();
    for (source, timestamp) in reordered {
        let moves = match aux.latest_time(source, &abstract_ids)? {
            None => false,
            Some(None) => true,
            Some(Some(latest)) => {
                let (t_ms, canonical) = parse_timestamp(&timestamp);
                !canonical || t_ms <= latest
            }
        };
        if moves {
            members.insert(source.to_string());
        }
    }
    for member in members {
        let is_source = sources.contains(&member);
        // A member that is no source of a class predicate keeps its classes: without entries
        // it is not in a class.
        if !is_source && !aux.has_entries(&member)? {
            continue;
        }
        // `new_unchecked` as the store writes links: a legacy-spelled id (`literal://string:x`)
        // does not parse as an IRI and is a subject all the same.
        refresh_member(aux, rules, &NamedNode::new_unchecked(member), is_source)?;
    }
    Ok(())
}

/// Throw the derived graphs and the scope index away and compute every subject again with
/// `rules`, and every link scope again. The `rdfs:subClassOf` statements of the abstract classes are written in both graphs.
/// Returns how many `rdf:type` triples the shared-or-local graph holds.
pub fn rebuild(tx: &mut Transaction<'_>, store: &Store, rules: &TypeRules) -> Result<usize, Error> {
    for name in [
        SHARED_GRAPH,
        ALL_GRAPH,
        current::SHARED_GRAPH,
        current::ALL_GRAPH,
    ] {
        let old: Vec<Quad> = tx
            .quads_for_pattern(None, None, None, Some(graph(name)))
            .collect::<Result<_, _>>()?;
        for quad in &old {
            tx.remove(quad);
        }
    }
    ScopeIndex::clear_tx(store, tx)?;
    // The link scopes do not depend on the rules, but the clear removes them.
    index_all_reifiers(tx)?;
    let mut aux = Apply::new(tx, store, true);
    // A subject of a class carries every predicate of the class, so one predicate per class
    // finds all candidates.
    let mut subjects: BTreeSet<NamedNode> = BTreeSet::new();
    for rule in &rules.classes {
        let first = rule
            .flags
            .first()
            .map(|(p, _)| p.as_str())
            .or_else(|| rule.required.first().map(String::as_str));
        let Some(p) = first.map(NamedNode::new_unchecked) else {
            continue;
        };
        for quad in tx_link_quads(aux.tx(), None, Some(p.as_ref()), None)? {
            if let NamedOrBlankNode::NamedNode(s) = quad.subject {
                subjects.insert(s);
            }
        }
    }
    for subject in &subjects {
        refresh_member(&mut aux, rules, subject, true)?;
    }
    let tx = aux.tx();
    let sub = NamedNodeRef::new_unchecked(RDFS_SUBCLASS_OF);
    for (abstract_class, concrete) in &rules.abstracts {
        let Ok(a) = NamedNode::new(abstract_class) else {
            continue;
        };
        for class in concrete {
            let Ok(c) = NamedNode::new(class) else {
                continue;
            };
            for name in [SHARED_GRAPH, ALL_GRAPH] {
                tx.insert(QuadRef::new(c.as_ref(), sub, a.as_ref(), graph(name)));
            }
        }
    }
    let rdf_type = NamedNodeRef::new_unchecked(RDF_TYPE);
    Ok(tx
        .quads_for_pattern(None, Some(rdf_type), None, Some(graph(ALL_GRAPH)))
        .count())
}

/// The classes `subject` has in the named derived graph, sorted: the concrete classes and the
/// abstract ones.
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
                    ..ClassRule::default()
                },
                ClassRule {
                    class: POST.into(),
                    required: vec![HAS_TEXT.into()],
                    ..ClassRule::default()
                },
                ClassRule {
                    class: IMAGE_POST.into(),
                    flags: vec![],
                    required: vec![HAS_TEXT.into(), HAS_IMAGE.into()],
                    ..ClassRule::default()
                },
                ClassRule {
                    class: MESSAGE.into(),
                    flags: vec![],
                    required: vec!["t://body".into()],
                    ..ClassRule::default()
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
