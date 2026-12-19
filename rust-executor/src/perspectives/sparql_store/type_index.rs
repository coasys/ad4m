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
//! - A shape is added or changed: the perspective gives the store new [`TypeRules`], and
//!   [`rebuild_committed`] computes every subject again from the committed links. It loads the
//!   derived quads through the bulk loader, in one ingest: a transaction's write batch would
//!   slow every read of the rebuild and its commit, both growing faster than the number of
//!   subjects. The graphs are empty until the ingest, so the store is `types_dirty` meanwhile
//!   and readers use structural membership. [`rebuild`] does the same inside a transaction, for
//!   a caller that has links to write first (reload, restore).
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

/// How many subjects a rebuild derives before it hands their quads on.
const REBUILD_CHUNK: usize = 16384;

/// The subjects a rebuild computes: those that carry the first predicate of a class. A subject
/// of a class carries every predicate of the class, so one predicate per class finds all
/// candidates.
fn candidates<R: QuadReader + ?Sized>(
    reader: &R,
    rules: &TypeRules,
) -> Result<Vec<NamedNode>, Error> {
    // Classes often share their first predicate: scan each one once.
    let firsts: BTreeSet<&str> = rules
        .classes
        .iter()
        .filter_map(|rule| {
            rule.flags
                .first()
                .map(|(p, _)| p.as_str())
                .or_else(|| rule.required.first().map(String::as_str))
        })
        .collect();
    let mut subjects: BTreeSet<NamedNode> = BTreeSet::new();
    for p in firsts.into_iter().map(NamedNode::new_unchecked) {
        for quad in reader.quads(None, Some(p.as_ref()), None) {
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
/// writing `tx`: for a caller whose links are not committed yet. The `rdfs:subClassOf`
/// statements of the abstract classes are written in both graphs. Returns how many `rdf:type`
/// triples the shared-or-local graph holds.
pub fn rebuild(tx: &mut Transaction<'_>, rules: &TypeRules) -> Result<usize, Error> {
    for name in DERIVED_GRAPHS {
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
/// are read from the store, so no read merges with a write batch, and the derived quads go in
/// through the bulk loader, which ingests them in one commit: neither a transaction's batch
/// nor its commit grows with the number of subjects. The graphs are cleared first, so
/// **readers see no index until the loader commits**: the caller holds the writer lock and has
/// the store `types_dirty`, which sends readers to the structural membership meanwhile.
pub fn rebuild_committed(store: &Store, rules: &TypeRules) -> Result<usize, Error> {
    for name in DERIVED_GRAPHS {
        store.clear_graph(graph(name))?;
    }
    let mut loader = store.bulk_loader();
    let mut held = 0;
    let cands = candidates(store, rules)?;
    for chunk in cands.chunks(REBUILD_CHUNK) {
        // The reads of a subject do not depend on another's: every core derives a share.
        #[cfg(not(target_arch = "wasm32"))]
        let parts: Vec<_> = {
            use rayon::prelude::*;
            chunk
                .par_chunks(REBUILD_CHUNK / 64)
                .map(|share| derive_chunk(store, rules, share))
                .collect()
        };
        #[cfg(target_arch = "wasm32")]
        let parts = vec![derive_chunk(store, rules, chunk)];
        for part in parts {
            let (quads, count) = part?;
            held += count;
            loader.load_quads(quads)?;
        }
    }
    loader.load_quads(abstract_quads(rules))?;
    loader.commit()?;
    Ok(held)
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

    /// A rebuild that clears the graphs before it loads them must not leave readers on a
    /// half-built index: the store is dirty while it runs, and as dirty after as before.
    #[test]
    fn installing_rules_keeps_the_dirty_flag_it_found() {
        let store = SparqlStore::new(None).unwrap();
        let generation = store.invalidate_types();
        store.set_type_rules(rules()).unwrap();
        assert!(store.types_dirty());
        store.publish_types(generation, Ok(rules())).unwrap();
        assert!(!store.types_dirty());
        let mut changed = rules();
        changed.classes[1].required.push(HAS_IMAGE.into());
        store.set_type_rules(changed).unwrap();
        assert!(!store.types_dirty());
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
