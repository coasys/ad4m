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
//!   links, in the same transaction. A link whose predicate no rule names costs nothing.
//! - A shape is added or changed: the perspective gives the store new [`TypeRules`], and
//!   [`rebuild`] computes every subject again.
//! - The executor starts: the store holds no rules, so the perspective gives them when it
//!   opens a stored store (`initialize_from_db`), after the start-up sweep and migrations,
//!   which do not refresh the index themselves.

use super::current::{self, SingleProperty};
use super::{
    annotation_values, status_str, target_to_storage_term, ONT_PROOF_VALID, ONT_STATUS,
    ONT_TIMESTAMP, RDF_REIFIES,
};
use crate::types::LinkStatus;
use anyhow::Error;
use oxigraph::model::*;
use oxigraph::store::Transaction;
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

/// The counting reifiers of `subject` and `predicate`.
fn evidence(
    tx: &Transaction<'_>,
    #[allow(unused_variables)] rules: &TypeRules,
    subject: &NamedNode,
    predicate: &str,
) -> Result<Vec<Evidence>, Error> {
    let p = NamedNode::new_unchecked(predicate);
    let mut out = Vec::new();
    for quad in tx.quads_for_pattern(
        Some(subject.as_ref().into()),
        Some(p.as_ref()),
        None,
        Some(GraphNameRef::DefaultGraph),
    ) {
        let target = quad?.object;
        let triple = Triple::new(subject.clone(), p.clone(), target.clone());
        for reifier in tx.quads_for_pattern(
            None,
            Some(NamedNodeRef::new_unchecked(RDF_REIFIES)),
            Some(Term::Triple(Box::new(triple)).as_ref()),
            Some(GraphNameRef::DefaultGraph),
        ) {
            let NamedOrBlankNode::NamedNode(reifier) = reifier?.subject else {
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
    }
    Ok(out)
}

type CountingFacts = Result<(HashMap<String, Vec<Term>>, HashMap<String, Vec<Term>>), Error>;

/// The counting facts of `subject` on the predicates the rules read: for each predicate its
/// targets, from all counting links and from the counting `Shared` ones.
fn facts(
    tx: &Transaction<'_>,
    rules: &TypeRules,
    subject: &NamedNode,
) -> CountingFacts {
    let mut all: HashMap<String, Vec<Term>> = HashMap::new();
    let mut shared: HashMap<String, Vec<Term>> = HashMap::new();
    for predicate in rules.predicates() {
        for link in evidence(tx, rules, subject, predicate)? {
            if link.shared {
                shared
                    .entry(predicate.to_string())
                    .or_default()
                    .push(link.target.clone());
            }
            all.entry(predicate.to_string())
                .or_default()
                .push(link.target);
        }
    }
    Ok((all, shared))
}

fn graph(name: &str) -> GraphNameRef<'_> {
    GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(name))
}

/// Compute the classes and the current values of `subject` again and write them in the
/// derived graphs.
fn refresh_one(
    tx: &mut Transaction<'_>,
    rules: &TypeRules,
    subject: &NamedNode,
) -> Result<(), Error> {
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
    let (all, shared) = facts(tx, rules, subject)?;
    for (types_graph, values_graph, facts) in [
        (ALL_GRAPH, current::ALL_GRAPH, all),
        (SHARED_GRAPH, current::SHARED_GRAPH, shared),
    ] {
        let types = rules.classify(&facts);
        for class in &types {
            tx.insert(QuadRef::new(
                subject.as_ref(),
                rdf_type,
                NamedNodeRef::new_unchecked(class),
                graph(types_graph),
            ));
        }
        for property in rules.singles(&types) {
            let evidence = evidence(tx, rules, subject, &property.predicate)?;
            current::write(tx, values_graph, subject, &property, &evidence);
        }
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

/// Throw the derived graphs away and compute every subject again with `rules`. The
/// `rdfs:subClassOf` statements of the abstract classes are written in both graphs. Returns how
/// many `rdf:type` triples the shared-or-local graph holds.
pub fn rebuild(tx: &mut Transaction<'_>, rules: &TypeRules) -> Result<usize, Error> {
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
        for quad in tx.quads_for_pattern(
            None,
            Some(p.as_ref()),
            None,
            Some(GraphNameRef::DefaultGraph),
        ) {
            if let NamedOrBlankNode::NamedNode(s) = quad?.subject {
                subjects.insert(s);
            }
        }
    }
    for subject in &subjects {
        refresh_one(tx, rules, subject)?;
    }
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
