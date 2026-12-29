//! Resolve a URI to the subject classes it is an instance of.
//!
//! The mirror of this — "is this URI an instance of class X" — has existed since
//! the beginning as `isSubjectInstance`. The other direction had no answer at
//! all: `getSubjectClassMetadata` goes className → metadata and nothing goes
//! back. Callers needing it looped over every registered class asking the
//! yes/no question, one round trip per class per URI.
//!
//! # Membership
//!
//! Apps write no `rdf:type` triple for instances. Class membership is *structural*: a URI is
//! an instance of a class when it carries that class's required triples — its flags, and its
//! required properties ([`membership_triples`]). The executor keeps the answer as an index of
//! derived `rdf:type` triples (`sparql_store::type_index`), computed from this rule
//! ([`class_rules`]). A read of committed links asks the index
//! ([`indexed_class_iris_of`]).
//!
//! **Membership is not exclusive.** A subclass carries everything its parent requires,
//! so an `ImagePost` conforms to `Post` as well — and to any unrelated class
//! whose required set happens to be a subset. Membership is therefore genuinely
//! a *set*, and that set is what this module returns. Picking one member out of
//! it is a policy, not a fact, so this module does not pick: it orders the set
//! most specific first and leaves the choice to the caller.
//!
//! # Staged links
//!
//! The index holds committed links only. A caller whose links are staged in an open batch
//! uses [`subject_classes_of_with_pending`], which applies the rule in memory. Two queries
//! fetch the relevant triples of the whole batch of URIs:
//!
//! - flag predicates, with their objects, since a flag matches a fixed
//!   `(predicate, value)` pair;
//! - required-property predicates, without their objects, since only the
//!   predicate's presence is checked and hauling literal bodies back for a
//!   presence test wastes bandwidth on exactly the largest fields.
//!
//! Both are `VALUES`-bound to the URIs asked about, so neither scans the store.

use anyhow::Error;
use serde_json::Value;
use std::collections::{BTreeSet, HashMap, HashSet};

use super::model_query::sparql_builder::LinkGuard;
use super::model_query::types::{ModelShape, ShapeProperty, ShapeResolver};
use super::model_query::utils::looks_like_absolute_iri;
use super::shacl_parser::{class_name_of, ABSTRACT_PREDICATE};
use super::sparql_store::current::SingleProperty;
use super::sparql_store::type_index::{concrete_types_of, ClassRule, ALL_GRAPH};
#[cfg(test)]
use super::sparql_store::TypeDirtMark;
use super::sparql_store::{DirtSnapshot, EvalStop, SparqlStore};

/// Every subject class registered in this perspective.
///
/// The SHACL writer records each one as
/// `<namespace://ClassName> http://www.w3.org/1999/02/22-rdf-syntax-ns#type <ad4m://SubjectClass>`, so the class
/// names are the local parts of those subjects.
///
/// The registration triple joins a *counting* reifier, as every schema read
/// does: a link whose stored verdict does not count registers no class.
pub fn all_subject_class_names(stop: &EvalStop, store: &SparqlStore) -> Result<Vec<String>, Error> {
    let query = format!(
        r#"
        SELECT ?targetClass WHERE {{
            ?targetClass <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <ad4m://SubjectClass> .{type_guard}
        }}
    "#,
        type_guard = LinkGuard::default().join(
            "?_ga_type",
            "?targetClass",
            "<http://www.w3.org/1999/02/22-rdf-syntax-ns#type>",
            "<ad4m://SubjectClass>"
        ),
    );
    let rows: Vec<Value> = serde_json::from_str(&store.query(stop, &query)?)?;

    let mut names: Vec<String> = rows
        .iter()
        .filter_map(|r| r["targetClass"].as_str())
        .map(local_name)
        .filter(|n| !n.is_empty())
        .collect();
    names.sort();
    names.dedup();
    Ok(names)
}

/// Every registered class that is not abstract (#1435): the classes a record
/// can be classified as. An abstract class names what a record has, not what
/// it is, so it is never one of a record's classes. By target class IRI,
/// sorted. Two classes may share a name (`a://Task`, `b://Task`); each is its
/// own class here.
///
/// Every triple joins a counting reifier, inside the `MINUS` too (the
/// abstract index's rule): a marker that does not count makes no class
/// abstract, and a shape link that does not count marries the class to no
/// marked shape — neither one hides it from this list.
///
/// `MINUS`, not `FILTER NOT EXISTS`: the two agree here (the group shares
/// `?targetClass` with the outer pattern), but Oxigraph evaluates a reifier
/// join inside `NOT EXISTS` per class by scanning every reifier in the store
/// — a second per call in a perspective of a few thousand links, against
/// tens of milliseconds for `MINUS`.
pub fn concrete_subject_classes(
    stop: &EvalStop,
    store: &SparqlStore,
) -> Result<Vec<String>, Error> {
    let guard = LinkGuard::default();
    let query = format!(
        r#"
        SELECT ?targetClass WHERE {{
            ?targetClass <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <ad4m://SubjectClass> .{type_guard}
            MINUS {{
                ?targetClass <ad4m://shape> ?shape .{shape_guard}
                ?shape <{ABSTRACT_PREDICATE}> ?marker .{marker_guard}
            }}
        }}
    "#,
        type_guard = guard.join(
            "?_gc_type",
            "?targetClass",
            "<http://www.w3.org/1999/02/22-rdf-syntax-ns#type>",
            "<ad4m://SubjectClass>"
        ),
        shape_guard = guard.join("?_gc_shape", "?targetClass", "<ad4m://shape>", "?shape"),
        marker_guard = guard.join(
            "?_gc_marker",
            "?shape",
            &format!("<{ABSTRACT_PREDICATE}>"),
            "?marker"
        ),
    );
    let rows: Vec<Value> = serde_json::from_str(&store.query(stop, &query)?)?;
    let mut classes: Vec<String> = rows
        .iter()
        .filter_map(|r| r["targetClass"].as_str())
        .filter(|c| !class_name_of(c).is_empty())
        .map(str::to_string)
        .collect();
    classes.sort();
    classes.dedup();
    Ok(classes)
}

/// The type-index rule of each class in `classes`: its flags and required predicates, read
/// with [`membership_triples`]. A class the resolver does not know gets no rule.
pub(crate) fn class_rules(
    resolver: &dyn ShapeResolver,
    classes: impl IntoIterator<Item = String>,
) -> Vec<ClassRule> {
    let mut rules = Vec::new();
    for class in classes {
        let Ok(shape) = resolver.get_shape(&class) else {
            continue;
        };
        let mut rule = ClassRule {
            class,
            flags: Vec::new(),
            required: Vec::new(),
            single: single_valued(&shape),
        };
        let Some(triples) = required_triples(&shape) else {
            continue;
        };
        for (predicate, value) in triples {
            match value {
                Some(value) => rule.flags.push((predicate, value)),
                None => rule.required.push(predicate),
            }
        }
        rules.push(rule);
    }
    rules
}

/// The properties of `shape` that hold one value: not a flag, not a collection, written on
/// the instance itself and not computed by a getter. A predicate that a collection of the
/// class also reads has many values, so it is not one of them.
pub(crate) fn single_valued(shape: &ModelShape) -> Vec<SingleProperty> {
    // A to-one relation is a collection that holds one value, with a conformance getter.
    let many = |p: &ShapeProperty| p.is_collection && !p.is_scalar_relation;
    shape
        .properties
        .iter()
        .filter(|p| !many(p) && !p.is_flag)
        .filter(|p| p.getter.is_none() || p.is_scalar_relation)
        .filter(|p| p.direction.as_deref() != Some("reverse"))
        .filter(|p| looks_like_absolute_iri(&p.predicate))
        .filter(|p| {
            !shape
                .properties
                .iter()
                .any(|other| many(other) && other.predicate == p.predicate)
        })
        .map(|p| SingleProperty {
            predicate: p.predicate.clone(),
            local: p.local,
        })
        .collect()
}

pub(crate) fn local_name(uri: &str) -> String {
    if let Some(p) = uri.rfind('#') {
        return uri[p + 1..].to_string();
    }
    if let Some(p) = uri.rfind('/') {
        let after = &uri[p + 1..];
        if !after.is_empty() {
            return after.to_string();
        }
    }
    uri.to_string()
}

/// The triples an instance of this class must carry. This is the membership rule.
///
/// Flags contribute `(predicate, Some(value))`; required properties contribute
/// `(predicate, None)` — the value is whatever the instance holds, so only the
/// predicate's presence is checked. This mirrors what `isSubjectInstance` builds
/// its `ASK` from, so the two agree on what membership means.
///
/// The type index reads these: it compares stored terms, so a part that is not an
/// absolute IRI is matched as it is.
pub(crate) fn membership_triples(shape: &ModelShape) -> Vec<(String, Option<String>)> {
    let mut triples = Vec::new();
    for p in &shape.properties {
        if p.is_flag {
            // A flag with no fixed value pins nothing, so there is no triple to
            // require — that is not a reason to reject the class.
            if let Some(value) = p.initial_value.as_ref() {
                triples.push((p.predicate.clone(), Some(value.clone())));
            }
        } else if p.is_required && p.getter.is_none() {
            triples.push((p.predicate.clone(), None));
        }
    }
    triples
}

/// [`membership_triples`] for a query that writes them into SPARQL text, or `None`
/// when it cannot.
///
/// Every part of a required triple is emitted as an `<…>` IRIREF, where a
/// relative reference does not merely fail to match — it fails to *parse*, and
/// SPARQL rejects the whole query. A class carrying one is therefore dropped
/// entirely rather than tested with the offending property quietly removed,
/// which would only make the class easier to match than its definition says.
pub(crate) fn required_triples(shape: &ModelShape) -> Option<Vec<(String, Option<String>)>> {
    let triples = membership_triples(shape);
    triples
        .iter()
        .all(|(predicate, value)| {
            looks_like_absolute_iri(predicate) && value.as_ref().is_none_or(|v| !v.is_empty())
        })
        .then_some(triples)
}

/// Order the classes a URI belongs to, most specific first.
///
/// **More required triples wins.** A subclass's required set is a superset of
/// its parent's — it inherits every flag and required property and adds its own
/// — so "matched more" is the same ordering as "more derived", without this
/// module needing to know anything about the inheritance graph (which SHACL does
/// not record).
///
/// Ties break alphabetically by name, then by target class IRI. Two genuinely
/// different classes with identical required sets are indistinguishable *by definition of how membership works
/// here*, so any tie-break is arbitrary; the point of sorting is that every peer
/// makes the same arbitrary choice rather than returning whatever the hash map
/// iterated first.
///
/// This is only an ordering. It ranks the members of a set without removing any
/// of them — the caller decides whether the tail matters.
fn order_by_specificity(matches: &mut [(String, usize)]) -> Vec<String> {
    matches.sort_by(|a, b| {
        b.1.cmp(&a.1)
            .then_with(|| class_name_of(&a.0).cmp(&class_name_of(&b.0)))
            .then_with(|| a.0.cmp(&b.0))
    });
    matches.iter().map(|(class, _)| class.clone()).collect()
}

/// Each URI's classes, most specific first, by the structural rule, counting links that
/// are staged but not yet committed.
///
/// `pending` is `(source, predicate, target)` for links an open batch holds. The
/// store cannot see them until the batch commits, and a subject is *created*
/// inside a batch: the constructor actions that write its class flags and the
/// setters that populate its relations are all staged together. Classifying such
/// a URI against the store alone answers "no class", which for the ordering
/// lookup means a collection created and ordered in one batch silently gets no
/// ordering entries.
///
/// Membership is set containment, so a staged triple counts exactly as a
/// committed one does — this widens what is known, never what conforms.
///
/// A URI is **absent** from the result when no *registered* class matched it.
/// That covers two situations, and nothing here separates them: the URI may not
/// be a subject instance at all, or it may be an instance of a class this
/// perspective has not registered. Absence is used rather than an empty list
/// because an empty list would claim the stronger thing — that the URI belongs
/// to no class — which this cannot know.
pub fn subject_classes_of_with_pending(
    stop: &EvalStop,
    store: &SparqlStore,
    resolver: &dyn ShapeResolver,
    uris: &[String],
    pending: &[(String, String, String)],
) -> Result<HashMap<String, Vec<String>>, Error> {
    Ok(class_names(subject_class_iris_of_with_pending(
        stop, store, resolver, uris, pending,
    )?))
}

/// The class names of each URI, answered by the type index: the classes of the links now
/// committed. A caller with staged links uses [`subject_classes_of_with_pending`].
pub fn indexed_subject_classes_of(
    store: &SparqlStore,
    resolver: &dyn ShapeResolver,
    uris: &[String],
) -> HashMap<String, Vec<String>> {
    class_names(indexed_class_iris_of(store, ALL_GRAPH, resolver, uris))
}

/// Class names for class IRIs, each name once, the order kept.
fn class_names(by_iri: HashMap<String, Vec<String>>) -> HashMap<String, Vec<String>> {
    by_iri
        .into_iter()
        .map(|(uri, classes)| {
            let mut names: Vec<String> = Vec::new();
            for name in classes.iter().map(|c| class_name_of(c)) {
                if !names.contains(&name) {
                    names.push(name);
                }
            }
            (uri, names)
        })
        .collect()
}

// Fires in `indexed_class_iris_of` between the dirt snapshot and the row
// reads, so a test lands a shape write's mark exactly there.
#[cfg(test)]
thread_local! {
    pub(crate) static DIRT_MID_READ: std::cell::RefCell<TypeDirtMark> =
        const { std::cell::RefCell::new(None) };
}

/// Each URI's classes by target class IRI, most specific first, read from a graph of the type
/// index: one triple lookup per URI, no join. Two classes of one name are told apart here, so a
/// reader hydrates an instance through the class it conforms to.
pub(crate) fn indexed_class_iris_of(
    store: &SparqlStore,
    graph: &str,
    resolver: &dyn ShapeResolver,
    uris: &[String],
) -> HashMap<String, Vec<String>> {
    // The dirt applied below is read before the row reads: a shape write that marks a
    // class between them would leave it answered from rows its rebuild may rewrite.
    // Recompute while the marked set moves — the snapshot's version moves on every
    // dirt write, so a rebuild that cleaned up after itself between the two reads
    // counts as a move too; when it does not settle, every class is tested on the
    // links.
    for _ in 0..crate::perspectives::sparql_store::TYPE_DIRT_RETRIES {
        let before = store.type_dirt();
        #[cfg(test)]
        DIRT_MID_READ.with(|mark| {
            // The borrow ends before `observe` runs: a hook that drives a
            // write may re-enter this function.
            let observe = mark.borrow_mut().take();
            if let Some(observe) = observe {
                observe(store);
            }
        });
        let out = classify_indexed(store, graph, resolver, uris, &before);
        if store.type_dirt() == before {
            return out;
        }
    }
    classify_indexed(store, graph, resolver, uris, &DirtSnapshot::ALL_STALE)
}

/// One pass of [`indexed_class_iris_of`], classifying under `dirt` as
/// [`SparqlStore::type_dirt`] reads it.
fn classify_indexed(
    store: &SparqlStore,
    graph: &str,
    resolver: &dyn ShapeResolver,
    uris: &[String],
    dirt: &DirtSnapshot,
) -> HashMap<String, Vec<String>> {
    let guard = LinkGuard {
        status: (graph == super::sparql_store::type_index::SHARED_GRAPH)
            .then_some(&crate::types::LinkStatus::Shared),
        include_unverified: None,
    };
    let DirtSnapshot {
        any: any_dirty,
        classes,
        ..
    } = dirt;
    if *any_dirty && classes.is_none() {
        // Every class's rows can be stale: classify them all from the links.
        return structural_classes(&EvalStop::none(), store, resolver, uris, &[], guard, None)
            .unwrap_or_else(|e| {
                log::warn!("structural classification failed: {e}");
                HashMap::new()
            });
    }
    // The classes a scoped rebuild is recomputing answer structurally; the stored
    // `rdf:type` rows of every other class are trusted as they are.
    let dirty = classes.clone().unwrap_or_default();
    let structural = if dirty.is_empty() {
        HashMap::new()
    } else {
        structural_classes(
            &EvalStop::none(),
            store,
            resolver,
            uris,
            &[],
            guard,
            Some(&dirty),
        )
        .unwrap_or_else(|e| {
            log::warn!("structural classification failed: {e}");
            HashMap::new()
        })
    };
    let mut out = HashMap::new();
    for uri in uris.iter().filter(|u| looks_like_absolute_iri(u)) {
        let mut classes = concrete_types_of(store, graph, uri);
        classes.retain(|class| !dirty.contains(class));
        if let Some(found) = structural.get(uri) {
            classes.extend(found.iter().cloned());
        }
        let mut matches: Vec<(String, usize)> = Vec::new();
        for class in classes {
            // A class the resolver cannot load has no rule, so it is not in the index.
            let Ok(shape) = resolver.get_shape(&class) else {
                continue;
            };
            let weight = membership_triples(&shape).len();
            matches.push((class, weight));
        }
        if !matches.is_empty() {
            out.insert(uri.clone(), order_by_specificity(&mut matches));
        }
    }
    out
}

/// [`indexed_class_iris_of`] computed from the links and `pending`: the same rule, without
/// the index.
pub(crate) fn subject_class_iris_of_with_pending(
    stop: &EvalStop,
    store: &SparqlStore,
    resolver: &dyn ShapeResolver,
    uris: &[String],
    pending: &[(String, String, String)],
) -> Result<HashMap<String, Vec<String>>, Error> {
    structural_classes(
        stop,
        store,
        resolver,
        uris,
        pending,
        LinkGuard::default(),
        None,
    )
}

fn structural_classes(
    stop: &EvalStop,
    store: &SparqlStore,
    resolver: &dyn ShapeResolver,
    uris: &[String],
    pending: &[(String, String, String)],
    guard: LinkGuard,
    only: Option<&BTreeSet<String>>,
) -> Result<HashMap<String, Vec<String>>, Error> {
    let mut out: HashMap<String, Vec<String>> = HashMap::new();
    if uris.is_empty() {
        return Ok(out);
    }

    // Only URIs that can be emitted as an `<…>` IRIREF survive. A relative
    // reference in the VALUES clause is a parse error, not a non-match, so one
    // unusable input would otherwise cost every other URI in the batch its
    // answer. Dropping it here leaves it absent from the result, which is
    // already what "nothing matched" looks like.
    let valid: Vec<&String> = uris.iter().filter(|u| looks_like_absolute_iri(u)).collect();
    if valid.is_empty() {
        return Ok(out);
    }
    let values_clause = valid
        .iter()
        .map(|u| format!("<{u}>"))
        .collect::<Vec<_>>()
        .join(" ");

    // Load every class's shape once, by its IRI. Shapes are cached per
    // perspective, so this is a map lookup after the first call.
    let classes = concrete_subject_classes(stop, store)?;
    let classes: Vec<String> = match only {
        Some(keep) => classes
            .into_iter()
            .filter(|class| keep.contains(class))
            .collect(),
        None => classes,
    };
    type ClassTriples = (String, Vec<(String, Option<String>)>);
    let mut shapes: Vec<ClassTriples> = Vec::new();
    for class in classes {
        match resolver.get_shape(&class) {
            // A class with no required triples at all matches literally every
            // URI, which is not an answer — it is the absence of one.
            Ok(shape) => match required_triples(shape.as_ref()) {
                Some(triples) if !triples.is_empty() => shapes.push((class, triples)),
                Some(_) => {}
                None => log::warn!(
                    "subjectClassesOf: skipping class '{class}': a required predicate or flag \
                     value is not an absolute IRI"
                ),
            },
            // A class whose SHACL will not parse cannot classify anything; skip
            // it rather than failing the whole batch for the others.
            Err(e) => log::warn!("subjectClassesOf: skipping class '{class}': {e}"),
        }
    }
    if shapes.is_empty() {
        return Ok(out);
    }

    // Split the predicates by what each is used for: a flag has to match a
    // specific object, a required property only has to be present.
    let mut flag_preds: HashSet<&str> = HashSet::new();
    let mut presence_preds: HashSet<&str> = HashSet::new();
    for (_, triples) in &shapes {
        for (pred, value) in triples {
            match value {
                Some(_) => flag_preds.insert(pred.as_str()),
                None => presence_preds.insert(pred.as_str()),
            };
        }
    }

    // What each URI actually carries, in the two shapes membership asks about.
    let mut pairs: HashMap<String, HashSet<(String, String)>> = HashMap::new();
    let mut present: HashMap<String, HashSet<String>> = HashMap::new();

    // Staged links first. Both maps are sets, so a triple the store also
    // returns simply lands in the same slot.
    for (s, p, o) in pending {
        pairs
            .entry(s.clone())
            .or_default()
            .insert((p.clone(), super::sparql_store::canonical_target(o)));
        present.entry(s.clone()).or_default().insert(p.clone());
    }

    if !flag_preds.is_empty() {
        let rows = fetch(stop, store, &values_clause, &flag_preds, true, guard)?;
        for row in &rows {
            let (s, p, o) = match (row["s"].as_str(), row["p"].as_str(), row["target"].as_str()) {
                (Some(s), Some(p), Some(o)) => (s, p, o),
                _ => continue,
            };
            pairs
                .entry(s.to_string())
                .or_default()
                .insert((p.to_string(), o.to_string()));
            // A flag predicate can also be some other class's required
            // property, so it counts as present too.
            present
                .entry(s.to_string())
                .or_default()
                .insert(p.to_string());
        }
    }

    if !presence_preds.is_empty() {
        let rows = fetch(stop, store, &values_clause, &presence_preds, false, guard)?;
        for row in &rows {
            let (s, p) = match (row["s"].as_str(), row["p"].as_str()) {
                (Some(s), Some(p)) => (s, p),
                _ => continue,
            };
            present
                .entry(s.to_string())
                .or_default()
                .insert(p.to_string());
        }
    }

    // Set containment, in memory. Every class is tested against every URI —
    // which is what returning the full set requires, and is also why there was
    // nothing to gain from querying class by class.
    for uri in &valid {
        let uri = uri.as_str();
        let uri_pairs = pairs.get(uri);
        let uri_present = present.get(uri);

        let mut matches: Vec<(String, usize)> = Vec::new();
        for (class, triples) in &shapes {
            let conforms = triples.iter().all(|(pred, value)| match value {
                Some(v) => uri_pairs
                    .map(|p| p.contains(&(pred.clone(), super::sparql_store::canonical_target(v))))
                    .unwrap_or(false),
                None => uri_present.map(|p| p.contains(pred)).unwrap_or(false),
            });
            if conforms {
                matches.push((class.clone(), triples.len()));
            }
        }

        if !matches.is_empty() {
            out.insert(uri.to_string(), order_by_specificity(&mut matches));
        }
    }

    Ok(out)
}

/// One `VALUES`-bound query for the whole batch over one set of predicates.
///
/// `with_object` selects the object as well, which flag matching needs and a
/// presence test does not — a required property's value can be an arbitrarily
/// long literal, and none of it is read.
///
/// Each triple joins a *counting* reifier: an instance triple whose stored
/// verdict does not count makes the record conform to nothing — the cut that
/// keeps a peer's non-counting flag or required-property link from routing a
/// write to a class's setter or destructor.
fn fetch(
    stop: &EvalStop,
    store: &SparqlStore,
    values_clause: &str,
    preds: &HashSet<&str>,
    with_object: bool,
    guard: LinkGuard,
) -> Result<Vec<Value>, Error> {
    let pred_values = preds
        .iter()
        .map(|p| format!("<{p}>"))
        .collect::<Vec<_>>()
        .join(" ");

    let query = if with_object {
        format!(
            // ?target invokes wire hydration; ?o loses the datatype and literal prefix.
            "SELECT DISTINCT ?s ?p ?target WHERE {{ VALUES ?s {{ {values_clause} }} VALUES ?p {{ {pred_values} }} ?s ?p ?target .{guard} }}",
            guard = guard.join("?_r", "?s", "?p", "?target")
        )
    } else {
        format!(
            "SELECT DISTINCT ?s ?p WHERE {{ VALUES ?s {{ {values_clause} }} VALUES ?p {{ {pred_values} }} ?s ?p ?_o .{guard} }}",
            guard = guard.join("?_r", "?s", "?p", "?_o")
        )
    };

    Ok(serde_json::from_str(&store.query(stop, &query)?)?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_order_puts_more_required_triples_first() {
        // A subclass inherits its parent's requirements and adds its own, so it
        // matches strictly more — which is how "more derived" is recovered
        // without SHACL recording an inheritance graph. Both are returned: the
        // instance really is a Post as well.
        let mut c = vec![("Post".to_string(), 1), ("ImagePost".to_string(), 3)];
        assert_eq!(
            order_by_specificity(&mut c),
            vec!["ImagePost".to_string(), "Post".to_string()]
        );
    }

    #[test]
    fn test_order_is_deterministic_on_ties() {
        // Indistinguishable by construction, so the order is arbitrary — but it
        // must be the *same* arbitrary order on every peer, not hash order.
        let mut a = vec![("Beta".to_string(), 2), ("Alpha".to_string(), 2)];
        let mut b = vec![("Alpha".to_string(), 2), ("Beta".to_string(), 2)];
        assert_eq!(order_by_specificity(&mut a), order_by_specificity(&mut b));
        assert_eq!(
            order_by_specificity(&mut a),
            vec!["Alpha".to_string(), "Beta".to_string()]
        );
    }

    #[test]
    fn test_local_name_handles_both_separators() {
        assert_eq!(local_name("ns://models/ImagePost"), "ImagePost");
        assert_eq!(local_name("http://x/y#ImagePost"), "ImagePost");
        assert_eq!(local_name("ImagePost"), "ImagePost");
    }
}
