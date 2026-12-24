//! The current value of each single-valued property, as a derived graph in each store.
//!
//! A link set can hold more than one value for a property that a class declares single-valued:
//! two replicas write it, or a link arrives late. Plain SPARQL on the link triples then gives
//! each value. These graphs hold the one value that is current, so a query asks
//! `GRAPH <ad4m://derived/current> { ?s <predicate> ?value }` and gets one row.
//!
//! **The rule** ([`supersedes`]): of the counting links of a subject and a predicate, the one
//! with the latest timestamp is current, compared as instants. With equal instants, the greater
//! target is current.
//! The model query hydration uses the same function.
//!
//! **Which properties.** A subject gets a current value for each single-valued property of each
//! class it is a member of. The shared store works it out from its links; a `local: true`
//! property has none there, since only `Local` links give its value. A private store works it
//! out for a subject it holds a link of that a class reads (flag, required or single-valued
//! property), from its links and the shared ones, and a `local: true` property takes its own
//! links only. A reader of the private store's agent sees that value in
//! place of the shared one (`overlay`).
//!
//! **When it changes.** With the type index: in the same transaction for a write
//! ([`type_index::refresh`](super::type_index::refresh)), and in one bulk load for a rebuild
//! ([`type_index::rebuild_committed`](super::type_index::rebuild_committed)).

use super::storage_term_to_target_string;
use super::type_index::Evidence;
use chrono::{DateTime, FixedOffset};
use oxigraph::model::*;

/// The current values of the subjects of a store (the shared store: from its links; a private
/// store: from its links and the shared ones).
pub const ALL_GRAPH: &str = "ad4m://derived/current";

/// A property that a class declares single-valued.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SingleProperty {
    pub predicate: String,
    /// Declared `local: true`: only `Local` links give its value.
    pub local: bool,
}

/// Whether the link `(timestamp, target)` replaces `held` as the current value. The target is
/// in the wire form of the link.
pub(crate) fn supersedes(link: (&str, &str), held: (&str, &str)) -> bool {
    order(link) > order(held)
}

/// The order of a link: its time as an instant, so `.123Z` is before `.123001Z` and two
/// spellings of one instant are equal; then the target. A time that is no RFC 3339 time comes
/// before every instant, in the order of its text.
fn order<'a>(
    (timestamp, target): (&'a str, &'a str),
) -> (Option<DateTime<FixedOffset>>, &'a str, &'a str) {
    match DateTime::parse_from_rfc3339(timestamp) {
        Ok(instant) => (Some(instant), "", target),
        Err(_) => (None, timestamp, target),
    }
}

/// The current target among `evidence`, the counting reifiers of one subject and predicate.
fn winner<'a>(evidence: impl Iterator<Item = &'a Evidence>) -> Option<&'a Term> {
    let mut held: Option<(&str, String, &Term)> = None;
    for link in evidence {
        let wire = storage_term_to_target_string(&link.target);
        let wins = held.as_ref().is_none_or(|(timestamp, target, _)| {
            supersedes((&link.timestamp, &wire), (timestamp, target))
        });
        if wins {
            held = Some((&link.timestamp, wire, &link.target));
        }
    }
    held.map(|(_, _, term)| term)
}

/// The current value of one property of `subject` in the graph `name`, from the counting
/// reifiers of the property: the quad to write, or none when no link gives a value there.
pub(super) fn value<'a>(
    name: &str,
    subject: &NamedNode,
    property: &SingleProperty,
    evidence: impl Iterator<Item = &'a Evidence>,
) -> Option<Quad> {
    let in_graph = evidence.filter(|link| link.local || !property.local);
    winner(in_graph).map(|target| {
        Quad::new(
            subject.clone(),
            NamedNode::new_unchecked(&property.predicate),
            target.clone(),
            NamedNode::new_unchecked(name),
        )
    })
}
