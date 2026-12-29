//! The terms of the facts the store writes on the reifier of a link.
//!
//! A fact has the RDF type of its value, so plain SPARQL compares and sorts it correctly:
//! the author is an IRI (the DID), the time is an `xsd:dateTime`, and `proofValid` and `byBot`
//! are `xsd:boolean`. The other facts, the status among them, are string literals.
//!
//! **The signed time.** A signature and the reifier IRI cover the exact text of the time, and
//! an `xsd:dateTime` keeps the instant, not the text. [`timestamp_text`] gives the usual text
//! of a link time (UTC, milliseconds, `Z`) back from the instant. A link signed over a different
//! text also holds it in `ad4m://ontology/wireTimestamp` ([`signed_timestamp_annotation`]),
//! as `wireTarget` does for a target.

use super::{ONT_AUTHOR, ONT_BY_BOT, ONT_PROOF_VALID, ONT_TIMESTAMP};
use chrono::{DateTime, FixedOffset, SecondsFormat, Timelike, Utc};
use oxigraph::model::vocab::xsd;
use oxigraph::model::{Literal, NamedNode, Term};

/// The term of the fact `predicate` with the value `value`. A value that does not have the
/// form of its type (an author that is no IRI, a time that is no RFC 3339 time) stays a
/// string literal.
pub(super) fn fact_term(predicate: &str, value: &str) -> Term {
    match predicate {
        ONT_AUTHOR => NamedNode::new(value)
            .map(Term::from)
            .unwrap_or_else(|_| Literal::new_simple_literal(value).into()),
        ONT_TIMESTAMP => timestamp_literal(value).into(),
        ONT_PROOF_VALID | ONT_BY_BOT => Literal::new_typed_literal(value, xsd::BOOLEAN).into(),
        _ => Literal::new_simple_literal(value).into(),
    }
}

/// The text of a stored fact: the IRI of a node, [`timestamp_text`] of a literal. `None` for
/// a term that is no value.
pub(super) fn fact_text(term: &Term) -> Option<String> {
    match term {
        Term::NamedNode(n) => Some(n.as_str().to_string()),
        Term::Literal(l) => Some(timestamp_text(l)),
        Term::BlankNode(_) | Term::Triple(_) => None,
    }
}

/// The time `timestamp` as a literal: the instant in UTC as an `xsd:dateTime`, or a string
/// literal when the text is no RFC 3339 time. Its `to_string` is the term in a SPARQL query.
pub(crate) fn timestamp_literal(timestamp: &str) -> Literal {
    match DateTime::parse_from_rfc3339(timestamp) {
        Ok(time) => Literal::new_typed_literal(utc_text(time), xsd::DATE_TIME),
        Err(_) => Literal::new_simple_literal(timestamp),
    }
}

/// An instant as links write a time: UTC, `Z`, milliseconds (more digits when the instant has
/// them).
fn utc_text(time: DateTime<FixedOffset>) -> String {
    let precision = if time.nanosecond().is_multiple_of(1_000_000) {
        SecondsFormat::Millis
    } else {
        SecondsFormat::AutoSi
    };
    time.with_timezone(&Utc).to_rfc3339_opts(precision, true)
}

/// The lexical form of `literal`; for an `xsd:dateTime`, [`utc_text`] of its instant. The store
/// drops trailing zeros of the seconds, so its own lexical form does not sort as text.
pub(crate) fn timestamp_text(literal: &Literal) -> String {
    if literal.datatype() == xsd::DATE_TIME {
        if let Ok(time) = DateTime::parse_from_rfc3339(literal.value()) {
            return utc_text(time);
        }
    }
    literal.value().to_string()
}

/// The `ad4m://ontology/wireTimestamp` value of a link signed at `timestamp`: the signed text,
/// when the stored time does not read back as it.
pub(super) fn signed_timestamp_annotation(timestamp: &str) -> Option<&str> {
    (timestamp_text(&timestamp_literal(timestamp)) != timestamp).then_some(timestamp)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::signatures::TestSigner;
    use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
    use crate::types::{Link, LinkExpression, LinkStatus};
    use serde_json::Value;

    #[test]
    fn the_usual_time_text_needs_no_second_annotation() {
        for usual in ["2026-01-01T10:00:00.000Z", "2026-01-01T10:00:00.120Z"] {
            assert_eq!(timestamp_text(&timestamp_literal(usual)), usual);
            assert_eq!(signed_timestamp_annotation(usual), None);
        }
        for other in [
            "2026-01-01T10:00:00Z",
            "2026-01-01T12:00:00.000+02:00",
            "yesterday",
        ] {
            let kept = signed_timestamp_annotation(other);
            assert_eq!(kept, (other != "yesterday").then_some(other), "{other}");
        }
        assert_eq!(
            timestamp_text(&timestamp_literal("2026-01-01T12:00:00+02:00")),
            "2026-01-01T10:00:00.000Z"
        );
    }

    /// A boolean fact compares with `true` in plain SPARQL and reads back as the text the
    /// link decoders compare.
    #[test]
    fn the_verdict_and_bot_facts_are_booleans() {
        for predicate in [ONT_PROOF_VALID, ONT_BY_BOT] {
            let term = fact_term(predicate, "true");
            assert_eq!(
                term,
                Term::from(Literal::new_typed_literal("true", xsd::BOOLEAN)),
                "{predicate}"
            );
            assert_eq!(fact_text(&term).as_deref(), Some("true"), "{predicate}");
        }
    }

    /// A link `n://s p://p n://{target}` that carries the time as the text `timestamp`. The
    /// signature of a link without an anchor covers the instant.
    fn link_at(signer: &TestSigner, target: &str, timestamp: &str) -> LinkExpression {
        let data = Link {
            source: "n://s".into(),
            predicate: Some("p://p".into()),
            target: format!("n://{target}"),
        };
        let instant = DateTime::parse_from_rfc3339(timestamp).unwrap();
        let signed = signer.sign_at(data.normalize(), instant.with_timezone(&Utc));
        LinkExpression {
            author: signed.author,
            timestamp: timestamp.into(),
            data: signed.data,
            proof: signed.proof,
            status: Some(LinkStatus::Shared),
        }
    }

    fn targets(store: &SparqlStore, query: &str) -> Vec<String> {
        let json = store.query_arbitrary(&EvalStop::none(), query).unwrap();
        let rows: Vec<Value> = serde_json::from_str(&json).unwrap();
        rows.iter()
            .map(|row| row["o"].as_str().unwrap().trim_start_matches("n://").into())
            .collect()
    }

    /// A client compares times as instants, the author as an IRI and the verdict as a boolean.
    /// As strings, an offset sorts by its local hour, and `10:00:00Z` (zeros dropped) sorts
    /// after `10:00:00.5Z`.
    #[test]
    fn plain_sparql_reads_typed_facts() {
        let (me, other) = (TestSigner::generate(), TestSigner::generate());
        let store = SparqlStore::new(None).unwrap();
        for (signer, target, time) in [
            (&me, "first", "2026-01-01T10:00:00.000Z"),
            (&other, "third", "2026-01-01T10:00:00.500Z"),
            (&me, "second", "2026-01-01T12:00:00.250+02:00"),
        ] {
            store.add_link(&link_at(signer, target, time)).unwrap();
        }
        let query = |more: &str| {
            format!(
                "PREFIX ad4m: <ad4m://ontology/> \
                 SELECT ?o WHERE {{ ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> \
                 <<( <n://s> <p://p> ?o )>> ; ad4m:author ?a ; ad4m:timestamp ?t ; \
                 ad4m:proofValid ?v . {more} }} ORDER BY ?t"
            )
        };
        assert_eq!(targets(&store, &query("")), ["first", "second", "third"]);
        let later =
            "FILTER(?t > \"2026-01-01T10:00:00Z\"^^<http://www.w3.org/2001/XMLSchema#dateTime>)";
        assert_eq!(targets(&store, &query(later)), ["second", "third"]);
        let mine = format!("FILTER(?a = <{}> && ?v = true)", me.did);
        assert_eq!(targets(&store, &query(&mine)), ["first", "second"]);
    }

    /// The signature covers the text of the time, so a link read back must carry that text.
    #[test]
    fn a_link_signed_over_another_time_text_reads_back_exactly() {
        let signer = TestSigner::generate();
        let store = SparqlStore::new(None).unwrap();
        let time = "2026-01-01T12:00:00+02:00";
        let link = link_at(&signer, "x", time);
        store.add_link(&link).unwrap();

        let all = store.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(all.len(), 1);
        assert_eq!(all[0].timestamp, time);
        assert_eq!(all[0].proof.valid, Some(true));
        let found = store
            .query_links(
                &EvalStop::none(),
                Some("n://s"),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(found[0].timestamp, time);
        let by_author = store
            .links_by_authors(std::slice::from_ref(&signer.did), None, 10)
            .unwrap();
        assert_eq!(by_author[0].timestamp, time);

        store.remove_link(&link).unwrap();
        assert!(store.get_all_links(&EvalStop::none()).unwrap().is_empty());
        let left = "SELECT ?o WHERE { ?s <ad4m://ontology/wireTimestamp> ?o }";
        assert_eq!(store.query(&EvalStop::none(), left).unwrap().trim(), "[]");
    }
}
