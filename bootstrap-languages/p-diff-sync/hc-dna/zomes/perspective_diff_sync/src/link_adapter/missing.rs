//! Which of the links an agent asks about this cell's source chain does not hold
//! as additions: the zome side of `perspectiveSyncMissing`.
//!
//! The asker is the executor of this cell's agent, and asks only about links its
//! own agents wrote. Those went through this cell's `commit`, so the cell holds
//! them iff a `PerspectiveDiffEntryReference` on its own chain carries them.
//! A chunked commit writes each chunk as an entry of its own on the same chain,
//! each with its part of the diff inline, so the inline diffs of the entries
//! cover chunked commits too. Entries of other agents (pulled, merged) are not
//! on this chain: links they carry are not asked about.

use chrono::{DateTime, Duration, Utc};
use perspective_diff_sync_integrity::{LinkExpression, PerspectiveDiffEntryReference};
use std::collections::HashSet;

/// A link's timestamp is taken when the agent writes it; the commit that
/// carries it lands later. The chain is read back to this much before the
/// oldest asked timestamp, so a clock that differs a little does not hide an entry.
pub const WRITE_SKEW: Duration = Duration::minutes(5);

fn non_empty(part: &Option<String>) -> Option<&str> {
    part.as_deref().filter(|s| !s.is_empty())
}

/// Links are the same when author, timestamp, source, predicate and target are:
/// the exact strings, an empty part counting as none (`prepareLink` in index.ts
/// writes none for an empty part).
fn key(link: &LinkExpression) -> (&str, &str, Option<&str>, Option<&str>, Option<&str>) {
    (
        &link.author,
        &link.timestamp,
        non_empty(&link.data.source),
        non_empty(&link.data.predicate),
        non_empty(&link.data.target),
    )
}

/// The time before which no entry that carries one of `links` was written, or
/// None when that is unknown: a timestamp that does not parse asks for the
/// whole chain.
pub fn chain_cutoff(links: &[LinkExpression]) -> Option<DateTime<Utc>> {
    let mut oldest: Option<DateTime<Utc>> = None;
    for link in links {
        let written = DateTime::parse_from_rfc3339(&link.timestamp)
            .ok()?
            .with_timezone(&Utc);
        oldest = Some(oldest.map_or(written, |o| o.min(written)));
    }
    oldest.map(|oldest| oldest - WRITE_SKEW)
}

/// The links of `asked` that no entry of `entries` holds as an addition. A link
/// removed later still counts as held: the question is whether it was committed.
pub fn not_held(
    asked: Vec<LinkExpression>,
    entries: &[PerspectiveDiffEntryReference],
) -> Vec<LinkExpression> {
    let held: HashSet<_> = entries
        .iter()
        .flat_map(|entry| entry.diff.additions.iter())
        .map(key)
        .collect();
    asked
        .into_iter()
        .filter(|l| !held.contains(&key(l)))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use perspective_diff_sync_integrity::{ExpressionProof, PerspectiveDiff, Triple};

    fn link(target: &str, timestamp: &str) -> LinkExpression {
        LinkExpression {
            author: "did:test:alice".to_string(),
            data: Triple {
                source: Some("s".to_string()),
                target: Some(target.to_string()),
                predicate: None,
            },
            timestamp: timestamp.to_string(),
            proof: ExpressionProof {
                signature: String::new(),
                key: String::new(),
                anchor: None,
            },
        }
    }

    fn entry(additions: Vec<LinkExpression>) -> PerspectiveDiffEntryReference {
        PerspectiveDiffEntryReference::new(
            PerspectiveDiff {
                additions,
                removals: vec![],
            },
            None,
            0,
        )
    }

    #[test]
    fn held_links_are_not_returned_and_others_are() {
        let t = "2026-12-01T00:00:00Z";
        let answer = not_held(
            vec![link("a", t), link("b", t)],
            &[entry(vec![link("a", t)])],
        );
        assert_eq!(answer, vec![link("b", t)]);
    }

    #[test]
    fn a_link_differing_in_timestamp_is_another_link() {
        let answer = not_held(
            vec![link("a", "2026-12-01T00:00:00Z")],
            &[entry(vec![link("a", "2026-12-01T00:00:01Z")])],
        );
        assert_eq!(answer.len(), 1);
    }

    #[test]
    fn an_empty_part_and_none_are_the_same() {
        let t = "2026-12-01T00:00:00Z";
        let mut asked = link("a", t);
        asked.data.predicate = Some(String::new());
        assert!(not_held(vec![asked], &[entry(vec![link("a", t)])]).is_empty());
    }

    #[test]
    fn a_removal_does_not_count_as_holding() {
        let t = "2026-12-01T00:00:00Z";
        let removal = PerspectiveDiffEntryReference::new(
            PerspectiveDiff {
                additions: vec![],
                removals: vec![link("a", t)],
            },
            None,
            0,
        );
        assert_eq!(not_held(vec![link("a", t)], &[removal]).len(), 1);
    }

    #[test]
    fn the_cutoff_is_the_oldest_timestamp_less_the_skew() {
        let cutoff = chain_cutoff(&[
            link("a", "2026-12-01T00:10:00Z"),
            link("b", "2026-12-01T00:05:00+00:00"),
        ])
        .unwrap();
        assert_eq!(cutoff.to_rfc3339(), "2026-12-01T00:00:00+00:00");
    }

    #[test]
    fn a_timestamp_that_does_not_parse_asks_for_the_whole_chain() {
        assert!(
            chain_cutoff(&[link("a", "2026-12-01T00:10:00Z"), link("b", "yesterday")]).is_none()
        );
        assert!(chain_cutoff(&[]).is_none());
    }
}
