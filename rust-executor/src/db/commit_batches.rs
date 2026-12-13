//! Committing a queued pending-diff row in batches of at most a byte cap: the split, and
//! the write that keeps only the part of a row not committed yet.

use rusqlite::params;

use super::{Ad4mDb, Ad4mDbResult};
use crate::types::{LinkExpression, PerspectiveDiff};

/// The first commit batch of `diff`, at most `max_bytes` as `serde_json` writes it (the
/// measure of `get_pending_diffs_by_size`), and the rest; `None` when the whole diff fits.
/// The batch takes removals first, then additions, in order: the order a receiver applies
/// one diff in, so the batches applied one after another leave a receiver where the whole
/// diff would. A link larger than `max_bytes` makes a batch alone.
pub fn split_off_commit_batch(
    diff: &PerspectiveDiff,
    max_bytes: usize,
) -> Ad4mDbResult<Option<(PerspectiveDiff, PerspectiveDiff)>> {
    let (removals, additions) = first_batch(&diff.removals, &diff.additions, max_bytes)?;
    if removals == diff.removals.len() && additions == diff.additions.len() {
        return Ok(None);
    }
    let batch = PerspectiveDiff {
        removals: diff.removals[..removals].to_vec(),
        additions: diff.additions[..additions].to_vec(),
    };
    let rest = PerspectiveDiff {
        removals: diff.removals[removals..].to_vec(),
        additions: diff.additions[additions..].to_vec(),
    };
    Ok(Some((batch, rest)))
}

/// All of `diff` as the commit batches `split_off_commit_batch` takes one after another,
/// in one pass: each link is measured once, whatever the diff's size. An empty diff
/// makes no batch.
pub fn commit_batches(
    diff: &PerspectiveDiff,
    max_bytes: usize,
) -> Ad4mDbResult<Vec<PerspectiveDiff>> {
    let (mut removals, mut additions) = (0, 0);
    let mut batches = Vec::new();
    while removals < diff.removals.len() || additions < diff.additions.len() {
        let (r, a) = first_batch(
            &diff.removals[removals..],
            &diff.additions[additions..],
            max_bytes,
        )?;
        batches.push(PerspectiveDiff {
            removals: diff.removals[removals..removals + r].to_vec(),
            additions: diff.additions[additions..additions + a].to_vec(),
        });
        removals += r;
        additions += a;
    }
    Ok(batches)
}

/// How many of `removals`, then of `additions`, the first batch of at most `max_bytes`
/// takes. It measures only the links it takes and the one that ends the batch.
fn first_batch(
    removals: &[LinkExpression],
    additions: &[LinkExpression],
    max_bytes: usize,
) -> Ad4mDbResult<(usize, usize)> {
    let mut size = serde_json::to_string(&PerspectiveDiff::empty())?.len();
    let mut taken = [0, 0];
    for (list, links) in [removals, additions].into_iter().enumerate() {
        for link in links {
            // A comma before every entry but a list's first.
            let link_size = serde_json::to_string(link)?.len() + usize::from(taken[list] > 0);
            if size + link_size > max_bytes && taken != [0, 0] {
                return Ok((taken[0], taken[1]));
            }
            size += link_size;
            taken[list] += 1;
        }
    }
    Ok((taken[0], taken[1]))
}

impl Ad4mDb {
    /// Test seam: run `sql` on the connection, e.g. a trigger that fails a write.
    #[cfg(test)]
    pub(crate) fn execute_batch(&self, sql: &str) -> Ad4mDbResult<()> {
        self.conn.execute_batch(sql)?;
        Ok(())
    }

    /// Keeps only `diff` in queued row `id`: the part of a split row not committed yet.
    pub fn replace_pending_diff(
        &self,
        perspective_uuid: &str,
        id: u64,
        diff: &PerspectiveDiff,
    ) -> Ad4mDbResult<()> {
        self.conn.execute(
            "UPDATE perspective_diff SET additions = ?3, removals = ?4 WHERE perspective = ?1 AND id = ?2",
            params![
                perspective_uuid,
                id,
                serde_json::to_string(&diff.additions)?,
                serde_json::to_string(&diff.removals)?,
            ],
        )?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::db::tests::construct_dummy_link_expression;
    use crate::types::{LinkExpression, LinkStatus};

    /// A diff above the cap splits into batches of at most the cap, removals first,
    /// that together hold every link once, in order; a link above the cap goes alone.
    #[test]
    fn split_off_commit_batch_bounds_each_batch_and_keeps_order() {
        let links: Vec<LinkExpression> = (0..40)
            .map(|_| construct_dummy_link_expression(LinkStatus::Shared))
            .collect();
        let whole = PerspectiveDiff {
            additions: links[10..].to_vec(),
            removals: links[..10].to_vec(),
        };
        let size = serde_json::to_string(&whole).unwrap().len();
        assert!(split_off_commit_batch(&whole, size).unwrap().is_none());

        let max = size / 4;
        let mut sent = Vec::new();
        let mut rest = whole.clone();
        while let Some((batch, left)) = split_off_commit_batch(&rest, max).unwrap() {
            assert!(serde_json::to_string(&batch).unwrap().len() <= max);
            sent.extend(batch.removals);
            sent.extend(batch.additions);
            rest = left;
        }
        assert!(serde_json::to_string(&rest).unwrap().len() <= max);
        sent.extend(rest.removals);
        sent.extend(rest.additions);
        assert_eq!(sent, links, "removals first, then additions, each once");

        let mut big = construct_dummy_link_expression(LinkStatus::Shared);
        big.data.target = "x".repeat(max * 2);
        let (batch, left) = split_off_commit_batch(
            &PerspectiveDiff {
                additions: vec![big.clone(), links[0].clone()],
                removals: vec![],
            },
            max,
        )
        .unwrap()
        .unwrap();
        assert_eq!(batch.additions, vec![big]);
        assert_eq!(left.additions, vec![links[0].clone()]);
    }

    /// `commit_batches` gives the batches `split_off_commit_batch` takes one after another,
    /// and an empty diff makes none.
    #[test]
    fn commit_batches_are_the_split_off_batches_in_order() {
        let links: Vec<LinkExpression> = (0..40)
            .map(|_| construct_dummy_link_expression(LinkStatus::Shared))
            .collect();
        let whole = PerspectiveDiff {
            additions: links[10..].to_vec(),
            removals: links[..10].to_vec(),
        };
        let max = serde_json::to_string(&whole).unwrap().len() / 4;
        let mut expected = Vec::new();
        let mut rest = whole.clone();
        while let Some((batch, left)) = split_off_commit_batch(&rest, max).unwrap() {
            expected.push(batch);
            rest = left;
        }
        expected.push(rest);
        assert!(expected.len() >= 4);
        assert_eq!(commit_batches(&whole, max).unwrap(), expected);
        assert_eq!(
            commit_batches(&whole, usize::MAX).unwrap(),
            vec![whole.clone()]
        );
        assert!(commit_batches(&PerspectiveDiff::empty(), max)
            .unwrap()
            .is_empty());
    }
}
