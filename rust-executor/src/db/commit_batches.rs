//! Committing a queued pending-diff row in batches of at most a byte cap: the split, and
//! the write that keeps only the part of a row not committed yet.

use rusqlite::params;

use super::{Ad4mDb, Ad4mDbResult};
use crate::types::PerspectiveDiff;

/// The first commit batch of `diff`, at most `max_bytes` as `serde_json` writes it (the
/// measure of `get_pending_diffs_by_size`), and the rest; `None` when the whole diff fits.
/// The batch takes removals first, then additions, in order: the order a receiver applies
/// one diff in, so the batches applied one after another leave a receiver where the whole
/// diff would. A link larger than `max_bytes` makes a batch alone.
pub fn split_off_commit_batch(
    diff: &PerspectiveDiff,
    max_bytes: usize,
) -> Ad4mDbResult<Option<(PerspectiveDiff, PerspectiveDiff)>> {
    if serde_json::to_string(diff)?.len() <= max_bytes {
        return Ok(None);
    }
    let mut batch = PerspectiveDiff::empty();
    let mut size = serde_json::to_string(&batch)?.len();
    let ops = diff
        .removals
        .iter()
        .map(|link| (true, link))
        .chain(diff.additions.iter().map(|link| (false, link)));
    for (is_removal, link) in ops {
        let batch_empty = batch.removals.is_empty() && batch.additions.is_empty();
        let list = if is_removal {
            &mut batch.removals
        } else {
            &mut batch.additions
        };
        // A comma before every entry but a list's first.
        let link_size = serde_json::to_string(link)?.len() + usize::from(!list.is_empty());
        if size + link_size > max_bytes && !batch_empty {
            break;
        }
        size += link_size;
        list.push(link.clone());
    }
    let rest = PerspectiveDiff {
        removals: diff.removals[batch.removals.len()..].to_vec(),
        additions: diff.additions[batch.additions.len()..].to_vec(),
    };
    Ok(Some((batch, rest)))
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
}
