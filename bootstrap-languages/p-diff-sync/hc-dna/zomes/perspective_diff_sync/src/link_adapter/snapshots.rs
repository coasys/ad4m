//! Snapshots: a revision whose `diffs_since_snapshot` is 0 and that has a `Snapshot` link holds
//! the links of all entries since the previous snapshots, in chunk entries, and names those
//! snapshots in `previous`. A snapshot costs what is new since them, not the whole perspective;
//! a reader (`Workspace::collect_only_from_latest`) follows `previous` down to the first one.
use hdk::prelude::*;
use perspective_diff_sync_integrity::{
    LinkExpression, LinkTypes, PerspectiveDiffEntryReference, Snapshot,
};

use crate::errors::SocialContextResult;
use crate::link_adapter::chunked_diffs::{load_diff_from_entry, ChunkedDiffs};
use crate::link_adapter::walk::History;
use crate::retriever::HolochainRetreiver;
use crate::utils::get_now;
use crate::CHUNK_SIZE;

/// Whether `entry` is a revision that carries a snapshot this agent can see. A snapshot another
/// agent wrote counts once its link reached this agent; before that the entry is an ordinary one
/// and the walk goes on below it, which finds the snapshots before it.
fn carries_snapshot(entry: &PerspectiveDiffEntryReference) -> SocialContextResult<bool> {
    if entry.diffs_since_snapshot != 0 {
        return Ok(false);
    }
    let query = LinkQuery::try_new(hash_entry(entry)?, LinkTypes::Snapshot)?
        .tag_prefix(LinkTag::new("snapshot"));
    Ok(!get_links(query, GetStrategy::Local)?.is_empty())
}

/// The snapshot for the revision `latest`: the links of every entry that no snapshot below
/// `latest` holds, and the revisions that carry those snapshots.
pub fn generate_snapshot(
    latest: HoloHash<holo_hash::hash_type::Action>,
) -> SocialContextResult<Snapshot> {
    debug!("===PerspectiveDiffSync.generate_snapshot(): Function start");
    let fn_start = get_now()?.time();

    let (new_entries, previous) = History::<HolochainRetreiver>::new()
        .since_bases(&latest, &mut |_, entry| carries_snapshot(entry))?;

    let mut additions: BTreeSet<LinkExpression> = BTreeSet::new();
    let mut removals: BTreeSet<LinkExpression> = BTreeSet::new();
    for (_, entry) in &new_entries {
        let diff = load_diff_from_entry::<HolochainRetreiver>(entry)?;
        additions.extend(diff.additions);
        removals.extend(diff.removals);
    }

    let mut chunked_diffs = ChunkedDiffs::new(*CHUNK_SIZE);
    chunked_diffs.add_additions(additions.into_iter().collect());
    chunked_diffs.add_removals(removals.into_iter().collect());

    let snapshot = Snapshot {
        diff_chunks: chunked_diffs.into_entries::<HolochainRetreiver>()?,
        previous,
    };

    let fn_end = get_now()?.time();
    debug!(
        "===PerspectiveDiffSync.generate_snapshot() - Profiling: Took: {} to complete generate_snapshot function, {} entries, {} previous snapshots",
        (fn_end - fn_start).num_milliseconds(),
        new_entries.len(),
        snapshot.previous.len()
    );
    Ok(snapshot)
}
