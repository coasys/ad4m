//use chrono::Timelike;
use hdk::prelude::*;
use perspective_diff_sync_integrity::{
    expected_generation, EntryTypes, HashBroadcast, LinkTypes, LocalHashReference, PerspectiveDiff,
    PerspectiveDiffEntryReference,
};

use crate::errors::{SocialContextError, SocialContextResult};
use crate::link_adapter::chunked_diffs::ChunkedDiffs;
use crate::link_adapter::revisions::{current_revision, update_current_revision_with_pending};
use crate::link_adapter::snapshots::generate_snapshot;
use crate::retriever::holochain::{get_active_agent_anchor, get_active_agents};
use crate::retriever::PerspectiveDiffRetreiver;
use crate::utils::get_now;
use crate::{Hash, CHUNK_SIZE, ENABLE_SIGNALS, SNAPSHOT_INTERVAL};

/// Threshold for when to use chunked storage.
/// If total_diff_number exceeds this, we split into chunks to avoid exceeding
/// Holochain's 4MB entry size limit.
const CHUNKING_THRESHOLD: usize = 500;

pub fn commit<Retriever: PerspectiveDiffRetreiver>(
    diff: PerspectiveDiff,
    my_did: String,
) -> SocialContextResult<HoloHash<holo_hash::hash_type::Action>> {
    debug!("===PerspectiveDiffSync.commit(): Function start");
    let now_fn_start = get_now()?.time();
    let initial_current_revision: Option<LocalHashReference> = current_revision::<Retriever>()?;

    let mut entries_since_snapshot = 0;
    let mut parent_generations: Vec<u64> = vec![];
    // The head first, then the revisions this agent followed without merging (`pull`): this
    // commit takes them as parents, so the scribe can fast-forward to it.
    let mut parents: Option<Vec<Hash>> = None;
    // A followed revision that the validation of the new entry cannot resolve yet (its author's
    // entry has not reached the network) would fail the whole commit: it stays pending.
    let mut still_pending: Vec<Hash> = vec![];
    if let Some(initial) = &initial_current_revision {
        let current = Retriever::get::<PerspectiveDiffEntryReference>(initial.hash.clone())?;
        entries_since_snapshot = current.diffs_since_snapshot;
        parent_generations.push(current.generation);
        let mut all = vec![initial.hash.clone()];
        for followed in &initial.pending {
            if must_get_valid_record(followed.clone()).is_err() {
                still_pending.push(followed.clone());
                continue;
            }
            let followed_entry = Retriever::get::<PerspectiveDiffEntryReference>(followed.clone())?;
            entries_since_snapshot += followed_entry.diffs_since_snapshot;
            parent_generations.push(followed_entry.generation);
            all.push(followed.clone());
        }
        parents = Some(all);
    };
    debug!(
        "===PerspectiveDiffSync.commit(): Entries since snapshot: {:#?}",
        entries_since_snapshot
    );
    //Add one since we are comitting an entry here
    entries_since_snapshot += 1;
    let generation = expected_generation(parent_generations);

    let create_snapshot_here = if entries_since_snapshot >= *SNAPSHOT_INTERVAL {
        entries_since_snapshot = 0;
        true
    } else {
        false
    };

    let now = get_now()?.time();

    // Check if we need to use chunked storage for large diffs
    let (diff_entry_ref_entry, diff_entry_reference) = if diff.total_diff_number()
        > CHUNKING_THRESHOLD
    {
        debug!(
            "===PerspectiveDiffSync.commit(): Diff size {} exceeds threshold {}, using chunked storage",
            diff.total_diff_number(),
            CHUNKING_THRESHOLD
        );

        // Create chunked diff entries
        let mut chunked_diffs = ChunkedDiffs::new(*CHUNK_SIZE);
        chunked_diffs.add_additions(diff.additions.clone());
        chunked_diffs.add_removals(diff.removals.clone());

        // Store the chunk entries and get their hashes
        let chunk_hashes = chunked_diffs.into_entries::<Retriever>()?;
        debug!(
            "===PerspectiveDiffSync.commit(): Created {} chunk entries",
            chunk_hashes.len()
        );

        // CRITICAL: Verify all chunks are retrievable before creating parent entry
        // This ensures chunks are validated and available locally before we reference them
        for (idx, chunk_hash) in chunk_hashes.iter().enumerate() {
            let mut retry_count = 0;
            const MAX_RETRIES: u32 = 10;
            const RETRY_DELAY_MS: u64 = 100;

            loop {
                match Retriever::get::<PerspectiveDiffEntryReference>(chunk_hash.clone()) {
                    Ok(_) => {
                        debug!("===PerspectiveDiffSync.commit(): Chunk {}/{} verified available", idx + 1, chunk_hashes.len());
                        break;
                    }
                    Err(_) => {
                        retry_count += 1;
                        if retry_count >= MAX_RETRIES {
                            return Err(SocialContextError::InternalError(
                                "Failed to verify chunk availability after creation"
                            ));
                        }
                        debug!(
                            "===PerspectiveDiffSync.commit(): Chunk {}/{} not yet available, retry {}/{}",
                            idx + 1, chunk_hashes.len(), retry_count, MAX_RETRIES
                        );

                        // Wait before retry using sys_time
                        let start = sys_time()?;
                        loop {
                            let now = sys_time()?;
                            if now.as_millis() - start.as_millis() >= RETRY_DELAY_MS as i64 {
                                break;
                            }
                        }
                    }
                }
            }
        }

        debug!("===PerspectiveDiffSync.commit(): All {} chunks verified, creating parent entry", chunk_hashes.len());

        // Create the main entry reference with chunk hashes instead of inline diff
        let entry = PerspectiveDiffEntryReference {
            diff: PerspectiveDiff::new(), // Empty diff when using chunks
            parents: parents.clone(),
            diffs_since_snapshot: entries_since_snapshot,
            generation,
            diff_chunks: Some(chunk_hashes.clone()),
        };
        let hash =
            Retriever::create_entry(EntryTypes::PerspectiveDiffEntryReference(entry.clone()))?;
        (entry, hash)
    } else {
        // Small diff - use inline storage as before
        let entry = PerspectiveDiffEntryReference {
            diff: diff.clone(),
            parents: parents.clone(),
            diffs_since_snapshot: entries_since_snapshot,
            generation,
            diff_chunks: None,
        };
        let hash =
            Retriever::create_entry(EntryTypes::PerspectiveDiffEntryReference(entry.clone()))?;
        (entry, hash)
    };

    let after = get_now()?.time();
    // debug!(
    //     "===PerspectiveDiffSync.commit(): Created diff entry ref: {:#?}",
    //     diff_entry_reference
    // );
    debug!(
        "===PerspectiveDiffSync.commit() - Profiling: Took {} to create a PerspectiveDiffEntryReference",
        (after - now).num_milliseconds()
    );

    if create_snapshot_here {
        //fetch all the diff's, we need a new function which will traverse graph and then return + diffs + next found snapshot
        //create new snapshot linked from above diff_entry_reference
        let snapshot = generate_snapshot(diff_entry_reference.clone())?;

        let now = get_now()?.time();
        Retriever::create_entry(EntryTypes::Snapshot(snapshot.clone()))?;
        create_link(
            hash_entry(diff_entry_ref_entry.clone())?,
            hash_entry(snapshot)?,
            LinkTypes::Snapshot,
            LinkTag::new("snapshot"),
        )?;
        let after = get_now()?.time();
        debug!("===PerspectiveDiffSync.commit() - Profiling: Took {} to create snapshot entry and link", (after - now).num_milliseconds());
    };

    let now = get_now()?;
    let now_profile = get_now()?.time();
    let after = get_now()?.time();
    debug!(
        "===PerspectiveDiffSync.commit() - Profiling: Took {} to update the latest revision",
        (after - now_profile).num_milliseconds()
    );

    let latest_current_revision: Option<LocalHashReference> = current_revision::<Retriever>()?;

    if initial_current_revision
        .clone()
        .map(|r| format!("{:?}", r))
        == latest_current_revision.map(|r| format!("{:?}", r))
    {
        update_current_revision_with_pending::<Retriever>(
            diff_entry_reference.clone(),
            still_pending,
            now,
        )?;

        if *ENABLE_SIGNALS {
            // let signal_data = PerspectiveDiffReference {
            //     diff,
            //     reference: diff_entry_ref_entry,
            //     reference_hash: diff_entry_reference.clone(),
            // };
            // send_revision_signal(signal_data)?;
            // Announce the revision this call started from, not `diff_entry_reference`: a
            // remote signal leaves before the call's actions are flushed. When another call
            // moved the chain head meanwhile, the flush fails and drops them, and the
            // receivers keep a revision no agent can serve. The next sync announces the new
            // revision once it is flushed.
            if let Some(announced) = &initial_current_revision {
                broadcast_revision::<Retriever>(announced.hash.clone(), &my_did)?;
            }
        };
    } else {
        // Concurrent update detected; decide how to handle it
        debug!("Concurrent update detected in commit. Aborting commit without updating current revision.");
        return Err(SocialContextError::InternalError(
            "Concurrent update detected in commit",
        ));
    }

    let after_fn_end = get_now()?.time();
    debug!(
        "===PerspectiveDiffSync.commit() - Profiling: Took {} to complete whole commit function",
        (after_fn_end - now_fn_start).num_milliseconds()
    );
    Ok(diff_entry_reference)
}

pub fn add_active_agent_link<Retriever: PerspectiveDiffRetreiver>() -> SocialContextResult<()> {
    debug!("===PerspectiveDiffSync.add_active_agent_link(): Function start");
    let now_fn_start = get_now()?.time();
    let agent_root_entry = get_active_agent_anchor();
    let _agent_root_entry_action =
        Retriever::create_entry(EntryTypes::Anchor(agent_root_entry.clone()))?;

    let agent = agent_info()?.agent_initial_pubkey;
    let agent_root_hash = hash_entry(agent_root_entry)?;

    // Check if the link already exists to avoid duplicates
    let query = LinkQuery::try_new(agent_root_hash.clone(), LinkTypes::Index)?
        .tag_prefix(LinkTag::new("active_agent"));
    let existing_links = get_links(query, GetStrategy::Local)?;

    // Check if this agent already has an active link
    let link_exists = existing_links
        .iter()
        .any(|link| link.target.clone().into_agent_pub_key() == Some(agent.clone()));

    if !link_exists {
        debug!("===PerspectiveDiffSync.add_active_agent_link(): Creating new active agent link");
        create_link(
            agent_root_hash,
            agent,
            LinkTypes::Index,
            LinkTag::new("active_agent"),
        )?;
    } else {
        debug!("===PerspectiveDiffSync.add_active_agent_link(): Link already exists, skipping");
    }

    let after_fn_end = get_now()?.time();
    debug!("===PerspectiveDiffSync.add_active_agent_link() - Profiling: Took {} to complete whole add_active_agent_link()", (after_fn_end - now_fn_start).num_milliseconds());
    Ok(())
}

pub fn broadcast_current<Retriever: PerspectiveDiffRetreiver>(
    my_did: &str,
) -> SocialContextResult<Option<Hash>> {
    let current = current_revision::<Retriever>()?;
    if let Some(current_revision) = &current {
        broadcast_revision::<Retriever>(current_revision.hash.clone(), my_did)?;
    };
    Ok(current.map(|rev| rev.hash))
}

/// Sends the revision `hash` to the recently active agents. The caller names a revision that is
/// already flushed to the chain: the receivers fetch it from the network, and an action that a
/// failed flush drops is never served.
fn broadcast_revision<Retriever: PerspectiveDiffRetreiver>(
    hash: Hash,
    my_did: &str,
) -> SocialContextResult<()> {
    let entry_ref = Retriever::get::<PerspectiveDiffEntryReference>(hash.clone())?;
    let signal_data = HashBroadcast {
        reference: entry_ref,
        reference_hash: hash,
        broadcast_author: my_did.to_string(),
    };
    let recent_agents = get_active_agents()?;
    send_remote_signal(signal_data.get_sb()?, recent_agents)?;
    Ok(())
}
