use hdk::prelude::*;
use perspective_diff_sync_integrity::{
    LinkTypes, PerspectiveDiff, PerspectiveDiffEntryReference, Snapshot,
};
use std::collections::{BTreeMap, VecDeque};

use crate::errors::{SocialContextError, SocialContextResult};
use crate::link_adapter::chunked_diffs::load_diff_from_entry;
use crate::retriever::PerspectiveDiffRetreiver;
use crate::utils::get_now;
use crate::Hash;

/// The entries of one revision and its ancestors down to the snapshots, as `render` and the
/// first pull read them. What a pull has not seen yet comes from `walk::History`.
pub struct Workspace {
    pub entry_map: BTreeMap<Hash, PerspectiveDiffEntryReference>,
}

impl Workspace {
    pub fn new() -> Workspace {
        Workspace {
            entry_map: BTreeMap::new(),
        }
    }

    // This is the easy case when we only build from one hash.
    // (either latest or our current hash, like in render).
    // We don't have to check for forks, we just deep search from the given
    // diff and terminate at leafs and snapshots.
    // Since we don't have to detect and handle forks, we don't need
    // to unroll snapshots and just treat them as leafs.
    pub fn collect_only_from_latest<Retriever: PerspectiveDiffRetreiver>(
        &mut self,
        latest: Hash,
    ) -> SocialContextResult<()> {
        //debug!("===Workspace.collect_only_from_latest(): Function start");
        //let fn_start = get_now()?.time();

        // Initializing with only one branch starting from the given hash.
        let mut unprocessed_branches = VecDeque::new();
        unprocessed_branches.push_back(latest);

        let mut snapshot_seen = vec![];

        while !unprocessed_branches.is_empty() {
            let current_hash = unprocessed_branches[0].clone();

            if self.entry_map.contains_key(&current_hash) && !snapshot_seen.contains(&current_hash)
            {
                debug!("===Workspace.collect_only_from_latest(): CIRCLE DETECTED! Closing current branch...");
                unprocessed_branches.pop_front();
                continue;
            }

            let current_diff = Self::get_p_diff_reference::<Retriever>(current_hash.clone())?;

            if current_diff.diffs_since_snapshot == 0 {
                debug!("===Workspace.collect_only_from_latest(): Found a perspective diff reference containing a snapshot!");
                let snapshot = Self::get_snapshot(current_diff.clone())?;

                if snapshot.is_none() {
                    debug!("===Workspace.collect_only_from_latest(): ERROR: Expected to find snapshot link on current_diff where diffs_since_snapshot was 0");
                    self.handle_parents::<Retriever>(current_diff, current_hash, &mut unprocessed_branches)?;
                } else {
                    let mut snapshot = snapshot.unwrap();

                    // Process chunked diffs from snapshot
                    let mut last_diff = None;
                    for i in 0..snapshot.diff_chunks.len() {
                        let diff_chunk_hash = &snapshot.diff_chunks[i];

                        // Retrieve the actual chunked diff entry
                        let chunked_diff_entry =
                            Self::get_p_diff_reference::<Retriever>(diff_chunk_hash.clone())?;

                        self.entry_map
                            .insert(diff_chunk_hash.clone(), chunked_diff_entry);
                        last_diff = Some(vec![diff_chunk_hash.clone()]);
                    }

                    // Insert the current snapshot reference entry with empty diff and link to last chunk
                    self.entry_map.insert(
                        current_hash.clone(),
                        PerspectiveDiffEntryReference::new(
                            PerspectiveDiff::new(), // empty diff for snapshot reference itself
                            last_diff.clone(),
                            current_diff.generation,
                        ),
                    );

                    snapshot_seen.append(&mut snapshot.included_diffs);

                    // Snapshot terminates like an orphan.
                    // So we can close this branch and potentially continue
                    // with other unprocessed branches, if they exist.
                    unprocessed_branches.pop_front();
                };
            } else {
                self.handle_parents::<Retriever>(current_diff, current_hash, &mut unprocessed_branches)?;
            }
        }

        //let fn_end = get_now()?.time();
        //debug!("===Workspace.collect_only_from_latest() - Profiling: Took: {} to complete collect_only_from_latest() function", (fn_end - fn_start).num_milliseconds());

        Ok(())
    }

    fn handle_parents<Retriever: PerspectiveDiffRetreiver>(
        &mut self,
        current_diff: PerspectiveDiffEntryReference,
        current_hash: Hash,
        unprocessed_branches: &mut VecDeque<Hash>,
    ) -> SocialContextResult<()> {
        if let Some(parents) = &current_diff.parents {
            for i in 0..parents.len() {
                // Depth-first search:
                // We are replacing our search position (==current_hash==unprocessed_branches[0])
                // with the first parent.
                // Other parents are pushed on the vec as new branches to search later..
                if i == 0 {
                    unprocessed_branches[0] = parents[i].clone();
                } else {
                    unprocessed_branches.push_back(parents[i].clone())
                }
            }
        } else {
            // We arrived at a leaf/orphan (no parents).
            // So we can close this branch and potentially continue
            // with other unprocessed branches, if they exist.
            unprocessed_branches.pop_front();
        }

        // CRITICAL FIX: If the entry has chunked diffs, load them before inserting into entry_map
        // Otherwise render() will see empty additions/removals for chunked entries
        let resolved_diff = if current_diff.is_chunked() {
            debug!("===Workspace.handle_parents(): Entry {:?} is CHUNKED - loading {} chunk(s)",
                current_hash, current_diff.diff_chunks.as_ref().unwrap().len());
            let loaded_diff = load_diff_from_entry::<Retriever>(&current_diff)?;
            debug!("===Workspace.handle_parents(): Loaded chunked diff - additions: {}, removals: {}",
                loaded_diff.additions.len(), loaded_diff.removals.len());

            // Create a new entry with the loaded diff (inline, not chunked)
            PerspectiveDiffEntryReference {
                diff: loaded_diff,
                parents: current_diff.parents.clone(),
                diffs_since_snapshot: current_diff.diffs_since_snapshot,
                generation: current_diff.generation,
                diff_chunks: None, // No longer chunked after loading
            }
        } else {
            current_diff
        };

        self.entry_map.insert(current_hash, resolved_diff);
        Ok(())
    }

    pub fn get_p_diff_reference<Retriever: PerspectiveDiffRetreiver>(
        address: Hash,
    ) -> SocialContextResult<PerspectiveDiffEntryReference> {
        Retriever::get(address)
    }

    fn get_snapshot(
        address: PerspectiveDiffEntryReference,
    ) -> SocialContextResult<Option<Snapshot>> {
        debug!("===Workspace.get_snapshot(): Function start");
        let fn_start = get_now()?.time();

        let query = LinkQuery::try_new(hash_entry(address)?, LinkTypes::Snapshot)?
            .tag_prefix(LinkTag::new("snapshot"));
        let mut snapshot_links = get_links(query, GetStrategy::Local)?;

        if snapshot_links.len() > 0 {
            let snapshot = get(
                snapshot_links
                    .remove(0)
                    .target
                    .into_entry_hash()
                    .expect("Could not get entry hash"),
                GetOptions::network(),
            )?
            .ok_or(SocialContextError::InternalError(
                "Workspace::get_snapshot: Could not find entry while populating search",
            ))?
            .entry()
            .to_app_option::<Snapshot>()?
            .ok_or(SocialContextError::InternalError(
                "Expected element to contain app entry data",
            ))?;

            let fn_end = get_now()?.time();
            debug!("===Workspace.get_snapshot() - Profiling: Took: {} to complete get_snapshot() function", (fn_end - fn_start).num_milliseconds());

            Ok(Some(snapshot))
        } else {
            let fn_end = get_now()?.time();
            debug!("===Workspace.get_snapshot() - Profiling: Took: {} to complete get_snapshot() function", (fn_end - fn_start).num_milliseconds());

            Ok(None)
        }
    }

    pub fn squashed_diff<Retriever: PerspectiveDiffRetreiver>(
        &self,
    ) -> SocialContextResult<PerspectiveDiff> {
        //debug!("===Workspace.squashed_diff(): Function start");
        //let fn_start = get_now()?.time();

        let mut out = PerspectiveDiff {
            additions: vec![],
            removals: vec![],
        };
        for (_key, value) in self.entry_map.iter() {
            // Load diff handling both inline and chunked storage
            let mut loaded_diff = load_diff_from_entry::<Retriever>(value)?;
            out.additions.append(&mut loaded_diff.additions);
            out.removals.append(&mut loaded_diff.removals);
        }

        //let fn_end = get_now()?.time();
        //debug!("===Workspace.squashed_diff() - Profiling: Took: {} to complete squashed_diff() function", (fn_end - fn_start).num_milliseconds());

        Ok(out)
    }
}
