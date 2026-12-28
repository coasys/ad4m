use hdk::prelude::*;
use std::collections::HashSet;
use perspective_diff_sync_integrity::{
    expected_generation, EntryTypes, HashBroadcast, PerspectiveDiff, PerspectiveDiffEntryReference, PullResult,
};

use crate::errors::{SocialContextError, SocialContextResult};
use crate::link_adapter::chunked_diffs::load_diff_from_entry;
use crate::link_adapter::revisions::{
    current_revision, update_current_revision, update_current_revision_with_pending,
};
use crate::link_adapter::walk::History;
use crate::link_adapter::workspace::Workspace;
use crate::retriever::PerspectiveDiffRetreiver;
use crate::utils::get_now;
use crate::Hash;

/// Merges `latest` and `current`, and the pending revisions `extra_parents` that this agent has
/// followed but not merged, into one entry. `still_pending` stay pending. The scribe is the only
/// agent that calls it.
fn merge<Retriever: PerspectiveDiffRetreiver>(
    latest: Hash,
    current: Hash,
    extra_parents: Vec<Hash>,
    still_pending: Vec<Hash>,
) -> SocialContextResult<Hash> {
    debug!("===PerspectiveDiffSync.merge(): Function start");
    let fn_start = get_now()?.time();

    let latest_diff = Retriever::get::<PerspectiveDiffEntryReference>(latest.clone())?;
    let current_diff = Retriever::get::<PerspectiveDiffEntryReference>(current.clone())?;
    let mut diffs_since_snapshot =
        latest_diff.diffs_since_snapshot + current_diff.diffs_since_snapshot + 1;
    let mut parent_generations = vec![latest_diff.generation, current_diff.generation];
    for extra in &extra_parents {
        let extra_diff = Retriever::get::<PerspectiveDiffEntryReference>(extra.clone())?;
        diffs_since_snapshot += extra_diff.diffs_since_snapshot;
        parent_generations.push(extra_diff.generation);
    }
    //Create the merge diff
    let merge_diff = PerspectiveDiff {
        additions: vec![],
        removals: vec![],
    };

    let mut parents = vec![latest, current];
    parents.extend(extra_parents);

    //Create the merge entry reference
    let merge_entry_reference = PerspectiveDiffEntryReference {
        parents: Some(parents),
        diff: merge_diff.clone(),
        diffs_since_snapshot,
        generation: expected_generation(parent_generations),
        diff_chunks: None, // Merge entries always have empty inline diff
    };
    let merge_entry_reference_hash = Retriever::create_entry(
        EntryTypes::PerspectiveDiffEntryReference(merge_entry_reference.clone()),
    )?;
    debug!(
        "===PerspectiveDiffSync.merge(): Commited merge entry: {:#?}",
        merge_entry_reference_hash
    );

    let now = get_now()?;
    update_current_revision_with_pending::<Retriever>(
        merge_entry_reference_hash.clone(),
        still_pending,
        now,
    )?;

    let fn_end = get_now()?.time();
    debug!(
        "===PerspectiveDiffSync.merge() - Profiling: Took: {} to complete merge() function",
        (fn_end - fn_start).num_milliseconds()
    );
    Ok(merge_entry_reference_hash)
}

fn join_diffs<Retriever: PerspectiveDiffRetreiver>(
    entries: &[(Hash, PerspectiveDiffEntryReference)],
) -> SocialContextResult<PerspectiveDiff> {
    let mut out = PerspectiveDiff {
        additions: vec![],
        removals: vec![],
    };
    for diff_entry in entries {
        // Load diff handling both inline and chunked storage
        let mut loaded_diff = load_diff_from_entry::<Retriever>(&diff_entry.1)?;
        out.additions.append(&mut loaded_diff.additions);
        out.removals.append(&mut loaded_diff.removals);
    }
    Ok(out)
}

/// Takes the revision `theirs` of another agent into this agent's perspective.
///
/// - Our head is an ancestor of `theirs`: fast-forward.
/// - The scribe, with diverged heads: merge, and apply the diffs that are new.
/// - Any other agent, with diverged heads: apply the diffs that are new, keep our head, and
///   remember `theirs` as pending. The next commit takes the pending revisions as extra
///   parents (`commit`), so the scribe can fast-forward to that commit. A non-scribe never
///   writes a merge entry: two agents that merge the same pair never agree on one result.
///
/// A diff is applied once: `theirs` and the pending revisions are compared, and only what none of
/// our head and the pending revisions holds is applied.
pub fn pull<Retriever: PerspectiveDiffRetreiver>(
    emit: bool,
    theirs: Hash,
    is_scribe: bool,
) -> SocialContextResult<PullResult> {
    debug!("===PerspectiveDiffSync.pull(): Function start");
    let fn_start = get_now()?.time();

    let current = current_revision::<Retriever>()?;
    let current_hash = current.clone().map(|val| val.hash);
    debug!(
        "===PerspectiveDiffSync.pull(): Pull made with theirs: {:#?} and current: {:#?}",
        theirs, current
    );

    let theirs_hash = theirs.clone();

    if Some(theirs_hash) == current_hash {
        return Ok(PullResult {
            diff: PerspectiveDiff::default(),
            current_revision: current_hash,
        });
    }

    if current.is_none() {
        let mut workspace = Workspace::new();
        workspace.collect_only_from_latest::<Retriever>(theirs.clone())?;
        let diff = workspace.squashed_diff::<Retriever>()?;
        update_current_revision::<Retriever>(theirs, get_now()?)?;
        emit_signal(diff.clone())?;
        return Ok(PullResult {
            diff: PerspectiveDiff::default(),
            current_revision: None,
        });
    }

    let current = current.expect("current missing handled above");
    let nothing_new = || PullResult {
        diff: PerspectiveDiff::default(),
        current_revision: Some(current.hash.clone()),
    };

    // We followed this revision already.
    if current.pending.contains(&theirs) {
        return Ok(nothing_new());
    }

    let mut history = History::<Retriever>::new();
    let against_head = history.gap(&theirs, &current.hash)?;

    // First check if we are actually ahead of them -> we don't have to do anything
    // they will have to merge with / or fast-forward to our current
    if against_head.base_has_theirs {
        debug!("===PerspectiveDiffSync.pull(): We are ahead of them. They will have to pull/fast-forward. Exiting without change...");
        return Ok(nothing_new());
    }

    // The pending revisions: those that `theirs` includes are dropped (theirs becomes their
    // successor), the others stay. What a pending revision holds was applied when we followed
    // it, so it is not applied again.
    let mut unseen = against_head.unseen;
    let mut pending = vec![];
    for followed in &current.pending {
        let against_followed = history.gap(&theirs, followed)?;
        if against_followed.base_has_theirs {
            debug!("===PerspectiveDiffSync.pull(): A revision we followed holds theirs. Exiting without change...");
            return Ok(nothing_new());
        }
        if !against_followed.theirs_has_base {
            pending.push(followed.clone());
        }
        let new_to_followed = against_followed
            .unseen
            .into_iter()
            .map(|val| val.0)
            .collect::<HashSet<Hash>>();
        unseen.retain(|val| new_to_followed.contains(&val.0));
    }

    let fast_forward_possible = against_head.theirs_has_base;

    let (diffs, current_revision) = if fast_forward_possible {
        debug!("===PerspectiveDiffSync.pull(): There are paths between current and latest, lets fast forward the changes we have missed!");
        let out = join_diffs::<Retriever>(&unseen)?;
        update_current_revision_with_pending::<Retriever>(
            theirs.clone(),
            pending,
            get_now()?,
        )?;
        (out, theirs)
    } else if is_scribe {
        debug!("===PerspectiveDiffSync.pull():There are no paths between current and latest, we must merge current and latest");
        // The merge entry names its parents; it fails to commit while one of them is not valid
        // on the DHT yet, and the signal of what this pull applies would already be out. So the
        // pull ends before it applies anything, and the next tick retries. A followed revision
        // that is not valid yet stays pending for a later merge or commit.
        if !Retriever::is_valid_on_dht(&theirs) || !Retriever::is_valid_on_dht(&current.hash) {
            return Err(SocialContextError::InternalError(
                "pull: a parent of the merge is not valid on the DHT yet",
            ));
        }
        let (extra_parents, still_pending): (Vec<Hash>, Vec<Hash>) = pending
            .into_iter()
            .partition(|followed| Retriever::is_valid_on_dht(followed));
        let out = join_diffs::<Retriever>(&unseen)?;
        let merge_hash =
            merge::<Retriever>(theirs, current.hash.clone(), extra_parents, still_pending)?;
        (out, merge_hash)
    } else {
        debug!("===PerspectiveDiffSync.pull(): Have to merge but I'm not a scribe. Applying the new diffs and following theirs with my next commit...");
        let out = join_diffs::<Retriever>(&unseen)?;
        pending.push(theirs);
        update_current_revision_with_pending::<Retriever>(
            current.hash.clone(),
            pending,
            get_now()?,
        )?;
        (out, current.hash.clone())
    };

    let fn_end = get_now()?.time();
    debug!(
        "===PerspectiveDiffSync.pull() - Profiling: Took: {} to complete pull() function",
        (fn_end - fn_start).num_milliseconds()
    );

    //Emit the signal in case the client connection has a timeout during the zome call
    if emit {
        if diffs.additions.len() > 0 || diffs.removals.len() > 0 {
            emit_signal(diffs.clone())?;
        }
    }
    Ok(PullResult {
        diff: diffs,
        current_revision: Some(current_revision),
    })
}

pub fn handle_broadcast<Retriever: PerspectiveDiffRetreiver>(
    broadcast: HashBroadcast,
) -> SocialContextResult<()> {
    // debug!("===PerspectiveDiffSync.fast_forward_signal(): Function start");
    // let fn_start = get_now()?.time();
    let diff_reference = broadcast.reference.clone();
    let revision = broadcast.reference_hash.clone();

    let current_revision = current_revision::<Retriever>()?;

    if current_revision.is_some() {
        let current_revision = current_revision.unwrap();
        if revision == current_revision.hash {
            // debug!("===PerspectiveDiffSync.fast_forward_signal(): Revision is the same as current");
        };
        if diff_reference.parents == Some(vec![current_revision.hash]) {
            // debug!("===PerspectiveDiffSync.fast_forward_signal(): Revisions parent is the same as current, we can fast forward our current");
            // CRITICAL: Load diff BEFORE updating current_revision
            // If loading fails (e.g., chunks not available), we should NOT update current_revision
            let loaded_diff = load_diff_from_entry::<Retriever>(&broadcast.reference)?;
            // Only update current_revision if we successfully loaded the diff
            update_current_revision_with_pending::<Retriever>(
                revision,
                current_revision.pending.clone(),
                get_now()?,
            )?;
            emit_signal(loaded_diff)?;
        };
    };
    emit_signal(broadcast)?;
    // let fn_end = get_now()?.time();
    // debug!("===PerspectiveDiffSync.fast_forward_signal() - Profiling: Took: {} to complete fast_forward_signal() function", (fn_end - fn_start).num_milliseconds());
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::pull;
    use crate::retriever::{
        create_node_id_link_expression, create_node_id_vec, node_id_hash, MockPerspectiveGraph,
        PerspectiveDiffRetreiver, GLOBAL_MOCKED_GRAPH,
    };
    use crate::utils::create_link_expression;
    use dot_structures;

    #[test]
    fn test_fast_forward_merge() {
        fn update() {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(
                r#"digraph {
                0 [ label = "0" ]
                1 [ label = "1" ]
                2 [ label = "2" ]
                3 [ label = "3" ]

                1 -> 0 
                2 -> 0 
                3 -> 1 
                3 -> 2
                
            }"#,
            )
            .unwrap();
        }
        update();

        let latest_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("3")));

        let current_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("2")));
        let update_current =
            MockPerspectiveGraph::update_current_revision(current_node_hash, chrono::Utc::now());
        assert!(update_current.is_ok());

        let pull_res = pull::<MockPerspectiveGraph>(false, latest_node_hash, true);
        assert!(pull_res.is_ok());
        let pull_res = pull_res.unwrap();

        let node_1 = &node_id_hash(&dot_structures::Id::Plain(String::from("1"))).to_string();
        let node_3 = &node_id_hash(&dot_structures::Id::Plain(String::from("3"))).to_string();
        let expected_additions = vec![
            create_link_expression(node_1, node_1),
            create_link_expression(node_3, node_3),
        ];

        assert!(pull_res
            .diff
            .additions
            .iter()
            .all(|item| expected_additions.contains(item)));
    }

    #[test]
    fn test_complex_merge() {
        fn update() {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(
                r#"digraph {
                1 [ label = "1" ]
                2 [ label = "2" ]
                3 [ label = "3" ]
                4 [ label = "4" ]
                5 [ label = "5" ]
                6 [ label = "6" ]
            
                3 -> 2
                4 -> 2
                5 -> 3
                5 -> 4
                6 -> 5
            }"#,
            )
            .unwrap();
        }
        update();

        let latest_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("6")));

        let current_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("1")));
        let update_current =
            MockPerspectiveGraph::update_current_revision(current_node_hash, chrono::Utc::now());
        assert!(update_current.is_ok());

        let pull_res = pull::<MockPerspectiveGraph>(false, latest_node_hash.clone(), true);
        assert!(pull_res.is_ok());
        let pull_res = pull_res.unwrap();

        let node_2 = &node_id_hash(&dot_structures::Id::Plain(String::from("2"))).to_string();
        let node_3 = &node_id_hash(&dot_structures::Id::Plain(String::from("3"))).to_string();
        let node_4 = &node_id_hash(&dot_structures::Id::Plain(String::from("4"))).to_string();
        let node_5 = &node_id_hash(&dot_structures::Id::Plain(String::from("5"))).to_string();
        let node_6 = &node_id_hash(&dot_structures::Id::Plain(String::from("6"))).to_string();
        let expected_additions = vec![
            create_link_expression(node_2, node_2),
            create_link_expression(node_3, node_3),
            create_link_expression(node_4, node_4),
            create_link_expression(node_5, node_5),
            create_link_expression(node_6, node_6),
        ];

        assert!(pull_res
            .diff
            .additions
            .iter()
            .all(|item| expected_additions.contains(item)));

        //Test that a merge actually happened and current was updated
        let new_current = MockPerspectiveGraph::current_revision();
        assert!(new_current.is_ok());
        let new_current = new_current.unwrap();

        assert!(new_current.unwrap().hash != latest_node_hash);
    }

    #[test]
    fn test_complex_fast_forward() {
        fn update() {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(
                r#"digraph {
                1 [ label = "1" ]
                2 [ label = "2" ]
                3 [ label = "3" ]
                4 [ label = "4" ]
                5 [ label = "5" ]
                6 [ label = "6" ]
            
                3 -> 2
                4 -> 2
                5 -> 3
                5 -> 4
                6 -> 5
            }"#,
            )
            .unwrap();
        }
        update();

        let latest_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("6")));

        let current_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("4")));
        let update_current =
            MockPerspectiveGraph::update_current_revision(current_node_hash, chrono::Utc::now());
        assert!(update_current.is_ok());

        let pull_res = pull::<MockPerspectiveGraph>(false, latest_node_hash, true);
        assert!(pull_res.is_ok());
        let pull_res = pull_res.unwrap();

        let node_3 = &node_id_hash(&dot_structures::Id::Plain(String::from("3"))).to_string();
        let node_5 = &node_id_hash(&dot_structures::Id::Plain(String::from("5"))).to_string();
        let node_6 = &node_id_hash(&dot_structures::Id::Plain(String::from("6"))).to_string();
        let expected_additions = vec![
            create_link_expression(node_3, node_3),
            create_link_expression(node_5, node_5),
            create_link_expression(node_6, node_6),
        ];

        assert!(pull_res
            .diff
            .additions
            .iter()
            .all(|item| expected_additions.contains(item)));
    }

    #[test]
    fn test_fast_forward_after_merge() {
        fn update() {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(
                r#"digraph {
                1 [ label = "1" ]
                2 [ label = "2" ]
                3 [ label = "3" ]
                4 [ label = "4" ]
                5 [ label = "5" ]
                6 [ label = "6" ]
                7 [ label = "7" ]
            
                3 -> 2
                4 -> 2
                5 -> 3
                5 -> 4
                6 -> 5
                7 -> 1
                7 -> 6
            }"#,
            )
            .unwrap();
        }
        update();

        let latest_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("7")));

        let current_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("6")));
        let update_current =
            MockPerspectiveGraph::update_current_revision(current_node_hash, chrono::Utc::now());
        assert!(update_current.is_ok());

        let pull_res = pull::<MockPerspectiveGraph>(false, latest_node_hash, true);
        assert!(pull_res.is_ok());
        let pull_res = pull_res.unwrap();

        let node_1 = &node_id_hash(&dot_structures::Id::Plain(String::from("1"))).to_string();
        let node_7 = &node_id_hash(&dot_structures::Id::Plain(String::from("7"))).to_string();
        let expected_additions = vec![
            create_link_expression(node_1, node_1),
            create_link_expression(node_7, node_7),
        ];

        assert!(pull_res
            .diff
            .additions
            .iter()
            .all(|item| expected_additions.contains(item)));
    }

    #[test]
    fn test_pull_complex_merge_implicit_zero() {
        fn update() {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(
                r#"digraph {
                1 [ label = "1" ]
                2 [ label = "2" ]
                3 [ label = "3" ]
                4 [ label = "4" ]
                5 [ label = "5" ]
                6 [ label = "6" ]
                4 -> 2 [ label = "()" ]
                5 -> 4 [ label = "()" ]
                5 -> 3 [ label = "()" ]
                6 -> 5 [ label = "()" ]
            }"#,
            )
            .unwrap();
        }
        update();

        let node_1 = node_id_hash(&dot_structures::Id::Plain(String::from("1")));
        let node_6 = node_id_hash(&dot_structures::Id::Plain(String::from("6")));

        let latest_node_hash = node_1;

        let current_node_hash = node_6;
        let update_current = MockPerspectiveGraph::update_current_revision(
            current_node_hash.clone(),
            chrono::Utc::now(),
        );
        assert!(update_current.is_ok());

        let node_1 = &node_id_hash(&dot_structures::Id::Plain(String::from("1"))).to_string();
        let expected_additions = vec![create_link_expression(node_1, node_1)];

        let pull_res = pull::<MockPerspectiveGraph>(false, latest_node_hash.clone(), true);
        assert!(pull_res.is_ok());
        assert!(pull_res
            .unwrap()
            .diff
            .additions
            .iter()
            .all(|item| expected_additions.contains(item)));

        //ensure that merge was created and thus current revision got updated
        let current = MockPerspectiveGraph::current_revision();
        assert!(current.unwrap().unwrap().hash != current_node_hash);
    }

    #[test]
    fn test_pull_complex_merge_implicit_zero_reversed() {
        fn update() {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(
                r#"digraph {
                1 [ label = "1" ]
                2 [ label = "2" ]
                3 [ label = "3" ]
                4 [ label = "4" ]
                5 [ label = "5" ]
                6 [ label = "6" ]
                4 -> 2 [ label = "()" ]
                5 -> 4 [ label = "()" ]
                5 -> 3 [ label = "()" ]
                6 -> 5 [ label = "()" ]
            }"#,
            )
            .unwrap();
        }
        update();

        let node_1 = node_id_hash(&dot_structures::Id::Plain(String::from("1")));
        let node_6 = node_id_hash(&dot_structures::Id::Plain(String::from("6")));

        let latest_node_hash = node_6;

        let current_node_hash = node_1;
        let update_current = MockPerspectiveGraph::update_current_revision(
            current_node_hash.clone(),
            chrono::Utc::now(),
        );
        assert!(update_current.is_ok());

        let node_6 = &node_id_hash(&dot_structures::Id::Plain(String::from("6"))).to_string();
        let node_5 = &node_id_hash(&dot_structures::Id::Plain(String::from("5"))).to_string();
        let node_4 = &node_id_hash(&dot_structures::Id::Plain(String::from("4"))).to_string();
        let node_3 = &node_id_hash(&dot_structures::Id::Plain(String::from("3"))).to_string();
        let node_2 = &node_id_hash(&dot_structures::Id::Plain(String::from("2"))).to_string();
        let expected_additions = vec![
            create_link_expression(node_6, node_6),
            create_link_expression(node_5, node_5),
            create_link_expression(node_4, node_4),
            create_link_expression(node_3, node_3),
            create_link_expression(node_2, node_2),
        ];

        let pull_res = pull::<MockPerspectiveGraph>(false, latest_node_hash.clone(), true);
        assert!(pull_res.is_ok());
        assert!(pull_res
            .unwrap()
            .diff
            .additions
            .iter()
            .all(|item| expected_additions.contains(item)));

        //ensure that merge was created and thus current revision got updated
        let current = MockPerspectiveGraph::current_revision();
        assert!(current.unwrap().unwrap().hash != current_node_hash);
    }

    #[test]
    fn test_three_null_parents() {
        fn update() {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(
                r#"digraph {
                1 [ label = "1" ]
                2 [ label = "2" ]
                3 [ label = "3" ]
                4 [ label = "4" ]
                5 [ label = "5" ]

                4 -> 2
                4 -> 3
                5 -> 4
                5 -> 1
            }"#,
            )
            .unwrap();
        }
        update();

        let latest_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("5")));

        let current_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("2")));
        let update_current = MockPerspectiveGraph::update_current_revision(
            current_node_hash.clone(),
            chrono::Utc::now(),
        );
        assert!(update_current.is_ok());

        let pull_res = pull::<MockPerspectiveGraph>(false, latest_node_hash.clone(), true);
        assert!(pull_res.is_ok());
        println!("{:#?}", pull_res);
        let pull_res = pull_res.unwrap();

        let node_5 = &node_id_hash(&dot_structures::Id::Plain(String::from("5"))).to_string();
        let node_4 = &node_id_hash(&dot_structures::Id::Plain(String::from("4"))).to_string();
        let node_3 = &node_id_hash(&dot_structures::Id::Plain(String::from("3"))).to_string();
        let node_1 = &node_id_hash(&dot_structures::Id::Plain(String::from("1"))).to_string();
        let expected_additions = vec![
            create_link_expression(node_5, node_5),
            create_link_expression(node_4, node_4),
            create_link_expression(node_3, node_3),
            create_link_expression(node_1, node_1),
        ];

        assert!(pull_res
            .diff
            .additions
            .iter()
            .all(|item| expected_additions.contains(item)));

        //ensure that no merge was created
        //let latest = MockPerspectiveGraph::latest_revision();
        //assert!(latest.unwrap().unwrap().hash == latest_node_hash);
    }

    #[test]
    fn test_four_null_parents() {
        fn update() {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(
                r#"digraph {
                1 [ label = "1" ]
                2 [ label = "2" ]
                3 [ label = "3" ]
                4 [ label = "4" ]
                5 [ label = "5" ]
                6 [ label = "6" ]

                4 -> 2
                4 -> 3
                5 -> 4
                5 -> 1
            }"#,
            )
            .unwrap();
        }
        update();

        let latest_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("5")));

        let current_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("6")));
        let update_current = MockPerspectiveGraph::update_current_revision(
            current_node_hash.clone(),
            chrono::Utc::now(),
        );
        assert!(update_current.is_ok());

        let pull_res = pull::<MockPerspectiveGraph>(false, latest_node_hash.clone(), true);
        assert!(pull_res.is_ok());
        println!("{:#?}", pull_res);
        let pull_res = pull_res.unwrap();

        let node_5 = &node_id_hash(&dot_structures::Id::Plain(String::from("5"))).to_string();
        let node_4 = &node_id_hash(&dot_structures::Id::Plain(String::from("4"))).to_string();
        let node_3 = &node_id_hash(&dot_structures::Id::Plain(String::from("3"))).to_string();
        let node_2 = &node_id_hash(&dot_structures::Id::Plain(String::from("2"))).to_string();
        let node_1 = &node_id_hash(&dot_structures::Id::Plain(String::from("1"))).to_string();
        let expected_additions = vec![
            create_link_expression(node_5, node_5),
            create_link_expression(node_4, node_4),
            create_link_expression(node_3, node_3),
            create_link_expression(node_2, node_2),
            create_link_expression(node_1, node_1),
        ];

        assert!(pull_res
            .diff
            .additions
            .iter()
            .all(|item| expected_additions.contains(item)));

        //ensure that merge was created and thus current revision got updated
        let current = MockPerspectiveGraph::current_revision();
        assert!(current.unwrap().unwrap().hash != current_node_hash);
    }

    #[test]
    fn test_high_complex_graph() {
        fn update() {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(
                &crate::link_adapter::test_graphs::HIGH_COMPLEX_GRAPH,
            )
            .unwrap();
        }
        update();

        let latest_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("52")));

        let current_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("55")));
        let update_current = MockPerspectiveGraph::update_current_revision(
            current_node_hash.clone(),
            chrono::Utc::now(),
        );
        assert!(update_current.is_ok());

        let pull_res = pull::<MockPerspectiveGraph>(false, latest_node_hash.clone(), true);
        assert!(pull_res.is_ok());
        //println!("{:#?}", pull_res);
        let pull_res = pull_res.unwrap();

        let mut expected_additions = create_node_id_vec(23, 52);
        expected_additions.push(create_node_id_link_expression(20));
        expected_additions.push(create_node_id_link_expression(21));

        for addition in expected_additions.clone() {
            assert!(pull_res.diff.additions.contains(&addition));
        }
        assert!(pull_res
            .diff
            .additions
            .iter()
            .all(|item| expected_additions.contains(item)));

        //ensure that merge was created and thus current revision got updated
        let current = MockPerspectiveGraph::current_revision();
        assert!(current.unwrap().unwrap().hash != current_node_hash);
    }

    #[test]
    fn test_late_join() {
        fn update() {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(&crate::link_adapter::test_graphs::LATE_JOIN)
                .unwrap();
        }
        update();

        let latest_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("314")));

        let current_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("313")));
        let update_current = MockPerspectiveGraph::update_current_revision(
            current_node_hash.clone(),
            chrono::Utc::now(),
        );
        assert!(update_current.is_ok());

        let pull_res = pull::<MockPerspectiveGraph>(false, latest_node_hash.clone(), true);
        assert!(pull_res.is_ok());
        //println!("{:#?}", pull_res);
        let pull_res = pull_res.unwrap();

        let expected_additions = vec![create_node_id_link_expression(314)];

        assert!(pull_res
            .diff
            .additions
            .iter()
            .all(|item| expected_additions.contains(item)));

        //ensure that merge was created and thus current revision got updated
        let current = MockPerspectiveGraph::current_revision();
        assert!(current.unwrap().unwrap().hash != current_node_hash);
    }

    #[test]
    fn test_late_join_from_syncd() {
        fn update() {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(&crate::link_adapter::test_graphs::LATE_JOIN2)
                .unwrap();
        }
        update();

        let latest_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("304")));

        let current_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("301")));
        let update_current = MockPerspectiveGraph::update_current_revision(
            current_node_hash.clone(),
            chrono::Utc::now(),
        );
        assert!(update_current.is_ok());

        let pull_res = pull::<MockPerspectiveGraph>(false, latest_node_hash.clone(), true);
        assert!(pull_res.is_ok());
        let pull_res = pull_res.unwrap();

        let expected_additions = vec![
            create_node_id_link_expression(304),
            create_node_id_link_expression(303),
            create_node_id_link_expression(302),
        ];

        assert!(pull_res
            .diff
            .additions
            .iter()
            .all(|item| expected_additions.contains(item)));

        //ensure that merge was created and thus current revision got updated
        let current = MockPerspectiveGraph::current_revision();
        assert!(current.unwrap().unwrap().hash != current_node_hash);
    }

    #[test]
    fn test_late_join_from_unsyncd() {
        fn update() {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(&crate::link_adapter::test_graphs::LATE_JOIN2)
                .unwrap();
        }
        update();

        let latest_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("301")));

        let current_node_hash = node_id_hash(&dot_structures::Id::Plain(String::from("304")));
        let update_current = MockPerspectiveGraph::update_current_revision(
            current_node_hash.clone(),
            chrono::Utc::now(),
        );
        assert!(update_current.is_ok());

        let pull_res = pull::<MockPerspectiveGraph>(false, latest_node_hash.clone(), true);
        assert!(pull_res.is_ok());
        let pull_res = pull_res.unwrap();

        let expected_additions = create_node_id_vec(1, 301);

        assert!(pull_res
            .diff
            .additions
            .iter()
            .all(|item| expected_additions.contains(item)));

        //ensure that merge was created and thus current revision got updated
        let current = MockPerspectiveGraph::current_revision();
        assert!(current.unwrap().unwrap().hash != current_node_hash);
    }
}

#[cfg(test)]
mod stall_tests {
    //! The late stall between two executors. The scribe merges the host's head and the
    //! remote's head into `3`. The host (not the scribe) can follow `3` only while its head
    //! is still an ancestor of `3`. Node `1` is the host's head at the time of the merge,
    //! `2` the remote's commit, `3` the scribe's merge, `4` a host commit made after the
    //! merge but before the host pulls.
    use super::pull;
    use crate::retriever::{
        node_id_hash, MockPerspectiveGraph, PerspectiveDiffRetreiver, GLOBAL_MOCKED_GRAPH,
    };
    use crate::utils::create_link_expression;

    const MERGE_GRAPH: &str = r#"digraph {
        1 [ label = "1" ]
        2 [ label = "2" ]
        3 [ label = "3" ]
        4 [ label = "4" ]
        2 -> 1
        3 -> 1
        3 -> 2
        4 -> 1
    }"#;

    fn node(name: &str) -> crate::Hash {
        node_id_hash(&dot_structures::Id::Plain(String::from(name)))
    }

    fn pull_merge_from(current: &str, is_scribe: bool) -> perspective_diff_sync_integrity::PullResult {
        {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(MERGE_GRAPH).unwrap();
        }
        MockPerspectiveGraph::update_current_revision(node(current), chrono::Utc::now()).unwrap();
        pull::<MockPerspectiveGraph>(false, node("3"), is_scribe).unwrap()
    }

    fn remote_link() -> perspective_diff_sync_integrity::LinkExpression {
        let id = node("2").to_string();
        create_link_expression(&id, &id)
    }

    /// The host did not commit since the merge: it fast-forwards to the merge.
    #[test]
    fn non_scribe_with_unmoved_head_follows_the_merge() {
        let res = pull_merge_from("1", false);
        assert!(res.diff.additions.contains(&remote_link()));
        assert_eq!(res.current_revision, Some(node("3")));
    }

    /// Control: the scribe with a moved head merges and receives the remote's link.
    #[test]
    fn scribe_with_moved_head_receives_the_remote_link() {
        let res = pull_merge_from("4", true);
        assert!(res.diff.additions.contains(&remote_link()));
    }

    /// The host committed (`4`) after the merge. Its head is no ancestor of the merge and it
    /// is not the scribe: it applies the remote's link anyway and follows the merge with its
    /// next commit. Before this was possible the remote's link stayed unseen for as long as
    /// the host kept committing between two pulls.
    #[test]
    fn non_scribe_with_moved_head_receives_the_remote_link() {
        let res = pull_merge_from("4", false);
        assert!(
            res.diff.additions.contains(&remote_link()),
            "the host's pull applied nothing: {:?}",
            res.diff
        );
    }
}

#[cfg(test)]
mod follow_tests {
    //! A non-scribe that cannot fast-forward applies the new diffs once, keeps its head and
    //! remembers the revision as pending (`LocalHashReference::pending`); the next commit
    //! takes it as a parent. `1` is the common ancestor, `4` the host's head, `2` the remote's
    //! commit and `3` the scribe's merge of `1` and `2`. `5` is a later commit on top of `3`,
    //! `6` a later commit of the host on top of `4`, `7` the scribe's merge of `6` and `3`, `8`
    //! another remote head.
    use super::pull;
    use crate::link_adapter::revisions::current_revision;
    use crate::retriever::{
        node_id_hash, MockPerspectiveGraph, PerspectiveDiffRetreiver, GLOBAL_MOCKED_GRAPH,
        NOT_YET_ON_DHT,
    };
    use crate::utils::create_link_expression;
    use crate::Hash;
    use perspective_diff_sync_integrity::{LinkExpression, PerspectiveDiffEntryReference};

    const GRAPH: &str = r#"digraph {
        1 [ label = "1" ]
        2 [ label = "2" ]
        3 [ label = "3" ]
        4 [ label = "4" ]
        5 [ label = "5" ]
        6 [ label = "6" ]
        7 [ label = "7" ]
        8 [ label = "8" ]
        2 -> 1
        3 -> 1
        3 -> 2
        4 -> 1
        5 -> 3
        6 -> 4
        7 -> 6
        7 -> 3
        8 -> 1
    }"#;

    fn node(name: &str) -> Hash {
        node_id_hash(&dot_structures::Id::Plain(String::from(name)))
    }

    fn link(name: &str) -> LinkExpression {
        let id = node(name).to_string();
        create_link_expression(&id, &id)
    }

    fn start_at(head: &str) {
        {
            let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
            *graph = MockPerspectiveGraph::from_dot(GRAPH).unwrap();
        }
        NOT_YET_ON_DHT.lock().unwrap().clear();
        MockPerspectiveGraph::update_current_revision(node(head), chrono::Utc::now()).unwrap();
    }

    fn pull_as(theirs: &str, is_scribe: bool) -> perspective_diff_sync_integrity::PullResult {
        pull::<MockPerspectiveGraph>(false, node(theirs), is_scribe).unwrap()
    }

    fn state() -> (Hash, Vec<Hash>) {
        let current = current_revision::<MockPerspectiveGraph>().unwrap().unwrap();
        (current.hash, current.pending)
    }

    #[test]
    fn non_scribe_applies_the_merge_once_and_keeps_its_head() {
        start_at("4");
        let first = pull_as("3", false);
        assert!(first.diff.additions.contains(&link("2")));
        assert_eq!(first.current_revision, Some(node("4")));
        assert_eq!(state(), (node("4"), vec![node("3")]));

        let again = pull_as("3", false);
        assert!(again.diff.additions.is_empty() && again.diff.removals.is_empty());
        assert_eq!(state(), (node("4"), vec![node("3")]));
    }

    #[test]
    fn a_descendant_of_a_followed_revision_applies_only_what_is_new() {
        start_at("4");
        pull_as("3", false);
        let res = pull_as("5", false);
        assert_eq!(res.diff.additions, vec![link("5")]);
        assert_eq!(state(), (node("4"), vec![node("5")]));
    }

    #[test]
    fn an_ancestor_of_a_followed_revision_applies_nothing() {
        start_at("4");
        pull_as("5", false);
        let res = pull_as("3", false);
        assert!(res.diff.additions.is_empty());
        assert_eq!(state(), (node("4"), vec![node("5")]));
    }

    #[test]
    fn fast_forward_keeps_the_followed_revision_until_a_revision_includes_it() {
        start_at("4");
        pull_as("3", false);
        let ff = pull_as("6", false);
        assert_eq!(ff.diff.additions, vec![link("6")]);
        assert_eq!(state(), (node("6"), vec![node("3")]));

        let merged = pull_as("7", false);
        assert_eq!(merged.diff.additions, vec![link("7")]);
        assert_eq!(state(), (node("7"), vec![]));
    }

    #[test]
    fn two_diverged_remote_heads_are_both_followed() {
        start_at("4");
        pull_as("3", false);
        let res = pull_as("8", false);
        assert_eq!(res.diff.additions, vec![link("8")]);
        assert_eq!(state(), (node("4"), vec![node("3"), node("8")]));
    }

    /// A merge names `theirs` as a parent and fails to commit while `theirs` is not valid on the
    /// DHT; the signal of what the pull applied is out by then, and the next pull applies and
    /// signals it again. The pull ends before it applies anything.
    #[test]
    fn the_scribe_applies_nothing_while_theirs_is_not_valid_on_the_dht() {
        start_at("4");
        NOT_YET_ON_DHT.lock().unwrap().insert(node("3"));
        let before = state();
        assert!(pull::<MockPerspectiveGraph>(true, node("3"), true).is_err());
        assert_eq!(state(), before);

        NOT_YET_ON_DHT.lock().unwrap().clear();
        let res = pull_as("3", true);
        assert!(res.diff.additions.contains(&link("2")));
        assert_ne!(res.current_revision, Some(node("4")));
    }

    /// A followed revision that is not valid yet stays out of the merge and stays pending.
    #[test]
    fn the_scribe_leaves_a_followed_revision_that_is_not_valid_yet_pending() {
        start_at("4");
        pull_as("3", false);
        NOT_YET_ON_DHT.lock().unwrap().insert(node("3"));
        let res = pull_as("8", true);
        assert_eq!(res.diff.additions, vec![link("8")]);
        let (head, pending) = state();
        assert_eq!(pending, vec![node("3")]);
        let merge = MockPerspectiveGraph::get::<PerspectiveDiffEntryReference>(head).unwrap();
        assert_eq!(merge.parents, Some(vec![node("8"), node("4")]));
    }

    #[test]
    fn the_scribe_merges_the_followed_revisions_too() {
        start_at("4");
        pull_as("3", false);
        let res = pull_as("8", true);
        assert_eq!(res.diff.additions, vec![link("8")]);
        let (head, pending) = state();
        assert!(pending.is_empty());
        assert_eq!(Some(head.clone()), res.current_revision);
        let merge = MockPerspectiveGraph::get::<PerspectiveDiffEntryReference>(head).unwrap();
        assert_eq!(merge.parents, Some(vec![node("8"), node("4"), node("3")]));
    }
}

/// The walk of `pull` must visit the entries the pull is about, not the whole history.
#[cfg(test)]
mod walk_tests {
    use super::pull;
    use crate::retriever::{
        node_id_hash, MockPerspectiveGraph, PerspectiveDiffRetreiver, GET_COUNT,
        GLOBAL_MOCKED_GRAPH,
    };
    use crate::utils::create_link_expression;
    use std::sync::atomic::Ordering;

    fn node(name: &str) -> crate::Hash {
        node_id_hash(&dot_structures::Id::Plain(String::from(name)))
    }

    /// Two agents that commit all the time and follow each other with a lag of two entries:
    /// ours `1..=n`, theirs `1001..=1000+n`; entry `i` has the parents `i-1` and the entry
    /// `1000+i-2` of the other agent, and the same the other way round. No entry but the first is
    /// a common ancestor that all later entries pass through.
    fn ladder(n: usize) -> String {
        let mut dot = String::from("digraph {\n 0 [ label = \"0\" ]\n");
        for i in 1..=n {
            dot.push_str(&format!(" {i} [ label = \"{i}\" ]\n"));
            dot.push_str(&format!(" {} [ label = \"{}\" ]\n", 1000 + i, 1000 + i));
        }
        dot.push_str(" 1 -> 0\n 1001 -> 0\n");
        for i in 2..=n {
            dot.push_str(&format!(" {i} -> {}\n", i - 1));
            dot.push_str(&format!(" {} -> {}\n", 1000 + i, 1000 + i - 1));
            if i > 2 {
                dot.push_str(&format!(" {i} -> {}\n", 1000 + i - 2));
                dot.push_str(&format!(" {} -> {}\n", 1000 + i, i - 2));
            }
        }
        dot.push('}');
        dot
    }

    /// Pulls `1000+n` into the head `n` of the ladder; returns the pull result and the number of
    /// entries it loaded.
    fn pull_ladder(n: usize) -> (perspective_diff_sync_integrity::PullResult, usize) {
        *GLOBAL_MOCKED_GRAPH.lock().unwrap() =
            MockPerspectiveGraph::from_dot(&ladder(n)).unwrap();
        MockPerspectiveGraph::update_current_revision(node(&n.to_string()), chrono::Utc::now())
            .unwrap();
        let before = GET_COUNT.load(Ordering::Relaxed);
        let result =
            pull::<MockPerspectiveGraph>(false, node(&(1000 + n).to_string()), false).unwrap();
        (result, GET_COUNT.load(Ordering::Relaxed) - before)
    }

    #[test]
    fn test_ladder_pull_applies_the_entries_ours_lacks() {
        let (result, gets) = pull_ladder(30);
        eprintln!("ladder n=30: {gets} gets");
        let link = |name: &str| {
            let id = node(name).to_string();
            create_link_expression(&id, &id)
        };
        // Ours holds theirs up to `1000+n-2` (through its parent link), so two entries are new.
        assert_eq!(result.diff.additions.len(), 2);
        assert!(result.diff.additions.contains(&link("1030")));
        assert!(result.diff.additions.contains(&link("1029")));
    }

    /// The walk loads the entries newer than the merge bases, not the whole history (about `4n`):
    /// a pull of two entries costs the same at 50 and at 400 rounds.
    #[test]
    fn test_ladder_pull_loads_a_bounded_number_of_entries() {
        let small = pull_ladder(50).1;
        let large = pull_ladder(400).1;
        eprintln!("ladder gets: n=50 -> {small}, n=400 -> {large}");
        assert!(
            large <= small + 2,
            "a pull of 2 entries loaded {small} entries at n=50 and {large} at n=400"
        );
    }
}
