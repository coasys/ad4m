//! Ordering entries for an `addLink` on an ordered relation.
//!
//! The new member, and any member that has no entry yet, is chained from
//! the list head. A Shared append leaves out a target whose links are all Local.

use super::PerspectiveInstance;
use crate::types::{DecoratedLinkExpression, Link, LinkQuery, LinkStatus};
use anyhow::Error as AnyError;
use std::collections::HashMap;

impl PerspectiveInstance {
    /// The shape of `class_name`, or `None` when nothing is stored for it.
    ///
    /// A removal whose type-index refresh did not install new rules leaves the
    /// previous `rdf:type` rows in place, so the index can still name a class
    /// that has no shape. That class is not this predicate's ordering: log it
    /// and go on. A shape that is stored and cannot be read is an error.
    pub(super) fn shape_unless_missing(
        &self,
        class_name: &str,
        source: &str,
        predicate: &str,
    ) -> Result<Option<std::sync::Arc<crate::perspectives::model_query::types::ModelShape>>, AnyError>
    {
        match self.get_shape(class_name) {
            Ok(shape) => Ok(Some(shape)),
            Err(e)
                if e.downcast_ref::<crate::perspectives::model_query::MissingShape>()
                    .is_some() =>
            {
                log::warn!(
                    "ordering: class '{class_name}' has no shape stored; not read for '{predicate}' on '{source}'"
                );
                Ok(None)
            }
            Err(e) => Err(e),
        }
    }

    /// Ordering links that place `item` at the end of the ordered collection
    /// `source --predicate-->`. Empty when that predicate is not ordered, or
    /// when `item` is already last and every neighbour already says so.
    ///
    /// For `addLink`, which appends one member and has no array to diff. The
    /// tail is the chain reconstructed *without* `item`: an item that is
    /// already last would otherwise become its own predecessor. A Shared
    /// append leaves out a member whose links are all Local, because peers
    /// receive the entry and never a Local member. A member that also has a
    /// Shared link stays. A Shared append also reads only Shared ordering
    /// entries, so it does not follow a position peers never store. A Local
    /// append still uses every member and every entry.
    ///
    /// A new member is a leaf, so an append cannot close a cycle. After a private
    /// (Local) reorder it lands behind the last member of the Shared order, which
    /// can differ from the last member this agent sees.
    ///
    /// Every member with no entry gets one, then `item`. A pointer whose
    /// `after` is a raw member is not reachable from the head, so an append
    /// that only names that member hangs off an address the head cannot
    /// reach. An item that already has an entry is moved by the same diff:
    /// one new "item after the tail" entry leaves the neighbour that used to
    /// follow the item pointing at it, and those two pointers cycle.
    pub(super) async fn collection_append_link(
        &mut self,
        source: &str,
        predicate: &str,
        item: &str,
        batch_id: Option<&str>,
        status: &LinkStatus,
    ) -> Result<Vec<Link>, AnyError> {
        let strategy_name = match self
            .ordering_strategy_for(source, predicate, batch_id)
            .await?
        {
            Some(s) => s,
            None => return Ok(Vec::new()),
        };
        let strategy = match crate::perspectives::ordering::create_strategy(&strategy_name) {
            Ok(s) => s,
            Err(e) => {
                log::warn!("ordering: {e}");
                return Ok(Vec::new());
            }
        };

        // A stored link whose verdict does not count is not a member. Drop
        // those before merging the batch, so a staged link stays even when
        // its in-memory judgement is not valid yet.
        let persisted_members: Vec<_> = self
            .get_links(&LinkQuery {
                source: Some(source.to_string()),
                predicate: Some(predicate.to_string()),
                target: None,
                from_date: None,
                until_date: None,
                limit: None,
                include_unverified: None,
            })
            .await?
            .into_iter()
            .filter(|link| link.counts())
            .collect();
        let members = self
            .links_including_batch(persisted_members, source, Some(predicate), batch_id)
            .await;
        // `false`: the persisted links above already count, and a staged
        // link must still vote even when its judgement is not valid yet.
        let not_local = member_not_local(&members, false);
        let mut current_members: Vec<(String, String)> = Vec::new();
        let mut seen: std::collections::HashSet<String> = std::collections::HashSet::new();
        for link in &members {
            if link.data.target == item {
                continue;
            }
            // Peers never receive a member whose links are all Local, so a
            // Shared append must not name one as `after`. A target that also
            // has a Shared link stays. The timestamp is the first link's.
            if !ordering_target_in_chain(status, not_local.get(&link.data.target).copied()) {
                continue;
            }
            if seen.insert(link.data.target.clone()) {
                current_members.push((link.data.target.clone(), link.timestamp.clone()));
            }
        }

        let persisted_order_links: Vec<_> = self
            .get_links(&LinkQuery {
                source: Some(source.to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                target: None,
                from_date: None,
                until_date: None,
                limit: None,
                include_unverified: None,
            })
            .await?
            .into_iter()
            .filter(|link| link.counts())
            .collect();
        let existing_order_links = self
            .links_including_batch(
                persisted_order_links,
                source,
                Some(crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE),
                batch_id,
            )
            .await;
        // The chain a Shared write publishes is Shared entries only. The
        // stamp still sees every entry, including Local ones, so the new pid
        // outranks a Local entry this agent already holds.
        let stamp_targets: Vec<String> = existing_order_links
            .iter()
            .map(|l| l.data.target.clone())
            .collect();
        let stamp_entries =
            crate::perspectives::ordering::parse_ordering_entries(&stamp_targets, predicate);
        let chain_targets: Vec<String> = existing_order_links
            .iter()
            .filter(|link| ordering_entry_in_chain(status, link.status.as_ref()))
            .map(|l| l.data.target.clone())
            .collect();
        let current_entries =
            crate::perspectives::ordering::parse_ordering_entries(&chain_targets, predicate);

        // `seq` restarts at 0 on every call, and an equal pid is tie-broken
        // on `after`. That tie can keep the old pointer, so the neighbour
        // rewrite never lands and the cycle stays. The stamp is one
        // millisecond past every entry already stored — the same rule the
        // setter uses, so a setter in this millisecond cannot lose to an
        // append that was itself bumped.
        let now_ms = crate::perspectives::ordering::ordering_timestamp_ms(
            chrono::Utc::now().timestamp_millis().max(0) as u64,
            &stamp_entries,
        );
        let agent_did = crate::agent::did();
        // A member with no entry is not reachable from the head, so an append
        // that only names it as `after` is not reachable either. `diff` writes
        // an entry for every such member, in link-timestamp order then id,
        // after the chain that already exists, and then one for `item`. That
        // walk is O(members) once: afterwards every member has an entry, and
        // only a relation that was not ordered before pays it.
        let mut desired = strategy.reconstruct(&current_members, &current_entries);
        desired.push(item.to_string());
        let entries = strategy
            .diff(
                &current_entries,
                &current_members,
                &desired,
                predicate,
                &agent_did,
                now_ms,
            )
            .add;

        let links = entries
            .iter()
            .filter_map(
                |entry| match crate::perspectives::ordering::encode_ordering_entry(entry) {
                    Ok(target) => Some(Link {
                        source: source.to_string(),
                        predicate: Some(
                            crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                        ),
                        target,
                    }),
                    Err(e) => {
                        log::warn!("ordering: could not encode entry: {e}");
                        None
                    }
                },
            )
            .collect();
        Ok(links)
    }
}

/// Whether a member may sit in the ordering chain of a write that stores
/// its entries as `write_status`.
///
/// `not_local` is whether any counting link of that target is not Local.
/// A Shared entry is committed to peers. A target whose links are all Local
/// is not, so naming it as `after` hangs the shared chain off an address
/// those peers never store. A target that also has a Shared link stays.
/// Absent means the target is new in this write, and it stays in.
/// A Local write stays on this executor and may chain on every member.
pub(crate) fn ordering_target_in_chain(write_status: &LinkStatus, not_local: Option<bool>) -> bool {
    *write_status != LinkStatus::Shared || not_local.unwrap_or(true)
}

/// Whether an ordering entry may sit in the chain of a write that stores
/// its entries as `write_status`.
///
/// A Shared write keeps a Shared entry and an entry with no status. It drops
/// a Local entry, which peers never store. A Local write keeps every entry.
pub(crate) fn ordering_entry_in_chain(
    write_status: &LinkStatus,
    status: Option<&LinkStatus>,
) -> bool {
    ordering_target_in_chain(write_status, Some(status != Some(&LinkStatus::Local)))
}

/// For each target, whether any of its links is not Local.
///
/// `require_counts` drops links whose verdict does not count. The setter
/// passes the store's full list and asks for that. An append has already
/// dropped non-counting persisted links and must keep a staged link whose
/// in-memory judgement is not valid yet, so it passes `false`.
pub(crate) fn member_not_local(
    links: &[DecoratedLinkExpression],
    require_counts: bool,
) -> HashMap<String, bool> {
    let mut out = HashMap::new();
    for link in links {
        if require_counts && !link.counts() {
            continue;
        }
        let not_local = link.status.as_ref() != Some(&LinkStatus::Local);
        out.entry(link.data.target.clone())
            .and_modify(|flag| *flag |= not_local)
            .or_insert(not_local);
    }
    out
}

#[cfg(test)]
mod tests {
    use super::super::*;
    use crate::agent::signatures::TestSigner;
    use crate::db::Ad4mDb;
    use crate::prolog_service::init_prolog_service;
    use crate::test_utils::setup_wallet;

    /// The first ordered-relation write in a new perspective sometimes
    /// reads back with its first two members swapped.
    ///
    /// The reported steps, repeated over fresh perspectives: install a class
    /// whose `HasMany` is `linkedList`-ordered, create a parent and three
    /// children, add the children one call at a time in the reverse of the
    /// order they were created, and read the parent with `include`. Children
    /// are `we://c/0` < `we://c/1` < `we://c/2`, added as `[2, 1, 0]`. A
    /// timestamp tie broken by target URI reads back `[1, 2, 0]`.
    #[tokio::test]
    async fn first_ordered_write_in_a_new_perspective_keeps_order() {
        setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();
        AgentService::init_global_test_instance();
        init_prolog_service().await;

        const ITERATIONS: usize = 200;
        let ctx = AgentContext::main_agent();
        let child_shacl = r#"{
            "target_class": "we://Child",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://child",
                  "min_count": 1, "max_count": 1 }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://child"}
            ]
        }"#;
        // Same declaration the TypeScript model emits: ordering on the
        // relation, a conformance getter so `include` is getter-backed, the
        // collection setter, and the predicate the ordering entries live under
        // (the instance query builds its predicate filter from declared paths).
        let parent_shacl = r#"{
            "target_class": "we://Parent",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://parent",
                  "min_count": 1, "max_count": 1 },
                { "path": "we://children", "name": "children", "collection": true,
                  "relation_kind": "hasMany", "ordering": "linkedList",
                  "target_class_name": "Child",
                  "getter": "SELECT ?target WHERE { <Base> <we://children> ?target . ?target <we://flag> <we://child> . }",
                  "setter": [{"action": "collectionSetter", "source": "this", "predicate": "we://children", "target": "value"}] },
                { "path": "ad4m://collection_order", "name": "_collectionOrder" }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://parent"}
            ]
        }"#;

        let class = |name: &str| SubjectClassOption {
            class_name: Some(name.to_string()),
            query: None,
        };
        let children = ["we://c/2", "we://c/1", "we://c/0"];
        let expected = ["we://c/2", "we://c/1", "we://c/0"];
        let same_order = |got: &[String]| {
            got.len() == expected.len() && got.iter().zip(expected).all(|(g, e)| g.as_str() == e)
        };

        let mut setter_swaps = 0usize;
        let mut setter_other = 0usize;
        let mut adder_swaps = 0usize;
        let mut adder_other = 0usize;
        let mut setter_without_entries = 0usize;
        let mut tied_first_two = 0usize;
        let mut sample = String::new();

        for i in 0..ITERATIONS {
            let mut perspective = PerspectiveInstance::new(
                PerspectiveHandle {
                    uuid: Uuid::new_v4().to_string(),
                    name: Some(format!("ordered-{i}")),
                    shared_url: None,
                    neighbourhood: None,
                    state: PerspectiveState::Private,
                    owners: None,
                },
                None,
            );
            perspective
                .register_shape_json(child_shacl, &ctx)
                .await
                .expect("register Child");
            perspective
                .register_shape_json(parent_shacl, &ctx)
                .await
                .expect("register Parent");
            for id in ["we://c/0", "we://c/1", "we://c/2"] {
                perspective
                    .create_subject_raw(class("Child"), id.to_string(), None, None, &ctx)
                    .await
                    .expect("create child");
            }

            // Path the setter takes: each call replaces the collection with the
            // array so far, in add order [2], [2, 1], [2, 1, 0].
            let setter_parent = "we://parent/set";
            perspective
                .create_subject_raw(class("Parent"), setter_parent.to_string(), None, None, &ctx)
                .await
                .expect("create setter parent");
            let mut so_far: Vec<&str> = Vec::new();
            for child in children {
                so_far.push(child);
                perspective
                    .update_subject_raw(
                        class("Parent"),
                        setter_parent.to_string(),
                        serde_json::json!({ "children": so_far }),
                        None,
                        &ctx,
                    )
                    .await
                    .expect("collectionSetter");
            }

            // Path `addChild` takes: one `addLink` per member, no array.
            let adder_parent = "we://parent/add";
            perspective
                .create_subject_raw(class("Parent"), adder_parent.to_string(), None, None, &ctx)
                .await
                .expect("create adder parent");
            for child in children {
                perspective
                    .execute_commands(
                        vec![Command {
                            source: Some("this".to_string()),
                            predicate: Some("we://children".to_string()),
                            target: Some("value".to_string()),
                            local: None,
                            action: Action::AddLink,
                        }],
                        adder_parent.to_string(),
                        vec![Parameter {
                            name: "value".to_string(),
                            value: serde_json::Value::String(child.to_string()),
                        }],
                        None,
                        &ctx,
                    )
                    .await
                    .expect("addLink");
            }

            let setter_got = {
                let query = format!(
                    r#"{{"where":{{"id":"{setter_parent}"}},"include":{{"children":true}},"deepQuery":true}}"#
                );
                let raw = perspective
                    .model_query("Parent", &query)
                    .await
                    .expect("read setter parent");
                child_ids_from_model_query(&raw)
            };
            let adder_got = {
                let query = format!(
                    r#"{{"where":{{"id":"{adder_parent}"}},"include":{{"children":true}},"deepQuery":true}}"#
                );
                let raw = perspective
                    .model_query("Parent", &query)
                    .await
                    .expect("read adder parent");
                child_ids_from_model_query(&raw)
            };

            let order_n = perspective
                .get_links(&LinkQuery {
                    source: Some(setter_parent.to_string()),
                    predicate: Some(
                        crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                    ),
                    ..Default::default()
                })
                .await
                .expect("order links")
                .len();
            if order_n == 0 {
                setter_without_entries += 1;
            }
            let member_ts = perspective
                .get_links(&LinkQuery {
                    source: Some(setter_parent.to_string()),
                    predicate: Some("we://children".to_string()),
                    ..Default::default()
                })
                .await
                .expect("member links");
            let ts_of = |id: &str| {
                member_ts
                    .iter()
                    .find(|l| l.data.target == id)
                    .map(|l| l.timestamp.clone())
                    .unwrap_or_default()
            };
            if ts_of("we://c/2") == ts_of("we://c/1") {
                tied_first_two += 1;
            }

            let tally = |got: &[String], swaps: &mut usize, other: &mut usize| {
                if same_order(got) {
                    return;
                }
                let first_two_swapped = got.len() >= 2
                    && got[0] == "we://c/1"
                    && got[1] == "we://c/2"
                    && (got.len() == 2 || got[2] == "we://c/0");
                if first_two_swapped {
                    *swaps += 1;
                } else {
                    *other += 1;
                }
            };
            tally(&setter_got, &mut setter_swaps, &mut setter_other);
            tally(&adder_got, &mut adder_swaps, &mut adder_other);

            if sample.is_empty() && (!same_order(&setter_got) || !same_order(&adder_got)) {
                sample = format!(
                    "iter {i}: setter={setter_got:?} adder={adder_got:?} order_links={order_n} ts=[{}, {}, {}]",
                    ts_of("we://c/2"),
                    ts_of("we://c/1"),
                    ts_of("we://c/0")
                );
            }
        }

        let summary = format!(
            "iterations={ITERATIONS} setter_swaps={setter_swaps} setter_other={setter_other} \
             adder_swaps={adder_swaps} adder_other={adder_other} \
             setter_without_entries={setter_without_entries} tied_first_two={tied_first_two} \
             sample={sample}"
        );
        eprintln!("{summary}");
        assert!(
            setter_swaps == 0 && setter_other == 0 && adder_swaps == 0 && adder_other == 0,
            "first ordered write read back in the wrong order: {summary}"
        );
    }

    /// Re-adding a member that still has an ordering entry must
    /// not close a cycle.
    ///
    /// Start `a` after HEAD, `b` after `a`, `c` after `b`. Remove `a`, then
    /// add `a` again. A blind append writes `a` after `c` while `b` still
    /// follows `a` and `c` still follows `b`, so the winning entries loop and
    /// nothing is reachable from the head. The read has to come back
    /// `[b, c, a]`, and every member has to be reachable from the head.
    #[tokio::test]
    async fn readding_a_removed_member_keeps_every_member_reachable_from_head() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/readd";
        create_ordered_parent(&mut perspective, parent).await;
        for child in ["we://a", "we://b", "we://c"] {
            add_ordered_member(&mut perspective, parent, child).await;
        }
        assert_eq!(
            read_ordered_children(&perspective, parent).await,
            vec!["we://a", "we://b", "we://c"],
            "the chain before the removal"
        );

        remove_ordered_member(&mut perspective, parent, "we://a").await;
        assert_eq!(
            read_ordered_children(&perspective, parent).await,
            vec!["we://b", "we://c"],
            "removing a leaves b then c, still reachable through a's old entry"
        );

        add_ordered_member(&mut perspective, parent, "we://a").await;
        assert_valid_order(&perspective, parent, &["we://b", "we://c", "we://a"]).await;
    }

    /// The same cycle, without a removal: adding a member that is already in
    /// the collection and is not the tail. `generate_append` moves it to the
    /// end by superseding its entry, and the neighbour that still points at
    /// it closes the loop.
    #[tokio::test]
    async fn adding_an_existing_non_tail_member_again_keeps_a_valid_order() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/repeat";
        create_ordered_parent(&mut perspective, parent).await;
        for child in ["we://a", "we://b", "we://c"] {
            add_ordered_member(&mut perspective, parent, child).await;
        }
        add_ordered_member(&mut perspective, parent, "we://a").await;
        assert_valid_order(&perspective, parent, &["we://b", "we://c", "we://a"]).await;
    }

    /// Remove A, add A, add D in one batch. The re-added A is a member
    /// of the batch, so D appends after A. Dropping A because its old link is
    /// still in `removals` places D after C and the read comes back
    /// `[b, c, d, a]`.
    #[tokio::test]
    async fn readded_member_in_one_batch_is_ordered_before_the_later_append() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/readd-batch";
        create_ordered_parent(&mut perspective, parent).await;
        create_ordered_child(&mut perspective, "we://d").await;
        for child in ["we://a", "we://b", "we://c"] {
            add_ordered_member(&mut perspective, parent, child).await;
        }
        assert_valid_order(&perspective, parent, &["we://a", "we://b", "we://c"]).await;

        let batch_id = perspective.create_batch().await;
        run_member_command_in_batch(
            &mut perspective,
            parent,
            "we://a",
            Action::RemoveLink,
            Some(&batch_id),
        )
        .await;
        run_member_command_in_batch(
            &mut perspective,
            parent,
            "we://a",
            Action::AddLink,
            Some(&batch_id),
        )
        .await;
        run_member_command_in_batch(
            &mut perspective,
            parent,
            "we://d",
            Action::AddLink,
            Some(&batch_id),
        )
        .await;
        perspective
            .commit_batch(batch_id, &AgentContext::main_agent())
            .await
            .expect("commit re-add batch");

        assert_valid_order(
            &perspective,
            parent,
            &["we://b", "we://c", "we://a", "we://d"],
        )
        .await;
    }

    /// The same batch, without putting A back. A removal that is not replaced
    /// stays out, and D appends after C.
    #[tokio::test]
    async fn removed_member_in_one_batch_stays_out_of_the_later_append() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/remove-batch";
        create_ordered_parent(&mut perspective, parent).await;
        create_ordered_child(&mut perspective, "we://d").await;
        for child in ["we://a", "we://b", "we://c"] {
            add_ordered_member(&mut perspective, parent, child).await;
        }

        let batch_id = perspective.create_batch().await;
        run_member_command_in_batch(
            &mut perspective,
            parent,
            "we://a",
            Action::RemoveLink,
            Some(&batch_id),
        )
        .await;
        run_member_command_in_batch(
            &mut perspective,
            parent,
            "we://d",
            Action::AddLink,
            Some(&batch_id),
        )
        .await;
        perspective
            .commit_batch(batch_id, &AgentContext::main_agent())
            .await
            .expect("commit removal batch");

        assert_valid_order(&perspective, parent, &["we://b", "we://c", "we://d"]).await;
    }

    /// `collection_append_link` stamps a save that lands on an existing
    /// entry's millisecond one millisecond later. `apply_collection_ordering`
    /// used the wall clock as it stood, so a setter could write an older pid
    /// than an append that had already been bumped to `t+1`. The older pid
    /// loses, and reversing two members leaves them pointing at each other.
    ///
    /// The planted entry is that bumped append: same position B already has,
    /// timestamp a minute ahead of the clock. The chain is still `[a, b]`
    /// until the setter asks for `[b, a]`.
    #[tokio::test]
    async fn collection_setter_beats_an_ordering_entry_stamped_ahead_of_the_clock() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/stamp";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member(&mut perspective, parent, "we://a").await;
        add_ordered_member(&mut perspective, parent, "we://b").await;
        assert_valid_order(&perspective, parent, &["we://a", "we://b"]).await;

        let future_ms =
            (chrono::Utc::now().timestamp_millis().max(0) as u64).saturating_add(60_000);
        let ahead = crate::perspectives::ordering::OrderingEntry {
            predicate: "we://children".to_string(),
            item: "we://b".to_string(),
            pid: crate::perspectives::ordering::make_pid(future_ms, 0, &crate::agent::did()),
            after: Some("we://a".to_string()),
            position: None,
        };
        let target = crate::perspectives::ordering::encode_ordering_entry(&ahead)
            .expect("encode planted entry");
        perspective
            .add_link(
                Link {
                    source: parent.to_string(),
                    predicate: Some(
                        crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                    ),
                    target,
                },
                LinkStatus::Shared,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect("plant a newer ordering entry");
        assert_valid_order(&perspective, parent, &["we://a", "we://b"]).await;

        perspective
            .update_subject_raw(
                SubjectClassOption {
                    class_name: Some("Parent".to_string()),
                    query: None,
                },
                parent.to_string(),
                serde_json::json!({ "children": ["we://b", "we://a"] }),
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect("collectionSetter reverse");

        assert_valid_order(&perspective, parent, &["we://b", "we://a"]).await;
    }

    /// An ordinary `addLink` whose predicate no shape orders must not classify
    /// the source or load shapes. Classification is the expensive part, and it
    /// used to run before anything asked whether the predicate was ordered.
    #[tokio::test]
    async fn unordered_add_link_runs_no_class_or_shape_queries() {
        let mut perspective = super::super::tests::setup().await;
        let ctx = AgentContext::main_agent();
        // `children` is ordered, so a cache that simply stays empty would be
        // a wrong answer. `body` is not, and that is the link under test.
        let shacl = r#"{
            "target_class": "we://Note",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://note",
                  "min_count": 1, "max_count": 1 },
                { "path": "we://body", "name": "body" },
                { "path": "we://children", "name": "children", "ordering": "linkedList" }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://note"}
            ]
        }"#;
        perspective
            .register_shape_json(shacl, &ctx)
            .await
            .expect("register Note");
        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Note".to_string()),
                    query: None,
                },
                "we://note/1".to_string(),
                None,
                None,
                &ctx,
            )
            .await
            .expect("create note");

        let before = perspective.sparql_store.queries_run().len();
        perspective
            .execute_commands(
                vec![Command {
                    source: Some("this".to_string()),
                    predicate: Some("we://body".to_string()),
                    target: Some("value".to_string()),
                    local: None,
                    action: Action::AddLink,
                }],
                "we://note/1".to_string(),
                vec![Parameter {
                    name: "value".to_string(),
                    value: serde_json::Value::String("we://body/1".to_string()),
                }],
                None,
                &ctx,
            )
            .await
            .expect("unordered addLink");
        let ran = perspective.sparql_store.queries_run();
        let fresh: Vec<&str> = ran[before..].iter().map(String::as_str).collect();
        let class_or_shape: Vec<&str> = fresh
            .iter()
            .copied()
            .filter(|q| is_class_or_shape_query(q))
            .collect();
        assert!(
            class_or_shape.is_empty(),
            "unordered addLink ran {} class/shape queries (of {} new queries): {class_or_shape:#?}",
            class_or_shape.len(),
            fresh.len()
        );

        // The ordered predicate on the same class still records a position,
        // so the gate is not "skip every addLink".
        perspective
            .execute_commands(
                vec![Command {
                    source: Some("this".to_string()),
                    predicate: Some("we://children".to_string()),
                    target: Some("value".to_string()),
                    local: None,
                    action: Action::AddLink,
                }],
                "we://note/1".to_string(),
                vec![Parameter {
                    name: "value".to_string(),
                    value: serde_json::Value::String("we://kid/1".to_string()),
                }],
                None,
                &ctx,
            )
            .await
            .expect("ordered addLink");
        let order_links = perspective
            .get_links(&LinkQuery {
                source: Some("we://note/1".to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                ..Default::default()
            })
            .await
            .expect("order links");
        assert!(
            !order_links.is_empty(),
            "an ordered predicate still writes an entry after the unordered one was skipped"
        );
    }

    /// The ordered-predicate set is dropped when a shape changes. A set built
    /// while `we://items` was unordered must not keep the next `addLink` from
    /// writing an entry once the shape starts ordering it.
    #[tokio::test]
    async fn ordered_predicate_cache_notices_a_shape_that_starts_ordering() {
        let mut perspective = super::super::tests::setup().await;
        let ctx = AgentContext::main_agent();
        let plain = r#"{
            "target_class": "we://Note",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://note",
                  "min_count": 1, "max_count": 1 },
                { "path": "we://items", "name": "items" }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://note"}
            ]
        }"#;
        let ordered = r#"{
            "target_class": "we://Note",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://note",
                  "min_count": 1, "max_count": 1 },
                { "path": "we://items", "name": "items", "ordering": "linkedList" }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://note"}
            ]
        }"#;
        perspective
            .register_shape_json(plain, &ctx)
            .await
            .expect("register unordered Note");
        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Note".to_string()),
                    query: None,
                },
                "we://note/2".to_string(),
                None,
                None,
                &ctx,
            )
            .await
            .expect("create note");
        add_link_on(&mut perspective, "we://note/2", "we://items", "we://item/1").await;
        assert!(
            collection_order_targets(&perspective, "we://note/2")
                .await
                .is_empty(),
            "we://items is not ordered yet, so the first addLink writes no entry"
        );

        perspective
            .register_shape_json(ordered, &ctx)
            .await
            .expect("register ordering on we://items");
        add_link_on(&mut perspective, "we://note/2", "we://items", "we://item/2").await;
        assert!(
            !collection_order_targets(&perspective, "we://note/2")
                .await
                .is_empty(),
            "a shape that starts ordering a predicate still gets an entry"
        );
    }

    /// Clears the shape-load fault even when the test panics, so a later
    /// test on this thread does not inherit it.
    struct ClearShapeFault;

    impl Drop for ClearShapeFault {
        fn drop(&mut self) {
            super::super::FAIL_SHAPE_NAME.with(|cell| cell.set(None));
            super::super::FAIL_CLASSIFICATION.with(|cell| cell.set(false));
        }
    }

    /// A class whose shape will not load is not "unordered". The append
    /// returns that error and stores no member. A predicate no class orders
    /// still succeeds, and that answer does not load the shape.
    #[tokio::test]
    async fn a_shape_that_will_not_load_is_not_treated_as_unordered() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/shape-will-not-load";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member(&mut perspective, parent, "we://a").await;

        super::super::FAIL_SHAPE_NAME.with(|cell| cell.set(Some(("Parent", false))));
        let _clear = ClearShapeFault;

        add_link_on(&mut perspective, parent, "we://scratch", "we://note").await;

        let err = perspective
            .execute_commands(
                vec![Command {
                    source: Some("this".to_string()),
                    predicate: Some("we://children".to_string()),
                    target: Some("value".to_string()),
                    local: None,
                    action: Action::AddLink,
                }],
                parent.to_string(),
                vec![Parameter {
                    name: "value".to_string(),
                    value: serde_json::Value::String("we://b".to_string()),
                }],
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect_err("a shape that will not load is not an unordered predicate");
        assert!(
            err.to_string().contains("could not be loaded"),
            "the error names the failed load, got {err}"
        );
        assert!(
            member_link_status(&perspective, parent, "we://b")
                .await
                .is_none(),
            "the member is not stored when its position cannot be recorded"
        );
        let links = ordering_links_with_status(&perspective, parent).await;
        assert!(
            links.iter().all(|(entry, _)| entry.item != "we://b"),
            "no ordering entry is written for B: {links:?}"
        );
    }

    /// A classification that fails (a deadline, a store read error) fails the
    /// add, and the member is not stored. It does not read as "not ordered".
    #[tokio::test]
    async fn a_classification_that_fails_fails_the_add_and_stores_nothing() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/classification-fails";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member(&mut perspective, parent, "we://a").await;

        super::super::FAIL_CLASSIFICATION.with(|cell| cell.set(true));
        let _clear = ClearShapeFault;

        let err = perspective
            .execute_commands(
                vec![Command {
                    source: Some("this".to_string()),
                    predicate: Some("we://children".to_string()),
                    target: Some("value".to_string()),
                    local: None,
                    action: Action::AddLink,
                }],
                parent.to_string(),
                vec![Parameter {
                    name: "value".to_string(),
                    value: serde_json::Value::String("we://b".to_string()),
                }],
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect_err("a classification that fails fails the add");
        assert!(
            err.to_string().contains("classification failed"),
            "the error names the classification, got {err}"
        );
        assert!(
            member_link_status(&perspective, parent, "we://b")
                .await
                .is_none(),
            "the member is not stored when its position cannot be recorded"
        );
        let links = ordering_links_with_status(&perspective, parent).await;
        assert!(
            links.iter().all(|(entry, _)| entry.item != "we://b"),
            "no ordering entry is written for B: {links:?}"
        );
    }

    /// `Old` shares Parent's flag, so the source is an instance of both. Old
    /// has no shape stored. Parent's shape loads and orders `we://children`,
    /// so the member is stored and takes its position from Parent.
    #[tokio::test]
    async fn a_class_with_no_shape_does_not_fail_an_ordered_write() {
        let mut perspective = ordered_collection_perspective().await;
        let ctx = AgentContext::main_agent();
        let old = r#"{
            "target_class": "we://Old",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://parent",
                  "min_count": 1, "max_count": 1 }
            ]
        }"#;
        perspective
            .register_shape_json(old, &ctx)
            .await
            .expect("register Old");

        let parent = "we://parent/no-shape-at-all";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member(&mut perspective, parent, "we://a").await;

        super::super::FAIL_SHAPE_NAME.with(|cell| cell.set(Some(("Old", true))));
        let _clear = ClearShapeFault;

        add_ordered_member(&mut perspective, parent, "we://b").await;
        let links = ordering_links_with_status(&perspective, parent).await;
        let (entry, _) = winning_order_link(&links, "we://b");
        assert_eq!(
            entry.after.as_deref(),
            Some("we://a"),
            "B takes its position from Parent, the class whose shape loaded: {entry:?}"
        );
    }

    /// A Shared append must not name a Local member as `after`.
    /// Peers receive that entry and never receive the Local link, so the
    /// shared chain would hang off an address they cannot walk.
    ///
    /// A is Shared, B is Local, C is Shared. C's entry follows A. This agent
    /// still holds all three members. B's place in the local read is the
    /// fork beside C, so the assertion only requires that B is still there
    /// and that A stays ahead of C.
    #[tokio::test]
    async fn shared_append_leaves_a_local_member_out_of_the_chain() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/shared-after-local";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member_as(&mut perspective, parent, "we://a", false).await;
        add_ordered_member_as(&mut perspective, parent, "we://b", true).await;
        assert_eq!(
            member_link_status(&perspective, parent, "we://a").await,
            Some(LinkStatus::Shared)
        );
        assert_eq!(
            member_link_status(&perspective, parent, "we://b").await,
            Some(LinkStatus::Local)
        );

        add_ordered_member_as(&mut perspective, parent, "we://c", false).await;

        let links = ordering_links_with_status(&perspective, parent).await;
        let (entry, status) = winning_order_link(&links, "we://c");
        assert_eq!(
            entry.after.as_deref(),
            Some("we://a"),
            "a Shared append follows the last Shared member"
        );
        assert_ne!(
            entry.after.as_deref(),
            Some("we://b"),
            "a Shared append must not name the Local member as after"
        );
        assert_eq!(
            status.clone(),
            Some(LinkStatus::Shared),
            "the ordering entry carries the member link's status"
        );
        assert_eq!(
            member_link_status(&perspective, parent, "we://c").await,
            Some(LinkStatus::Shared)
        );

        let read = read_ordered_children(&perspective, parent).await;
        for id in ["we://a", "we://b", "we://c"] {
            assert!(
                read.iter().any(|got| got == id),
                "this agent still reads {id}, got {read:?}"
            );
        }
        let a = read.iter().position(|got| got == "we://a").unwrap();
        let c = read.iter().position(|got| got == "we://c").unwrap();
        assert!(
            a < c,
            "the shared chain still puts A before C, got {read:?}"
        );
    }

    /// B is a Shared member whose only ordering entry is Local. A Shared
    /// append of C has to record B's position as Shared too, or peers, who
    /// never store the Local entry, cannot walk from the head to B or to C.
    #[tokio::test]
    async fn a_shared_append_records_a_shared_position_for_a_local_entry() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/shared-append-local-entry";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member_as(&mut perspective, parent, "we://a", false).await;
        add_ordered_member_as(&mut perspective, parent, "we://b", true).await;
        let local_stamp = perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                target: Some("we://b".to_string()),
                ..Default::default()
            })
            .await
            .unwrap()
            .into_iter()
            .find(|link| link.counts() && link.status.as_ref() == Some(&LinkStatus::Local))
            .map(|link| link.timestamp)
            .expect("B's Local link");
        let shared_at = chrono::DateTime::parse_from_rfc3339(&local_stamp)
            .unwrap()
            .with_timezone(&chrono::Utc)
            + chrono::Duration::seconds(1);
        store_counted_link(
            &perspective,
            &TestSigner::generate(),
            parent,
            "we://children",
            "we://b",
            shared_at,
        );

        add_ordered_member_as(&mut perspective, parent, "we://c", false).await;

        let shared = chain_of_status(&perspective, parent, &LinkStatus::Shared).await;
        assert_eq!(
            shared.unwrap_or_else(|why| panic!("peers cannot walk the Shared chain: {why}")),
            ["we://a", "we://b", "we://c"]
                .into_iter()
                .map(str::to_string)
                .collect::<Vec<_>>()
        );
    }

    /// A Local append still chains on every member. A is Shared, B is Local,
    /// C is Local, and C follows B.
    #[tokio::test]
    async fn local_append_chains_on_every_member() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/local-after-local";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member_as(&mut perspective, parent, "we://a", false).await;
        add_ordered_member_as(&mut perspective, parent, "we://b", true).await;
        add_ordered_member_as(&mut perspective, parent, "we://c", true).await;

        let links = ordering_links_with_status(&perspective, parent).await;
        let (entry, status) = winning_order_link(&links, "we://c");
        assert_eq!(
            entry.after.as_deref(),
            Some("we://b"),
            "a Local append chains on the Local tail"
        );
        assert_eq!(status.clone(), Some(LinkStatus::Local));
        assert_eq!(
            member_link_status(&perspective, parent, "we://c").await,
            Some(LinkStatus::Local)
        );
        assert_valid_order(&perspective, parent, &["we://a", "we://b", "we://c"]).await;
    }

    /// The setter lists members and then writes an entry per desired item.
    /// A Shared `collectionSetter` that still names a Local member must not
    /// publish an entry whose `item` or `after` is that member. A is Shared,
    /// B is Local, and the setter adds C as Shared in `[A, B, C]`.
    #[tokio::test]
    async fn shared_setter_leaves_a_local_member_out_of_the_chain() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/setter-after-local";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member_as(&mut perspective, parent, "we://a", false).await;
        add_ordered_member_as(&mut perspective, parent, "we://b", true).await;
        assert_eq!(
            member_link_status(&perspective, parent, "we://b").await,
            Some(LinkStatus::Local)
        );

        perspective
            .update_subject_raw(
                SubjectClassOption {
                    class_name: Some("Parent".to_string()),
                    query: None,
                },
                parent.to_string(),
                serde_json::json!({ "children": ["we://a", "we://b", "we://c"] }),
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect("collectionSetter");

        let links = ordering_links_with_status(&perspective, parent).await;
        for (entry, status) in &links {
            if status == &Some(LinkStatus::Shared) {
                assert_ne!(
                    entry.item, "we://b",
                    "a Shared entry must not place B: {entry:?}"
                );
                assert_ne!(
                    entry.after.as_deref(),
                    Some("we://b"),
                    "a Shared entry must not follow B: {entry:?}"
                );
            }
        }
        let (entry, status) = winning_order_link(&links, "we://c");
        assert_eq!(
            entry.after.as_deref(),
            Some("we://a"),
            "the Shared setter follows the last Shared member"
        );
        assert_eq!(status.clone(), Some(LinkStatus::Shared));
        assert_eq!(
            member_link_status(&perspective, parent, "we://c").await,
            Some(LinkStatus::Shared)
        );
        assert_eq!(
            member_link_status(&perspective, parent, "we://b").await,
            Some(LinkStatus::Local),
            "the setter keeps B's Local data link"
        );

        let read = read_ordered_children(&perspective, parent).await;
        for id in ["we://a", "we://b", "we://c"] {
            assert!(
                read.iter().any(|got| got == id),
                "this agent still reads {id}, got {read:?}"
            );
        }
        let a = read.iter().position(|got| got == "we://a").unwrap();
        let c = read.iter().position(|got| got == "we://c").unwrap();
        assert!(
            a < c,
            "the shared chain still puts A before C, got {read:?}"
        );
    }

    /// A raw member has no ordering entry. Appending after it must put that
    /// member on the chain from the head, then the new members, or the new
    /// entries hang off an address the head cannot reach and a read falls
    /// back to timestamp order. The three member links share one timestamp,
    /// so that fallback is target order (`a`, `b`, `z`), not append order.
    #[tokio::test]
    async fn an_append_after_a_raw_member_stays_reachable_from_the_head() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/raw-then-append";
        create_ordered_parent(&mut perspective, parent).await;
        create_ordered_child(&mut perspective, "we://z").await;

        let signer = TestSigner::generate();
        let at = chrono::DateTime::parse_from_rfc3339("2026-06-01T00:00:00.000Z")
            .unwrap()
            .with_timezone(&chrono::Utc);
        store_counted_link(&perspective, &signer, parent, "we://children", "we://z", at);

        for child in ["we://b", "we://a"] {
            let order_links = perspective
                .collection_append_link(parent, "we://children", child, None, &LinkStatus::Shared)
                .await
                .unwrap_or_else(|e| panic!("append {child}: {e}"));
            store_counted_link(&perspective, &signer, parent, "we://children", child, at);
            for link in order_links {
                store_counted_link(
                    &perspective,
                    &signer,
                    parent,
                    link.predicate.as_deref().expect("ordering predicate"),
                    &link.target,
                    at,
                );
            }
        }

        let pairs = member_pairs(&perspective, parent).await;
        let stamps: std::collections::HashSet<&str> =
            pairs.iter().map(|(_, ts)| ts.as_str()).collect();
        assert_eq!(
            stamps.len(),
            1,
            "member links must share one timestamp or the fallback is time order: {pairs:?}"
        );
        let entries = ordering_entries(&perspective, parent).await;
        let strategy =
            crate::perspectives::ordering::create_strategy("linkedList").expect("linkedList");
        let reconstructed = strategy.reconstruct(&pairs, &entries);
        assert_eq!(
            reconstructed,
            vec![
                "we://z".to_string(),
                "we://b".to_string(),
                "we://a".to_string()
            ],
            "reconstruct must walk z, b, a from the head, not the equal-timestamp tie {pairs:?}"
        );
        let members = member_targets(&perspective, parent).await;
        match chain_from_head(&entries, &members) {
            Ok(order) => assert_eq!(
                order,
                vec![
                    "we://z".to_string(),
                    "we://b".to_string(),
                    "we://a".to_string()
                ]
            ),
            Err(why) => panic!("entries are not reachable from the head: {why}"),
        }
        assert_eq!(
            read_ordered_children(&perspective, parent).await,
            vec!["we://z", "we://b", "we://a"]
        );
    }

    /// A newer ordering entry whose proof does not count must not move the
    /// tail. Counting entries put B after A. A forged entry puts B after the
    /// head with a later pid. Appending C has to follow B. Following A is the
    /// forged entry winning.
    #[tokio::test]
    async fn a_non_counting_ordering_entry_does_not_steer_an_append() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/uncounted-entry";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member(&mut perspective, parent, "we://a").await;
        add_ordered_member(&mut perspective, parent, "we://b").await;
        assert_valid_order(&perspective, parent, &["we://a", "we://b"]).await;

        let future_ms =
            (chrono::Utc::now().timestamp_millis().max(0) as u64).saturating_add(120_000);
        let forged_entry = crate::perspectives::ordering::OrderingEntry {
            predicate: "we://children".to_string(),
            item: "we://b".to_string(),
            pid: crate::perspectives::ordering::make_pid(future_ms, 0, "did:key:forged"),
            after: Some(crate::perspectives::ordering::LIST_HEAD.to_string()),
            position: None,
        };
        let target = crate::perspectives::ordering::encode_ordering_entry(&forged_entry)
            .expect("encode forged entry");
        let signer = TestSigner::generate();
        let mut forged: LinkExpression = signer
            .sign(
                Link {
                    source: parent.to_string(),
                    predicate: Some(
                        crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                    ),
                    target,
                }
                .normalize(),
            )
            .into();
        forged.proof.signature = "ab".repeat(64);
        forged.status = Some(LinkStatus::Shared);
        perspective.sparql_store.add_link(&forged).unwrap();
        let stored = perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                ..Default::default()
            })
            .await
            .unwrap();
        assert!(
            stored.iter().any(|link| link.proof.valid != Some(true)),
            "the planted entry must be stored and must not count"
        );

        add_ordered_member(&mut perspective, parent, "we://c").await;
        let links = ordering_links_with_status(&perspective, parent).await;
        let (entry, _) = winning_order_link(&links, "we://c");
        assert_eq!(
            entry.after.as_deref(),
            Some("we://b"),
            "C follows the counting tail, not the forged one: {entry:?}"
        );
        assert_eq!(
            read_ordered_children(&perspective, parent).await,
            vec!["we://a", "we://b", "we://c"]
        );
    }

    /// `addLink` expands terms only when it signs. The ordering entry is built
    /// before that, so a short target (`rdfs:Class`) must already be the
    /// expanded IRI the member link will store.
    #[tokio::test]
    async fn a_short_member_spelling_orders_the_expanded_member() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/expanded-term";
        create_ordered_parent(&mut perspective, parent).await;
        let expanded = "http://www.w3.org/2000/01/rdf-schema#Class";
        add_ordered_member(&mut perspective, parent, "rdfs:Class").await;

        let entries = ordering_entries(&perspective, parent).await;
        let items: Vec<&str> = entries.iter().map(|entry| entry.item.as_str()).collect();
        assert!(
            !items.is_empty(),
            "the short target still has to record a position"
        );
        assert!(
            items.iter().all(|item| *item == expanded),
            "the entry must name the expanded member, got {items:?}"
        );
        assert!(
            member_targets(&perspective, parent)
                .await
                .iter()
                .any(|target| target == expanded),
            "the stored member link is the expanded IRI"
        );

        add_ordered_member(&mut perspective, parent, "rdfs:Class").await;
        let entries = ordering_entries(&perspective, parent).await;
        let items: Vec<&str> = entries.iter().map(|entry| entry.item.as_str()).collect();
        assert!(
            items.iter().all(|item| *item == expanded),
            "adding the short spelling again must not record a second item, got {items:?}"
        );
    }

    /// A Shared write that sees the Local link of a target first must still
    /// keep the target when that target also has a Shared link. A is Shared,
    /// B is Local and then Shared, and the setter adds C in `[A, B, C]`.
    /// C follows B.
    #[tokio::test]
    async fn a_shared_chain_keeps_a_member_that_also_has_a_local_link() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/local-and-shared";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member_as(&mut perspective, parent, "we://a", false).await;
        add_ordered_member_as(&mut perspective, parent, "we://b", true).await;
        // A second write in the same millisecond, by the same author, is the
        // same stored link, so the Shared link would replace the Local one.
        // Plant it a second later, under another signer.
        let local_stamp = perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                target: Some("we://b".to_string()),
                ..Default::default()
            })
            .await
            .unwrap()
            .into_iter()
            .find(|link| link.counts() && link.status.as_ref() == Some(&LinkStatus::Local))
            .map(|link| link.timestamp)
            .expect("B's Local link");
        let shared_at = chrono::DateTime::parse_from_rfc3339(&local_stamp)
            .unwrap()
            .with_timezone(&chrono::Utc)
            + chrono::Duration::seconds(1);
        store_counted_link(
            &perspective,
            &TestSigner::generate(),
            parent,
            "we://children",
            "we://b",
            shared_at,
        );
        let member_links = perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                target: Some("we://b".to_string()),
                ..Default::default()
            })
            .await
            .unwrap();
        assert!(
            member_links
                .iter()
                .any(|link| { link.counts() && link.status.as_ref() == Some(&LinkStatus::Local) }),
            "B still has its Local link"
        );
        assert!(
            member_links
                .iter()
                .any(|link| { link.counts() && link.status.as_ref() == Some(&LinkStatus::Shared) }),
            "B also has a Shared link"
        );
        assert_eq!(
            member_links
                .iter()
                .find(|link| link.counts())
                .and_then(|link| link.status.as_ref()),
            Some(&LinkStatus::Local),
            "the earliest counting link is the Local one, which is the one a first-link check sees"
        );

        perspective
            .update_subject_raw(
                SubjectClassOption {
                    class_name: Some("Parent".to_string()),
                    query: None,
                },
                parent.to_string(),
                serde_json::json!({ "children": ["we://a", "we://b", "we://c"] }),
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect("collectionSetter");

        let links = ordering_links_with_status(&perspective, parent).await;
        let (entry, status) = winning_order_link(&links, "we://c");
        assert_eq!(
            entry.after.as_deref(),
            Some("we://b"),
            "the Shared chain keeps B, so C follows B: {entry:?}"
        );
        assert_eq!(status, Some(LinkStatus::Shared));
        let shared = chain_of_status(&perspective, parent, &LinkStatus::Shared).await;
        assert_eq!(
            shared.unwrap_or_else(|why| panic!("peers cannot walk the Shared chain: {why}")),
            ["we://a", "we://b", "we://c"]
                .into_iter()
                .map(str::to_string)
                .collect::<Vec<_>>()
        );
    }

    /// Z has a Local link and A a Shared link, and neither has an ordering
    /// entry. Staging a Shared link for Z and then saving `[Z, A]` in that
    /// batch must order Z before A. A read of `[A, Z]` means the staged
    /// Shared link was hidden by the Local one, so Z was left out of the order.
    #[tokio::test]
    async fn a_staged_shared_link_is_not_hidden_by_a_local_one() {
        staged_shared_z_reads_ahead_of_a("we://parent/staged-shared", false).await;
    }

    /// The same, with one more link for Z: a Shared copy whose proof does not
    /// verify (a peer's link). It does not count, so it must not hide the
    /// Shared link the batch stages either, or Z reads as Local-only again.
    #[tokio::test]
    async fn a_staged_shared_link_is_not_hidden_by_a_non_counting_shared_copy() {
        staged_shared_z_reads_ahead_of_a("we://parent/staged-shared-uncounted", true).await;
    }

    async fn staged_shared_z_reads_ahead_of_a(parent: &str, uncounted_shared_copy: bool) {
        let mut perspective = ordered_collection_perspective().await;
        create_ordered_parent(&mut perspective, parent).await;
        create_ordered_child(&mut perspective, "we://z").await;
        let signer = TestSigner::generate();
        let z_at = chrono::DateTime::parse_from_rfc3339("2026-06-01T00:00:00Z")
            .unwrap()
            .with_timezone(&chrono::Utc);
        store_counted_link_as(
            &perspective,
            &signer,
            parent,
            "we://children",
            "we://z",
            z_at,
            LinkStatus::Local,
        );
        if uncounted_shared_copy {
            // A Shared copy of Z that does not verify: it does not count, so it
            // cannot stand in for the Shared link the batch stages.
            store_uncounted_shared_link(
                &perspective,
                &TestSigner::generate(),
                parent,
                "we://children",
                "we://z",
                z_at + chrono::Duration::milliseconds(500),
            );
        }
        store_counted_link_as(
            &perspective,
            &TestSigner::generate(),
            parent,
            "we://children",
            "we://a",
            z_at + chrono::Duration::seconds(1),
            LinkStatus::Shared,
        );
        assert!(
            ordering_entries(&perspective, parent).await.is_empty(),
            "the raw members start with no ordering entry"
        );

        let batch_id = perspective.create_batch().await;
        perspective
            .add_link(
                Link {
                    source: parent.to_string(),
                    predicate: Some("we://children".to_string()),
                    target: "we://z".to_string(),
                },
                LinkStatus::Shared,
                Some(batch_id.clone()),
                &AgentContext::main_agent(),
            )
            .await
            .expect("stage a Shared link for Z");
        perspective
            .update_subject_raw(
                SubjectClassOption {
                    class_name: Some("Parent".to_string()),
                    query: None,
                },
                parent.to_string(),
                serde_json::json!({ "children": ["we://z", "we://a"] }),
                Some(batch_id.clone()),
                &AgentContext::main_agent(),
            )
            .await
            .expect("collectionSetter");
        perspective
            .commit_batch(batch_id, &AgentContext::main_agent())
            .await
            .expect("commit staged Shared link");

        assert_eq!(
            read_ordered_children(&perspective, parent).await,
            vec!["we://z", "we://a"],
            "Z stays ahead of A"
        );
        let links = ordering_links_with_status(&perspective, parent).await;
        let (z_entry, z_status) = winning_order_link(&links, "we://z");
        assert_eq!(
            z_status,
            Some(LinkStatus::Shared),
            "Z's own position is Shared: {z_entry:?}"
        );
        let (a_entry, a_status) = winning_order_link(&links, "we://a");
        assert_eq!(
            a_entry.after.as_deref(),
            Some("we://z"),
            "A follows Z, so a timestamp fallback cannot pass: {a_entry:?}"
        );
        assert_eq!(a_status, Some(LinkStatus::Shared));
    }

    async fn save_children(
        perspective: &mut PerspectiveInstance,
        parent: &str,
        children: &[&str],
        local: bool,
    ) {
        perspective
            .execute_commands(
                vec![Command {
                    source: Some("this".to_string()),
                    predicate: Some("we://children".to_string()),
                    target: Some("value".to_string()),
                    local: Some(local),
                    action: Action::CollectionSetter,
                }],
                parent.to_string(),
                children
                    .iter()
                    .map(|child| Parameter {
                        name: "value".to_string(),
                        value: serde_json::Value::String(child.to_string()),
                    })
                    .collect(),
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap_or_else(|e| panic!("save {children:?} (local {local}) on {parent}: {e}"));
    }

    /// Both views of a collection after a Shared save: what peers walk (the Shared
    /// links only) and what this agent reads (every status). Both must be the
    /// saved order.
    async fn assert_both_views(perspective: &PerspectiveInstance, parent: &str, saved: &[&str]) {
        let saved: Vec<String> = saved.iter().map(|child| child.to_string()).collect();
        assert_eq!(
            chain_of_status(perspective, parent, &LinkStatus::Shared).await,
            Ok(saved.clone()),
            "peers walk the saved order from the Shared links"
        );
        assert_eq!(
            read_ordered_children(perspective, parent).await,
            saved,
            "this agent reads the saved order over all statuses"
        );
    }

    async fn ordered_parent_with(
        perspective: &mut PerspectiveInstance,
        parent: &str,
        children: &[&str],
    ) {
        create_ordered_parent(perspective, parent).await;
        for child in children {
            // The setup creates `a`, `b` and `c`; a read hydrates only members
            // that exist as `Child` records.
            if !["we://a", "we://b", "we://c"].contains(child) {
                create_ordered_child(perspective, child).await;
            }
            add_ordered_member(perspective, parent, child).await;
        }
    }

    /// A Local reorder, then a Shared reorder. The Shared diff reads only Shared
    /// entries, so it did not rewrite a member whose Shared position was already
    /// right, and a newer Local entry for that member stayed. For `[A, B, C, D]`,
    /// Local `[B, A, C, D]` (A after B) and Shared `[A, C, B, D]` (B after C, C
    /// after A) read A after B after C after A: a cycle.
    #[tokio::test]
    async fn a_shared_reorder_after_a_local_reorder_leaves_no_cycle() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/local-then-shared-reorder";
        ordered_parent_with(
            &mut perspective,
            parent,
            &["we://a", "we://b", "we://c", "we://d"],
        )
        .await;
        save_children(
            &mut perspective,
            parent,
            &["we://b", "we://a", "we://c", "we://d"],
            true,
        )
        .await;
        save_children(
            &mut perspective,
            parent,
            &["we://a", "we://c", "we://b", "we://d"],
            false,
        )
        .await;
        assert_both_views(
            &perspective,
            parent,
            &["we://a", "we://c", "we://b", "we://d"],
        )
        .await;
    }

    /// A private reorder to `[C, B, A]`, then a Shared save of `[B, A, C]`: every
    /// member's predecessor changes in the Shared view, and both views read the
    /// saved order.
    #[tokio::test]
    async fn a_shared_save_replaces_an_earlier_private_reorder() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/shared-replaces-private";
        ordered_parent_with(&mut perspective, parent, &["we://a", "we://b", "we://c"]).await;
        save_children(
            &mut perspective,
            parent,
            &["we://c", "we://b", "we://a"],
            true,
        )
        .await;
        assert_eq!(
            read_ordered_children(&perspective, parent).await,
            ["we://c", "we://b", "we://a"],
            "the private reorder shows to this agent"
        );
        save_children(
            &mut perspective,
            parent,
            &["we://b", "we://a", "we://c"],
            false,
        )
        .await;
        assert_both_views(&perspective, parent, &["we://b", "we://a", "we://c"]).await;
    }

    /// A Shared save that equals the Shared view and differs only from the Local
    /// one still writes entries: after a private reorder, saving `[A, B, C]`
    /// again makes both views `[A, B, C]`.
    #[tokio::test]
    async fn a_shared_save_equal_to_the_shared_view_undoes_a_private_reorder() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/shared-equals-shared-view";
        ordered_parent_with(&mut perspective, parent, &["we://a", "we://b", "we://c"]).await;
        save_children(
            &mut perspective,
            parent,
            &["we://c", "we://b", "we://a"],
            true,
        )
        .await;
        let before = ordering_links_with_status(&perspective, parent).await.len();
        save_children(
            &mut perspective,
            parent,
            &["we://a", "we://b", "we://c"],
            false,
        )
        .await;
        assert!(
            ordering_links_with_status(&perspective, parent).await.len() > before,
            "the save writes Shared entries although the Shared view already matched"
        );
        assert_both_views(&perspective, parent, &["we://a", "we://b", "we://c"]).await;
    }

    /// Random Local and Shared saves of 4 to 6 members: after every Shared save,
    /// both views equal the saved order, and after every save this agent's read
    /// equals it. The random numbers come from a fixed seed, so a failure repeats.
    #[tokio::test]
    async fn random_local_and_shared_saves_keep_both_views_equal_to_the_saved_order() {
        let mut state: u64 = 0x2355_c0ff_ee12_3457;
        let mut next = move || {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state
        };
        for round in 0..6 {
            let count = 4 + (next() % 3) as usize;
            let members: Vec<String> = (0..count).map(|i| format!("we://m{round}-{i}")).collect();
            let refs: Vec<&str> = members.iter().map(String::as_str).collect();
            let mut perspective = ordered_collection_perspective().await;
            let parent = format!("we://parent/random-saves-{round}");
            ordered_parent_with(&mut perspective, &parent, &refs).await;
            for step in 0..8 {
                // A Fisher-Yates shuffle of the members.
                let mut order = members.clone();
                for i in (1..order.len()).rev() {
                    order.swap(i, (next() % (i as u64 + 1)) as usize);
                }
                let local = next() % 2 == 0;
                let order_refs: Vec<&str> = order.iter().map(String::as_str).collect();
                save_children(&mut perspective, &parent, &order_refs, local).await;
                assert_eq!(
                    read_ordered_children(&perspective, &parent).await,
                    order,
                    "round {round} step {step}: this agent reads the saved order (local {local})"
                );
                if !local {
                    assert_eq!(
                        chain_of_status(&perspective, &parent, &LinkStatus::Shared).await,
                        Ok(order),
                        "round {round} step {step}: peers walk the saved order"
                    );
                }
            }
        }
    }

    fn store_uncounted_shared_link(
        perspective: &PerspectiveInstance,
        signer: &TestSigner,
        source: &str,
        predicate: &str,
        target: &str,
        at: chrono::DateTime<chrono::Utc>,
    ) {
        let mut link: LinkExpression = signer
            .sign_at(
                Link {
                    source: source.to_string(),
                    predicate: Some(predicate.to_string()),
                    target: target.to_string(),
                }
                .normalize(),
                at,
            )
            .into();
        link.proof.signature = "ab".repeat(64);
        link.status = Some(LinkStatus::Shared);
        perspective
            .sparql_store
            .add_link(&link)
            .unwrap_or_else(|e| panic!("store uncounted {predicate} {target}: {e}"));
    }

    fn store_counted_link(
        perspective: &PerspectiveInstance,
        signer: &TestSigner,
        source: &str,
        predicate: &str,
        target: &str,
        at: chrono::DateTime<chrono::Utc>,
    ) {
        store_counted_link_as(
            perspective,
            signer,
            source,
            predicate,
            target,
            at,
            LinkStatus::Shared,
        );
    }

    fn store_counted_link_as(
        perspective: &PerspectiveInstance,
        signer: &TestSigner,
        source: &str,
        predicate: &str,
        target: &str,
        at: chrono::DateTime<chrono::Utc>,
        status: LinkStatus,
    ) {
        let mut link: LinkExpression = signer
            .sign_at(
                Link {
                    source: source.to_string(),
                    predicate: Some(predicate.to_string()),
                    target: target.to_string(),
                }
                .normalize(),
                at,
            )
            .into();
        link.status = Some(status);
        perspective
            .sparql_store
            .add_link(&link)
            .unwrap_or_else(|e| panic!("store {predicate} {target}: {e}"));
    }

    async fn member_pairs(
        perspective: &PerspectiveInstance,
        parent: &str,
    ) -> Vec<(String, String)> {
        perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                ..Default::default()
            })
            .await
            .expect("member links")
            .into_iter()
            .filter(|link| link.counts())
            .map(|link| (link.data.target, link.timestamp))
            .collect()
    }

    async fn add_link_on(
        perspective: &mut PerspectiveInstance,
        source: &str,
        predicate: &str,
        target: &str,
    ) {
        perspective
            .execute_commands(
                vec![Command {
                    source: Some("this".to_string()),
                    predicate: Some(predicate.to_string()),
                    target: Some("value".to_string()),
                    local: None,
                    action: Action::AddLink,
                }],
                source.to_string(),
                vec![Parameter {
                    name: "value".to_string(),
                    value: serde_json::Value::String(target.to_string()),
                }],
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap_or_else(|e| panic!("addLink {predicate} {target} on {source}: {e}"));
    }

    async fn collection_order_targets(
        perspective: &PerspectiveInstance,
        source: &str,
    ) -> Vec<String> {
        perspective
            .get_links(&LinkQuery {
                source: Some(source.to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                ..Default::default()
            })
            .await
            .expect("order links")
            .into_iter()
            .map(|link| link.data.target)
            .collect()
    }

    fn is_class_or_shape_query(query: &str) -> bool {
        query.contains("ad4m://SubjectClass")
            || query.contains("sh://property")
            || query.contains("ad4m://shape")
            || query.contains("VALUES ?s")
    }

    async fn ordered_collection_perspective() -> PerspectiveInstance {
        let mut perspective = super::super::tests::setup().await;
        let ctx = AgentContext::main_agent();
        let child_shacl = r#"{
            "target_class": "we://Child",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://child",
                  "min_count": 1, "max_count": 1 }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://child"}
            ]
        }"#;
        let parent_shacl = r#"{
            "target_class": "we://Parent",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://parent",
                  "min_count": 1, "max_count": 1 },
                { "path": "we://children", "name": "children", "collection": true,
                  "relation_kind": "hasMany", "ordering": "linkedList",
                  "target_class_name": "Child",
                  "getter": "SELECT ?target WHERE { <Base> <we://children> ?target . ?target <we://flag> <we://child> . }",
                  "setter": [{"action": "collectionSetter", "source": "this", "predicate": "we://children", "target": "value"}] },
                { "path": "ad4m://collection_order", "name": "_collectionOrder" }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://parent"}
            ]
        }"#;
        perspective
            .register_shape_json(child_shacl, &ctx)
            .await
            .expect("register Child");
        perspective
            .register_shape_json(parent_shacl, &ctx)
            .await
            .expect("register Parent");
        for id in ["we://a", "we://b", "we://c"] {
            perspective
                .create_subject_raw(
                    SubjectClassOption {
                        class_name: Some("Child".to_string()),
                        query: None,
                    },
                    id.to_string(),
                    None,
                    None,
                    &ctx,
                )
                .await
                .expect("create child");
        }
        perspective
    }

    async fn create_ordered_parent(perspective: &mut PerspectiveInstance, id: &str) {
        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Parent".to_string()),
                    query: None,
                },
                id.to_string(),
                None,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect("create parent");
    }

    async fn create_ordered_child(perspective: &mut PerspectiveInstance, id: &str) {
        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Child".to_string()),
                    query: None,
                },
                id.to_string(),
                None,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect("create child");
    }

    async fn run_member_command(
        perspective: &mut PerspectiveInstance,
        parent: &str,
        child: &str,
        action: Action,
    ) {
        run_member_command_in_batch(perspective, parent, child, action, None).await;
    }

    async fn run_member_command_in_batch(
        perspective: &mut PerspectiveInstance,
        parent: &str,
        child: &str,
        action: Action,
        batch_id: Option<&str>,
    ) {
        let what = format!("{action:?}");
        perspective
            .execute_commands(
                vec![Command {
                    source: Some("this".to_string()),
                    predicate: Some("we://children".to_string()),
                    target: Some("value".to_string()),
                    local: None,
                    action,
                }],
                parent.to_string(),
                vec![Parameter {
                    name: "value".to_string(),
                    value: serde_json::Value::String(child.to_string()),
                }],
                batch_id.map(str::to_string),
                &AgentContext::main_agent(),
            )
            .await
            .unwrap_or_else(|e| panic!("{what} {child} on {parent}: {e}"));
    }

    async fn add_ordered_member(perspective: &mut PerspectiveInstance, parent: &str, child: &str) {
        run_member_command(perspective, parent, child, Action::AddLink).await;
    }

    async fn add_ordered_member_as(
        perspective: &mut PerspectiveInstance,
        parent: &str,
        child: &str,
        local: bool,
    ) {
        let kind = if local { "local" } else { "shared" };
        perspective
            .execute_commands(
                vec![Command {
                    source: Some("this".to_string()),
                    predicate: Some("we://children".to_string()),
                    target: Some("value".to_string()),
                    local: Some(local),
                    action: Action::AddLink,
                }],
                parent.to_string(),
                vec![Parameter {
                    name: "value".to_string(),
                    value: serde_json::Value::String(child.to_string()),
                }],
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap_or_else(|e| panic!("{kind} addLink {child} on {parent}: {e}"));
    }

    async fn member_link_status(
        perspective: &PerspectiveInstance,
        parent: &str,
        child: &str,
    ) -> Option<LinkStatus> {
        perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                target: Some(child.to_string()),
                ..Default::default()
            })
            .await
            .expect("member link")
            .into_iter()
            .find_map(|link| link.status)
    }

    async fn ordering_links_with_status(
        perspective: &PerspectiveInstance,
        parent: &str,
    ) -> Vec<(
        crate::perspectives::ordering::OrderingEntry,
        Option<LinkStatus>,
    )> {
        perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                ..Default::default()
            })
            .await
            .expect("order links")
            .into_iter()
            .filter_map(|link| {
                let entry = crate::perspectives::ordering::parse_ordering_entries(
                    std::slice::from_ref(&link.data.target),
                    "we://children",
                )
                .into_iter()
                .next()?;
                Some((entry, link.status))
            })
            .collect()
    }

    fn winning_order_link(
        links: &[(
            crate::perspectives::ordering::OrderingEntry,
            Option<LinkStatus>,
        )],
        item: &str,
    ) -> (
        crate::perspectives::ordering::OrderingEntry,
        Option<LinkStatus>,
    ) {
        use crate::perspectives::ordering::LIST_HEAD;
        links
            .iter()
            .filter(|(entry, _)| entry.item == item)
            .max_by(|a, b| {
                let left = (a.0.pid.as_str(), a.0.after.as_deref().unwrap_or(LIST_HEAD));
                let right = (b.0.pid.as_str(), b.0.after.as_deref().unwrap_or(LIST_HEAD));
                left.cmp(&right)
            })
            .cloned()
            .unwrap_or_else(|| panic!("no ordering entry for {item}"))
    }

    async fn remove_ordered_member(
        perspective: &mut PerspectiveInstance,
        parent: &str,
        child: &str,
    ) {
        run_member_command(perspective, parent, child, Action::RemoveLink).await;
    }

    async fn read_ordered_children(perspective: &PerspectiveInstance, parent: &str) -> Vec<String> {
        let query = format!(
            r#"{{"where":{{"id":"{parent}"}},"include":{{"children":true}},"deepQuery":true}}"#
        );
        let raw = perspective
            .model_query("Parent", &query)
            .await
            .expect("read parent");
        child_ids_from_model_query(&raw)
    }

    /// The order the winning entries actually encode, or why it is not a
    /// chain from the head. A read that falls back to link order can still
    /// look right when the entries loop, so this walks the entries.
    async fn assert_valid_order(
        perspective: &PerspectiveInstance,
        parent: &str,
        expected: &[&str],
    ) {
        let read = read_ordered_children(perspective, parent).await;
        let members = member_targets(perspective, parent).await;
        let entries = ordering_entries(perspective, parent).await;
        let chain = chain_from_head(&entries, &members);
        assert_eq!(
            read.as_slice(),
            expected,
            "read order, chain {chain:?}, members {members:?}"
        );
        match chain {
            Ok(order) => assert_eq!(
                order, expected,
                "every member must be reachable from the head, with no cycle"
            ),
            Err(why) => panic!("ordering entries are not a chain from the head: {why}"),
        }
    }

    async fn member_targets(perspective: &PerspectiveInstance, parent: &str) -> Vec<String> {
        let mut targets: Vec<String> = perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                ..Default::default()
            })
            .await
            .expect("member links")
            .into_iter()
            .map(|l| l.data.target)
            .collect();
        targets.sort();
        targets.dedup();
        targets
    }

    async fn ordering_entries(
        perspective: &PerspectiveInstance,
        parent: &str,
    ) -> Vec<crate::perspectives::ordering::OrderingEntry> {
        let targets: Vec<String> = perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                ..Default::default()
            })
            .await
            .expect("order links")
            .into_iter()
            .map(|l| l.data.target)
            .collect();
        crate::perspectives::ordering::parse_ordering_entries(&targets, "we://children")
    }

    /// The chain peers can walk: counting member links and counting ordering
    /// entries of `status` only.
    async fn chain_of_status(
        perspective: &PerspectiveInstance,
        parent: &str,
        status: &LinkStatus,
    ) -> Result<Vec<String>, String> {
        let mut members: Vec<String> = perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                ..Default::default()
            })
            .await
            .expect("member links")
            .into_iter()
            .filter(|link| link.counts() && link.status.as_ref() == Some(status))
            .map(|link| link.data.target)
            .collect();
        members.sort();
        members.dedup();
        let entries: Vec<crate::perspectives::ordering::OrderingEntry> = perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                ..Default::default()
            })
            .await
            .expect("order links")
            .into_iter()
            .filter(|link| link.counts() && link.status.as_ref() == Some(status))
            .filter_map(|link| {
                crate::perspectives::ordering::parse_ordering_entries(
                    std::slice::from_ref(&link.data.target),
                    "we://children",
                )
                .into_iter()
                .next()
            })
            .collect();
        chain_from_head(&entries, &members)
    }

    /// Winning `after` pointer per item, then the members in the order a walk
    /// from [`LIST_HEAD`](crate::perspectives::ordering::LIST_HEAD) emits them.
    /// A cycle, or a member the walk never reaches, is an error.
    fn chain_from_head(
        entries: &[crate::perspectives::ordering::OrderingEntry],
        members: &[String],
    ) -> Result<Vec<String>, String> {
        use crate::perspectives::ordering::LIST_HEAD;
        use std::collections::{HashMap, HashSet};

        let mut best: HashMap<&str, &crate::perspectives::ordering::OrderingEntry> = HashMap::new();
        for entry in entries {
            best.entry(entry.item.as_str())
                .and_modify(|winner| {
                    let new_key = (
                        entry.pid.as_str(),
                        entry.after.as_deref().unwrap_or(LIST_HEAD),
                    );
                    let old_key = (
                        winner.pid.as_str(),
                        winner.after.as_deref().unwrap_or(LIST_HEAD),
                    );
                    if new_key > old_key {
                        *winner = entry;
                    }
                })
                .or_insert(entry);
        }
        let after: HashMap<&str, &str> = best
            .iter()
            .map(|(item, entry)| (*item, entry.after.as_deref().unwrap_or(LIST_HEAD)))
            .collect();

        // Follow predecessor pointers. Each item has one, so a loop is a cycle
        // even when the head can no longer reach it.
        let mut color: HashMap<&str, u8> = HashMap::new();
        fn visit<'a>(
            node: &'a str,
            after: &HashMap<&'a str, &'a str>,
            color: &mut HashMap<&'a str, u8>,
        ) -> bool {
            match color.get(node).copied().unwrap_or(0) {
                1 => return true,
                2 => return false,
                _ => {}
            }
            color.insert(node, 1);
            if let Some(pred) = after.get(node) {
                if *pred != LIST_HEAD && visit(pred, after, color) {
                    return true;
                }
            }
            color.insert(node, 2);
            false
        }
        for item in after.keys().copied() {
            if visit(item, &after, &mut color) {
                return Err(format!("cycle involving {item}"));
            }
        }

        let mut followers: HashMap<&str, Vec<&str>> = HashMap::new();
        for (item, pred) in &after {
            followers.entry(*pred).or_default().push(*item);
        }
        for list in followers.values_mut() {
            list.sort();
        }
        let member_set: HashSet<&str> = members.iter().map(String::as_str).collect();
        let mut order = Vec::new();
        let mut seen: HashSet<&str> = HashSet::new();
        let mut stack = vec![LIST_HEAD];
        while let Some(current) = stack.pop() {
            if !seen.insert(current) {
                return Err(format!("cycle at {current}"));
            }
            if current != LIST_HEAD && member_set.contains(current) {
                order.push(current.to_string());
            }
            if let Some(next) = followers.get(current) {
                for item in next.iter().rev() {
                    stack.push(*item);
                }
            }
        }
        let mut missing: Vec<&str> = member_set
            .iter()
            .copied()
            .filter(|member| !seen.contains(member))
            .collect();
        missing.sort();
        if !missing.is_empty() {
            return Err(format!(
                "not reachable from {LIST_HEAD}: {missing:?}; walked {order:?}"
            ));
        }
        Ok(order)
    }

    fn child_ids_from_model_query(raw: &str) -> Vec<String> {
        let parsed: serde_json::Value = serde_json::from_str(raw).expect("model_query json");
        parsed["instances"]
            .as_array()
            .and_then(|a| a.first())
            .and_then(|row| row.get("children"))
            .and_then(|v| v.as_array())
            .cloned()
            .unwrap_or_default()
            .into_iter()
            .filter_map(|v| {
                v.as_str()
                    .map(|s| s.to_string())
                    .or_else(|| v.get("id").and_then(|i| i.as_str()).map(|s| s.to_string()))
            })
            .collect()
    }
}
