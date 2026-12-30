//! Ordered relations written one member at a time through the model API:
//! `add*` (`instances::add_to_collection`) and `set*` (`collectionSetter`).
//! A raw `addLink` records no position, so none of these tests uses it.

use super::*;
use crate::agent::signatures::TestSigner;
use crate::db::Ad4mDb;
use crate::perspectives::instances::{self, InstanceAddToCollection, InstanceRemoveFromCollection};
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

        // Path `add*` takes: one add per member, no array.
        let adder_parent = "we://parent/add";
        perspective
            .create_subject_raw(class("Parent"), adder_parent.to_string(), None, None, &ctx)
            .await
            .expect("create adder parent");
        for child in children {
            add_ordered_member(&mut perspective, adder_parent, child).await;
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

/// `add*` on a member that is already in the collection writes nothing
/// (`already_member`). The member keeps its place, and the entries stay a
/// chain from the head.
#[tokio::test]
async fn adding_an_existing_non_tail_member_again_keeps_a_valid_order() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/repeat";
    create_ordered_parent(&mut perspective, parent).await;
    for child in ["we://a", "we://b", "we://c"] {
        add_ordered_member(&mut perspective, parent, child).await;
    }
    add_ordered_member(&mut perspective, parent, "we://a").await;
    assert_valid_order(&perspective, parent, &["we://a", "we://b", "we://c"]).await;
}

/// A save stamps its entries newer than every entry already stored.
/// `apply_collection_ordering` used the wall clock as it stood, so a
/// setter could write an older pid than an entry that carries a later
/// stamp. The older pid loses, and reversing two members leaves them
/// pointing at each other.
///
/// The planted entry has the position B already has and a timestamp a
/// minute ahead of the clock. The chain is still `[a, b]` until the setter
/// asks for `[b, a]`.
#[tokio::test]
async fn collection_setter_beats_an_ordering_entry_stamped_ahead_of_the_clock() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/stamp";
    create_ordered_parent(&mut perspective, parent).await;
    add_ordered_member(&mut perspective, parent, "we://a").await;
    add_ordered_member(&mut perspective, parent, "we://b").await;
    assert_valid_order(&perspective, parent, &["we://a", "we://b"]).await;

    let future_ms = (chrono::Utc::now().timestamp_millis().max(0) as u64).saturating_add(60_000);
    let ahead = crate::perspectives::ordering::OrderingEntry {
        predicate: "we://children".to_string(),
        item: "we://b".to_string(),
        pid: crate::perspectives::ordering::make_pid(future_ms, 0, &crate::agent::did()),
        after: Some("we://a".to_string()),
        position: None,
    };
    let target =
        crate::perspectives::ordering::encode_ordering_entry(&ahead).expect("encode planted entry");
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

/// An ordering entry whose proof does not count cannot move the stamp of
/// the next save. The entry is stored in the unadmitted graph, so the
/// check that it does not count reads through `with_unadmitted`. A default
/// `get_links` leaves it out. The stamp of an `add*` and of a setter
/// follows that read: a pid on a link that does not count is not one
/// millisecond before the entries this save writes.
#[tokio::test]
async fn stamp_source_a_non_counting_entry_does_not_move_the_next_save() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/forged-stamp";
    create_ordered_parent(&mut perspective, parent).await;

    let future_ms =
        (chrono::Utc::now().timestamp_millis().max(0) as u64).saturating_add(86_400_000);
    let ahead = ahead_entry(future_ms);
    let planted_pid = ahead.pid.clone();
    plant_ordering_entry(&perspective, parent, &ahead, false);
    assert!(
        !planted_counts(&perspective, parent, &planted_pid).await,
        "the planted ordering entry must not count"
    );

    let steps = add_then_set(&mut perspective, parent, &planted_pid).await;
    let slack = 5_000;
    for (which, millis) in [("add*", &steps.add), ("setter", &steps.set)] {
        assert!(
            !millis.is_empty(),
            "{which} wrote no ordering entry, so the stamp was not observed"
        );
        for ms in millis {
            assert!(
                ms.saturating_add(slack) >= steps.before && *ms <= steps.after.saturating_add(slack),
                "{which} stamp {ms} is not near the wall clock [{}, {}]; a non-counting pid {future_ms} must not move it",
                steps.before,
                steps.after
            );
            assert_ne!(
                *ms,
                future_ms.saturating_add(1),
                "{which} stamp is one millisecond past the non-counting pid {future_ms}"
            );
        }
    }
    assert_eq!(
        read_ordered_children(&perspective, parent).await,
        vec!["we://a", "we://b"]
    );
}

/// An ordering entry whose proof does not count cannot move the stamp of a
/// save on the widened handle. #2237 mounts run `perspective.mutate` with
/// `includeUnverified`, so the write handle is the widened one. That
/// `get_links` returns the entry, and `counts()` is what leaves its pid out
/// of the stamp. The order check stays on the admitted read.
#[tokio::test]
async fn stamp_source_a_widened_save_ignores_a_non_counting_pid() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/forged-stamp-wide";
    create_ordered_parent(&mut perspective, parent).await;

    let future_ms =
        (chrono::Utc::now().timestamp_millis().max(0) as u64).saturating_add(86_400_000);
    let ahead = ahead_entry(future_ms);
    let planted_pid = ahead.pid.clone();
    plant_ordering_entry(&perspective, parent, &ahead, false);
    assert!(
        !planted_counts(&perspective, parent, &planted_pid).await,
        "the planted ordering entry must not count"
    );

    let mut wide = perspective.with_unadmitted();
    let steps = add_then_set(&mut wide, parent, &planted_pid).await;
    let slack = 5_000;
    for (which, millis) in [("add*", &steps.add), ("setter", &steps.set)] {
        assert!(
            !millis.is_empty(),
            "{which} wrote no ordering entry, so the stamp was not observed"
        );
        for ms in millis {
            assert!(
                ms.saturating_add(slack) >= steps.before && *ms <= steps.after.saturating_add(slack),
                "{which} stamp {ms} is not near the wall clock [{}, {}]; a non-counting pid {future_ms} must not move it",
                steps.before,
                steps.after
            );
            assert_ne!(
                *ms,
                future_ms.saturating_add(1),
                "{which} stamp is one millisecond past the non-counting pid {future_ms}"
            );
        }
    }
    assert_eq!(
        read_ordered_children(&perspective, parent).await,
        vec!["we://a", "we://b"]
    );
}

/// A counting entry whose pid is ahead of the wall clock is what the next
/// stamp follows. The save is not clamped back to the clock: a clamped
/// stamp would lose the tie against this entry, and a reader would ignore
/// the move. `add*` lands one millisecond past the planted pid; the setter
/// after it lands one millisecond past that.
#[tokio::test]
async fn stamp_source_a_counting_entry_ahead_of_the_clock_sets_the_next_save() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/counted-stamp";
    create_ordered_parent(&mut perspective, parent).await;

    let future_ms =
        (chrono::Utc::now().timestamp_millis().max(0) as u64).saturating_add(86_400_000);
    let ahead = ahead_entry(future_ms);
    let planted_pid = ahead.pid.clone();
    plant_ordering_entry(&perspective, parent, &ahead, true);
    assert!(
        planted_counts(&perspective, parent, &planted_pid).await,
        "the planted ordering entry must count"
    );

    let steps = add_then_set(&mut perspective, parent, &planted_pid).await;
    assert!(
        !steps.add.is_empty() && !steps.set.is_empty(),
        "add* wrote {:?}, setter wrote {:?}",
        steps.add,
        steps.set
    );
    assert!(
        steps.add.iter().all(|ms| *ms == future_ms + 1),
        "add* stamps {:?}, planted pid {future_ms}",
        steps.add
    );
    assert!(
        steps.set.iter().all(|ms| *ms == future_ms + 2),
        "setter stamps {:?}, planted pid {future_ms}",
        steps.set
    );
    assert_eq!(
        read_ordered_children(&perspective, parent).await,
        vec!["we://a", "we://b"]
    );
}

/// Two setters in one batch, while the local signer's cached head is older
/// than `ADMIT_FRESHNESS`.
///
/// Committed order is `[a, b]`. The batch sets `[b, a]`, then `[a, b]`, and
/// membership does not change. Decorating the first setter's staged entries
/// with the ordinary check makes them `cantCheck` on that head, so a filter
/// that keeps counting entries only drops them. The second setter then sees
/// the committed `[a, b]` and writes nothing
/// (`LinkedListStrategy::diff` skips a save whose projection already matches).
/// Commit judges those same entries as this executor's own write, which still
/// counts, so the reverse is what would land.
///
/// The second setter has to write the entries that put the order back, and
/// the committed read has to be `[a, b]`.
#[tokio::test]
async fn a_second_setter_in_one_batch_restores_order_on_a_stale_local_head() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/stale-batch";
    create_ordered_parent(&mut perspective, parent).await;
    set_ordered_children(&mut perspective, parent, &["we://a", "we://b"], None).await;
    assert_valid_order(&perspective, parent, &["we://a", "we://b"]).await;

    let _head = stale_local_head();

    let batch_id = perspective.create_batch().await;
    set_ordered_children(
        &mut perspective,
        parent,
        &["we://b", "we://a"],
        Some(batch_id.clone()),
    )
    .await;
    let reversed = staged_order_links(&perspective, &batch_id, parent).await;
    assert!(
        !reversed.is_empty(),
        "the first setter stages the reverse of the committed order"
    );
    for link in &reversed {
        let status = link.status.clone().unwrap_or_default();
        let ordinary = DecoratedLinkExpression::from((link.clone(), status.clone()));
        let own = DecoratedLinkExpression::own(link.clone(), status);
        assert!(
            !ordinary.counts(),
            "ordinary check must not count a staged entry while the local head is stale: {ordinary:?}"
        );
        assert!(
            own.counts(),
            "the own-write judgement commit uses must count that entry: {own:?}"
        );
    }

    set_ordered_children(
        &mut perspective,
        parent,
        &["we://a", "we://b"],
        Some(batch_id.clone()),
    )
    .await;
    let after = staged_order_links(&perspective, &batch_id, parent).await;
    perspective
        .commit_batch(batch_id, &AgentContext::main_agent())
        .await
        .expect("commit the batch");
    let order = read_ordered_children(&perspective, parent).await;
    assert!(
        after.len() > reversed.len(),
        "the second setter wrote no restore entries (staged {} then {}); committed order is {order:?}",
        reversed.len(),
        after.len()
    );
    assert_valid_order(&perspective, parent, &["we://a", "we://b"]).await;
}

/// An ordering entry staged through `addLinkExpression` carries the caller's
/// signature. A signature that does not count is dropped when staged additions
/// are judged with `DecoratedLinkExpression::own` and the list is then filtered
/// with `counts()`. Commit signs every plain staged addition again as the
/// committing agent, so that entry counts after the commit and the next save
/// in the batch has to read it now. The setter's new stamp is one millisecond
/// past the foreign pid, and the setter does not restate the item that entry
/// already places.
#[tokio::test]
async fn a_foreign_staged_entry_in_the_batch_sets_the_next_save() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/foreign-staged";
    create_ordered_parent(&mut perspective, parent).await;

    let future_ms =
        (chrono::Utc::now().timestamp_millis().max(0) as u64).saturating_add(86_400_000);
    let ahead = crate::perspectives::ordering::OrderingEntry {
        predicate: "we://children".to_string(),
        item: "we://a".to_string(),
        pid: crate::perspectives::ordering::make_pid(future_ms, 0, "did:key:zForeign"),
        after: Some(crate::perspectives::ordering::LIST_HEAD.to_string()),
        position: None,
    };
    let planted_pid = ahead.pid.clone();
    let target =
        crate::perspectives::ordering::encode_ordering_entry(&ahead).expect("encode foreign entry");
    let signer = TestSigner::generate();
    let mut link: LinkExpression = signer
        .sign_at(
            Link {
                source: parent.to_string(),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                target: "we://signed-other-target".to_string(),
            }
            .normalize(),
            chrono::Utc::now(),
        )
        .into();
    link.data.target = target;
    link.status = Some(LinkStatus::Shared);
    let ordinary = DecoratedLinkExpression::from((link.clone(), LinkStatus::Shared));
    let own = DecoratedLinkExpression::own(link.clone(), LinkStatus::Shared);
    assert!(
        !ordinary.counts() && !own.counts(),
        "the foreign signature must not count, including under the own-write check: ordinary {ordinary:?}, own {own:?}"
    );

    let batch_id = perspective.create_batch().await;
    perspective
        .add_link_expression(link, LinkStatus::Shared, Some(batch_id.clone()))
        .await
        .expect("stage the foreign ordering entry");
    set_ordered_children(
        &mut perspective,
        parent,
        &["we://a", "we://b"],
        Some(batch_id.clone()),
    )
    .await;

    let staged = staged_order_links(&perspective, &batch_id, parent).await;
    let entries = crate::perspectives::ordering::parse_ordering_entries(
        &staged
            .iter()
            .map(|link| link.data.target.clone())
            .collect::<Vec<_>>(),
        "we://children",
    );
    assert!(
        entries.iter().any(|entry| entry.pid == planted_pid),
        "the foreign entry must still be staged"
    );
    let written: Vec<_> = entries
        .iter()
        .filter(|entry| entry.pid != planted_pid)
        .collect();
    assert!(
        !written.is_empty(),
        "the setter wrote no ordering entry of its own"
    );
    let stamps: Vec<u64> = written
        .iter()
        .map(|entry| {
            entry
                .pid
                .split('_')
                .next()
                .and_then(|ms| ms.parse::<u64>().ok())
                .unwrap_or_else(|| panic!("pid {}", entry.pid))
        })
        .collect();
    assert!(
        stamps.iter().all(|ms| *ms == future_ms + 1),
        "setter stamps {stamps:?} for items {:?}; the foreign pid {future_ms} must move them",
        written
            .iter()
            .map(|entry| entry.item.as_str())
            .collect::<Vec<_>>()
    );
    assert!(
        written.iter().all(|entry| entry.item != "we://a"),
        "the setter restated we://a, which the foreign entry already places: {:?}",
        written
            .iter()
            .map(|entry| entry.item.as_str())
            .collect::<Vec<_>>()
    );
}

/// A raw member has no ordering entry. `add*` after it must put that
/// member on the chain from the head, then the new members, or the new
/// entries hang off an address the head cannot reach and a read falls
/// back to timestamp order. The raw member `z` is stamped far in the
/// future, so that fallback would read it last.
#[tokio::test]
async fn an_append_after_a_raw_member_stays_reachable_from_the_head() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/raw-then-append";
    create_ordered_parent(&mut perspective, parent).await;
    create_ordered_child(&mut perspective, "we://z").await;

    let signer = TestSigner::generate();
    let at = chrono::DateTime::parse_from_rfc3339("2099-06-01T00:00:00.000Z")
        .unwrap()
        .with_timezone(&chrono::Utc);
    store_counted_link(&perspective, &signer, parent, "we://children", "we://z", at);

    for child in ["we://b", "we://a"] {
        add_ordered_member(&mut perspective, parent, child).await;
    }

    let pairs = member_pairs(&perspective, parent).await;
    let entries = ordering_entries(&perspective, parent).await;
    let strategy =
        crate::perspectives::ordering::create_strategy("linkedList").expect("linkedList");
    let expected = vec![
        "we://z".to_string(),
        "we://b".to_string(),
        "we://a".to_string(),
    ];
    assert_eq!(
        strategy.reconstruct(&pairs, &entries),
        expected,
        "reconstruct must walk z, b, a from the head, not time order {pairs:?}"
    );
    let members = member_targets(&perspective, parent).await;
    match chain_from_head(&entries, &members) {
        Ok(order) => assert_eq!(order, expected),
        Err(why) => panic!("entries are not reachable from the head: {why}"),
    }
    assert_eq!(
        read_ordered_children(&perspective, parent).await,
        vec!["we://z", "we://b", "we://a"]
    );
}

fn ahead_entry(future_ms: u64) -> crate::perspectives::ordering::OrderingEntry {
    crate::perspectives::ordering::OrderingEntry {
        predicate: "we://children".to_string(),
        item: "we://a".to_string(),
        pid: crate::perspectives::ordering::make_pid(future_ms, 0, "did:key:zPlanted"),
        after: Some(crate::perspectives::ordering::LIST_HEAD.to_string()),
        position: None,
    }
}

/// `counts` stores a link whose proof covers the entry. Otherwise the
/// signature covers a different target, so the stored verdict does not count.
fn plant_ordering_entry(
    perspective: &PerspectiveInstance,
    parent: &str,
    entry: &crate::perspectives::ordering::OrderingEntry,
    counts: bool,
) {
    let target =
        crate::perspectives::ordering::encode_ordering_entry(entry).expect("encode planted entry");
    let signer = TestSigner::generate();
    let at = chrono::Utc::now();
    if counts {
        store_counted_link(
            perspective,
            &signer,
            parent,
            crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE,
            &target,
            at,
        );
    } else {
        store_uncounted_link(
            perspective,
            &signer,
            parent,
            crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE,
            &target,
            at,
        );
    }
}

fn store_uncounted_link(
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
                target: "we://signed-other-target".to_string(),
            }
            .normalize(),
            at,
        )
        .into();
    link.data.target = target.to_string();
    link.status = Some(LinkStatus::Shared);
    assert!(!link.compute_proof_valid(), "the fixture must not verify");
    perspective
        .sparql_store
        .add_link(&link)
        .unwrap_or_else(|e| panic!("store uncounted {predicate}: {e}"));
}

async fn planted_counts(perspective: &PerspectiveInstance, parent: &str, pid: &str) -> bool {
    // A link that does not count lives in the unadmitted graph. The default
    // read omits it, so this check cannot tell a missing entry from one
    // that is stored and does not count.
    let links = perspective
        .with_unadmitted()
        .get_links(&LinkQuery {
            source: Some(parent.to_string()),
            predicate: Some(crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string()),
            ..Default::default()
        })
        .await
        .expect("order links");
    for link in &links {
        let parsed = crate::perspectives::ordering::parse_ordering_entries(
            &[link.data.target.clone()],
            "we://children",
        );
        if parsed.iter().any(|entry| entry.pid == pid) {
            return link.counts();
        }
    }
    panic!("planted ordering entry {pid} is not stored");
}

struct StampSteps {
    add: Vec<u64>,
    set: Vec<u64>,
    before: u64,
    after: u64,
}

/// `add*` of `we://b`, then a setter to `[we://a, we://b]`. The planted
/// entry positions `we://a`, which is not a member yet, so both writes
/// have to emit a new entry.
async fn add_then_set(
    perspective: &mut PerspectiveInstance,
    parent: &str,
    planted_pid: &str,
) -> StampSteps {
    let before = chrono::Utc::now().timestamp_millis().max(0) as u64;
    add_ordered_member(perspective, parent, "we://b").await;
    let after_add = ordering_pids(perspective, parent).await;
    let add = new_millis(&after_add, planted_pid, &[]);
    perspective
        .update_subject_raw(
            SubjectClassOption {
                class_name: Some("Parent".to_string()),
                query: None,
            },
            parent.to_string(),
            serde_json::json!({ "children": ["we://a", "we://b"] }),
            None,
            &AgentContext::main_agent(),
        )
        .await
        .expect("collectionSetter");
    let after = chrono::Utc::now().timestamp_millis().max(0) as u64;
    let after_set = ordering_pids(perspective, parent).await;
    let set = new_millis(&after_set, planted_pid, &after_add);
    StampSteps {
        add,
        set,
        before,
        after,
    }
}

async fn ordering_pids(perspective: &PerspectiveInstance, parent: &str) -> Vec<String> {
    ordering_entries(perspective, parent)
        .await
        .into_iter()
        .map(|entry| entry.pid)
        .collect()
}

fn new_millis(pids: &[String], planted_pid: &str, already: &[String]) -> Vec<u64> {
    pids.iter()
        .filter(|pid| pid.as_str() != planted_pid && !already.iter().any(|old| old == *pid))
        .map(|pid| {
            pid.split('_')
                .next()
                .and_then(|ms| ms.parse::<u64>().ok())
                .unwrap_or_else(|| panic!("pid {pid}"))
        })
        .collect()
}

fn store_counted_link(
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
    link.status = Some(LinkStatus::Shared);
    perspective
        .sparql_store
        .add_link(&link)
        .unwrap_or_else(|e| panic!("store {predicate} {target}: {e}"));
}

async fn member_pairs(perspective: &PerspectiveInstance, parent: &str) -> Vec<(String, String)> {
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

async fn ordered_collection_perspective() -> PerspectiveInstance {
    let mut perspective = super::tests::setup().await;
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

async fn set_ordered_children(
    perspective: &mut PerspectiveInstance,
    parent: &str,
    children: &[&str],
    batch_id: Option<String>,
) {
    perspective
        .update_subject_raw(
            SubjectClassOption {
                class_name: Some("Parent".to_string()),
                query: None,
            },
            parent.to_string(),
            serde_json::json!({ "children": children }),
            batch_id,
            &AgentContext::main_agent(),
        )
        .await
        .unwrap_or_else(|e| panic!("set {children:?} on {parent}: {e:?}"));
}

/// The local signer's key, listed in a log the store confirmed longer ago than
/// `ADMIT_FRESHNESS`. Drop restores whatever the key map held for that key.
fn stale_local_head() -> StaleHeadGuard {
    use crate::identity::cache::tests::TestLog;
    use crate::identity::cache::{global_key_map, KeyLookup, TrustedLog};
    use crate::identity::resolver::{multikey_of, ADMIT_FRESHNESS};
    use ad4m_identity_core::build::Signer;

    let secret = crate::wallet::wallet_backend()
        .get_secret_key(crate::wallet::KEY_NAME_MAIN)
        .expect("the test wallet holds the main key");
    let device = ed25519_dalek::SigningKey::from_bytes(
        &secret[..32]
            .try_into()
            .expect("the wallet holds a 32-byte ed25519 secret"),
    );
    let log = TestLog::with_device(211, device);
    let main = crate::agent::did();
    assert_eq!(
        format!("did:key:{}", log.device.key()),
        main,
        "the planted log must list this executor's own device key"
    );
    let map = global_key_map();
    let key = multikey_of(&main).expect("the main agent is a did:key");
    let now = chrono::Utc::now().timestamp() as u64;
    let previous = match map.lookup(key) {
        KeyLookup::Listed { scid, log } => Some(ListedHead {
            scid: scid.clone(),
            state: log.state.clone(),
            trusted: log.trusted,
            admitted: map.admits(&scid, now, ADMIT_FRESHNESS),
        }),
        _ => None,
    };
    map.publish(
        &log.scid(),
        TrustedLog {
            state: log.chain().state().clone(),
            trusted: 0,
        },
    );
    map.note_confirmed(&log.scid(), now - ADMIT_FRESHNESS - 10);
    assert!(
        !map.admits(&log.scid(), now, ADMIT_FRESHNESS),
        "the planted confirmation must be outside the freshness window"
    );
    StaleHeadGuard {
        scid: log.scid(),
        previous,
    }
}

struct ListedHead {
    scid: String,
    state: ad4m_identity_core::KeyState,
    trusted: u64,
    admitted: bool,
}

struct StaleHeadGuard {
    scid: String,
    previous: Option<ListedHead>,
}

impl Drop for StaleHeadGuard {
    fn drop(&mut self) {
        use crate::identity::cache::{global_key_map, TrustedLog};
        use crate::identity::resolver::ADMIT_FRESHNESS;

        let map = global_key_map();
        map.forget(&self.scid);
        let Some(previous) = self.previous.take() else {
            return;
        };
        map.publish(
            &previous.scid,
            TrustedLog {
                state: previous.state,
                trusted: previous.trusted,
            },
        );
        let now = chrono::Utc::now().timestamp() as u64;
        let at = if previous.admitted {
            now
        } else {
            now.saturating_sub(ADMIT_FRESHNESS + 10)
        };
        map.note_confirmed(&previous.scid, at);
    }
}

async fn staged_order_links(
    perspective: &PerspectiveInstance,
    batch_id: &str,
    parent: &str,
) -> Vec<LinkExpression> {
    let batches = perspective.batch_store.read().await;
    let batch = batches.get(batch_id).expect("batch is still open");
    batch
        .diff
        .additions
        .iter()
        .filter(|link| {
            link.data.source == parent
                && link.data.predicate.as_deref()
                    == Some(crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE)
        })
        .cloned()
        .collect()
}

async fn add_ordered_member(perspective: &mut PerspectiveInstance, parent: &str, child: &str) {
    instances::add_to_collection(
        perspective,
        &AgentContext::main_agent(),
        InstanceAddToCollection {
            class_name: "Parent".to_string(),
            base_uri: parent.to_string(),
            collection: "children".to_string(),
            item_uri: child.to_string(),
            batch_id: None,
        },
    )
    .await
    .unwrap_or_else(|e| panic!("add {child} to {parent}: {e:?}"));
}

async fn remove_ordered_member(perspective: &mut PerspectiveInstance, parent: &str, child: &str) {
    instances::remove_from_collection(
        perspective,
        &AgentContext::main_agent(),
        InstanceRemoveFromCollection {
            class_name: "Parent".to_string(),
            base_uri: parent.to_string(),
            collection: "children".to_string(),
            item_uri: child.to_string(),
            batch_id: None,
        },
    )
    .await
    .unwrap_or_else(|e| panic!("remove {child} from {parent}: {e:?}"));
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
async fn assert_valid_order(perspective: &PerspectiveInstance, parent: &str, expected: &[&str]) {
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
            predicate: Some(crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string()),
            ..Default::default()
        })
        .await
        .expect("order links")
        .into_iter()
        .map(|l| l.data.target)
        .collect();
    crate::perspectives::ordering::parse_ordering_entries(&targets, "we://children")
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
