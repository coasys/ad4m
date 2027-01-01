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
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://z",
        LinkStatus::Shared,
        at,
    );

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

/// A Local member `l` and a Shared member `s` are already stored on the
/// ordered relation. A Shared `add*` of `n` must not publish an ordering
/// entry whose `after` is `l`: peers receive that entry and never `l`.
/// The Shared chain from the head is `s` then `n`, and `l` is not on it.
#[tokio::test]
async fn a_shared_add_leaves_a_local_member_out_of_the_chain() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/shared-add-skips-local";
    create_ordered_parent(&mut perspective, parent).await;
    for child in ["we://l", "we://s", "we://n"] {
        create_ordered_child(&mut perspective, child).await;
    }
    let signer = TestSigner::generate();
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://s",
        LinkStatus::Shared,
        at("2020-01-01T00:00:00.000Z"),
    );
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://l",
        LinkStatus::Local,
        at("2020-01-02T00:00:00.000Z"),
    );
    assert_counting(&perspective, parent, "we://s", LinkStatus::Shared).await;
    assert_counting(&perspective, parent, "we://l", LinkStatus::Local).await;

    add_ordered_member(&mut perspective, parent, "we://n").await;

    let links = ordering_links_with_status(&perspective, parent).await;
    let (entry, status) = entry_for(&links, "we://n");
    assert_ne!(
        entry.after.as_deref(),
        Some("we://l"),
        "a Shared add must not name the Local member as after: {links:?}"
    );
    assert_eq!(
        status,
        &Some(LinkStatus::Shared),
        "the entry a Shared add publishes is Shared"
    );
    let chain = shared_chain(&links);
    assert_eq!(
        chain,
        vec!["we://s".to_string(), "we://n".to_string()],
        "the Shared chain from the head is s then n, links {links:?}"
    );
    assert!(
        !chain.iter().any(|item| item == "we://l"),
        "l is not in the Shared chain: {chain:?}"
    );
}

/// A member that has a counting Shared link and a later counting Local link
/// stays on the Shared chain. The append reads links in timestamp order, so
/// the Local link is last. A flag that keeps only the last link would drop
/// the member. A Local-only member still does not: `n` follows `m`, and `l`
/// is not on the chain.
#[tokio::test]
async fn a_shared_add_keeps_a_member_that_also_has_a_shared_link() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/shared-add-keeps-mixed";
    create_ordered_parent(&mut perspective, parent).await;
    for child in ["we://m", "we://l", "we://n"] {
        create_ordered_child(&mut perspective, child).await;
    }
    let signer = TestSigner::generate();
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://m",
        LinkStatus::Shared,
        at("2020-02-01T00:00:00.000Z"),
    );
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://m",
        LinkStatus::Local,
        at("2020-02-02T00:00:00.000Z"),
    );
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://l",
        LinkStatus::Local,
        at("2020-02-03T00:00:00.000Z"),
    );
    assert_counting(&perspective, parent, "we://m", LinkStatus::Shared).await;
    assert_counting(&perspective, parent, "we://m", LinkStatus::Local).await;
    assert_counting(&perspective, parent, "we://l", LinkStatus::Local).await;
    let seen = perspective
        .get_links(&LinkQuery {
            source: Some(parent.to_string()),
            predicate: Some("we://children".to_string()),
            target: Some("we://m".to_string()),
            ..Default::default()
        })
        .await
        .expect("both links for m");
    assert_eq!(
        seen.len(),
        2,
        "m has a Shared link and a later Local one: {seen:?}"
    );
    assert!(
        seen[0].timestamp.as_str() < seen[1].timestamp.as_str()
            && seen[0].status == Some(LinkStatus::Shared)
            && seen[1].status == Some(LinkStatus::Local),
        "the Local link is last in the list the append reads: {seen:?}"
    );

    add_ordered_member(&mut perspective, parent, "we://n").await;

    let links = ordering_links_with_status(&perspective, parent).await;
    let chain = shared_chain(&links);
    assert!(
        chain.iter().any(|item| item == "we://m"),
        "a member with a Shared link stays in the chain: {chain:?} links {links:?}"
    );
    assert_eq!(
        chain,
        vec!["we://m".to_string(), "we://n".to_string()],
        "the Shared chain is the mixed member then n, links {links:?}"
    );
    assert!(
        !chain.iter().any(|item| item == "we://l"),
        "the Local-only member is not in the Shared chain: {chain:?}"
    );
    let (entry, _) = entry_for(&links, "we://n");
    assert_ne!(
        entry.after.as_deref(),
        Some("we://l"),
        "a Shared add must not name the Local-only member as after"
    );
}

/// Two counting Shared links can name one member, and the earlier one is not
/// always first in the list an append sees. A batch lists committed links
/// before staged additions, so a staged copy with an older timestamp arrives
/// second. The append must leave the members where that earlier timestamp
/// places them.
///
/// A@2019 is the only member with an ordering entry, at the head. C@2021 and
/// B@2022 are committed and unpositioned. B@2020 is staged, then N is
/// appended in that batch. The order before the append is [A, B, C]; after
/// it, [A, B, C, N].
#[tokio::test]
async fn a_shared_add_keeps_the_earlier_timestamp_of_a_duplicate_member() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/earlier-duplicate";
    create_ordered_parent(&mut perspective, parent).await;
    create_ordered_child(&mut perspective, "we://n").await;
    let signer = TestSigner::generate();
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://a",
        LinkStatus::Shared,
        at("2019-01-01T00:00:00.000Z"),
    );
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://c",
        LinkStatus::Shared,
        at("2021-01-01T00:00:00.000Z"),
    );
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://b",
        LinkStatus::Shared,
        at("2022-01-01T00:00:00.000Z"),
    );
    let head = crate::perspectives::ordering::OrderingEntry {
        predicate: "we://children".to_string(),
        item: "we://a".to_string(),
        pid: crate::perspectives::ordering::make_pid(1, 0, &crate::agent::did()),
        after: Some(crate::perspectives::ordering::LIST_HEAD.to_string()),
        position: None,
    };
    let target =
        crate::perspectives::ordering::encode_ordering_entry(&head).expect("encode A's entry");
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
        .expect("plant A's ordering entry at the head");

    let batch = perspective.create_batch().await;
    let staged: LinkExpression = signer
        .sign_at(
            Link {
                source: parent.to_string(),
                predicate: Some("we://children".to_string()),
                target: "we://b".to_string(),
            }
            .normalize(),
            at("2020-01-01T00:00:00.000Z"),
        )
        .into();
    perspective
        .add_link_expression(staged, LinkStatus::Shared, Some(batch.clone()))
        .await
        .expect("stage B at 2020");

    let effective = perspective
        .get_links_effective(
            &LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                ..Default::default()
            },
            Some(&batch),
        )
        .await
        .expect("members the append sees");
    let pairs: Vec<(String, String)> = effective
        .iter()
        .map(|link| (link.link.data.target.clone(), link.link.timestamp.clone()))
        .collect();
    let b_stamps: Vec<&str> = pairs
        .iter()
        .filter(|(target, _)| target == "we://b")
        .map(|(_, stamp)| stamp.as_str())
        .collect();
    assert!(
        b_stamps.iter().any(|stamp| stamp.starts_with("2020-"))
            && b_stamps.iter().any(|stamp| stamp.starts_with("2022-")),
        "both B links reach the append, committed then staged: {b_stamps:?} pairs={pairs:?}"
    );
    let entries = ordering_entries(&perspective, parent).await;
    assert_eq!(entries.len(), 1, "only A is positioned: {entries:?}");
    let strategy =
        crate::perspectives::ordering::create_strategy("linkedList").expect("linkedList");
    let before = strategy.reconstruct(&pairs, &entries);
    assert_eq!(
        before,
        vec![
            "we://a".to_string(),
            "we://b".to_string(),
            "we://c".to_string()
        ],
        "B@2020 sorts ahead of C before the append: {pairs:?}"
    );

    let added = instances::add_to_collection(
        &mut perspective,
        &AgentContext::main_agent(),
        InstanceAddToCollection {
            class_name: "Parent".to_string(),
            base_uri: parent.to_string(),
            collection: "children".to_string(),
            item_uri: "we://n".to_string(),
            batch_id: Some(batch.clone()),
        },
    )
    .await
    .unwrap_or_else(|e| panic!("append n: {e:?}"));
    assert_eq!(added.links_added, 1, "n is a new member");
    perspective
        .commit_batch(batch, &AgentContext::main_agent())
        .await
        .expect("commit the append");

    let links = ordering_links_with_status(&perspective, parent).await;
    let chain = shared_chain(&links);
    let mut expected = before.clone();
    expected.push("we://n".to_string());
    assert_eq!(
        chain, expected,
        "append N keeps the existing order; keeping B@2022 instead of B@2020 writes [A, C, B, N]. links={links:?}"
    );
    assert_eq!(
        &chain[..before.len()],
        before.as_slice(),
        "the members already there stay in their order"
    );
    assert_eq!(
        read_ordered_children(&perspective, parent).await,
        expected,
        "the read follows the entries the append wrote"
    );
}

/// A link that does not count can name the same member as a counting Shared
/// link. It is stored in the unadmitted graph. The append runs on the
/// widened handle, the one a mutate with `includeUnverified` uses, so the
/// link is in the list the append reads and `counts()` is what leaves its
/// timestamp out. B stays at its counting Shared timestamp, 2022.
///
/// A@2019 is the only member with an ordering entry, at the head. C@2021 and
/// B@2022 are counting and Shared. B@2018 is Shared and its signature does
/// not hold (`proof.valid` is not `Some(true)`). Counting B@2018 would write
/// [A, B, C, N]. The append of N writes [A, C, B, N].
#[tokio::test]
async fn a_shared_add_ignores_an_earlier_non_counting_link_of_the_same_member() {
    let chain = shared_chain_with_an_earlier_link_for_b(
        "we://parent/earlier-non-counting",
        LinkStatus::Shared,
        "2018-01-01T00:00:00.000Z",
        false,
    )
    .await;
    assert_eq!(
        chain,
        vec![
            "we://a".to_string(),
            "we://c".to_string(),
            "we://b".to_string(),
            "we://n".to_string()
        ],
        "B stays at 2022; a non-counting B@2018 listed first would write [A, B, C, N]. chain={chain:?}"
    );
}

/// A counting Local link can name the same member as a counting Shared link,
/// and the Local one can be the earlier timestamp, listed first. A Shared
/// append chains on Shared members only, so the Local timestamp must not
/// move the member.
///
/// Same committed members as the non-counting case: A@2019 at the head,
/// C@2021 and B@2022 counting and Shared. B@2016 is counting and Local, and
/// it is the first link for B that the append reads. Counting it would write
/// [A, B, C, N]. The append of N writes [A, C, B, N].
#[tokio::test]
async fn a_shared_add_ignores_an_earlier_local_link_of_the_same_member() {
    let chain = shared_chain_with_an_earlier_link_for_b(
        "we://parent/earlier-local",
        LinkStatus::Local,
        "2016-01-01T00:00:00.000Z",
        true,
    )
    .await;
    assert_eq!(
        chain,
        vec![
            "we://a".to_string(),
            "we://c".to_string(),
            "we://b".to_string(),
            "we://n".to_string()
        ],
        "B stays at 2022; a Local B@2016 listed first would write [A, B, C, N]. chain={chain:?}"
    );
}

/// Counting Shared A@2019, C@2021 and B@2022, plus one earlier link for B,
/// and an ordering entry only for A at the head. Returns the Shared chain
/// after appending N.
///
/// The widened read sorts by timestamp, so the earlier link is before
/// B@2022. When that link's signature does not hold, the append runs on
/// the widened handle: a default `get_links` would leave the link out, and
/// the timestamp gate would never see it. `earlier_counts` is false when
/// that signature does not hold.
async fn shared_chain_with_an_earlier_link_for_b(
    parent: &str,
    earlier_status: LinkStatus,
    earlier_stamp: &str,
    earlier_counts: bool,
) -> Vec<String> {
    let mut perspective = ordered_collection_perspective().await;
    create_ordered_parent(&mut perspective, parent).await;
    create_ordered_child(&mut perspective, "we://n").await;
    let signer = TestSigner::generate();
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://a",
        LinkStatus::Shared,
        at("2019-01-01T00:00:00.000Z"),
    );
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://c",
        LinkStatus::Shared,
        at("2021-01-01T00:00:00.000Z"),
    );
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://b",
        LinkStatus::Shared,
        at("2022-01-01T00:00:00.000Z"),
    );
    store_member_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://b",
        earlier_status.clone(),
        at(earlier_stamp),
        earlier_counts,
    );
    let head = crate::perspectives::ordering::OrderingEntry {
        predicate: "we://children".to_string(),
        item: "we://a".to_string(),
        pid: crate::perspectives::ordering::make_pid(1, 0, &crate::agent::did()),
        after: Some(crate::perspectives::ordering::LIST_HEAD.to_string()),
        position: None,
    };
    let target =
        crate::perspectives::ordering::encode_ordering_entry(&head).expect("encode A's entry");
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
        .expect("plant A's ordering entry at the head");

    // A link that does not count is in the unadmitted graph. This check
    // uses the widened handle, and so does the append below when the
    // earlier link does not count.
    let seen = perspective
        .with_unadmitted()
        .get_links(&LinkQuery {
            source: Some(parent.to_string()),
            predicate: Some("we://children".to_string()),
            ..Default::default()
        })
        .await
        .expect("both member links, admitted or not");
    let b_links: Vec<_> = seen
        .iter()
        .filter(|link| link.data.target == "we://b")
        .collect();
    assert_eq!(
        b_links.len(),
        2,
        "B has the earlier link and the counting Shared one: {seen:?}"
    );
    assert!(
        b_links[0].timestamp.as_str() < b_links[1].timestamp.as_str(),
        "the earlier link is first on the widened read: {:?}",
        b_links
            .iter()
            .map(|link| &link.timestamp)
            .collect::<Vec<_>>()
    );
    assert_eq!(b_links[0].status.as_ref(), Some(&earlier_status));
    assert_eq!(
        b_links[0].counts(),
        earlier_counts,
        "the earlier link's proof.valid is {:?}",
        b_links[0].proof.valid
    );
    if !earlier_counts {
        assert_ne!(
            b_links[0].proof.valid,
            Some(true),
            "a non-counting link is stored with proof.valid not Some(true): {:?}",
            b_links[0].proof
        );
    }
    assert!(
        b_links[1].counts() && b_links[1].status == Some(LinkStatus::Shared),
        "the later link is the counting Shared member: {:?}",
        b_links[1]
    );
    assert!(
        b_links[1].timestamp.starts_with("2022-"),
        "the counting Shared link is B@2022, not the earlier one: {}",
        b_links[1].timestamp
    );
    let entries = ordering_entries(&perspective, parent).await;
    assert_eq!(entries.len(), 1, "only A is positioned: {entries:?}");

    if earlier_counts {
        add_ordered_member(&mut perspective, parent, "we://n").await;
    } else {
        let mut wide = perspective.with_unadmitted();
        add_ordered_member(&mut wide, parent, "we://n").await;
    }

    let links = ordering_links_with_status(&perspective, parent).await;
    let chain = shared_chain(&links);
    assert_eq!(
        read_ordered_children(&perspective, parent).await,
        chain,
        "the read follows the entries the append wrote"
    );
    chain
}

/// A Local add chains on every member, including a Local one. `l` is Local,
/// `s` is Shared, and the Local add of `n` places `n` after `l` as well.
#[tokio::test]
async fn a_local_add_chains_after_a_local_member_too() {
    let mut perspective = ordered_collection_perspective_with(true).await;
    let parent = "we://parent/local-add-keeps-all";
    create_ordered_parent(&mut perspective, parent).await;
    for child in ["we://l", "we://s", "we://n"] {
        create_ordered_child(&mut perspective, child).await;
    }
    let signer = TestSigner::generate();
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://s",
        LinkStatus::Shared,
        at("2020-03-01T00:00:00.000Z"),
    );
    store_counted_link(
        &perspective,
        &signer,
        parent,
        "we://children",
        "we://l",
        LinkStatus::Local,
        at("2020-03-02T00:00:00.000Z"),
    );

    add_ordered_member(&mut perspective, parent, "we://n").await;

    let links = ordering_links_with_status(&perspective, parent).await;
    let chain = chain_of(&links, |_| true);
    let l_at = chain
        .iter()
        .position(|item| item == "we://l")
        .unwrap_or_else(|| panic!("a Local add keeps l: {chain:?} links {links:?}"));
    let n_at = chain
        .iter()
        .position(|item| item == "we://n")
        .unwrap_or_else(|| panic!("a Local add places n: {chain:?}"));
    assert!(
        chain.iter().any(|item| item == "we://s"),
        "a Local add keeps the Shared member: {chain:?}"
    );
    assert!(l_at < n_at, "Local n chains after l: {chain:?}");
    assert_eq!(chain.last().map(String::as_str), Some("we://n"));
    let (entry, status) = entry_for(&links, "we://n");
    assert_eq!(status, &Some(LinkStatus::Local), "{entry:?}");
    assert_eq!(
        member_status(&perspective, parent, "we://n").await,
        Some(LinkStatus::Local),
        "a local collection writes a Local membership link"
    );
}

/// Two Shared adds in one batch, while the local signer's cached head is
/// older than `ADMIT_FRESHNESS`.
///
/// The first add stages `a`. The ordinary check of that staged link is
/// `cantCheck`, so a later add that keeps only counting links chains `b` as
/// if `a` were absent. Both ordering entries then follow the head, and the
/// higher pid (`b`) is read first. Commit signs the staged additions again,
/// so the committed order has to be `[a, b]`, every member reachable from
/// the head.
#[tokio::test]
async fn two_shared_adds_in_one_batch_keep_order_on_a_stale_local_head() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/stale-two-adds";
    create_ordered_parent(&mut perspective, parent).await;

    let _guard = stale_local_head();
    let batch = perspective.create_batch().await;
    let first =
        add_ordered_member_in(&mut perspective, parent, "we://a", Some(batch.clone())).await;
    assert_eq!(first.links_added, 1, "a is a new member: {first:?}");
    let (staged, link) = effective_member(&perspective, &batch, parent, "we://a").await;
    assert!(
        staged && !link.counts(),
        "ordinary check must not count the staged member while the local head is stale: {:?}",
        link.proof
    );
    let second =
        add_ordered_member_in(&mut perspective, parent, "we://b", Some(batch.clone())).await;
    assert_eq!(second.links_added, 1, "b is a new member: {second:?}");
    perspective
        .commit_batch(batch, &AgentContext::main_agent())
        .await
        .expect("commit the batch");
    assert_valid_order(&perspective, parent, &["we://a", "we://b"]).await;
}

/// Adding the same Shared member twice in one batch, on that stale head.
///
/// The first add stages `a`. The second add reads the batch's effective
/// graph and must write nothing (`already_member`, `links_added` 0). The
/// ordinary check of the staged link is `cantCheck`, so a check that keeps
/// only `proof.valid == Some(true)` does not see it and writes `a` again.
#[tokio::test]
async fn a_repeated_shared_add_in_one_batch_writes_nothing_on_a_stale_local_head() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/stale-twice";
    create_ordered_parent(&mut perspective, parent).await;

    let _guard = stale_local_head();
    let batch = perspective.create_batch().await;
    let first =
        add_ordered_member_in(&mut perspective, parent, "we://a", Some(batch.clone())).await;
    assert_eq!(first.links_added, 1, "the first add stages a: {first:?}");
    let (staged, link) = effective_member(&perspective, &batch, parent, "we://a").await;
    assert!(
        staged && !link.counts(),
        "ordinary check must not count the staged member while the local head is stale: {:?}",
        link.proof
    );
    let second =
        add_ordered_member_in(&mut perspective, parent, "we://a", Some(batch.clone())).await;
    assert_eq!(
        (second.already_member, second.links_added),
        (true, 0),
        "a repeated Shared add in the same batch writes nothing: {second:?}"
    );
}

/// One member staged through `addLinkExpression` with another key's
/// signature, then a Shared add in the same batch.
///
/// The staged link is the only expression in the batch when the add runs,
/// and its signature does not hold, so `counts()` is false. The add treats
/// it as a member — a staged link counts for that add — so `b` follows `a`.
/// Commit signs every plain staged addition again as the committing agent,
/// so the stored membership is no longer the foreign one.
#[tokio::test]
async fn a_shared_add_chains_after_one_staged_foreign_member() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/staged-foreign";
    create_ordered_parent(&mut perspective, parent).await;
    let signer = TestSigner::generate();
    let batch = perspective.create_batch().await;
    let mut staged: LinkExpression = signer
        .sign_at(
            Link {
                source: parent.to_string(),
                predicate: Some("we://children".to_string()),
                target: "we://a".to_string(),
            }
            .normalize(),
            at("2020-01-01T00:00:00.000Z"),
        )
        .into();
    staged.proof.signature = "ab".repeat(64);
    perspective
        .add_link_expression(staged, LinkStatus::Shared, Some(batch.clone()))
        .await
        .expect("stage the foreign member");
    {
        let batches = perspective.batch_store.read().await;
        let additions = &batches
            .get(&batch)
            .expect("batch is still open")
            .diff
            .additions;
        assert_eq!(additions.len(), 1, "one staged foreign expression");
        assert_eq!(additions[0].author, signer.did);
    }
    let (is_staged, link) = effective_member(&perspective, &batch, parent, "we://a").await;
    assert!(is_staged, "the foreign member is staged");
    assert_eq!(link.author, signer.did);
    assert!(
        !link.counts(),
        "the staged foreign link's signature does not hold: {:?}",
        link.proof
    );

    let added =
        add_ordered_member_in(&mut perspective, parent, "we://b", Some(batch.clone())).await;
    assert_eq!(added.links_added, 1, "b is a new member: {added:?}");
    perspective
        .commit_batch(batch, &AgentContext::main_agent())
        .await
        .expect("commit the batch");
    assert_valid_order(&perspective, parent, &["we://a", "we://b"]).await;

    let stored = perspective
        .get_links(&LinkQuery {
            source: Some(parent.to_string()),
            predicate: Some("we://children".to_string()),
            target: Some("we://a".to_string()),
            ..Default::default()
        })
        .await
        .expect("stored membership of a");
    assert_eq!(stored.len(), 1, "one stored membership for a: {stored:?}");
    assert_eq!(
        stored[0].author,
        crate::agent::did(),
        "commit_batch_if signs the staged addition again; foreign author was {}",
        signer.did
    );
}

/// A counting Local membership for `a` is stored, with no ordering entry.
/// The same expression is staged as Shared: `addLinkExpression` keeps the
/// status it is given. A Shared add of `b` in that batch must place `a`
/// before `b`. Commit signs the staged copy again and keeps Shared, so
/// peers see `a`, and the ordering entry has to name it.
#[tokio::test]
async fn a_shared_add_places_a_restaged_local_member_before_the_new_one() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/restaged-local";
    create_ordered_parent(&mut perspective, parent).await;
    let signer = TestSigner::generate();
    let mut stored: LinkExpression = signer
        .sign_at(
            Link {
                source: parent.to_string(),
                predicate: Some("we://children".to_string()),
                target: "we://a".to_string(),
            }
            .normalize(),
            at("2020-04-01T00:00:00.000Z"),
        )
        .into();
    stored.status = Some(LinkStatus::Local);
    perspective
        .sparql_store
        .add_link(&stored)
        .expect("store the Local membership");
    assert_counting(&perspective, parent, "we://a", LinkStatus::Local).await;
    assert!(
        ordering_entries(&perspective, parent).await.is_empty(),
        "a has no ordering entry yet"
    );

    let batch = perspective.create_batch().await;
    perspective
        .add_link_expression(stored, LinkStatus::Shared, Some(batch.clone()))
        .await
        .expect("stage the same expression as Shared");
    let (staged, link) = effective_member(&perspective, &batch, parent, "we://a").await;
    assert!(
        staged,
        "the restaged membership is on the batch; status the append sees is {:?}",
        link.status
    );

    let added =
        add_ordered_member_in(&mut perspective, parent, "we://b", Some(batch.clone())).await;
    assert_eq!(added.links_added, 1, "b is a new member: {added:?}");
    perspective
        .commit_batch(batch, &AgentContext::main_agent())
        .await
        .expect("commit the append");

    assert_counting(&perspective, parent, "we://a", LinkStatus::Shared).await;
    let links = ordering_links_with_status(&perspective, parent).await;
    let chain = shared_chain(&links);
    assert_eq!(
        chain,
        vec!["we://a".to_string(), "we://b".to_string()],
        "a Shared restage of a Local member is placed before the new one. links={links:?}"
    );
    let (entry, status) = entry_for(&links, "we://a");
    assert_eq!(
        status,
        &Some(LinkStatus::Shared),
        "the entry that places a is Shared: {entry:?}"
    );
}

/// A counting Local membership for `a` is stored, with no ordering entry.
/// The same expression is staged as Shared and then as Local in one batch.
/// Both copies stay. Commit publishes the Shared one, so a Shared add of
/// `b` in that batch must place `a` before `b`.
#[tokio::test]
async fn a_shared_add_places_a_member_staged_shared_then_local_before_the_new_one() {
    let mut perspective = ordered_collection_perspective().await;
    let parent = "we://parent/staged-shared-then-local";
    create_ordered_parent(&mut perspective, parent).await;
    let signer = TestSigner::generate();
    let mut stored: LinkExpression = signer
        .sign_at(
            Link {
                source: parent.to_string(),
                predicate: Some("we://children".to_string()),
                target: "we://a".to_string(),
            }
            .normalize(),
            at("2020-04-02T00:00:00.000Z"),
        )
        .into();
    stored.status = Some(LinkStatus::Local);
    perspective
        .sparql_store
        .add_link(&stored)
        .expect("store the Local membership");
    assert_counting(&perspective, parent, "we://a", LinkStatus::Local).await;
    assert!(
        ordering_entries(&perspective, parent).await.is_empty(),
        "a has no ordering entry yet"
    );

    let batch = perspective.create_batch().await;
    perspective
        .add_link_expression(stored.clone(), LinkStatus::Shared, Some(batch.clone()))
        .await
        .expect("stage the same expression as Shared");
    perspective
        .add_link_expression(stored, LinkStatus::Local, Some(batch.clone()))
        .await
        .expect("stage the same expression as Local");
    {
        let batches = perspective.batch_store.read().await;
        let additions = &batches
            .get(&batch)
            .expect("batch is still open")
            .diff
            .additions;
        assert_eq!(
            additions
                .iter()
                .map(|link| link.status.clone())
                .collect::<Vec<_>>(),
            vec![Some(LinkStatus::Shared), Some(LinkStatus::Local)],
            "the batch keeps both staged copies: {additions:?}"
        );
    }

    let added =
        add_ordered_member_in(&mut perspective, parent, "we://b", Some(batch.clone())).await;
    assert_eq!(added.links_added, 1, "b is a new member: {added:?}");
    perspective
        .commit_batch(batch, &AgentContext::main_agent())
        .await
        .expect("commit the append");

    assert_counting(&perspective, parent, "we://a", LinkStatus::Shared).await;
    let links = ordering_links_with_status(&perspective, parent).await;
    let chain = shared_chain(&links);
    assert_eq!(
        chain,
        vec!["we://a".to_string(), "we://b".to_string()],
        "a Shared copy staged before a Local copy stays on the chain. links={links:?}"
    );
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

fn at(rfc3339: &str) -> chrono::DateTime<chrono::Utc> {
    chrono::DateTime::parse_from_rfc3339(rfc3339)
        .unwrap()
        .with_timezone(&chrono::Utc)
}

fn store_counted_link(
    perspective: &PerspectiveInstance,
    signer: &TestSigner,
    source: &str,
    predicate: &str,
    target: &str,
    status: LinkStatus,
    at: chrono::DateTime<chrono::Utc>,
) {
    store_member_link(
        perspective,
        signer,
        source,
        predicate,
        target,
        status,
        at,
        true,
    );
}

/// [`store_counted_link`], and with `counts` false a signature that does not
/// hold. The store judges the link from the signature, so the read comes
/// back with `proof.valid` not `Some(true)`.
fn store_member_link(
    perspective: &PerspectiveInstance,
    signer: &TestSigner,
    source: &str,
    predicate: &str,
    target: &str,
    status: LinkStatus,
    at: chrono::DateTime<chrono::Utc>,
    counts: bool,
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
    if !counts {
        link.proof.signature = "ab".repeat(64);
    }
    perspective
        .sparql_store
        .add_link(&link)
        .unwrap_or_else(|e| panic!("store {predicate} {target}: {e}"));
}

async fn assert_counting(
    perspective: &PerspectiveInstance,
    parent: &str,
    target: &str,
    status: LinkStatus,
) {
    let found = perspective
        .get_links(&LinkQuery {
            source: Some(parent.to_string()),
            predicate: Some("we://children".to_string()),
            target: Some(target.to_string()),
            ..Default::default()
        })
        .await
        .expect("member links")
        .into_iter()
        .any(|link| link.counts() && link.status == Some(status.clone()));
    assert!(
        found,
        "expected a counting {status:?} link {parent} -> {target}"
    );
}

async fn member_status(
    perspective: &PerspectiveInstance,
    parent: &str,
    target: &str,
) -> Option<LinkStatus> {
    perspective
        .get_links(&LinkQuery {
            source: Some(parent.to_string()),
            predicate: Some("we://children".to_string()),
            target: Some(target.to_string()),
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
            predicate: Some(crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string()),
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

fn entry_for<'a>(
    links: &'a [(
        crate::perspectives::ordering::OrderingEntry,
        Option<LinkStatus>,
    )],
    item: &str,
) -> &'a (
    crate::perspectives::ordering::OrderingEntry,
    Option<LinkStatus>,
) {
    use crate::perspectives::ordering::LIST_HEAD;
    links
        .iter()
        .filter(|(entry, _)| entry.item == item)
        .max_by(|left, right| {
            let left_key = (
                left.0.pid.as_str(),
                left.0.after.as_deref().unwrap_or(LIST_HEAD),
            );
            let right_key = (
                right.0.pid.as_str(),
                right.0.after.as_deref().unwrap_or(LIST_HEAD),
            );
            left_key.cmp(&right_key)
        })
        .unwrap_or_else(|| panic!("no ordering entry for {item}: {links:?}"))
}

/// The chain from the head over the entries `include` keeps. Every item those
/// entries name is a member of the walk, so a Local member that received a
/// Shared entry shows up here.
fn chain_of(
    links: &[(
        crate::perspectives::ordering::OrderingEntry,
        Option<LinkStatus>,
    )],
    include: impl Fn(Option<&LinkStatus>) -> bool,
) -> Vec<String> {
    let entries: Vec<_> = links
        .iter()
        .filter(|(_, status)| include(status.as_ref()))
        .map(|(entry, _)| entry.clone())
        .collect();
    let mut members: Vec<String> = entries.iter().map(|entry| entry.item.clone()).collect();
    members.sort();
    members.dedup();
    chain_from_head(&entries, &members)
        .unwrap_or_else(|why| panic!("ordering entries are not a chain from the head: {why}"))
}

fn shared_chain(
    links: &[(
        crate::perspectives::ordering::OrderingEntry,
        Option<LinkStatus>,
    )],
) -> Vec<String> {
    chain_of(links, |status| status != Some(&LinkStatus::Local))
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
    ordered_collection_perspective_with(false).await
}

/// `local_children` declares the `children` relation `local: true`, so an
/// `add*` through the instance API writes Local links.
async fn ordered_collection_perspective_with(local_children: bool) -> PerspectiveInstance {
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
    let local = if local_children {
        "\"local\": true, "
    } else {
        ""
    };
    let parent_shacl = format!(
        r#"{{
        "target_class": "we://Parent",
        "properties": [
            {{ "path": "we://flag", "name": "flag", "has_value": "we://parent",
              "min_count": 1, "max_count": 1 }},
            {{ "path": "we://children", "name": "children", "collection": true,
              "relation_kind": "hasMany", "ordering": "linkedList", {local}
              "target_class_name": "Child",
              "getter": "SELECT ?target WHERE {{ <Base> <we://children> ?target . ?target <we://flag> <we://child> . }}",
              "setter": [{{"action": "collectionSetter", "source": "this", "predicate": "we://children", "target": "value"}}] }},
            {{ "path": "ad4m://collection_order", "name": "_collectionOrder" }}
        ],
        "constructor_actions": [
            {{"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://parent"}}
        ]
    }}"#
    );
    perspective
        .register_shape_json(child_shacl, &ctx)
        .await
        .expect("register Child");
    perspective
        .register_shape_json(&parent_shacl, &ctx)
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

async fn add_ordered_member(perspective: &mut PerspectiveInstance, parent: &str, child: &str) {
    add_ordered_member_in(perspective, parent, child, None).await;
}

async fn add_ordered_member_in(
    perspective: &mut PerspectiveInstance,
    parent: &str,
    child: &str,
    batch_id: Option<String>,
) -> instances::CollectionItemAdded {
    instances::add_to_collection(
        perspective,
        &AgentContext::main_agent(),
        InstanceAddToCollection {
            class_name: "Parent".to_string(),
            base_uri: parent.to_string(),
            collection: "children".to_string(),
            item_uri: child.to_string(),
            batch_id,
        },
    )
    .await
    .unwrap_or_else(|e| panic!("add {child} to {parent}: {e:?}"))
}

async fn effective_member(
    perspective: &PerspectiveInstance,
    batch: &str,
    parent: &str,
    child: &str,
) -> (bool, DecoratedLinkExpression) {
    let links = perspective
        .get_links_effective(
            &LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                ..Default::default()
            },
            Some(batch),
        )
        .await
        .expect("effective members");
    let found = links
        .into_iter()
        .find(|effective| effective.link.data.target == child)
        .unwrap_or_else(|| panic!("{child} is not on the batch's effective graph"));
    (found.staged, found.link)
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
