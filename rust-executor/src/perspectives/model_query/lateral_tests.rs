//! The first N rows of each anchor, cut in the store by a `LATERAL` subquery.
//!
//! A `limit_per_anchor` is a property of the scope: the id phase runs once for each anchor, with
//! `?_anchor` bound, and its `LIMIT` is the limit of that anchor. These tests read the result a
//! caller gets, and compare it with the newest N of each parent computed by hand from the links.

use super::test_helpers::{read_from_json, signed_link};
use super::types::{ModelQueryInput, OrderDirection, Scope, ScopeDirection};
use crate::perspectives::sparql_store::SparqlStore;

const COMMENT_SHAPE_JSON: &str = r#"{
    "className": "Comment",
    "properties": {
        "type": {
            "predicate": "ad4m://type",
            "required": true,
            "flag": true,
            "initial": "we://Comment"
        }
    },
    "relations": {}
}"#;

const PARENTS: [&str; 3] = ["we://p1", "we://p2", "we://p3"];

/// Three parents with 6, 4 and 2 replies, each reply created one second after the last. `p1`
/// also holds `p2`'s first reply, which is newer than all of its own. Returns the replies of
/// each parent, oldest first (by the creation time of the reply).
fn thread_store() -> (SparqlStore, Vec<(&'static str, Vec<String>)>) {
    let store = SparqlStore::new(None).unwrap();
    let mut second = 0;
    let mut tick = || {
        second += 1;
        format!("2026-01-01T00:00:{second:02}Z")
    };
    let mut replies = Vec::new();
    for (parent, count) in PARENTS.iter().zip([6usize, 4, 2]) {
        let mut ids = Vec::new();
        for n in 0..count {
            let child = format!("{parent}/r{n}");
            let ts = tick();
            store
                .add_link(&signed_link(parent, "we://comment", &child, &ts))
                .unwrap();
            store
                .add_link(&signed_link(&child, "ad4m://type", "we://Comment", &ts))
                .unwrap();
            ids.push(child);
        }
        replies.push((*parent, ids));
    }
    let shared = "we://p2/r0".to_string();
    let ts = tick();
    store
        .add_link(&signed_link("we://p1", "we://comment", &shared, &ts))
        .unwrap();
    replies[0].1.push(shared);
    (store, replies)
}

fn per_anchor(ids: &[&str], limit: usize) -> ModelQueryInput {
    ModelQueryInput {
        parent: Some(Scope::Traverse {
            ids: ids.iter().map(|s| s.to_string()).collect(),
            predicate: Some("we://comment".to_string()),
            transitive: false,
            direction: ScopeDirection::Out,
            limit_per_anchor: Some(limit),
            levels: None,
            max_depth: None,
        }),
        order: Some(vec![("createdAt".to_string(), OrderDirection::DESC)]),
        ..Default::default()
    }
}

async fn ids_of(store: &SparqlStore, query: &ModelQueryInput) -> Vec<String> {
    read_from_json(store, "Comment", query, COMMENT_SHAPE_JSON)
        .await
        .expect("query should execute")
        .instances
        .iter()
        .filter_map(|i| i["id"].as_str().map(str::to_string))
        .collect()
}

/// The newest `n` of each parent's replies, as a set.
fn newest(replies: &[(&str, Vec<String>)], parents: &[&str], n: usize) -> Vec<String> {
    let mut out: Vec<String> = replies
        .iter()
        .filter(|(parent, _)| parents.contains(parent))
        .flat_map(|(_, ids)| ids.iter().rev().take(n).cloned())
        .collect();
    out.sort();
    out.dedup();
    out
}

#[tokio::test]
async fn the_newest_n_of_each_parent_come_from_one_lateral_read() {
    let (store, replies) = thread_store();
    for n in [1, 2, 3, 5] {
        let logged = store.queries_run().len();
        let mut ids = ids_of(&store, &per_anchor(&PARENTS, n)).await;
        let ran = store.queries_run()[logged..].to_vec();
        assert!(
            ran.iter().any(|q| q.contains("LATERAL")),
            "limit {n}: no id query ran as LATERAL: {ran:#?}"
        );
        ids.sort();
        ids.dedup();
        assert_eq!(ids, newest(&replies, &PARENTS, n), "limit {n}");
    }
}

#[tokio::test]
async fn a_prolific_parent_does_not_starve_the_others() {
    let (store, replies) = thread_store();
    let ids = ids_of(&store, &per_anchor(&PARENTS, 2)).await;
    for (parent, children) in &replies {
        for child in children.iter().rev().take(2) {
            assert!(
                ids.contains(child),
                "{parent} lost its newest reply {child}: {ids:?}"
            );
        }
    }
}

#[tokio::test]
async fn a_limit_larger_than_every_parent_returns_every_reply() {
    let (store, replies) = thread_store();
    let mut ids = ids_of(&store, &per_anchor(&PARENTS, 100)).await;
    ids.sort();
    ids.dedup();
    assert_eq!(ids, newest(&replies, &PARENTS, 100));
}

#[tokio::test]
async fn a_parent_without_replies_and_an_unknown_parent_give_nothing() {
    let (store, replies) = thread_store();
    let ids = ids_of(&store, &per_anchor(&["we://p3", "we://nobody"], 1)).await;
    assert_eq!(ids, newest(&replies, &["we://p3"], 1));
    assert!(ids_of(&store, &per_anchor(&["we://nobody"], 3))
        .await
        .is_empty());
}

/// A limit chooses what is read, not how many match: a limit of 0 reads nothing, and its total
/// still counts every reply.
#[tokio::test]
async fn a_limit_of_zero_reads_nothing_and_counts_every_reply() {
    let (store, replies) = thread_store();
    for limit in [0, 2] {
        let mut query = per_anchor(&["we://p2"], limit);
        query.count = Some(true);
        let result = read_from_json(&store, "Comment", &query, COMMENT_SHAPE_JSON)
            .await
            .expect("query should execute");
        assert_eq!(result.instances.len(), limit, "limit {limit}");
        assert_eq!(
            result.total_count,
            Some(replies[1].1.len()),
            "limit {limit}"
        );
    }
}

/// A per-anchor bound chooses in the store, before a value that a Language resolves is read:
/// a `where` or an `order` on such a property is refused with it, not answered from the cut.
#[tokio::test]
async fn a_per_anchor_bound_refuses_a_language_value_in_where_or_order() {
    let (store, _) = thread_store();
    let shape = COMMENT_SHAPE_JSON.replace(
        r#""properties": {"#,
        r#""properties": { "file": { "predicate": "we://file", "resolveLanguage": "QmFiles" },"#,
    );
    let mut levels = per_anchor(&["we://p1"], 1);
    if let Some(Scope::Traverse {
        limit_per_anchor,
        levels: by_level,
        ..
    }) = &mut levels.parent
    {
        *limit_per_anchor = None;
        *by_level = Some(vec![1]);
    }
    for scope in [per_anchor(&["we://p1"], 1), levels] {
        let mut by_where = scope.clone();
        by_where.where_clause =
            Some(serde_json::from_value(serde_json::json!({ "file": "x" })).unwrap());
        let mut by_order = scope.clone();
        by_order.order = Some(vec![("file.name".to_string(), OrderDirection::ASC)]);
        for query in [by_where, by_order] {
            let refusal = read_from_json(&store, "Comment", &query, &shape)
                .await
                .expect_err("refused");
            assert!(
                refusal
                    .to_string()
                    .contains("before a value that a Language resolves"),
                "{refusal}"
            );
        }
    }
}

#[tokio::test]
async fn the_cut_follows_the_order_ascending_too() {
    let (store, replies) = thread_store();
    let mut query = per_anchor(&["we://p1"], 2);
    query.order = Some(vec![("createdAt".to_string(), OrderDirection::ASC)]);
    let ids = ids_of(&store, &query).await;
    let oldest: Vec<String> = replies[0].1.iter().take(2).cloned().collect();
    assert_eq!(ids, oldest);
}
