//! Hydration selects the current value of a single-valued property from the links.

use super::test_helpers::{flag, prop, shape, signed_link_by, StaticShapeResolver};
use super::types::{ModelQueryInput, ModelShape, ShapeProperty};
use crate::agent::signatures::TestSigner;
use crate::perspectives::sparql_store::SparqlStore;
use crate::types::{LinkExpression, LinkStatus};
use std::sync::OnceLock;

const KIND: &str = "ns://kind";
const TITLE: &str = "ns://title";
const DRAFT: &str = "ns://draft";
const TASK: &str = "ns://models/Task";

fn task() -> ModelShape {
    let mut title = prop("title", TITLE);
    title.is_required = true;
    let draft = ShapeProperty {
        local: true,
        ..prop("draft", DRAFT)
    };
    shape(TASK, vec![flag("kind", KIND, "ns://task"), title, draft])
}

fn resolver() -> StaticShapeResolver {
    let resolver = StaticShapeResolver::new();
    resolver.register(TASK, task());
    resolver
}

/// The agent that writes every link of these tests: its `Local` links are in its private store.
fn author() -> &'static TestSigner {
    static AUTHOR: OnceLock<TestSigner> = OnceLock::new();
    AUTHOR.get_or_init(TestSigner::generate)
}

fn link(
    subject: &str,
    predicate: &str,
    target: &str,
    time: &str,
    status: LinkStatus,
) -> LinkExpression {
    let mut link = signed_link_by(author(), subject, predicate, target, time);
    link.status = Some(status);
    link
}

/// The value of `property` of each instance the read hydrates, by id.
async fn values(store: &SparqlStore, property: &str) -> Vec<(String, Option<String>)> {
    let result = super::query::execute_model_query(
        store,
        &task(),
        &ModelQueryInput::default(),
        &resolver(),
    )
    .await
    .unwrap();
    let mut out: Vec<_> = result
        .instances
        .iter()
        .map(|i| {
            (
                i["id"].as_str().unwrap().to_string(),
                i[property].as_str().map(str::to_string),
            )
        })
        .collect();
    out.sort();
    out
}

#[tokio::test]
async fn the_current_value_is_the_latest_instant() {
    let store = SparqlStore::new(None).unwrap();
    for link in [
        link(
            "ns://s/1",
            KIND,
            "ns://task",
            "2026-01-01T00:00:00.000Z",
            LinkStatus::Shared,
        ),
        link(
            "ns://s/1",
            TITLE,
            "literal:string:later",
            "2026-01-01T00:00:00.123001Z",
            LinkStatus::Shared,
        ),
        link(
            "ns://s/1",
            TITLE,
            "literal:string:earlier",
            "2026-01-01T00:00:00.123Z",
            LinkStatus::Shared,
        ),
        link(
            "ns://s/2",
            KIND,
            "ns://task",
            "2026-01-01T00:00:00.000Z",
            LinkStatus::Shared,
        ),
        link(
            "ns://s/2",
            TITLE,
            "literal:string:b",
            "2026-01-01T10:00:00.000+10:00",
            LinkStatus::Shared,
        ),
        link(
            "ns://s/2",
            TITLE,
            "literal:string:a",
            "2026-01-01T00:00:00Z",
            LinkStatus::Shared,
        ),
    ] {
        store.add_link(&link).unwrap();
    }
    assert_eq!(
        values(&store, "title").await,
        [
            ("ns://s/1".to_string(), Some("later".to_string())),
            ("ns://s/2".to_string(), Some("b".to_string())),
        ],
        "later by instant, and the greater target when the instants are equal"
    );
}

/// An agent's `Local` link competes with the shared ones by the same rule, in its own reads
/// only; a property declared `local` takes the `Local` links alone.
#[tokio::test]
async fn an_agents_local_value_is_current_for_that_agent_only() {
    let store = SparqlStore::new(None).unwrap();
    let mine = store.view_for(&author().did);
    for link in [
        link(
            "ns://s/1",
            KIND,
            "ns://task",
            "2026-01-01T00:00:00.000Z",
            LinkStatus::Shared,
        ),
        link(
            "ns://s/1",
            TITLE,
            "literal:string:theirs",
            "2026-01-01T00:00:01.000Z",
            LinkStatus::Shared,
        ),
        link(
            "ns://s/1",
            TITLE,
            "literal:string:mine",
            "2026-01-01T00:00:02.000Z",
            LinkStatus::Local,
        ),
        link(
            "ns://s/1",
            DRAFT,
            "literal:string:wip",
            "2026-01-01T00:00:03.000Z",
            LinkStatus::Local,
        ),
    ] {
        mine.add_link(&link).unwrap();
    }
    let one = |value: &str| vec![("ns://s/1".to_string(), Some(value.to_string()))];
    assert_eq!(values(&mine, "title").await, one("mine"));
    assert_eq!(values(&mine, "draft").await, one("wip"));
    let shared = store.shared_only();
    assert_eq!(values(&shared, "title").await, one("theirs"));
    assert_eq!(
        values(&shared, "draft").await,
        vec![("ns://s/1".to_string(), None)],
        "a local property has no shared value"
    );
}
