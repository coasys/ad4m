//! A `Local` link is the storing agent's alone: two agents that own one perspective on one executor
//! see the shared links in common, and each sees its own `Local` links besides.
//!
//! Every read path is asked as both agents: a model query, `querySparql`, `queryLinks`, the
//! snapshot, the link events and the MCP read tools. A class whose instance has properties from
//! both a `Shared` and a `Local` link classifies for its author and not for the other agent.
//! (Live queries are in `perspective_instance_subscription_tests`, which can drive the
//! re-check the background loop runs.)

use serde_json::{json, Value};

use super::multi_user::{Executor, User};
use super::support::{registered_perspective, Registered};
use crate::agent::capabilities::ListenerReach;
use crate::agent::signatures::TestSigner;
use crate::events::{Audience, Event, Topic};
use crate::mcp::server::McpContext;
use crate::mcp::tools::Ad4mMcpHandler;
use crate::pubsub::get_global_pubsub;
use crate::types::{Link, LinkExpression};

/// A Memo: flagged by `rdf:type`, with a `title` and a `note`, each optional.
pub(crate) const MEMO_SHACL: &str = r#"{
  "target_class": "ns://Memo",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"ns://Memo"}
  ],
  "properties": [
    {"path":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","name":"kind","has_value":"ns://Memo","min_count":1,"max_count":1},
    {"path":"ns://memo_title","name":"title","datatype":"xsd:string","min_count":0,"max_count":1},
    {"path":"ns://memo_note","name":"note","datatype":"xsd:string","min_count":0,"max_count":1}
  ]
}"#;

const RDF_TYPE: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type";
const NOTE: &str = "alice-secret-note";

/// Two owners of one perspective, with the links of the scenario written by the first:
///
/// | link                            | status | what it makes of its subject                 |
/// |---------------------------------|--------|----------------------------------------------|
/// | `memo/1 rdf:type Memo`          | Shared | a Memo for both                              |
/// | `memo/1 memo_title "shared"`    | Shared | its title                                    |
/// | `memo/1 memo_note NOTE`         | Local  | its note, which only Alice reads             |
/// | `memo/2 rdf:type Memo`          | Local  | a Memo for Alice only                        |
/// | `memo/2 memo_title "second"`    | Shared | the title of a subject Bob sees no class of  |
struct Scenario {
    ex: Executor,
    alice: User,
    bob: User,
    uuid: String,
    _registered: Registered,
}

impl Scenario {
    async fn write() -> (Self, Vec<Value>) {
        let ex = Executor::start().await;
        // The perspective's setup resets the agent and the user table: sign the users up after.
        let registered = registered_perspective(&[("Memo", MEMO_SHACL)]).await;
        let alice = ex.user("alice");
        let bob = ex.user("bob");
        let uuid = registered.0.clone();
        crate::perspectives::get_perspective(&uuid)
            .expect("registered perspective")
            .persisted
            .update(|h| h.owners = Some(vec![alice.did.clone(), bob.did.clone()]))
            .await;
        let scenario = Scenario {
            ex,
            alice,
            bob,
            uuid,
            _registered: registered,
        };

        // Events of the writes below, seen by the one subscription of the test.
        let mut events = get_global_pubsub().await.subscribe_events();
        let writes: [(&str, &str, &str, &str); 5] = [
            ("ns://memo/1", RDF_TYPE, "ns://Memo", "shared"),
            (
                "ns://memo/1",
                "ns://memo_title",
                "literal://string:shared",
                "shared",
            ),
            (
                "ns://memo/1",
                "ns://memo_note",
                &format!("literal://string:{NOTE}"),
                "local",
            ),
            ("ns://memo/2", RDF_TYPE, "ns://Memo", "local"),
            (
                "ns://memo/2",
                "ns://memo_title",
                "literal://string:second",
                "shared",
            ),
        ];
        for (source, predicate, target, status) in writes {
            scenario
                .ex
                .call(
                    "perspective.addLink",
                    json!({
                        "uuid": scenario.uuid,
                        "link": { "source": source, "predicate": predicate, "target": target },
                        "status": status,
                    }),
                    &scenario.alice.session,
                )
                .await
                .unwrap_or_else(|e| {
                    panic!("addLink {source} {predicate}: {} {}", e.code, e.message)
                });
        }

        // The link events: one per link, each to its audience.
        let mut added = Vec::new();
        tokio::time::timeout(std::time::Duration::from_secs(10), async {
            while added.len() < writes.len() {
                let event = match events.recv().await {
                    Ok(event) => event,
                    Err(tokio::sync::broadcast::error::RecvError::Lagged(_)) => continue,
                    Err(e) => panic!("pubsub receiver closed: {e}"),
                };
                if event.topic == Topic::LinkAdded
                    && event.payload["perspectiveUuid"] == json!(scenario.uuid)
                {
                    added.push(json!({
                        "payload": event.payload.clone(),
                        "audience": match &event.audience {
                            Audience::Dids(dids) => json!(dids),
                            other => json!(format!("{other:?}")),
                        },
                    }));
                }
            }
        })
        .await
        .unwrap_or_else(|_| panic!("five link-added events expected, got {}", added.len()));
        (scenario, added)
    }

    async fn call(&self, user: &User, op: &str, mut params: Value) -> Value {
        params["uuid"] = json!(self.uuid);
        self.ex
            .call(op, params, &user.session)
            .await
            .unwrap_or_else(|e| panic!("{op}: {} {}", e.code, e.message))
    }

    fn mcp(&self, user: &User) -> Ad4mMcpHandler {
        Ad4mMcpHandler::new(
            McpContext::new(Some("test-admin".into()), ListenerReach::Network, false)
                .with_token(&user.token),
        )
    }
}

fn contains(value: &impl ToString, needle: &str) -> bool {
    value.to_string().contains(needle)
}

#[tokio::test(flavor = "multi_thread")]
async fn a_local_link_is_its_authors_in_every_read_path() {
    let (s, events) = Scenario::write().await;

    // Model query: a class whose instance has a Shared type and title and a Local note.
    let query = |user: &User| {
        let user = user.session.clone();
        let uuid = s.uuid.clone();
        let ex = &s.ex;
        async move {
            let raw = ex
                .call(
                    "perspective.modelQuery",
                    json!({ "uuid": uuid, "class_name": "Memo", "query_json": "{}" }),
                    &user,
                )
                .await
                .unwrap_or_else(|e| panic!("modelQuery: {} {}", e.code, e.message));
            serde_json::from_str::<Value>(raw.as_str().expect("result string"))
                .expect("result JSON")
        }
    };
    let alice_memos = query(&s.alice).await;
    let bob_memos = query(&s.bob).await;
    assert_eq!(
        alice_memos["instances"].as_array().map(Vec::len),
        Some(2),
        "Alice's Memos: memo/1 (Shared type) and memo/2 (Local type): {alice_memos}"
    );
    assert!(
        contains(&alice_memos, NOTE),
        "Alice reads her note: {alice_memos}"
    );
    assert!(contains(&alice_memos, "ns://memo/2"), "{alice_memos}");
    assert_eq!(
        bob_memos["instances"].as_array().map(Vec::len),
        Some(1),
        "Bob's Memos: memo/1 only: {bob_memos}"
    );
    assert!(contains(&bob_memos, "ns://memo/1"), "{bob_memos}");
    assert!(
        !contains(&bob_memos, NOTE),
        "Bob never reads the note: {bob_memos}"
    );
    assert!(!contains(&bob_memos, "ns://memo/2"), "{bob_memos}");

    // querySparql, over the links and over the derived type graph.
    let sparql = |user: User, query: &'static str| {
        let s = &s;
        async move {
            s.call(&user, "perspective.querySparql", json!({ "query": query }))
                .await
        }
    };
    let note = "SELECT ?o WHERE { <ns://memo/1> <ns://memo_note> ?o }";
    assert!(contains(&sparql(clone(&s.alice), note).await, NOTE));
    assert!(!contains(&sparql(clone(&s.bob), note).await, NOTE));
    let classified = "SELECT ?s WHERE { GRAPH <ad4m://derived/all> { ?s a <ns://Memo> } }";
    assert!(contains(
        &sparql(clone(&s.alice), classified).await,
        "ns://memo/2"
    ));
    assert!(!contains(
        &sparql(clone(&s.bob), classified).await,
        "ns://memo/2"
    ));

    // queryLinks.
    for (user, expected, sees_note) in [(&s.alice, 3, true), (&s.bob, 2, false)] {
        let links = s
            .call(
                user,
                "perspective.queryLinks",
                json!({ "source": "ns://memo/1" }),
            )
            .await;
        assert_eq!(links.as_array().map(Vec::len), Some(expected), "{links}");
        assert_eq!(contains(&links, NOTE), sees_note, "{links}");
    }

    // snapshot.
    let alice_snapshot = s.call(&s.alice, "perspective.snapshot", json!({})).await;
    let bob_snapshot = s.call(&s.bob, "perspective.snapshot", json!({})).await;
    assert!(contains(&alice_snapshot, NOTE), "{alice_snapshot}");
    assert!(!contains(&bob_snapshot, NOTE), "{bob_snapshot}");
    // The perspective holds the class's own links besides the scenario's: Alice's snapshot
    // has the two Local links more than Bob's.
    let alice_links = alice_snapshot["links"].as_array().map(Vec::len).unwrap();
    let bob_links = bob_snapshot["links"].as_array().map(Vec::len).unwrap();
    assert_eq!(alice_links, bob_links + 2, "{alice_snapshot}");

    // Link events: a Local link goes to its author alone, a Shared one to both owners.
    for event in &events {
        let local = contains(&event["payload"]["link"]["status"], "LOCAL");
        let audience: Vec<String> = serde_json::from_value(event["audience"].clone())
            .unwrap_or_else(|_| panic!("a list of DIDs: {event}"));
        if local {
            assert_eq!(audience, vec![s.alice.did.clone()], "{event}");
        } else {
            assert!(
                audience.contains(&s.alice.did) && audience.contains(&s.bob.did),
                "{event}"
            );
        }
    }
    assert_eq!(
        events
            .iter()
            .filter(|e| contains(&e["payload"]["link"]["status"], "LOCAL"))
            .count(),
        2,
        "the two Local writes"
    );

    // MCP read tools.
    for (user, expected, sees_note) in [(&s.alice, 3, true), (&s.bob, 2, false)] {
        let links = s
            .mcp(user)
            .call_tool_by_name(
                "query_links",
                json!({ "perspective_id": s.uuid, "source": "ns://memo/1" }),
            )
            .await
            .expect("query_links dispatched");
        assert_eq!(contains(&links, NOTE), sees_note, "{links}");
        assert!(links.matches("ns://memo/1").count() >= expected, "{links}");

        let instances = s
            .mcp(user)
            .call_tool_by_name(
                "instance_query",
                json!({ "perspective_id": s.uuid, "class_name": "Memo" }),
            )
            .await
            .expect("instance_query dispatched");
        assert_eq!(contains(&instances, NOTE), sees_note, "{instances}");
        assert_eq!(
            contains(&instances, "ns://memo/2"),
            sees_note,
            "{instances}"
        );
    }
}

/// A `Local` link that another key signed belongs to the agent that stores it: the storing
/// agent hears its events, reads it, updates it and removes it, and nobody else sees it.
#[tokio::test(flavor = "multi_thread")]
async fn a_local_link_signed_elsewhere_is_the_storing_agents() {
    let (s, _) = Scenario::write().await;
    let signer = TestSigner::generate();
    let signed = signer.sign(
        Link {
            source: "ns://memo/3".into(),
            predicate: Some("ns://memo_note".into()),
            target: "literal://string:signed-elsewhere".into(),
        }
        .normalize(),
    );
    let link = serde_json::to_value(LinkExpression {
        author: signed.author,
        timestamp: signed.timestamp,
        data: signed.data,
        proof: signed.proof,
        status: None,
    })
    .unwrap();
    let of_memo = json!({ "source": "ns://memo/3" });
    let targets = |links: &Value| -> Vec<String> {
        links
            .as_array()
            .expect("a list of links")
            .iter()
            .map(|l| l["data"]["target"].as_str().unwrap().to_string())
            .collect()
    };

    let mut events = get_global_pubsub().await.subscribe_events();
    s.call(
        &s.alice,
        "perspective.addLinkExpression",
        json!({ "link": link, "status": "local" }),
    )
    .await;
    assert_eq!(
        next_audience(&mut events, Topic::LinkAdded, &s.uuid).await,
        vec![s.alice.did.clone()]
    );
    let alices = s
        .call(&s.alice, "perspective.queryLinks", of_memo.clone())
        .await;
    assert_eq!(targets(&alices), ["literal://string:signed-elsewhere"]);
    let bobs = s
        .call(&s.bob, "perspective.queryLinks", of_memo.clone())
        .await;
    assert!(targets(&bobs).is_empty(), "{bobs}");

    s.call(
        &s.alice,
        "perspective.updateLink",
        json!({
            "oldLink": alices[0],
            "newLink": {
                "source": "ns://memo/3",
                "predicate": "ns://memo_note",
                "target": "literal://string:replacement",
            },
        }),
    )
    .await;
    assert_eq!(
        next_audience(&mut events, Topic::LinkUpdated, &s.uuid).await,
        vec![s.alice.did.clone()]
    );
    let alices = s
        .call(&s.alice, "perspective.queryLinks", of_memo.clone())
        .await;
    assert_eq!(targets(&alices), ["literal://string:replacement"]);

    // Remove a link another key signed: store it again, then take it out.
    s.call(
        &s.alice,
        "perspective.addLinkExpression",
        json!({ "link": link, "status": "local" }),
    )
    .await;
    s.call(&s.alice, "perspective.removeLink", json!({ "link": link }))
        .await;
    assert_eq!(
        next_audience(&mut events, Topic::LinkRemoved, &s.uuid).await,
        vec![s.alice.did.clone()]
    );
    let alices = s.call(&s.alice, "perspective.queryLinks", of_memo).await;
    assert_eq!(targets(&alices), ["literal://string:replacement"]);
}

/// The audience of the next `topic` event of the perspective `uuid`.
async fn next_audience(
    events: &mut tokio::sync::broadcast::Receiver<std::sync::Arc<Event>>,
    topic: Topic,
    uuid: &str,
) -> Vec<String> {
    tokio::time::timeout(std::time::Duration::from_secs(10), async {
        loop {
            let event = match events.recv().await {
                Ok(event) => event,
                Err(tokio::sync::broadcast::error::RecvError::Lagged(_)) => continue,
                Err(e) => panic!("pubsub receiver closed: {e}"),
            };
            if event.topic == topic && event.payload["perspectiveUuid"] == json!(uuid) {
                match &event.audience {
                    Audience::Dids(dids) => return dids.clone(),
                    other => panic!("a list of DIDs: {other:?}"),
                }
            }
        }
    })
    .await
    .unwrap_or_else(|_| panic!("no {topic:?} event"))
}

fn clone(user: &User) -> User {
    User {
        email: user.email.clone(),
        did: user.did.clone(),
        session: user.session.clone(),
        token: user.token.clone(),
    }
}
