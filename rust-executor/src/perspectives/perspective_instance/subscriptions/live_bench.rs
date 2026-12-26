//! Measurements of live queries over a large space. Run by hand:
//! `cargo test --lib -p ad4m-executor live_bench -- --ignored --nocapture`.

use std::sync::Arc;
use std::time::Instant;

use serde_json::{json, Value};
use tokio::sync::broadcast;

use super::model_tests::sdna;
use super::reruns;
use crate::agent::signatures::TestSigner;
use crate::agent::AgentContext;
use crate::events::{Event, Topic};
use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
use crate::perspectives::model_query::test_helpers::wire;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::perspectives::sparql_store::EvalStop;
use crate::pubsub::get_global_pubsub;
use crate::types::{Link, LinkExpression, LinkStatus};

const CHANNELS: usize = 20;
/// A message is its flag, its body and its place in a channel.
const LINKS: usize = 237_002;

fn links_of(channel: usize, message: usize) -> [Link; 3] {
    let id = format!("ns://m{channel}-{message}");
    let link = |source: &str, predicate: &str, target: &str| Link {
        source: source.into(),
        predicate: Some(predicate.into()),
        target: target.into(),
    };
    [
        link(&id, "ns://type", "ns://message"),
        link(
            &id,
            "ns://body",
            &format!("literal:string:message {message}"),
        ),
        link(&format!("ns://channel{channel}"), "ns://child", &id),
    ]
}

fn newest(channel: usize) -> Value {
    json!({
        "parent": { "id": format!("ns://channel{channel}"), "predicate": "ns://child" },
        "order": [["timestamp", "DESC"]],
        "limit": 20,
    })
}

fn update_bytes(
    rx: &mut broadcast::Receiver<Arc<Event>>,
    p: &PerspectiveInstance,
) -> Vec<(String, usize)> {
    let mut updates = Vec::new();
    loop {
        match rx.try_recv() {
            Ok(event)
                if event.topic == Topic::PerspectiveQuerySubscription
                    && event.payload["perspectiveUuid"] == p.uuid =>
            {
                let id = event.payload["subscriptionId"].as_str().unwrap_or_default();
                updates.push((id.to_string(), event.payload.to_string().len()));
            }
            Ok(_) | Err(broadcast::error::TryRecvError::Lagged(_)) => {}
            Err(_) => return updates,
        }
    }
}

/// Write one message into channel 0 and run what it woke.
async fn one_message(
    p: &mut PerspectiveInstance,
    rx: &mut broadcast::Receiver<Arc<Event>>,
    ids: &[String],
    message: usize,
    label: &str,
) {
    update_bytes(rx, p);
    let before: Vec<usize> = ids.iter().map(|id| reruns::count(id)).collect();
    for data in links_of(0, message) {
        p.add_link(data, LinkStatus::Shared, None, &AgentContext::main_agent())
            .await
            .expect("add_link");
    }
    let started = Instant::now();
    p.check_subscribed_queries().await;
    let took = started.elapsed();
    let woken = ids
        .iter()
        .zip(before)
        .filter(|(id, before)| reruns::count(id) > *before)
        .count();
    let sent = update_bytes(rx, p);
    println!(
        "{label}: {woken} of {} views woken, pass {took:?}, updates (bytes) {:?}",
        ids.len(),
        sent.iter().map(|(_, bytes)| bytes).collect::<Vec<_>>()
    );
}

#[tokio::test(flavor = "multi_thread")]
#[ignore = "bench"]
async fn twenty_live_views_of_a_large_space() {
    let message = sdna("Message", &[("body", "ns://body")], &[]);
    let (mut p, _, _) = setup_perspective_no_llm(&[("Message", &message)]).await;
    let signer = TestSigner::generate();
    let messages = LINKS.div_ceil(3);
    let started = Instant::now();
    for i in 0..messages {
        for data in links_of(i % CHANNELS, i / CHANNELS) {
            let mut signed = LinkExpression::from(signer.sign(data));
            signed.status = Some(LinkStatus::Shared);
            p.sparql_store.add_link(&signed).expect("store");
        }
    }
    println!("{} links loaded in {:?}", messages * 3, started.elapsed());

    let mut rx = get_global_pubsub().await.subscribe_events();
    let mut ids = Vec::new();
    for channel in 0..CHANNELS {
        let id = format!("bench-model-{channel}");
        let started = Instant::now();
        let first = p
            .model_subscribe_and_query(
                &EvalStop::none(),
                "Message".into(),
                wire(newest(channel).to_string()),
                id.clone(),
                "c".into(),
                None,
                None,
            )
            .await
            .expect("model subscribe");
        if channel == 0 {
            let result = first.result.expect("first result");
            println!(
                "model view, first reply: {:?}, {} bytes, {} instances",
                started.elapsed(),
                result.to_string().len(),
                result["instances"].as_array().map_or(0, Vec::len),
            );
        }
        ids.push(id);
    }
    for round in 0..3 {
        one_message(&mut p, &mut rx, &ids, messages + round, "model views").await;
    }
    for id in ids.drain(..) {
        p.dispose_query_subscription(&id, "c").await;
    }

    for channel in 0..CHANNELS {
        let id = format!("bench-graph-{channel}");
        let query = format!(
            "CONSTRUCT {{ ?m <ns://body> ?body }} WHERE {{ \
             <ns://channel{channel}> <ns://child> ?m . ?m <ns://body> ?body }}"
        );
        let started = Instant::now();
        let first = p
            .subscribe_and_query(&EvalStop::none(), query, id.clone(), "c".into(), None, None)
            .await
            .expect("subscribe");
        if channel == 0 {
            let result = first.result.expect("first part");
            println!(
                "graph view of a channel, first part: {:?}, {} bytes, {} triples, more: {}",
                started.elapsed(),
                result.to_string().len(),
                result.as_array().map_or(0, Vec::len),
                first.next.is_some(),
            );
        }
        ids.push(id);
    }
    for round in 3..6 {
        one_message(&mut p, &mut rx, &ids, messages + round, "graph views").await;
    }
    for id in ids.drain(..) {
        p.dispose_query_subscription(&id, "c").await;
    }

    let started = Instant::now();
    let first = p
        .subscribe_and_query(
            &EvalStop::none(),
            "CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o }".into(),
            "bench-copy".into(),
            "c".into(),
            None,
            None,
        )
        .await
        .expect("subscribe");
    let result = first.result.expect("first part");
    println!(
        "dataset copy, first part: {:?}, {} bytes, {} triples, more: {}",
        started.elapsed(),
        result.to_string().len(),
        result.as_array().map_or(0, Vec::len),
        first.next.is_some(),
    );
    let (mut triples, mut next) = (result.as_array().map_or(0, Vec::len), first.next);
    while let Some(offset) = next {
        let part = p
            .subscription_state("bench-copy", "c", Some(offset))
            .await
            .expect("part")
            .expect("subscribed");
        triples += part
            .result
            .as_ref()
            .and_then(Value::as_array)
            .map_or(0, Vec::len);
        next = part.next;
    }
    println!(
        "dataset copy, every part: {:?}, {triples} triples",
        started.elapsed()
    );
    ids.push("bench-copy".to_string());
    for round in 6..9 {
        one_message(&mut p, &mut rx, &ids, messages + round, "dataset copy").await;
    }
}
