//! A live query as a stream of whole results.
//! [`crate::subscription::LiveQuery`] keeps the result current; this module
//! opens it and hands each one out. SPARQL subscriptions are this stream, and
//! [`crate::model::ModelSubscription`] reads its results from one.

use std::sync::Arc;

use anyhow::Result;
use serde_json::Value;
use tokio::sync::broadcast;

use crate::subscription::{open_query, replace_query, LiveQuery, SharedQuery};
use crate::ws_rpc::WsRpcClient;

/// A live query: its result, then every later one. Ends when disposed.
///
/// A `SELECT` gives its rows, an `ASK` its answer, and a `CONSTRUCT` or
/// `DESCRIBE` the array of its triples, each term in the SPARQL 1.2 JSON
/// results form.
pub struct QuerySubscription {
    pub(crate) live: LiveQuery,
    query: SharedQuery,
    rx: broadcast::Receiver<Value>,
    initial: Option<Value>,
}

impl QuerySubscription {
    /// Subscribe `query`, the `sparql` or `model` field of
    /// `perspective.subscribe`.
    pub(crate) async fn open(
        ws: Arc<WsRpcClient>,
        uuid: &str,
        query: (&'static str, Value),
    ) -> Result<Self> {
        let query: SharedQuery = Arc::new(std::sync::Mutex::new(query));
        let open = open_query(ws.clone(), uuid.to_string(), query.clone());
        let live = LiveQuery::new(ws, uuid, open);
        // Attach the receiver before `start`: updates drained out of the open's
        // buffer emit on `results()` as start resolves, and a broadcast send
        // reaches only receivers that already exist.
        let rx = live.results();
        match live.start().await {
            Ok(initial) => Ok(Self {
                live,
                query,
                rx,
                initial: Some(initial),
            }),
            Err(e) => {
                // A failed open must not leave the installed watch, the
                // listener and the reconnect registration running.
                live.dispose().await;
                Err(e)
            }
        }
    }

    /// The next result, whole: the first one, then each change. `None` when
    /// the subscription ended (disposed or the socket closed for good).
    pub async fn next(&mut self) -> Option<Value> {
        if let Some(initial) = self.initial.take() {
            return Some(initial);
        }
        loop {
            match self.rx.recv().await {
                Ok(result) => return Some(result),
                // A later result holds everything a missed one did.
                Err(broadcast::error::RecvError::Lagged(_)) => continue,
                Err(broadcast::error::RecvError::Closed) => return None,
            }
        }
    }

    /// Watch `sparql` instead, on the same subscription: the executor sends
    /// only what differs from the current result.
    pub async fn replace(&self, sparql: &str) -> Result<()> {
        replace_query(&self.live, &self.query, ("sparql", sparql.into())).await
    }

    /// The current subscription id on the executor, if opened.
    pub async fn id(&self) -> Option<String> {
        self.live.id().await
    }

    /// End the subscription on the executor and stop the stream.
    pub async fn dispose(&self) {
        self.live.dispose().await;
    }
}
