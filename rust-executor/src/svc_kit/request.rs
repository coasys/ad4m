//! One request to a service.
//!
//! The wire is HTTP with a JSON body and a bearer token. The caller's side:
//! [`ServiceClient::call`] sends once; [`ServiceClient::call_retrying`] sends again, with a
//! [`Backoff`], while the service is unreachable and the deadline has not passed.
//!
//! A request that may have run (a timeout, a broken connection) is not sent again here. The
//! services make a repeat safe themselves: the node agent and the directory take a request at
//! the tenant's epoch and refuse one below it, and the directory changes a tenant's placement
//! only under that tenant's lock, so a second `activate` finds the tenant running.

use super::backoff::Backoff;
use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use std::time::{Duration, Instant};

/// A request to a service: the body, with how long the caller waits.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Call<T> {
    /// How long the caller waits for the reply, in total.
    pub deadline_ms: u32,
    pub body: T,
}

impl<T> Call<T> {
    pub fn new(body: T, deadline_ms: u32) -> Call<T> {
        Call { deadline_ms, body }
    }
}

/// Why a call did not get an answer.
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error, Serialize, Deserialize)]
pub enum CallError {
    /// Nothing listens, or the connection did not open.
    #[error("the service is unreachable")]
    Unreachable,
    /// No reply within the deadline. The service may still have done the request.
    #[error("no reply within the deadline")]
    Timeout,
    /// The service understood the request and says no (a stale epoch, an unknown tenant, a
    /// wrong token). Asking again the same way gets the same answer.
    #[error("refused: {0}")]
    Refused(String),
    /// The service failed, or the connection broke after the request was sent.
    #[error("failed: {0}")]
    Failed(String),
}

/// The client of one service: its base URL and bearer token.
#[derive(Clone)]
pub struct ServiceClient {
    base: String,
    token: String,
    http: reqwest::Client,
}

impl ServiceClient {
    pub fn new(base_url: &str, token: &str) -> ServiceClient {
        ServiceClient {
            base: base_url.trim_end_matches('/').to_string(),
            token: token.to_string(),
            http: reqwest::Client::new(),
        }
    }

    /// Sends `call` to `path` once and waits at most its deadline.
    pub async fn call<T: Serialize, R: DeserializeOwned>(
        &self,
        path: &str,
        call: &Call<T>,
    ) -> Result<R, CallError> {
        self.call_within(
            path,
            call,
            Duration::from_millis(u64::from(call.deadline_ms)),
        )
        .await
    }

    async fn call_within<T: Serialize, R: DeserializeOwned>(
        &self,
        path: &str,
        call: &Call<T>,
        wait: Duration,
    ) -> Result<R, CallError> {
        let response = self
            .http
            .post(format!("{}{path}", self.base))
            .bearer_auth(&self.token)
            .timeout(wait)
            .json(&call.body)
            .send()
            .await
            .map_err(transport_error)?;
        let status = response.status();
        if status.is_success() {
            return response.json().await.map_err(transport_error);
        }
        let text = response.text().await.unwrap_or_default();
        let message = match serde_json::from_str::<serde_json::Value>(&text) {
            Ok(v) => match (v["kind"].as_str(), v["message"].as_str()) {
                (Some(kind), Some(message)) => format!("{kind}: {message}"),
                _ => text,
            },
            Err(_) => text,
        };
        Err(if status.is_client_error() {
            CallError::Refused(message)
        } else {
            CallError::Failed(message)
        })
    }

    /// Sends `call` until it has an answer or the deadline (of the whole) passes. It sends
    /// again after [`CallError::Unreachable`], pausing as `backoff` says, because nothing ran.
    /// Any other error ends it.
    pub async fn call_retrying<T: Serialize, R: DeserializeOwned>(
        &self,
        path: &str,
        call: &Call<T>,
        backoff: &Backoff,
    ) -> Result<R, CallError> {
        let end = Instant::now() + Duration::from_millis(u64::from(call.deadline_ms));
        let mut failures = 0u32;
        loop {
            let left = end.saturating_duration_since(Instant::now());
            let error = match self.call_within(path, call, left).await {
                Ok(reply) => return Ok(reply),
                Err(e) => e,
            };
            failures += 1;
            let pause = backoff.delay(failures);
            if error != CallError::Unreachable || Instant::now() + pause >= end {
                return Err(error);
            }
            tokio::time::sleep(pause).await;
        }
    }
}

fn transport_error(e: reqwest::Error) -> CallError {
    if e.is_timeout() {
        CallError::Timeout
    } else if e.is_connect() {
        CallError::Unreachable
    } else {
        CallError::Failed(e.to_string())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use axum::extract::State;
    use axum::http::StatusCode;
    use axum::routing::post;
    use axum::{Json, Router};
    use std::net::SocketAddr;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::Arc;
    use tokio::net::TcpListener;
    use tokio::task::JoinHandle;

    /// A real service on a loopback socket: it answers `{"n": <runs so far>}` and holds each
    /// request `hold` before it answers.
    #[derive(Clone)]
    struct Counting {
        runs: Arc<AtomicUsize>,
        hold: Duration,
    }

    async fn handle(
        State(s): State<Counting>,
        Json(body): Json<serde_json::Value>,
    ) -> Json<serde_json::Value> {
        tokio::time::sleep(s.hold).await;
        let n = s.runs.fetch_add(1, Ordering::SeqCst) + 1;
        Json(serde_json::json!({ "n": n, "echo": body }))
    }

    async fn serve_on(addr: SocketAddr, hold: Duration) -> (SocketAddr, JoinHandle<()>) {
        let state = Counting {
            runs: Arc::new(AtomicUsize::new(0)),
            hold,
        };
        let listener = TcpListener::bind(addr).await.unwrap();
        let bound = listener.local_addr().unwrap();
        let router = Router::new().route("/x", post(handle)).with_state(state);
        let task = tokio::spawn(async move {
            let _ = axum::serve(listener, router).await;
        });
        (bound, task)
    }

    fn url(addr: SocketAddr) -> String {
        format!("http://{addr}")
    }

    #[tokio::test]
    async fn a_caller_reconnects_with_backoff_after_the_socket_dropped() {
        let (addr, task) = serve_on("127.0.0.1:0".parse().unwrap(), Duration::ZERO).await;
        let client = ServiceClient::new(&url(addr), "t");
        let call = Call::new(serde_json::json!("up"), 5_000);
        client
            .call::<_, serde_json::Value>("/x", &call)
            .await
            .unwrap();

        // The service dies: its listener and open connections go with the task.
        task.abort();
        let _ = task.await;
        let down = Call::new(serde_json::json!("down"), 300);
        let error = client
            .call::<_, serde_json::Value>("/x", &down)
            .await
            .unwrap_err();
        assert_eq!(error, CallError::Unreachable);

        // It comes back on the same port after 700 ms; a retrying call started while it was
        // down gets through, and it took several pauses, each at least as long as the one
        // before, to do so.
        let back = tokio::spawn(async move {
            tokio::time::sleep(Duration::from_millis(700)).await;
            serve_on(addr, Duration::ZERO).await
        });
        let backoff = Backoff {
            first_ms: 50,
            max_ms: 400,
            stable_run_ms: 1_000,
        };
        let started = Instant::now();
        let call = Call::new(serde_json::json!("retry"), 10_000);
        let reply: serde_json::Value = client.call_retrying("/x", &call, &backoff).await.unwrap();
        let waited = started.elapsed();
        assert_eq!(reply["echo"], "retry");
        assert!(
            waited >= Duration::from_millis(650),
            "it waited for the service: {waited:?}"
        );
        assert!(
            waited < Duration::from_millis(2_500),
            "it did not wait much past it: {waited:?}"
        );
        let _server = back.await.unwrap();
    }

    #[tokio::test]
    async fn a_refusal_is_not_retried() {
        let router = Router::new().route(
            "/x",
            post(|| async {
                (
                    StatusCode::CONFLICT,
                    Json(serde_json::json!({"kind": "staleEpoch", "message": "epoch 2 < 3"})),
                )
            }),
        );
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let addr = listener.local_addr().unwrap();
        tokio::spawn(async move {
            let _ = axum::serve(listener, router).await;
        });
        let client = ServiceClient::new(&url(addr), "t");
        let backoff = Backoff {
            first_ms: 50,
            max_ms: 400,
            stable_run_ms: 1_000,
        };
        let started = Instant::now();
        let call = Call::new(serde_json::json!(1), 5_000);
        let error = client
            .call_retrying::<_, serde_json::Value>("/x", &call, &backoff)
            .await
            .unwrap_err();
        assert_eq!(error, CallError::Refused("staleEpoch: epoch 2 < 3".into()));
        assert!(started.elapsed() < Duration::from_millis(500));
    }

    #[tokio::test]
    async fn a_slow_service_is_a_timeout_and_is_not_sent_again() {
        let (addr, _task) = serve_on("127.0.0.1:0".parse().unwrap(), Duration::from_secs(3)).await;
        let client = ServiceClient::new(&url(addr), "t");
        let call = Call::new(serde_json::json!(1), 200);
        let error = client
            .call::<_, serde_json::Value>("/x", &call)
            .await
            .unwrap_err();
        assert_eq!(error, CallError::Timeout);
        let started = Instant::now();
        let error = client
            .call_retrying::<_, serde_json::Value>(
                "/x",
                &call,
                &Backoff {
                    first_ms: 50,
                    max_ms: 400,
                    stable_run_ms: 1_000,
                },
            )
            .await
            .unwrap_err();
        assert_eq!(error, CallError::Timeout);
        assert!(started.elapsed() < Duration::from_millis(400));
    }
}
