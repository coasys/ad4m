//! One request to a service, and the guards a service puts before its handler.
//!
//! The wire is HTTP with a JSON body. The id, the deadline and the key travel in headers, so a
//! service that ignores them (the node agent's control socket) still takes the same body.
//!
//! The caller's side: [`ServiceClient::call`] sends once; [`ServiceClient::call_retrying`]
//! sends again, with a [`Backoff`], while the service is unreachable or overfull and the
//! deadline has not passed. The server's side: [`Admission`] refuses a request when too many
//! are in flight ([`CallError::Overloaded`]); [`Idempotent`] runs the requests that share a
//! key once.

use super::backoff::Backoff;
use axum::http::{HeaderMap, StatusCode};
use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use std::collections::{HashMap, VecDeque};
use std::future::Future;
use std::sync::atomic::{AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};
use tokio::sync::OnceCell;

pub const HEADER_REQUEST_ID: &str = "x-request-id";
pub const HEADER_DEADLINE_MS: &str = "x-deadline-ms";
pub const HEADER_IDEMPOTENCY_KEY: &str = "idempotency-key";

/// A request to a service: the body, with how it is told apart and how long the caller waits.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Call<T> {
    /// Unique per caller process; a service logs it.
    pub request_id: u64,
    /// How long the caller waits for the reply, in total.
    pub deadline_ms: u32,
    /// Requests with the same key are one request: the service runs it once.
    pub idempotency_key: Option<String>,
    pub body: T,
}

static NEXT_REQUEST_ID: AtomicU64 = AtomicU64::new(1);

impl<T> Call<T> {
    pub fn new(body: T, deadline_ms: u32) -> Call<T> {
        Call {
            request_id: NEXT_REQUEST_ID.fetch_add(1, Ordering::Relaxed),
            deadline_ms,
            idempotency_key: None,
            body,
        }
    }

    pub fn with_key(mut self, key: impl Into<String>) -> Call<T> {
        self.idempotency_key = Some(key.into());
        self
    }

    /// The call a service received: its body and the headers the caller set.
    pub fn received(headers: &HeaderMap, body: T) -> Call<T> {
        let text = |name: &str| headers.get(name).and_then(|v| v.to_str().ok());
        Call {
            request_id: text(HEADER_REQUEST_ID)
                .and_then(|v| v.parse().ok())
                .unwrap_or(0),
            deadline_ms: text(HEADER_DEADLINE_MS)
                .and_then(|v| v.parse().ok())
                .unwrap_or(0),
            idempotency_key: text(HEADER_IDEMPOTENCY_KEY).map(str::to_string),
            body,
        }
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
    /// The service has too many requests in flight; ask again later.
    #[error("the service is overloaded")]
    Overloaded,
    /// The service failed, or the connection broke after the request was sent.
    #[error("failed: {0}")]
    Failed(String),
}

impl CallError {
    /// The HTTP status a service answers with.
    pub fn status(&self) -> StatusCode {
        match self {
            CallError::Overloaded => StatusCode::TOO_MANY_REQUESTS,
            CallError::Refused(_) => StatusCode::FORBIDDEN,
            CallError::Unreachable | CallError::Timeout | CallError::Failed(_) => {
                StatusCode::INTERNAL_SERVER_ERROR
            }
        }
    }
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
        let mut request = self
            .http
            .post(format!("{}{path}", self.base))
            .bearer_auth(&self.token)
            .header(HEADER_REQUEST_ID, call.request_id)
            .header(
                HEADER_DEADLINE_MS,
                wait.as_millis().min(u128::from(u32::MAX)) as u32,
            )
            .timeout(wait)
            .json(&call.body);
        if let Some(key) = &call.idempotency_key {
            request = request.header(HEADER_IDEMPOTENCY_KEY, key);
        }
        let response = request.send().await.map_err(transport_error)?;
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
        Err(if status.as_u16() == 429 {
            CallError::Overloaded
        } else if status.is_client_error() {
            CallError::Refused(message)
        } else {
            CallError::Failed(message)
        })
    }

    /// Sends `call` until it has an answer or the deadline (of the whole) passes. It sends
    /// again after [`CallError::Unreachable`] and [`CallError::Overloaded`], pausing as
    /// `backoff` says; a call with an idempotency key also after [`CallError::Timeout`] and
    /// [`CallError::Failed`], because a second run of it does no harm. Any other error ends it.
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
            let again = match &error {
                CallError::Unreachable | CallError::Overloaded => true,
                CallError::Timeout | CallError::Failed(_) => call.idempotency_key.is_some(),
                CallError::Refused(_) => false,
            };
            failures += 1;
            let pause = backoff.delay(failures);
            if !again || Instant::now() + pause >= end {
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

/// Counts the requests in flight and refuses past a limit.
#[derive(Clone)]
pub struct Admission {
    limit: usize,
    in_flight: Arc<AtomicUsize>,
}

/// One admitted request; it leaves when this drops.
pub struct Permit {
    in_flight: Arc<AtomicUsize>,
}

impl Drop for Permit {
    fn drop(&mut self) {
        self.in_flight.fetch_sub(1, Ordering::AcqRel);
    }
}

impl Admission {
    pub fn new(limit: usize) -> Admission {
        Admission {
            limit,
            in_flight: Arc::new(AtomicUsize::new(0)),
        }
    }

    pub fn enter(&self) -> Result<Permit, CallError> {
        let before = self.in_flight.fetch_add(1, Ordering::AcqRel);
        if before >= self.limit {
            self.in_flight.fetch_sub(1, Ordering::AcqRel);
            return Err(CallError::Overloaded);
        }
        Ok(Permit {
            in_flight: self.in_flight.clone(),
        })
    }
}

/// Runs the requests that share an idempotency key once. A duplicate that arrives while the
/// first runs waits for it; one that arrives later gets the same answer. The last `keep` keys
/// are remembered. An answer that is an error is not remembered: asking again runs it again.
pub struct Idempotent<R> {
    keep: usize,
    seen: Mutex<Seen<R>>,
}

struct Seen<R> {
    cells: HashMap<String, Arc<OnceCell<R>>>,
    order: VecDeque<String>,
}

impl<R: Clone> Idempotent<R> {
    pub fn new(keep: usize) -> Idempotent<R> {
        Idempotent {
            keep,
            seen: Mutex::new(Seen {
                cells: HashMap::new(),
                order: VecDeque::new(),
            }),
        }
    }

    /// Runs `run` unless a request with `key` ran. `run` answers `Ok` for an answer to
    /// remember and `Err` for one to give but not remember. No key: it just runs.
    pub async fn run<F, Fut>(&self, key: Option<&str>, run: F) -> R
    where
        F: FnOnce() -> Fut,
        Fut: Future<Output = Result<R, R>>,
    {
        let Some(key) = key else {
            return run().await.unwrap_or_else(|e| e);
        };
        let cell = {
            let mut seen = self.seen.lock().unwrap();
            match seen.cells.get(key) {
                Some(cell) => cell.clone(),
                None => {
                    let cell = Arc::new(OnceCell::new());
                    seen.cells.insert(key.to_string(), cell.clone());
                    seen.order.push_back(key.to_string());
                    while seen.order.len() > self.keep {
                        if let Some(old) = seen.order.pop_front() {
                            seen.cells.remove(&old);
                        }
                    }
                    cell
                }
            }
        };
        let mut not_remembered = None;
        let answer = cell
            .get_or_try_init(|| async {
                run().await.map_err(|e| {
                    not_remembered = Some(e);
                })
            })
            .await
            .cloned();
        match answer {
            Ok(answer) => answer,
            // This request ran and its answer is an error: the next one with the key runs again.
            Err(()) => not_remembered.expect("the failed run left its answer"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use axum::extract::State;
    use axum::routing::post;
    use axum::{Json, Router};
    use std::net::SocketAddr;
    use tokio::net::TcpListener;
    use tokio::task::JoinHandle;

    /// A real service on a loopback socket: it counts the requests it runs per key, answers
    /// `{"n": <runs so far>}`, and holds each request `hold` before it answers.
    #[derive(Clone)]
    struct Counting {
        runs: Arc<AtomicUsize>,
        idem: Arc<Idempotent<serde_json::Value>>,
        admission: Admission,
        hold: Duration,
    }

    async fn handle(
        State(s): State<Counting>,
        headers: HeaderMap,
        Json(body): Json<serde_json::Value>,
    ) -> Result<Json<serde_json::Value>, (StatusCode, Json<serde_json::Value>)> {
        let call = Call::received(&headers, body);
        let _permit = s.admission.enter().map_err(|e| {
            (
                e.status(),
                Json(serde_json::json!({"kind": "overloaded", "message": e.to_string()})),
            )
        })?;
        let key = call.idempotency_key.clone();
        let runs = s.runs.clone();
        let hold = s.hold;
        let answer = s
            .idem
            .run(key.as_deref(), || async move {
                tokio::time::sleep(hold).await;
                let n = runs.fetch_add(1, Ordering::SeqCst) + 1;
                Ok(serde_json::json!({ "n": n, "echo": call.body }))
            })
            .await;
        Ok(Json(answer))
    }

    async fn serve_on(
        addr: SocketAddr,
        hold: Duration,
        limit: usize,
    ) -> (SocketAddr, Counting, JoinHandle<()>) {
        let state = Counting {
            runs: Arc::new(AtomicUsize::new(0)),
            idem: Arc::new(Idempotent::new(16)),
            admission: Admission::new(limit),
            hold,
        };
        let listener = TcpListener::bind(addr).await.unwrap();
        let bound = listener.local_addr().unwrap();
        let router = Router::new()
            .route("/x", post(handle))
            .with_state(state.clone());
        let task = tokio::spawn(async move {
            let _ = axum::serve(listener, router).await;
        });
        (bound, state, task)
    }

    fn url(addr: SocketAddr) -> String {
        format!("http://{addr}")
    }

    #[tokio::test]
    async fn a_duplicate_key_runs_once() {
        let (addr, state, _task) = serve_on(
            "127.0.0.1:0".parse().unwrap(),
            Duration::from_millis(150),
            16,
        )
        .await;
        let client = ServiceClient::new(&url(addr), "t");
        // Five calls with one key at once, then one more after: one run, one answer.
        let calls: Vec<_> = (0..5)
            .map(|_| {
                let client = client.clone();
                tokio::spawn(async move {
                    let call = Call::new(serde_json::json!("same"), 5_000).with_key("k1");
                    client.call::<_, serde_json::Value>("/x", &call).await
                })
            })
            .collect();
        for call in calls {
            assert_eq!(call.await.unwrap().unwrap()["n"], 1);
        }
        let later = Call::new(serde_json::json!("same"), 5_000).with_key("k1");
        assert_eq!(
            client
                .call::<_, serde_json::Value>("/x", &later)
                .await
                .unwrap()["n"],
            1
        );
        // Another key, and a call with no key, run again.
        let other = Call::new(serde_json::json!("same"), 5_000).with_key("k2");
        assert_eq!(
            client
                .call::<_, serde_json::Value>("/x", &other)
                .await
                .unwrap()["n"],
            2
        );
        let none = Call::new(serde_json::json!("same"), 5_000);
        assert_eq!(
            client
                .call::<_, serde_json::Value>("/x", &none)
                .await
                .unwrap()["n"],
            3
        );
        assert_eq!(state.runs.load(Ordering::SeqCst), 3);
    }

    #[tokio::test]
    async fn an_answer_that_is_an_error_is_not_remembered() {
        let idem: Idempotent<&'static str> = Idempotent::new(4);
        let runs = AtomicUsize::new(0);
        for expected in ["no", "no"] {
            let answer = idem
                .run(Some("k"), || async {
                    runs.fetch_add(1, Ordering::SeqCst);
                    Err("no")
                })
                .await;
            assert_eq!(answer, expected);
        }
        assert_eq!(runs.load(Ordering::SeqCst), 2, "an error runs again");
        let answer = idem.run(Some("k"), || async { Ok("yes") }).await;
        assert_eq!(answer, "yes");
        let answer = idem.run(Some("k"), || async { Ok("again") }).await;
        assert_eq!(answer, "yes", "a good answer is remembered");
    }

    #[tokio::test]
    async fn an_overfull_service_answers_overloaded() {
        let (addr, _state, _task) = serve_on(
            "127.0.0.1:0".parse().unwrap(),
            Duration::from_millis(400),
            2,
        )
        .await;
        let client = ServiceClient::new(&url(addr), "t");
        let calls: Vec<_> = (0..6)
            .map(|_| {
                let client = client.clone();
                tokio::spawn(async move {
                    let call = Call::new(serde_json::json!(1), 5_000);
                    client.call::<_, serde_json::Value>("/x", &call).await
                })
            })
            .collect();
        let mut ok = 0;
        let mut overloaded = 0;
        for call in calls {
            match call.await.unwrap() {
                Ok(_) => ok += 1,
                Err(CallError::Overloaded) => overloaded += 1,
                Err(e) => panic!("unexpected {e}"),
            }
        }
        assert_eq!((ok, overloaded), (2, 4), "two in flight, four refused");
        // Once the queue drains, a call goes through again.
        let call = Call::new(serde_json::json!(1), 5_000);
        client
            .call::<_, serde_json::Value>("/x", &call)
            .await
            .unwrap();
    }

    #[tokio::test]
    async fn a_caller_reconnects_with_backoff_after_the_socket_dropped() {
        let (addr, _state, task) =
            serve_on("127.0.0.1:0".parse().unwrap(), Duration::ZERO, 16).await;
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
            serve_on(addr, Duration::ZERO, 16).await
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
    async fn a_slow_service_is_a_timeout() {
        let (addr, _state, _task) =
            serve_on("127.0.0.1:0".parse().unwrap(), Duration::from_secs(3), 16).await;
        let client = ServiceClient::new(&url(addr), "t");
        let call = Call::new(serde_json::json!(1), 200);
        let error = client
            .call::<_, serde_json::Value>("/x", &call)
            .await
            .unwrap_err();
        assert_eq!(error, CallError::Timeout);
    }
}
