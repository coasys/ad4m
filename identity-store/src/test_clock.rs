//! A clock that tests move forward while the store runs (feature `test-clock`).
//!
//! The clock reads the system clock plus an offset. The offset starts at `--clock-offset <s>`
//! and grows with `POST /v1/test/clock` (`{"seconds": N}`); `GET /v1/test/clock` answers the
//! store's `now` and the offset. The offset only grows, and it lives in memory: a restarted
//! store starts again at the `--clock-offset` it is given.
//!
//! A default build has neither this module, the option nor the routes.

use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Arc;

use axum::extract::State;
use axum::routing::get;
use axum::{Json, Router};
use serde::Deserialize;
use serde_json::{json, Value};

use crate::{system_clock, Clock};

/// The system clock plus a shared offset in seconds.
#[derive(Clone)]
pub struct TestClock {
    offset_s: Arc<AtomicU64>,
    base: Clock,
}

#[derive(Deserialize)]
struct Advance {
    seconds: u64,
}

impl TestClock {
    pub fn new(offset_s: u64) -> Self {
        TestClock {
            offset_s: Arc::new(AtomicU64::new(offset_s)),
            base: system_clock(),
        }
    }

    pub fn now(&self) -> u64 {
        (self.base)().saturating_add(self.offset_s.load(Ordering::SeqCst))
    }

    /// The clock the `Store` takes.
    pub fn clock(&self) -> Clock {
        let this = self.clone();
        Arc::new(move || this.now())
    }

    /// The routes that read and advance the clock. Merge them into the store's router.
    pub fn router(&self) -> Router {
        Router::new()
            .route("/v1/test/clock", get(read).post(advance))
            .with_state(self.clone())
    }

    fn report(&self) -> Value {
        json!({ "now": self.now(), "offsetS": self.offset_s.load(Ordering::SeqCst) })
    }
}

async fn read(State(clock): State<TestClock>) -> Json<Value> {
    Json(clock.report())
}

async fn advance(State(clock): State<TestClock>, Json(by): Json<Advance>) -> Json<Value> {
    clock.offset_s.fetch_add(by.seconds, Ordering::SeqCst);
    Json(clock.report())
}

/// The seconds after `--clock-offset` in the arguments of `serve` (0 when absent).
pub fn offset_of(args: &[String]) -> Result<u64, String> {
    match args {
        [] => Ok(0),
        [flag, seconds] if flag == "--clock-offset" => seconds
            .parse()
            .map_err(|_| format!("--clock-offset {seconds} is not a whole number of seconds")),
        _ => Err("the only option of serve is --clock-offset <seconds>".into()),
    }
}
