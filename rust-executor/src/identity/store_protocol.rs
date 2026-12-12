//! Whether the configured identity store is new enough for this build.
//!
//! A store answers `GET /v1/health` with `protocol`, the number of the interface it serves
//! ([`ad4m_ldk::identity::STORE_PROTOCOL`] is the one this build needs). A store older than the
//! number says a lower one, or none (`0`): it lacks routes this build calls and answers them with
//! an empty 404, which a flow would show as an odd error mid-way. `identity.status` reports
//! `outdated` instead, so the app says so before a flow starts.
//!
//! A current answer is kept for the run of the executor. No answer, or an outdated one, is asked
//! again after [`RETRY_AFTER`], so a store updated under the same URL is seen without a restart.

use std::collections::HashMap;
use std::sync::{Mutex, OnceLock};
use std::time::{Duration, Instant};

use ad4m_ldk::identity::STORE_PROTOCOL;

const PROBE_TIMEOUT: Duration = Duration::from_secs(3);
/// How long a probe that got no answer, or an outdated one, is not repeated.
const RETRY_AFTER: Duration = Duration::from_secs(30);

type Seen = Mutex<HashMap<String, (Instant, Option<u32>)>>;

fn seen() -> &'static Seen {
    static SEEN: OnceLock<Seen> = OnceLock::new();
    SEEN.get_or_init(Default::default)
}

/// The protocol number of the store at `base`: `Some(0)` for a store that answers without one
/// (or has no `/v1/health`), `None` when it did not answer.
pub async fn protocol_of(base: &str) -> Option<u32> {
    let base = base.trim_end_matches('/');
    if let Some((at, answer)) = seen().lock().unwrap().get(base).copied() {
        let current = answer.is_some() && !outdated(answer);
        if current || at.elapsed() < RETRY_AFTER {
            return answer;
        }
    }
    let answer = fetch(base).await;
    seen()
        .lock()
        .unwrap()
        .insert(base.to_string(), (Instant::now(), answer));
    answer
}

async fn fetch(base: &str) -> Option<u32> {
    let client = reqwest::Client::builder()
        .timeout(PROBE_TIMEOUT)
        .redirect(reqwest::redirect::Policy::none())
        .build()
        .ok()?;
    let reply = match client.get(format!("{base}/v1/health")).send().await {
        Ok(reply) => reply,
        Err(e) => {
            log::warn!("identity: the store at {base} did not answer its health probe: {e}");
            return None;
        }
    };
    let status = reply.status();
    if status == reqwest::StatusCode::NOT_FOUND {
        return Some(0);
    }
    if !status.is_success() {
        log::warn!("identity: the store at {base} answered its health probe with {status}");
        return None;
    }
    let body: serde_json::Value = reply.json().await.unwrap_or_default();
    Some(
        body.get("protocol")
            .and_then(serde_json::Value::as_u64)
            .map_or(0, |n| u32::try_from(n).unwrap_or(u32::MAX)),
    )
}

/// Whether a store that served `protocol` is too old for this build.
pub fn outdated(protocol: Option<u32>) -> bool {
    protocol.is_some_and(|n| n < STORE_PROTOCOL)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::identity::src_fetch::test_host::{response, TestHost};

    async fn protocol_from(answer: &'static [u8], status: &'static str) -> Option<u32> {
        let host = TestHost::start(move |_| response(status, &[], answer)).await;
        protocol_of(&format!("http://127.0.0.1:{}", host.port)).await
    }

    #[tokio::test]
    async fn a_store_without_a_protocol_number_is_outdated() {
        // The health answer of a store older than the protocol number.
        let old = protocol_from(br#"{"ok":true}"#, "200 OK").await;
        assert_eq!(old, Some(0));
        assert!(outdated(old));
        // A store that has no health route either.
        let none = protocol_from(b"", "404 Not Found").await;
        assert!(outdated(none));
    }

    #[tokio::test]
    async fn a_store_at_this_protocol_is_current() {
        let body: &'static [u8] = Box::leak(
            format!(r#"{{"ok":true,"protocol":{STORE_PROTOCOL}}}"#)
                .into_bytes()
                .into(),
        );
        let now = protocol_from(body, "200 OK").await;
        assert_eq!(now, Some(STORE_PROTOCOL));
        assert!(!outdated(now));
    }

    #[tokio::test]
    async fn a_store_that_does_not_answer_is_not_called_outdated() {
        let unanswered = protocol_of("http://127.0.0.1:9").await;
        assert_eq!(unanswered, None);
        assert!(!outdated(unanswered));
        let failing = protocol_from(b"", "500 Internal Server Error").await;
        assert!(!outdated(failing));
    }
}
