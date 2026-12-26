use super::*;
use crate::node::platform::signature;
use axum::body::Bytes;
use axum::extract::State;
use axum::http::{HeaderMap, StatusCode};
use axum::routing::post;
use axum::Router;
use std::sync::Mutex;

const SECRET: &str = "abcdefghijklmnopqrstuvwxyz0123456789ABCD";
const TOKEN: &str = "service-token-for-the-fake-platform";
const DID: &str = "did:scid:coasys:1:abc";

#[test]
fn the_signature_is_the_one_the_platform_computes() {
    // The expected value comes from `openssl dgst -sha256 -hmac <secret>` over
    // "<timestamp>\nPOST\n<path>\n<body>".
    assert_eq!(
        signature(
            SECRET,
            "1700000000000",
            "post",
            "/v1/internal/tenant-state",
            r#"{"did":"did:scid:coasys:1:abc","state":"active"}"#
        ),
        "v1=a11e344211a801d7d7836e0ceb82a6466287fe9651dfa2e34fb89e85cff20eaf"
    );
}

fn seen(did: &str, state: &str) -> Seen {
    (did.to_string(), state.to_string())
}

fn acked(rows: &[(&str, &str)]) -> BTreeMap<String, String> {
    rows.iter()
        .map(|(d, s)| (d.to_string(), s.to_string()))
        .collect()
}

#[test]
fn a_join_a_leave_and_a_removal_are_due_once() {
    assert_eq!(
        due(&[seen("a", "active")], &acked(&[])),
        vec![seen("a", "active")]
    );
    assert!(due(&[seen("a", "active")], &acked(&[("a", "active")])).is_empty());
    assert_eq!(
        due(&[seen("a", "detached")], &acked(&[("a", "active")])),
        vec![seen("a", "detached")]
    );
    // The executor deletes the row of a removed person: it is no longer listed.
    assert_eq!(
        due(&[], &acked(&[("a", "active")])),
        vec![seen("a", "detached")]
    );
    assert!(due(&[], &acked(&[("a", "detached")])).is_empty());
    assert!(due(&[seen("a", "detached")], &acked(&[("a", "detached")])).is_empty());
}

#[test]
fn a_person_in_a_state_the_node_does_not_report_is_left_alone() {
    for state in ["pending", "held", "leaving_keep", "leaving_delete"] {
        assert!(due(&[seen("a", state)], &acked(&[])).is_empty(), "{state}");
    }
}

#[derive(Clone, Debug)]
struct Call {
    authorization: String,
    timestamp: String,
    signature: String,
    path: String,
    body: String,
}

#[derive(Default)]
struct Platform {
    calls: Mutex<Vec<Call>>,
    /// The statuses to answer, first to last; 200 when empty.
    statuses: Mutex<Vec<u16>>,
}

async fn take(
    State(p): State<Arc<Platform>>,
    headers: HeaderMap,
    body: Bytes,
) -> (StatusCode, String) {
    let text = |name: &str| {
        headers
            .get(name)
            .and_then(|v| v.to_str().ok())
            .unwrap_or("")
            .to_string()
    };
    p.calls.lock().unwrap().push(Call {
        authorization: text("authorization"),
        timestamp: text("x-coasys-timestamp"),
        signature: text("x-coasys-signature"),
        path: "/v1/internal/tenant-state".to_string(),
        body: String::from_utf8(body.to_vec()).unwrap(),
    });
    let mut statuses = p.statuses.lock().unwrap();
    let status = if statuses.is_empty() {
        200
    } else {
        statuses.remove(0)
    };
    // The platform names the refusal in the body, as the real one does.
    let reason = match status {
        404 => r#"{"error":"unknown-account"}"#,
        409 => r#"{"error":"bad-transition"}"#,
        _ => "",
    };
    (StatusCode::from_u16(status).unwrap(), reason.to_string())
}

async fn fake_platform(statuses: Vec<u16>) -> (Arc<Platform>, String) {
    let platform = Arc::new(Platform {
        calls: Mutex::new(Vec::new()),
        statuses: Mutex::new(statuses),
    });
    let router = Router::new()
        .route("/v1/internal/tenant-state", post(take))
        .with_state(platform.clone());
    let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
    let url = format!(
        "http://{}/v1/internal/tenant-state",
        listener.local_addr().unwrap()
    );
    tokio::spawn(async move {
        axum::serve(listener, router).await.unwrap();
    });
    (platform, url)
}

fn link(url: String) -> PlatformLink {
    PlatformLink {
        tenant_state_url: url,
        token: TOKEN.to_string(),
        hmac_secret: SECRET.to_string(),
    }
}

fn quick() -> Backoff {
    Backoff {
        first_ms: 1,
        max_ms: 2,
        stable_run_ms: 0,
    }
}

fn observed(state: &str) -> Vec<(String, Vec<Seen>)> {
    vec![("acme".to_string(), vec![seen(DID, state)])]
}

#[tokio::test]
async fn a_report_carries_the_token_and_a_signature_the_platform_can_check() {
    let (platform, url) = fake_platform(vec![]).await;
    let dir = tempfile::tempdir().unwrap();
    let mut reporter = Reporter::new(link(url), dir.path(), quick());
    assert_eq!(reporter.pass(&observed("active")).await, 1);

    let calls = platform.calls.lock().unwrap().clone();
    assert_eq!(calls.len(), 1);
    let call = &calls[0];
    assert_eq!(call.authorization, format!("Bearer {TOKEN}"));
    assert_eq!(call.body, format!(r#"{{"did":"{DID}","state":"active"}}"#));
    // The platform recomputes the signature from the headers, the path and the raw body.
    assert_eq!(
        call.signature,
        signature(SECRET, &call.timestamp, "POST", &call.path, &call.body)
    );
    let sent: u128 = call.timestamp.parse().unwrap();
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_millis();
    assert!(
        now.abs_diff(sent) < 60_000,
        "the timestamp is in milliseconds"
    );
}

#[tokio::test]
async fn a_change_is_sent_once_and_a_failed_report_is_sent_again() {
    let (platform, url) = fake_platform(vec![503, 500]).await;
    let dir = tempfile::tempdir().unwrap();
    let mut reporter = Reporter::new(link(url), dir.path(), quick());
    let people = observed("active");

    // Two failures: nothing is acked, and a pass inside the pause sends nothing.
    assert_eq!(reporter.pass(&people).await, 0);
    assert_eq!(platform.calls.lock().unwrap().len(), 1);
    let mut answered = 0;
    while answered == 0 {
        answered = reporter.pass(&people).await;
        tokio::task::yield_now().await;
    }
    assert_eq!(platform.calls.lock().unwrap().len(), 3);

    // Accepted: more passes send nothing.
    assert_eq!(reporter.pass(&people).await, 0);
    assert_eq!(platform.calls.lock().unwrap().len(), 3);

    // A leave is the next difference.
    assert_eq!(reporter.pass(&observed("detached")).await, 1);
    let calls = platform.calls.lock().unwrap().clone();
    assert!(calls[3].body.contains(r#""state":"detached""#));
}

#[tokio::test]
async fn a_refusal_for_good_is_not_sent_again() {
    // 409 bad-transition and 401 (bad credentials) never change.
    for status in [409, 401] {
        let (platform, url) = fake_platform(vec![status]).await;
        let dir = tempfile::tempdir().unwrap();
        let mut reporter = Reporter::new(link(url), dir.path(), quick());
        assert_eq!(reporter.pass(&observed("active")).await, 1, "{status}");
        assert_eq!(reporter.pass(&observed("active")).await, 0, "{status}");
        assert_eq!(platform.calls.lock().unwrap().len(), 1, "{status}");
    }
}

/// The platform knows no account by that DID yet: the person may have joined before the
/// account exists. The report is not stored as accepted and is sent again.
#[tokio::test]
async fn an_unknown_account_is_sent_again_and_not_stored() {
    let (platform, url) = fake_platform(vec![404, 404]).await;
    let dir = tempfile::tempdir().unwrap();
    let mut reporter = Reporter::new(link(url.clone()), dir.path(), quick());
    let people = observed("active");

    assert_eq!(reporter.pass(&people).await, 0);
    let mut answered = 0;
    while answered == 0 {
        answered = reporter.pass(&people).await;
        tokio::task::yield_now().await;
    }
    // Two refusals, then the account exists and the third call is taken.
    assert_eq!(platform.calls.lock().unwrap().len(), 3);

    // A refused report is never in the file: a restart before the third call sends it again.
    let (platform, url) = fake_platform(vec![404]).await;
    let dir = tempfile::tempdir().unwrap();
    {
        let mut first = Reporter::new(link(url.clone()), dir.path(), quick());
        assert_eq!(first.pass(&people).await, 0);
    }
    let mut second = Reporter::new(link(url), dir.path(), quick());
    assert_eq!(second.pass(&people).await, 1);
    assert_eq!(platform.calls.lock().unwrap().len(), 2);
}

#[tokio::test]
async fn a_restart_keeps_what_the_platform_accepted_and_the_reports_it_did_not() {
    let (platform, url) = fake_platform(vec![]).await;
    let dir = tempfile::tempdir().unwrap();
    {
        let mut reporter = Reporter::new(link(url.clone()), dir.path(), quick());
        assert_eq!(reporter.pass(&observed("active")).await, 1);
    }
    // The new reporter reads the file: the join is not sent again, the leave is.
    let mut reporter = Reporter::new(link(url), dir.path(), quick());
    assert_eq!(reporter.pass(&observed("active")).await, 0);
    assert_eq!(platform.calls.lock().unwrap().len(), 1);
    assert_eq!(reporter.pass(&[("acme".to_string(), vec![])]).await, 1);
    let calls = platform.calls.lock().unwrap().clone();
    assert!(calls[1].body.contains(r#""state":"detached""#));
}

#[tokio::test]
async fn a_report_that_failed_before_a_restart_is_still_due_after_it() {
    let (platform, url) = fake_platform(vec![503]).await;
    let dir = tempfile::tempdir().unwrap();
    {
        let mut reporter = Reporter::new(link(url.clone()), dir.path(), quick());
        assert_eq!(reporter.pass(&observed("active")).await, 0);
    }
    let mut reporter = Reporter::new(link(url), dir.path(), quick());
    assert_eq!(reporter.pass(&observed("active")).await, 1);
    assert_eq!(platform.calls.lock().unwrap().len(), 2);
}
