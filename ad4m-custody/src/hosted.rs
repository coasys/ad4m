//! Add a hosted device: the host's side of the step (`IdentityStep::AddHostedDevice`). A host is
//! any executor that takes tenants (AR-05): a friend's computer, a community server, or the host
//! Coasys runs, which is one host among many. Here live the parts that need no identity flow: which
//! address a host has, what `host.info` says, how an invite is read, how a refusal of `host.join`
//! is worded, and how the join is followed until the host serves the person.
//!
//! The calls go to the host over its WebSocket RPC with no credential: `host.info`, `host.join`
//! and `host.joinStatus` are open to anyone, because each carries its own proof.

use std::time::Duration;

use ad4m_identity_client::executor::RpcError;
use ad4m_identity_client::ExecutorRpc;
use serde::{Deserialize, Serialize};
use serde_json::json;

/// The address of the host Coasys runs (AR-05 4.11). `COASYS_HOST_URL` replaces it (staging, a
/// local host).
pub const DEFAULT_COASYS_HOST_URL: &str = "https://cloud.coasys.app";

/// The environment variable that sets the address of the host Coasys runs.
pub const COASYS_HOST_URL_VAR: &str = "COASYS_HOST_URL";

/// The address of the host Coasys runs: `COASYS_HOST_URL` when it is set, else
/// [`DEFAULT_COASYS_HOST_URL`]; an error when that is not an address. The one place the address is
/// read, so a change of domain is one edit.
pub fn coasys_url() -> Result<String, String> {
    HostChoice::Coasys.url(std::env::var(COASYS_HOST_URL_VAR).ok().as_deref())
}

/// How long the host may take to activate a join after the holder confirmed: the host checks the
/// key log every 5 seconds, and a pending join lasts 10 minutes at most (AR-05 4.4).
pub const ACTIVATION_WAIT: Duration = Duration::from_secs(120);

/// How long the host may take to finish the WebSocket handshake.
pub const CONNECT_WAIT: Duration = Duration::from_secs(15);

/// Which host the person adds: any executor that takes tenants, such as a friend's computer.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "kebab-case")]
pub enum HostChoice {
    /// The host Coasys runs, one host among many.
    Coasys,
    /// A host the person types the address of.
    Address { url: String },
}

impl HostChoice {
    /// The host's address, as `https://name[:port]`, or `http://…` for a host on this computer.
    /// `coasys_host_url` is what `COASYS_HOST_URL` holds, when it is set.
    pub fn url(&self, coasys_host_url: Option<&str>) -> Result<String, String> {
        match self {
            HostChoice::Coasys => host_url(coasys_host_url.unwrap_or(DEFAULT_COASYS_HOST_URL)),
            HostChoice::Address { url } => host_url(url),
        }
    }
}

/// The origin of the address a person typed: `friend.example.org` is `https://friend.example.org`.
/// A path, query or fragment is dropped, because the host's RPC is at the origin. A plain `http`
/// or `ws` address is refused unless it is this computer's own.
pub fn host_url(typed: &str) -> Result<String, String> {
    const NOT_AN_ADDRESS: &str = "That isn't a host address. Check it and try again.";
    let typed = typed.trim();
    if typed.is_empty() {
        return Err("Type the host's address.".into());
    }
    let with_scheme = if typed.contains("://") {
        typed.to_string()
    } else {
        format!("https://{typed}")
    };
    let url = url::Url::parse(&with_scheme).map_err(|_| NOT_AN_ADDRESS.to_string())?;
    // ws and wss are the same address as http and https for the RPC's socket.
    let scheme = match url.scheme() {
        "https" | "wss" => "https",
        "http" | "ws" => "http",
        _ => return Err(NOT_AN_ADDRESS.into()),
    };
    let host = url.host_str().ok_or_else(|| NOT_AN_ADDRESS.to_string())?;
    // The join carries the invite's secret: only this computer's own address may go without TLS.
    if scheme == "http" && !is_loopback(&url) {
        return Err("That host needs a secure address (https). Check it and try again.".into());
    }
    Ok(match url.port() {
        Some(port) => format!("{scheme}://{host}:{port}"),
        None => format!("{scheme}://{host}"),
    })
}

/// Whether `url` names this computer (`localhost`, `127.0.0.0/8`, `::1`).
fn is_loopback(url: &url::Url) -> bool {
    match url.host() {
        Some(url::Host::Domain(name)) => name.eq_ignore_ascii_case("localhost"),
        Some(url::Host::Ipv4(ip)) => ip.is_loopback(),
        Some(url::Host::Ipv6(ip)) => ip.is_loopback(),
        None => false,
    }
}

/// Who may join a host (`SignupPolicy`).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Signup {
    Anyone,
    ByInvite,
    NoOne,
}

/// What a host says of itself before anyone joins (`HostInfo`).
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct HostInfo {
    pub multi_user: bool,
    pub signup: Signup,
    pub name: String,
    pub run_by_coasys: bool,
}

impl HostInfo {
    /// Why the host cannot take this person, in words; `None` when it can.
    pub fn refuses(&self) -> Option<String> {
        if !self.multi_user {
            return Some(format!("{} doesn't take other people.", self.name));
        }
        if self.signup == Signup::NoOne {
            return Some(format!("{} isn't taking new people.", self.name));
        }
        None
    }
}

/// `host.info` of the host behind `rpc`. Whether the host is full is not read: `host.join`
/// admits the person's own pending join and answers `host-full` to anyone else.
pub async fn info<H: ExecutorRpc>(rpc: &H) -> Result<HostInfo, String> {
    let answer = rpc
        .call("host.info", json!({}))
        .await
        .map_err(|e| unreachable_host(&e))?;
    serde_json::from_value(answer).map_err(|e| {
        log::warn!("custody: a host answered host.info in a shape this build does not know: {e}");
        "That address isn't a host this app can add.".to_string()
    })
}

/// What the person reads when the host does not answer.
pub const UNREACHABLE: &str = "Can't reach that host. Check the address and your connection.";

/// [`UNREACHABLE`], with the cause kept in the log.
pub fn unreachable_host(e: &RpcError) -> String {
    log::warn!("custody: the host did not answer: {e}");
    UNREACHABLE.into()
}

/// The text after the last `#` of what was typed, or all of it with no `#`.
fn invite_fragment(typed: &str) -> &str {
    let typed = typed.trim();
    typed
        .rsplit_once('#')
        .map_or(typed, |(_, fragment)| fragment)
}

/// The value of `name` in the `name=value&…` fragment of an invite link, percent-decoded.
fn fragment_value(fragment: &str, name: &str) -> Option<String> {
    url::form_urlencoded::parse(fragment.as_bytes())
        .find(|(key, _)| key == name)
        .map(|(_, value)| value.into_owned())
}

/// The invite's secret, from the link (`https://<site>/invite#host=<origin>&secret=<secret>`),
/// the older link (`https://…#<secret>`) or the secret alone. `None` when what was typed holds
/// none: the secret is base64url. The host the link names is not checked here
/// ([`invite_secret_for`] does).
pub fn invite_secret(typed: &str) -> Option<String> {
    let fragment = invite_fragment(typed);
    let secret = fragment_value(fragment, "secret").unwrap_or_else(|| fragment.to_string());
    let well_formed = !secret.is_empty()
        && secret.len() <= 256
        && secret
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || c == '-' || c == '_');
    well_formed.then_some(secret)
}

/// What the person reads when a pasted invite link names another host than the one being joined.
pub const INVITE_FOR_ANOTHER_HOST: &str = "This invite link is for another host.";

/// What the person reads when what was pasted holds no invite.
pub const NOT_AN_INVITE: &str = "That isn't an invite. Check it and try again.";

/// [`invite_secret`] of `typed` for the host at `host` (an origin as [`host_url`] gives it). A
/// link that names a host (`host=`) must name this one in every `host=` it holds; a secret alone
/// or an older link names none. The error is what the person reads.
pub fn invite_secret_for(typed: &str, host: &str) -> Result<String, &'static str> {
    let secret = invite_secret(typed).ok_or(NOT_AN_INVITE)?;
    let this_host = host_url(host);
    let names_another = url::form_urlencoded::parse(invite_fragment(typed).as_bytes())
        .filter(|(key, _)| key == "host")
        .any(|(_, named)| !matches!((host_url(&named), &this_host), (Ok(a), Ok(b)) if &a == b));
    if names_another {
        return Err(INVITE_FOR_ANOTHER_HOST);
    }
    Ok(secret)
}

/// What `host.join` answers.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Joined {
    pub join_handle: String,
    pub tenant_id: String,
    /// `did:key:` of the device key the host made for the person and claims the offer with.
    pub device_did: String,
    /// Kept data was reattached.
    pub rejoin: bool,
}

impl Joined {
    /// Whether `device_key`, the key of the claim the store lists, is the one this join named. The
    /// store sees the offer's secret in the host's claim, so it could list a claim by a key of its
    /// own, co-signed as any claim is: only the host's answer says which key is the host's.
    pub fn claimed_by_host(&self, device_key: &str) -> bool {
        self.device_did.strip_prefix("did:key:") == Some(device_key)
    }
}

/// What the person reads when the claim the store lists is not by the key the host named.
pub const NOT_THE_HOSTS_CLAIM: &str = "The host didn't claim the link itself. Nothing was added.";

/// Why `host.join` did not take the person.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum JoinRefused {
    /// The invite is missing, used, revoked or expired: the person can type another and go on.
    Invite,
    /// The join cannot go on; the words say why and what to do.
    Stopped(String),
}

/// A refusal of `host.join` as the person reads it. The host's message starts with its refusal
/// code (AR-05 4.13.3).
pub fn join_refused(e: &RpcError) -> JoinRefused {
    let code = e.message.split(':').next().unwrap_or("").trim();
    let words = match code {
        "invite-invalid" => return JoinRefused::Invite,
        "signups-closed" => "This host isn't taking new people.",
        "host-full" => "This host is full. Try another host.",
        "already-a-tenant" => "You already use this host.",
        "unknown-identity" => "The host can't find your identity. Try again in a minute.",
        "offer-invalid" => "The host didn't accept the link. Try again.",
        "rate-limited" => "Too many tries. Wait a few minutes and try again.",
        "not-a-host" => "That address isn't a host that takes people.",
        "store-unreachable" => "The host can't reach the identity service now. Try again later.",
        _ => {
            log::warn!("custody: host.join was refused: {e}");
            "The host didn't take you. Try again later."
        }
    };
    JoinRefused::Stopped(words.into())
}

/// `host.join` for the person's `did`, with the offer string the holder opened and the invite's
/// secret when the host asks for one. `join_handle` is the handle of this person's earlier join
/// that did not end: the host replaces its pending record only for the call that holds it.
pub async fn join<H: ExecutorRpc>(
    rpc: &H,
    did_scid: &str,
    offer: &str,
    invite: Option<&str>,
    join_handle: Option<&str>,
) -> Result<Joined, RpcError> {
    let answer = rpc
        .call(
            "host.join",
            json!({ "didScid": did_scid, "offer": offer, "inviteSecret": invite,
                    "joinHandle": join_handle }),
        )
        .await?;
    serde_json::from_value(answer).map_err(|e| RpcError {
        code: 500,
        message: format!("internal: host.join answered in a shape this build does not know: {e}"),
    })
}

/// The join handles of joins a host has not finished, by the person and the host's address. A
/// host replaces a pending join of a person only for the call that holds its handle (or once it
/// expired), so a retry of a join that was cancelled, or whose window closed, sends the handle
/// the first call got. The handle is no credential: it names the pending attempt and reveals
/// only its state.
static PENDING_JOINS: std::sync::Mutex<Vec<(String, String, String)>> =
    std::sync::Mutex::new(Vec::new());

/// The handle of the pending join of `did_scid` at the host at `url`, when this process made one.
pub fn pending_join(did_scid: &str, url: &str) -> Option<String> {
    PENDING_JOINS
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .iter()
        .find(|(d, u, _)| d == did_scid && u == url)
        .map(|(_, _, handle)| handle.clone())
}

/// Keeps `handle` as the pending join of `did_scid` at `url`, in place of an earlier one.
pub fn keep_join(did_scid: &str, url: &str, handle: &str) {
    let mut pending = PENDING_JOINS.lock().unwrap_or_else(|e| e.into_inner());
    pending.retain(|(d, u, _)| !(d == did_scid && u == url));
    pending.push((did_scid.into(), url.into(), handle.into()));
}

/// Drops the handle of `did_scid` at `url`: the join ended, so there is nothing to take over.
pub fn forget_join(did_scid: &str, url: &str) {
    PENDING_JOINS
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .retain(|(d, u, _)| !(d == did_scid && u == url));
}

/// How a join stands (`host.joinStatus`).
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum JoinState {
    Pending,
    Active,
    /// The host ended the join before the key was listed: `expired` or `failed`, and why.
    Ended(String),
}

/// `host.joinStatus` for `handle`.
pub async fn status<H: ExecutorRpc>(rpc: &H, handle: &str) -> Result<JoinState, RpcError> {
    let answer = rpc
        .call("host.joinStatus", json!({ "joinHandle": handle }))
        .await?;
    Ok(match answer["state"].as_str() {
        Some("active") => JoinState::Active,
        Some("pending") => JoinState::Pending,
        Some(other) => JoinState::Ended(match answer["reason"].as_str() {
            Some(reason) => format!("{other}: {reason}"),
            None => other.to_string(),
        }),
        None => JoinState::Ended("no state".into()),
    })
}

/// Asks `host.joinStatus` every `every` until the host serves the person, ends the join, or `wait`
/// is over. `wait` is one deadline for the calls and the pauses between them. `Ok(true)`: active.
/// `Ok(false)`: still pending when `wait` ended.
pub async fn until_active<H: ExecutorRpc>(
    rpc: &H,
    handle: &str,
    every: Duration,
    wait: Duration,
) -> Result<bool, String> {
    let deadline = tokio::time::Instant::now() + wait;
    loop {
        match tokio::time::timeout_at(deadline, status(rpc, handle)).await {
            Err(_) => return Ok(false),
            Ok(Ok(JoinState::Active)) => return Ok(true),
            Ok(Ok(JoinState::Ended(why))) => {
                log::warn!("custody: the host ended the join: {why}");
                return Err("The host ended the join before it finished. Try again.".into());
            }
            Ok(Ok(JoinState::Pending)) => {}
            Ok(Err(e)) => return Err(unreachable_host(&e)),
        }
        if tokio::time::Instant::now() + every >= deadline {
            return Ok(false);
        }
        tokio::time::sleep(every).await;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::Value;
    use std::cell::RefCell;
    use std::collections::VecDeque;

    /// A host that answers each method from a queue, and keeps what it was asked.
    struct FakeHost {
        answers: RefCell<std::collections::HashMap<String, VecDeque<Result<Value, RpcError>>>>,
        asked: RefCell<Vec<(String, Value)>>,
    }

    impl FakeHost {
        fn new(list: Vec<(&str, Result<Value, RpcError>)>) -> Self {
            let mut answers: std::collections::HashMap<String, VecDeque<_>> = Default::default();
            for (method, answer) in list {
                answers.entry(method.into()).or_default().push_back(answer);
            }
            FakeHost {
                answers: RefCell::new(answers),
                asked: RefCell::new(Vec::new()),
            }
        }
    }

    impl ad4m_identity_client::KeyCalls for FakeHost {}

    #[async_trait::async_trait(?Send)]
    impl ExecutorRpc for FakeHost {
        fn keys(&self) -> &dyn ad4m_identity_client::KeyCalls {
            self
        }

        async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
            self.asked.borrow_mut().push((method.into(), params));
            let mut answers = self.answers.borrow_mut();
            let queue = answers.get_mut(method).expect("a method the test names");
            // The last answer stays for any call after it.
            if queue.len() > 1 {
                queue.pop_front().unwrap()
            } else {
                queue.front().unwrap().clone()
            }
        }
    }

    fn refusal(message: &str) -> RpcError {
        RpcError {
            code: 403,
            message: message.into(),
        }
    }

    #[test]
    fn a_typed_address_becomes_the_origin_of_the_host() {
        for (typed, url) in [
            ("friend.example.org", "https://friend.example.org"),
            (
                "  https://friend.example.org/  ",
                "https://friend.example.org",
            ),
            (
                "wss://friend.example.org/api/v1/ws",
                "https://friend.example.org",
            ),
            ("http://localhost:12000", "http://localhost:12000"),
            ("ws://localhost:12000/x?y=1#z", "http://localhost:12000"),
        ] {
            assert_eq!(host_url(typed).as_deref(), Ok(url), "{typed}");
        }
        for typed in ["", "   ", "ftp://example.org", "https://", "not a host"] {
            assert!(host_url(typed).is_err(), "{typed:?}");
        }
    }

    #[test]
    fn a_plain_address_is_refused_unless_it_is_this_computer() {
        for typed in [
            "http://friend.example.org",
            "ws://friend.example.org:12000",
            "http://192.168.1.5:12000",
            "http://localhost.example.org",
        ] {
            let why = host_url(typed).unwrap_err();
            assert!(why.contains("https"), "{typed}: {why}");
        }
        for (typed, url) in [
            ("http://127.0.0.1:12000", "http://127.0.0.1:12000"),
            ("ws://[::1]:12000", "http://[::1]:12000"),
            ("http://LOCALHOST", "http://localhost"),
        ] {
            assert_eq!(host_url(typed).as_deref(), Ok(url), "{typed}");
        }
    }

    /// A host whose every answer takes `answer_in`.
    struct SlowHost {
        answer_in: Duration,
    }

    impl ad4m_identity_client::KeyCalls for SlowHost {}

    #[async_trait::async_trait(?Send)]
    impl ExecutorRpc for SlowHost {
        fn keys(&self) -> &dyn ad4m_identity_client::KeyCalls {
            self
        }

        async fn call(&self, _method: &str, _params: Value) -> Result<Value, RpcError> {
            tokio::time::sleep(self.answer_in).await;
            Ok(json!({ "state": "pending", "reason": null }))
        }
    }

    #[tokio::test(start_paused = true)]
    async fn the_wait_for_activation_counts_the_calls_too() {
        let host = SlowHost {
            answer_in: Duration::from_secs(5),
        };
        let start = tokio::time::Instant::now();
        assert_eq!(
            until_active(&host, "h", Duration::from_secs(2), ACTIVATION_WAIT).await,
            Ok(false)
        );
        assert!(start.elapsed() <= ACTIVATION_WAIT, "{:?}", start.elapsed());
    }

    #[test]
    fn the_coasys_host_has_its_own_address_and_a_staging_one_replaces_it() {
        assert_eq!(
            HostChoice::Coasys.url(None).as_deref(),
            Ok("https://cloud.coasys.app")
        );
        assert_eq!(
            HostChoice::Coasys
                .url(Some("https://staging.example.org"))
                .as_deref(),
            Ok("https://staging.example.org")
        );
        assert_eq!(
            HostChoice::Address {
                url: "host.example.org".into()
            }
            .url(None)
            .as_deref(),
            Ok("https://host.example.org")
        );
    }

    #[test]
    fn the_host_step_crosses_ipc_in_the_windows_shape() {
        let coasys: HostChoice = serde_json::from_value(json!({ "kind": "coasys" })).unwrap();
        assert_eq!(coasys, HostChoice::Coasys);
        let address: HostChoice =
            serde_json::from_value(json!({ "kind": "address", "url": "a.example.org" })).unwrap();
        assert_eq!(
            address,
            HostChoice::Address {
                url: "a.example.org".into()
            }
        );
    }

    #[test]
    fn an_invite_is_read_from_its_link_or_alone() {
        assert_eq!(
            invite_secret("https://coasys.id/i#abc-DEF_123").as_deref(),
            Some("abc-DEF_123")
        );
        assert_eq!(
            invite_secret("  abc-DEF_123 ").as_deref(),
            Some("abc-DEF_123")
        );
        for typed in [
            "",
            " ",
            "https://coasys.id/i#",
            "has space",
            "a+b",
            "#",
            "https://coasys.id/invite#host=https%3A%2F%2Fh.example",
            "https://coasys.id/invite#host=https%3A%2F%2Fh.example&secret=",
            "https://coasys.id/invite#secret=has%20space",
        ] {
            assert_eq!(invite_secret(typed), None, "{typed:?}");
        }
    }

    #[test]
    fn an_invite_link_with_a_host_gives_its_secret() {
        let link = "https://coasys.id/invite#host=https%3A%2F%2Fh.example&secret=abc-DEF_123";
        assert_eq!(invite_secret(link).as_deref(), Some("abc-DEF_123"));
        // Order does not matter, and a percent-encoded secret is decoded.
        assert_eq!(
            invite_secret(
                "https://coasys.id/invite#secret=abc%2DDEF%5F1&host=https%3A%2F%2Fh.example"
            )
            .as_deref(),
            Some("abc-DEF_1")
        );
    }

    #[test]
    fn an_invite_for_another_host_is_refused() {
        let link = "https://coasys.id/invite#host=https%3A%2F%2Fh.example&secret=abc-DEF_123";
        assert_eq!(
            invite_secret_for(link, "https://h.example").as_deref(),
            Ok("abc-DEF_123")
        );
        // The origin is compared as `host_url` reads it: a port, a path and a scheme spelling.
        let spelled = "https://x/invite#host=wss%3A%2F%2FH.example%2Fpath&secret=s1";
        assert_eq!(
            invite_secret_for(spelled, "https://h.example").as_deref(),
            Ok("s1")
        );
        assert_eq!(
            invite_secret_for(link, "https://other.example"),
            Err(INVITE_FOR_ANOTHER_HOST)
        );
        assert_eq!(
            invite_secret_for(link, "https://h.example:8443"),
            Err(INVITE_FOR_ANOTHER_HOST)
        );
        // Every `host=` counts: a second one cannot hide behind a first that names this host.
        for twice in [
            "https://x/invite#host=https%3A%2F%2Fh.example&host=https%3A%2F%2Fother.example&secret=s1",
            "https://x/invite#host=https%3A%2F%2Fother.example&host=https%3A%2F%2Fh.example&secret=s1",
            "https://x/invite#host=&host=https%3A%2F%2Fh.example&secret=s1",
        ] {
            assert_eq!(
                invite_secret_for(twice, "https://h.example"),
                Err(INVITE_FOR_ANOTHER_HOST),
                "{twice}"
            );
        }
        let unreadable = "https://x/invite#host=ftp%3A%2F%2Fh&secret=s1";
        assert_eq!(
            invite_secret_for(unreadable, "https://h.example"),
            Err(INVITE_FOR_ANOTHER_HOST)
        );
        // No host named: the old link and the bare secret are for whichever host asks.
        assert_eq!(
            invite_secret_for("https://coasys.id/i#abc", "https://h.example").as_deref(),
            Ok("abc")
        );
        assert_eq!(
            invite_secret_for("abc", "https://h.example").as_deref(),
            Ok("abc")
        );
        assert_eq!(
            invite_secret_for("has space", "https://h.example"),
            Err(NOT_AN_INVITE)
        );
    }

    #[tokio::test]
    async fn a_host_that_is_closed_full_or_not_a_host_says_why() {
        let info = |multi_user, signup| HostInfo {
            multi_user,
            signup,
            name: "Garden host".into(),
            run_by_coasys: false,
        };
        assert_eq!(info(true, Signup::Anyone).refuses(), None);
        assert_eq!(info(true, Signup::ByInvite).refuses(), None);
        assert!(info(true, Signup::NoOne)
            .refuses()
            .unwrap()
            .contains("isn't taking new people"));
        assert!(info(false, Signup::Anyone)
            .refuses()
            .unwrap()
            .contains("doesn't take other people"));

        let host = FakeHost::new(vec![(
            "host.info",
            Ok(
                json!({ "multiUser": true, "signup": "by_invite", "name": "Coasys",
                       "runByCoasys": true, "full": false }),
            ),
        )]);
        let read = info_of(&host).await;
        assert_eq!(read.signup, Signup::ByInvite);
        assert!(read.run_by_coasys);
        assert_eq!(
            host.asked.borrow()[0],
            ("host.info".to_string(), json!({})),
            "host.info is asked as no one: its answer does not depend on who asks"
        );
    }

    async fn info_of(host: &FakeHost) -> HostInfo {
        info(host).await.unwrap()
    }

    #[tokio::test]
    async fn an_answer_that_is_not_host_info_is_not_a_host() {
        let host = FakeHost::new(vec![("host.info", Ok(json!({ "hello": 1 })))]);
        assert!(info(&host).await.unwrap_err().contains("isn't a host"));
        let down = FakeHost::new(vec![(
            "host.info",
            Err(RpcError {
                code: 503,
                message: "down".into(),
            }),
        )]);
        assert!(info(&down).await.unwrap_err().contains("Can't reach"));
    }

    #[test]
    fn each_refusal_of_a_join_has_its_words_and_only_a_bad_invite_goes_on() {
        assert_eq!(
            join_refused(&refusal("invite-invalid: no invite")),
            JoinRefused::Invite
        );
        for (code, says) in [
            ("signups-closed", "isn't taking new people"),
            ("host-full", "full"),
            ("already-a-tenant", "already use"),
            ("unknown-identity", "can't find your identity"),
            ("offer-invalid", "didn't accept"),
            ("rate-limited", "Too many"),
            ("not-a-host", "isn't a host"),
            ("store-unreachable", "identity service"),
            ("something-new", "Try again later"),
        ] {
            let JoinRefused::Stopped(words) = join_refused(&refusal(&format!("{code}: why")))
            else {
                panic!("{code}");
            };
            assert!(words.contains(says), "{code}: {words}");
        }
    }

    #[test]
    fn only_the_key_the_join_named_is_the_hosts_claim() {
        let joined = Joined {
            join_handle: "h1".into(),
            tenant_id: "t1".into(),
            device_did: "did:key:z6MkHost".into(),
            rejoin: false,
        };
        assert!(joined.claimed_by_host("z6MkHost"));
        for other in ["z6MkStore", "did:key:z6MkHost", "", "z6MkHos"] {
            assert!(!joined.claimed_by_host(other), "{other}");
        }
        let bare = Joined {
            device_did: "z6MkHost".into(),
            ..joined
        };
        assert!(!bare.claimed_by_host("z6MkHost"));
    }

    #[tokio::test]
    async fn the_join_sends_the_identity_the_offer_and_the_invite() {
        let host = FakeHost::new(vec![(
            "host.join",
            Ok(
                json!({ "joinHandle": "h1", "tenantId": "t1", "deviceDid": "did:key:zD",
                       "rejoin": false }),
            ),
        )]);
        let joined = join(
            &host,
            "did:scid:abc",
            "coasys:offer:1:x",
            Some("secret"),
            Some("h0"),
        )
        .await
        .unwrap();
        assert_eq!(joined.join_handle, "h1");
        assert_eq!(joined.device_did, "did:key:zD");
        assert!(!joined.rejoin);
        assert_eq!(
            host.asked.borrow()[0],
            (
                "host.join".to_string(),
                json!({ "didScid": "did:scid:abc", "offer": "coasys:offer:1:x",
                        "inviteSecret": "secret", "joinHandle": "h0" })
            )
        );
        let none = FakeHost::new(vec![(
            "host.join",
            Ok(json!({ "joinHandle": "h", "tenantId": "t", "deviceDid": "d", "rejoin": true })),
        )]);
        join(&none, "did:scid:abc", "o", None, None).await.unwrap();
        assert_eq!(none.asked.borrow()[0].1["inviteSecret"], Value::Null);
        assert_eq!(none.asked.borrow()[0].1["joinHandle"], Value::Null);
    }

    #[test]
    fn a_pending_join_is_kept_per_person_and_host_until_it_ends() {
        let (did, url) = ("did:scid:kept", "https://kept.example");
        assert_eq!(pending_join(did, url), None);
        keep_join(did, url, "h1");
        keep_join(did, "https://other.example", "h-other");
        assert_eq!(pending_join(did, url).as_deref(), Some("h1"));
        // A later attempt replaces the handle.
        keep_join(did, url, "h2");
        assert_eq!(pending_join(did, url).as_deref(), Some("h2"));
        forget_join(did, url);
        assert_eq!(pending_join(did, url), None);
        assert_eq!(
            pending_join(did, "https://other.example").as_deref(),
            Some("h-other")
        );
        forget_join(did, "https://other.example");
    }

    #[tokio::test(start_paused = true)]
    async fn the_join_is_followed_until_the_host_serves_the_person() {
        let step = Duration::from_secs(2);
        let host = FakeHost::new(vec![
            (
                "host.joinStatus",
                Ok(json!({ "state": "pending", "reason": null })),
            ),
            (
                "host.joinStatus",
                Ok(json!({ "state": "pending", "reason": null })),
            ),
            (
                "host.joinStatus",
                Ok(json!({ "state": "active", "reason": null })),
            ),
        ]);
        assert_eq!(
            until_active(&host, "h", step, ACTIVATION_WAIT).await,
            Ok(true)
        );
        assert_eq!(host.asked.borrow().len(), 3);
    }

    #[tokio::test(start_paused = true)]
    async fn a_join_that_stays_pending_is_still_pending_after_the_wait() {
        let host = FakeHost::new(vec![(
            "host.joinStatus",
            Ok(json!({ "state": "pending", "reason": null })),
        )]);
        assert_eq!(
            until_active(&host, "h", Duration::from_secs(2), Duration::from_secs(6)).await,
            Ok(false)
        );
    }

    #[tokio::test(start_paused = true)]
    async fn a_join_the_host_ended_is_an_error_with_words() {
        for state in ["expired", "failed"] {
            let host = FakeHost::new(vec![(
                "host.joinStatus",
                Ok(json!({ "state": state, "reason": "no key" })),
            )]);
            let why = until_active(&host, "h", Duration::from_secs(2), ACTIVATION_WAIT)
                .await
                .unwrap_err();
            assert!(why.contains("ended the join"), "{why}");
        }
    }
}
