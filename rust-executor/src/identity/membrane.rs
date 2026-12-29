//! The membrane header of a language's write to the universe's own services.
//!
//! A language's write that a service of the active seed takes only with a membrane
//! ([`service_in`]: every write to the gateway, the link server and the relay-login service, and a
//! `did:key` agent record at the identity store) carries `X-Coasys-Membrane` (`ad4m_identity_core::membrane`): a pass
//! that the identity store signed for a vouched identity, and a request signature by the device
//! key the pass names. Every other write goes out as it is, so a person who is not vouched yet
//! can still attach a vouching note or revoke a device. A language does not
//! build the header.
//!
//! A pass opens a door; it is never a login. It shows that a vouched identity stands behind a
//! write, and nothing more: any language signs through this fetch, also one that came with a
//! joined space, so no service may take a pass in place of its own proof of who may act. The fetch of every language runtime asks [`header_for`] for each write
//! (`js_core/language_bootstrap.js`), so the bundles of the bootstrap languages stay as they
//! are.
//!
//! Whose key signs:
//!
//! - the agent the call runs for, when it speaks for an identity through a device key;
//! - the main agent (the host), for a guest: a managed agent that speaks for no identity;
//! - nobody, for an agent bound to an identity whose key cannot get a pass (a sign-in key):
//!   the write goes out without the header and the service answers `membrane-required`.
//!
//! A pass comes from `POST /v1/pass` at the identity store, kept for each signing agent and
//! asked again [`RENEW_BEFORE_S`] before it ends. When the store refuses (`not-vouched`,
//! `sign-in-key`, `denied`), the write does not go out: [`Membrane::Refused`] carries the
//! store's reason and the fetch answers `401 {"error":"membrane-required","reason":...}`, the
//! answer a service gives, so a caller matches one shape. A store that gives no answer it can
//! read refuses the same way, with [`STORE_UNREACHABLE`], unless the agent still holds a pass
//! that has not ended: that pass serves, and only a refusal drops it. The wait for a pass is at
//! most [`PASS_TIMEOUT`], and a store that did not answer is not asked again for
//! [`UNREACHABLE_FOR_S`]. A write to the link server is the
//! exception ([`without_pass`]): the server asks for a pass only of a newcomer (a new room, an
//! auto-admit join) and lets a member in without one, so the write goes out bare
//! ([`Membrane::Bare`]) and the server decides; its `membrane-required` answer gets the store's
//! reason. So a store that is away stops no member's sync.
//!
//! One exception: a write to the gateway carries `Authorization: Bearer` with the gateway's
//! operator token, in place of a membrane, when [`GATEWAY_TOKEN_ENV`] is set
//! ([`operator_credential`]). The token never goes into a log. It applies to every write of the
//! process, guests included, and skips the gateway's write-once check: set it only for the
//! bootstrap publish run, never on an executor that serves agents.

use std::collections::HashMap;
use std::sync::{Arc, Mutex, OnceLock};
use std::time::Duration;

use ad4m_identity_core::{sign_request, MembranePass, MembraneRequest, REQUEST_MAX_TTL_S};
use base64::Engine;
use serde::Deserialize;

use super::device::WalletSigner;
use super::record::DevicePosition;
use super::service::{db, now, IdentityService};
use crate::agent::AgentContext;

/// A pass is asked for again when it ends within this many seconds.
pub const RENEW_BEFORE_S: u64 = 600;
/// A write's signature lives this long: more than a slow write needs, under the limit the
/// services enforce.
const REQUEST_TTL_S: u64 = REQUEST_MAX_TTL_S / 2;
/// The longest wait for a pass. Well under the 10 s that `httpFetch` gives a whole write
/// (`js_core/host.js`), so a write that goes out bare after it still reaches its service.
const PASS_TIMEOUT: Duration = Duration::from_secs(3);
/// After a pass request the store did not answer, the store is not asked again for this many
/// seconds, so not every write waits for it.
const UNREACHABLE_FOR_S: u64 = 30;

/// The reason of a write that does not go out because the identity store gave no pass and no
/// refusal (it did not answer, or answered with something other than a pass or a `403`).
pub const STORE_UNREACHABLE: &str = "store-unreachable";

/// The environment variable that holds the gateway's operator token (`REPLACE_TOKEN` of
/// `bootstrap-store-gateway`). When set, a write to the seed's gateway carries it as
/// `Authorization: Bearer` instead of a membrane.
pub const GATEWAY_TOKEN_ENV: &str = "AD4M_GATEWAY_TOKEN";

/// What the fetch of a write does.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Membrane {
    /// Send the write with this `X-Coasys-Membrane` value.
    Header(String),
    /// Send the write with this `Authorization` value: the operator credential of the gateway.
    Authorization(String),
    /// Send the write as it is: no service of the seed needs a membrane for it, or this agent has no key
    /// that can get a pass.
    Unsigned,
    /// Do not send the write: the identity store refused a pass for this reason.
    Refused(String),
    /// Send the write without a header, and let the service decide: the identity store gave no
    /// pass, for this reason, to a write that the service may take without one. When the service
    /// answers `membrane-required`, the answer carries this reason.
    Bare(String),
}

#[derive(Clone)]
struct Held {
    pass: MembranePass,
    sig: String,
}

/// What one signing agent holds: its pass, and until when the store is taken as unreachable.
#[derive(Default)]
struct Holding {
    held: Option<Held>,
    unreachable_until: u64,
}

type Slot = Arc<tokio::sync::Mutex<Holding>>;

/// The passes held, one slot for each signing agent. A slot's lock covers the fetch of its
/// pass, so concurrent writes of one agent ask the store once.
fn slots() -> &'static Mutex<HashMap<String, Slot>> {
    static SLOTS: OnceLock<Mutex<HashMap<String, Slot>>> = OnceLock::new();
    SLOTS.get_or_init(Default::default)
}

/// The authority (`host` or `host:port`) of `url`, as a service takes it for `aud`.
pub fn authority(url: &url::Url) -> Option<String> {
    let host = url.host_str()?;
    Some(match url.port() {
        Some(port) => format!("{host}:{port}"),
        None => host.to_string(),
    })
}

/// True when `service` is an HTTP(S) URL with the scheme and the authority of `url`. A cleartext
/// URL for an https service names no service: its header would travel in the clear.
fn names(service: &str, url: &url::Url) -> bool {
    url::Url::parse(service).ok().is_some_and(|service| {
        matches!(service.scheme(), "http" | "https")
            && service.scheme() == url.scheme()
            && authority(&service) == authority(url)
    })
}

/// A service of the seed that takes some writes only with a membrane.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Service {
    /// The bootstrap-store gateway: every write needs a membrane.
    Gateway,
    /// The link server: only room creation and an auto-admit join need one; a member signs in
    /// without.
    LinkServer,
    /// The identity store: a `did:key` agent record needs one.
    IdentityStore,
    /// The relay-login service: its one write, `POST /v1/login`, needs one, and a refusal is
    /// the answer (no relay login without a pass).
    RelayLogin,
}

/// The service of `seed` that takes a write of `method` to `url` only with a membrane, if any.
/// Only the writes a service may take only with a membrane carry one: every write to the gateway,
/// the link server and the relay-login service (`POST /v1/login`), and at the identity store the agent record of a `did:key`
/// (`PUT /v1/agents/did:key:…`), its one write without a signed request of its own. Every other
/// store write (a vouching note, a device revocation, an offer) carries its own signed request,
/// so a person who is not vouched yet can make it; the identity services' vouch routes are for
/// people without a pass; the hosting index checks none. A service that takes a new write behind
/// the membrane gets a line here.
fn service_in(
    seed: &crate::runtime_service::BootstrapSeed,
    method: &str,
    url: &url::Url,
) -> Option<Service> {
    if names(&seed.bootstrap_store_gateway, url) {
        return Some(Service::Gateway);
    }
    if names(&seed.link_server, url) {
        return Some(Service::LinkServer);
    }
    if seed
        .relay_login
        .as_deref()
        .is_some_and(|relay| names(relay, url))
    {
        return Some(Service::RelayLogin);
    }
    (names(&seed.identity_store.url, url)
        && method.eq_ignore_ascii_case("PUT")
        && is_key_agent_record(url))
    .then_some(Service::IdentityStore)
}

/// True when `url` is the store path of a `did:key`'s agent record (`…/v1/agents/did:key:…`).
fn is_key_agent_record(url: &url::Url) -> bool {
    let segments: Vec<&str> = url
        .path_segments()
        .map(Iterator::collect)
        .unwrap_or_default();
    matches!(segments.as_slice(), [.., "v1", "agents", did]
        if percent_encoding::percent_decode_str(did)
            .decode_utf8_lossy()
            .starts_with("did:key:"))
}

/// [`service_in`] for the active seed.
fn service_of(method: &str, url: &url::Url) -> Option<Service> {
    service_in(&crate::runtime_service::active_seed(), method, url)
}

/// What a write to `service` does when the identity store gives no pass, for `reason`. The link
/// server lets a member in without a pass and asks for one only of a newcomer, so the write goes
/// out bare and the server decides; the gateway, the agent record and the relay login never take a
/// write without one, so it stays in.
fn without_pass(service: Service, reason: String) -> Membrane {
    match service {
        Service::LinkServer => Membrane::Bare(reason),
        Service::Gateway | Service::IdentityStore | Service::RelayLogin => {
            Membrane::Refused(reason)
        }
    }
}

/// The operator credential of the seed's gateway: `Authorization: Bearer` with `token`, when
/// `token` is set and the write goes to the gateway (`is_gateway`), else nothing. The gateway
/// takes it in place of a membrane (its `REPLACE_TOKEN`); the bootstrap publish of a universe
/// signs as its trusted agent, a `did:key` that can get no pass.
fn operator_credential(is_gateway: bool, token: Option<&str>) -> Option<Membrane> {
    match token {
        Some(token) if is_gateway && !token.is_empty() => {
            Some(Membrane::Authorization(format!("Bearer {token}")))
        }
        _ => None,
    }
}

/// The agent whose key signs for `agent`: itself, or the main agent for a guest.
fn signing_agent(agent: &AgentContext) -> Result<AgentContext, String> {
    let Some(did) = agent.managed_did() else {
        return Ok(AgentContext::main_agent());
    };
    let bound = db(|db| db.agent_identity(did)).map_err(|e| e.message)?;
    Ok(if bound.is_some() {
        agent.clone()
    } else {
        AgentContext::main_agent()
    })
}

/// What a write of `agent` to `url` carries. `Unsigned` for any URL that is no service of the
/// seed, and for a read.
pub async fn header_for(agent: &AgentContext, method: &str, url: &str, body: &[u8]) -> Membrane {
    let Ok(url) = url::Url::parse(url) else {
        return Membrane::Unsigned;
    };
    if matches!(
        method.to_ascii_uppercase().as_str(),
        "GET" | "HEAD" | "OPTIONS"
    ) {
        return Membrane::Unsigned;
    }
    let Some(service) = service_of(method, &url) else {
        return Membrane::Unsigned;
    };
    if let Some(credential) = operator_credential(
        service == Service::Gateway,
        std::env::var(GATEWAY_TOKEN_ENV).ok().as_deref(),
    ) {
        return credential;
    }
    let signed = match super::service() {
        Ok(identity) => sign(&identity, agent, method, &url, body).await,
        Err(e) => Err(e.message),
    };
    match signed {
        Ok(Membrane::Refused(reason)) => without_pass(service, reason),
        Ok(membrane) => membrane,
        Err(why) => {
            log::warn!(
                "membrane: no header for a write to {}: {why}",
                url.host_str().unwrap_or("")
            );
            Membrane::Unsigned
        }
    }
}

async fn sign(
    identity: &IdentityService,
    agent: &AgentContext,
    method: &str,
    url: &url::Url,
    body: &[u8],
) -> Result<Membrane, String> {
    let signer = signing_agent(agent)?;
    let Some(position) = identity
        .device_position(&signer)
        .await
        .map_err(|e| e.message)?
    else {
        return Ok(Membrane::Unsigned);
    };
    let Some(store) = identity.store_url.clone() else {
        return Ok(Membrane::Unsigned);
    };
    let slot = {
        let mut slots = slots().lock().unwrap();
        slots.entry(position.did.clone()).or_default().clone()
    };
    let held = {
        let mut holding = slot.lock().await;
        let now = now();
        // A held pass serves while it outlives a request of this key, also when its renewal fails.
        holding.held = holding
            .held
            .take()
            .filter(|held| held.pass.key == position.key && held.pass.exp > now + REQUEST_TTL_S);
        let renew = holding
            .held
            .as_ref()
            .is_none_or(|held| held.pass.exp <= now + RENEW_BEFORE_S);
        if renew && holding.unreachable_until <= now {
            match fetch_pass(&store, &position).await {
                Ok(Fetched::Pass(pass)) => holding.held = Some(pass),
                Ok(Fetched::Refused(reason)) => {
                    holding.held = None;
                    return Ok(Membrane::Refused(reason));
                }
                Err(why) => {
                    log::warn!("membrane: no pass for {}: {why}", position.did);
                    holding.unreachable_until = now + UNREACHABLE_FOR_S;
                }
            }
        }
        match holding.held.clone() {
            Some(held) => held,
            None => return Ok(Membrane::Refused(STORE_UNREACHABLE.into())),
        }
    };
    let path = ad4m_identity_core::percent_decode(url.path()).ok_or("the URL path is not UTF-8")?;
    let req = MembraneRequest::new(
        &authority(url).ok_or("the URL has no host")?,
        method,
        &path,
        body,
        now() + REQUEST_TTL_S,
    );
    let wallet = WalletSigner::new(&position.agent)?;
    let header = sign_request(held.pass, held.sig, req, |bytes| {
        ad4m_identity_core::build::Signer::sign(&wallet, bytes)
    })
    .map_err(|e| e.to_string())?;
    wallet.check()?;
    Ok(Membrane::Header(
        header.encode().map_err(|e| e.to_string())?,
    ))
}

enum Fetched {
    Pass(Held),
    Refused(String),
}

#[derive(Deserialize)]
struct PassAnswer {
    pass: MembranePass,
    sig: String,
}

#[derive(Deserialize)]
struct Refusal {
    error: String,
}

/// `POST /v1/pass` at `store`, signed by the device key at `position`. `Refused` carries the
/// store's reason for a 403; a store that does not answer, or answers otherwise, is an `Err`.
async fn fetch_pass(store: &str, position: &DevicePosition) -> Result<Fetched, String> {
    let request = position
        .request("POST", "/v1/pass", b"")
        .map_err(|e| e.message)?;
    let value = serde_json::to_value(&request).map_err(|e| e.to_string())?;
    let text = ad4m_hash_chain::canonical_json(&value).map_err(|e| e.to_string())?;
    let header = base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(text);
    let client = reqwest::Client::builder()
        .redirect(reqwest::redirect::Policy::none())
        .timeout(PASS_TIMEOUT)
        .build()
        .map_err(|e| e.to_string())?;
    let response = client
        .post(format!("{}/v1/pass", store.trim_end_matches('/')))
        .header("X-Coasys-Request", header)
        .send()
        .await
        .map_err(|e| format!("the identity store does not answer: {e}"))?;
    let status = response.status();
    let bytes = response.bytes().await.map_err(|e| e.to_string())?;
    if status.is_success() {
        let answer: PassAnswer = serde_json::from_slice(&bytes).map_err(|e| e.to_string())?;
        return Ok(Fetched::Pass(Held {
            pass: answer.pass,
            sig: answer.sig,
        }));
    }
    match serde_json::from_slice::<Refusal>(&bytes) {
        Ok(refusal) if status == reqwest::StatusCode::FORBIDDEN => {
            Ok(Fetched::Refused(refusal.error))
        }
        _ => Err(format!(
            "the identity store answered {status} to a pass request"
        )),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::identity::record::tests::Bound;
    use ad4m_identity_core::{sign_pass, verify_header, Expected, MembraneError};
    use ed25519_dalek::Signer;
    use tokio::io::{AsyncReadExt, AsyncWriteExt};

    /// A store on loopback that answers every request with `status` and `body`, and keeps the
    /// `X-Coasys-Request` header of each.
    async fn mock_store(status: &'static str, body: String) -> (String, Arc<Mutex<Vec<String>>>) {
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let url = format!("http://{}", listener.local_addr().unwrap());
        let seen = Arc::new(Mutex::new(Vec::new()));
        let log = seen.clone();
        tokio::spawn(async move {
            loop {
                let (mut socket, _) = listener.accept().await.unwrap();
                let mut buffer = vec![0u8; 16384];
                let n = socket.read(&mut buffer).await.unwrap();
                let request = String::from_utf8_lossy(&buffer[..n]).to_string();
                let header = request.lines().find_map(|line| {
                    let (name, value) = line.split_once(':')?;
                    name.eq_ignore_ascii_case("x-coasys-request")
                        .then(|| value.trim().to_string())
                });
                log.lock().unwrap().push(header.unwrap_or_default());
                let answer = format!(
                    "HTTP/1.1 {status}\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
                    body.len()
                );
                socket.write_all(answer.as_bytes()).await.unwrap();
            }
        });
        (url, seen)
    }

    fn store_key() -> ed25519_dalek::SigningKey {
        ed25519_dalek::SigningKey::from_bytes(&[9u8; 32])
    }

    /// `world`'s service with `store_url` as its identity store.
    fn use_store(world: &mut Bound, store_url: String) {
        Arc::get_mut(&mut world.service)
            .expect("the service is not shared")
            .store_url = Some(store_url);
    }

    #[tokio::test]
    async fn a_write_carries_a_pass_that_a_service_verifies_and_the_pass_is_kept() {
        let mut world = Bound::new(81).await;
        let position = world.service.bound_position(&world.agent).await.unwrap();
        let key = store_key();
        let pass = MembranePass {
            did: position.did.clone(),
            key: position.key.clone(),
            exp: now() + 3300,
        };
        let sig = sign_pass(&pass, |bytes| key.sign(bytes).to_bytes()).unwrap();
        let body = serde_json::json!({ "pass": pass, "sig": sig }).to_string();
        let (store, seen) = mock_store("200 OK", body).await;
        use_store(&mut world, store);

        let url = url::Url::parse("http://g.example/rooms/a%3Ab/auth?x=1").unwrap();
        let payload = br#"{"key":"k","value":"v"}"#;
        let Membrane::Header(header) = sign(&world.service, &world.agent, "post", &url, payload)
            .await
            .unwrap()
        else {
            panic!("a vouched agent gets a header");
        };
        let store_keys = [ad4m_hash_chain::encode_ed25519_multikey(
            key.verifying_key().as_bytes(),
        )];
        let expected = |aud: &'static str, path: &'static str| Expected {
            aud,
            method: "POST",
            path,
            body: payload,
            now: now(),
            store_keys: &store_keys,
        };
        let verified = verify_header(&header, &expected("g.example", "/rooms/a%3Ab/auth")).unwrap();
        assert_eq!(verified.did, position.did);
        assert_eq!(verified.key, position.key);
        // Another service does not take it.
        assert_eq!(
            verify_header(&header, &expected("h.example", "/rooms/a%3Ab/auth")).unwrap_err(),
            MembraneError::Audience
        );
        assert_eq!(
            verify_header(&header, &expected("g.example", "/other")).unwrap_err(),
            MembraneError::Path
        );

        // The pass request is a store request for `POST /v1/pass` of the device key.
        let asked = seen.lock().unwrap().clone();
        assert_eq!(asked.len(), 1);
        let sent = base64::engine::general_purpose::URL_SAFE_NO_PAD
            .decode(&asked[0])
            .unwrap();
        let sent: serde_json::Value = serde_json::from_slice(&sent).unwrap();
        assert_eq!(sent["req"]["method"], "POST");
        assert_eq!(sent["req"]["path"], "/v1/pass");
        assert_eq!(sent["req"]["did"], position.did);

        // The next write uses the pass held: the store is not asked again.
        sign(&world.service, &world.agent, "POST", &url, payload)
            .await
            .unwrap();
        assert_eq!(seen.lock().unwrap().len(), 1);
    }

    #[tokio::test]
    async fn a_store_refusal_is_the_answer_and_the_write_does_not_go_out() {
        let mut world = Bound::new(82).await;
        let (store, _) = mock_store(
            "403 Forbidden",
            r#"{"error":"not-vouched","detail":"no note"}"#.into(),
        )
        .await;
        use_store(&mut world, store);
        let url = url::Url::parse("http://g.example/").unwrap();
        let answer = sign(&world.service, &world.agent, "POST", &url, b"{}")
            .await
            .unwrap();
        assert_eq!(answer, Membrane::Refused("not-vouched".into()));
    }

    #[tokio::test]
    async fn a_store_that_gives_no_pass_or_refusal_is_store_unreachable() {
        let mut world = Bound::new(83).await;
        let (store, _) = mock_store("500 Internal Server Error", "oops".into()).await;
        use_store(&mut world, store);
        let url = url::Url::parse("http://g.example/").unwrap();
        let answer = sign(&world.service, &world.agent, "POST", &url, b"{}")
            .await
            .unwrap();
        assert_eq!(answer, Membrane::Refused(STORE_UNREACHABLE.into()));
    }

    /// A store on loopback that takes each connection and never answers; counts the connections.
    async fn hanging_store() -> (String, Arc<std::sync::atomic::AtomicUsize>) {
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let url = format!("http://{}", listener.local_addr().unwrap());
        let asked = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let count = asked.clone();
        tokio::spawn(async move {
            let mut open = Vec::new();
            loop {
                let (socket, _) = listener.accept().await.unwrap();
                count.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
                open.push(socket);
            }
        });
        (url, asked)
    }

    /// A store that answers every pass request with a pass for the agent of `world` until `exp`.
    async fn store_with_pass(world: &Bound, exp: u64) -> String {
        let position = world.service.bound_position(&world.agent).await.unwrap();
        let pass = MembranePass {
            did: position.did.clone(),
            key: position.key.clone(),
            exp,
        };
        let sig = sign_pass(&pass, |bytes| store_key().sign(bytes).to_bytes()).unwrap();
        let body = serde_json::json!({ "pass": pass, "sig": sig }).to_string();
        mock_store("200 OK", body).await.0
    }

    #[tokio::test]
    async fn a_hanging_store_is_given_up_early_and_not_asked_again_for_a_while() {
        let mut world = Bound::new(84).await;
        let (store, asked) = hanging_store().await;
        use_store(&mut world, store);
        let url = url::Url::parse("http://g.example/").unwrap();
        let started = std::time::Instant::now();
        let answer = sign(&world.service, &world.agent, "POST", &url, b"{}")
            .await
            .unwrap();
        assert_eq!(answer, Membrane::Refused(STORE_UNREACHABLE.into()));
        // Well inside the 10 s that `httpFetch` gives the whole write, so a bare write still
        // has time to reach the link server.
        assert!(started.elapsed() < Duration::from_secs(5));
        let again = std::time::Instant::now();
        let answer = sign(&world.service, &world.agent, "POST", &url, b"{}")
            .await
            .unwrap();
        assert_eq!(answer, Membrane::Refused(STORE_UNREACHABLE.into()));
        assert!(again.elapsed() < Duration::from_millis(500));
        assert_eq!(asked.load(std::sync::atomic::Ordering::SeqCst), 1);
    }

    #[tokio::test]
    async fn a_held_pass_still_serves_while_the_store_is_away() {
        let mut world = Bound::new(85).await;
        // Inside the renewal window: every write asks the store again.
        let store = store_with_pass(&world, now() + RENEW_BEFORE_S / 2).await;
        use_store(&mut world, store);
        let url = url::Url::parse("http://g.example/").unwrap();
        let first = sign(&world.service, &world.agent, "POST", &url, b"{}").await;
        assert!(matches!(first, Ok(Membrane::Header(_))));
        let (down, _) = mock_store("500 Internal Server Error", "oops".into()).await;
        use_store(&mut world, down);
        let second = sign(&world.service, &world.agent, "POST", &url, b"{}").await;
        assert!(matches!(second, Ok(Membrane::Header(_))), "{second:?}");
    }

    #[tokio::test]
    async fn a_store_refusal_drops_the_held_pass() {
        let mut world = Bound::new(86).await;
        let store = store_with_pass(&world, now() + RENEW_BEFORE_S / 2).await;
        use_store(&mut world, store);
        let url = url::Url::parse("http://g.example/").unwrap();
        let first = sign(&world.service, &world.agent, "POST", &url, b"{}").await;
        assert!(matches!(first, Ok(Membrane::Header(_))));
        let (refusing, _) = mock_store(
            "403 Forbidden",
            r#"{"error":"denied","detail":"deny list"}"#.into(),
        )
        .await;
        use_store(&mut world, refusing);
        let refused = sign(&world.service, &world.agent, "POST", &url, b"{}")
            .await
            .unwrap();
        assert_eq!(refused, Membrane::Refused("denied".into()));
        let (down, _) = mock_store("500 Internal Server Error", "oops".into()).await;
        use_store(&mut world, down);
        let after = sign(&world.service, &world.agent, "POST", &url, b"{}")
            .await
            .unwrap();
        assert_eq!(after, Membrane::Refused(STORE_UNREACHABLE.into()));
    }

    #[tokio::test]
    async fn a_guest_signs_as_the_host_and_a_bound_agent_as_itself() {
        let world = Bound::new(83).await;
        let guest = AgentContext::managed(crate::test_utils::create_test_user(&format!(
            "guest-{}@example.org",
            uuid::Uuid::new_v4().simple()
        )));
        assert_eq!(signing_agent(&guest).unwrap(), AgentContext::main_agent());
        assert_eq!(signing_agent(&world.agent).unwrap(), world.agent);
        assert_eq!(
            signing_agent(&AgentContext::main_agent()).unwrap(),
            AgentContext::main_agent()
        );
    }

    /// A seed whose identity store is `https://ids.example`.
    fn seed_with_store() -> crate::runtime_service::BootstrapSeed {
        let mut seed = crate::runtime_service::active_seed();
        seed.bootstrap_store_gateway = "https://gw.example".into();
        seed.link_server = "https://link.example".into();
        seed.identity_store.url = "https://ids.example".into();
        seed.hosting_index = "https://hosting.example".into();
        seed.identity_services = Some("https://services.example".into());
        seed.relay_login = Some("https://relay.example".into());
        seed
    }

    #[test]
    fn an_unvouched_identity_attaches_a_note_without_a_pass() {
        let url = url::Url::parse("https://ids.example/v1/notes/EKYabc").unwrap();
        assert_eq!(service_in(&seed_with_store(), "POST", &url), None);
    }

    #[test]
    fn an_unvouched_identity_revokes_a_device_without_a_pass() {
        let url = url::Url::parse("https://ids.example/v1/logs/EKYabc/events").unwrap();
        assert_eq!(service_in(&seed_with_store(), "POST", &url), None);
    }

    #[test]
    fn only_a_did_key_agent_record_at_the_store_needs_a_pass() {
        let seed = seed_with_store();
        let of =
            |method: &str, url: &str| service_in(&seed, method, &url::Url::parse(url).unwrap());
        assert_eq!(
            of("PUT", "https://ids.example/v1/agents/did:key:z6Mkabc"),
            Some(Service::IdentityStore)
        );
        assert_eq!(
            of("put", "https://ids.example/v1/agents/did%3Akey%3Az6Mkabc"),
            Some(Service::IdentityStore)
        );
        assert_eq!(
            of("PUT", "https://ids.example/v1/agents/did:scid:EKYabc"),
            None
        );
        assert_eq!(
            of("POST", "https://ids.example/v1/agents/did:key:z6Mkabc"),
            None
        );
        assert_eq!(of("POST", "https://ids.example/v1/offers/EKYabc"), None);
    }

    #[test]
    fn every_write_to_the_gateway_and_the_link_server_needs_a_pass_and_no_other_service() {
        let seed = seed_with_store();
        let of = |url: &str| service_in(&seed, "POST", &url::Url::parse(url).unwrap());
        assert_eq!(of("https://gw.example/object/k"), Some(Service::Gateway));
        assert_eq!(
            of("https://link.example/rooms/r/auth"),
            Some(Service::LinkServer)
        );
        // The identity services' vouch routes are for people without a pass; the index checks none.
        assert_eq!(of("https://services.example/api/vouch"), None);
        assert_eq!(of("https://hosting.example/hosts"), None);
        // Another port or host is another service.
        assert_eq!(of("https://link.example:8443/x"), None);
        assert_eq!(
            of("https://elsewhere.example/v1/agents/did:key:z6Mkabc"),
            None
        );
    }

    #[test]
    fn a_write_to_the_relay_login_needs_a_pass_and_a_seed_without_one_has_no_such_service() {
        let seed = seed_with_store();
        let of = |seed: &crate::runtime_service::BootstrapSeed, url: &str| {
            service_in(seed, "POST", &url::Url::parse(url).unwrap())
        };
        assert_eq!(
            of(&seed, "https://relay.example/v1/login"),
            Some(Service::RelayLogin)
        );
        // Another host or port is another service.
        assert_eq!(of(&seed, "https://relay.example:8443/v1/login"), None);
        assert_eq!(of(&seed, "https://relay-other.example/v1/login"), None);
        let mut without = seed;
        without.relay_login = None;
        assert_eq!(of(&without, "https://relay.example/v1/login"), None);
    }

    #[test]
    fn a_cleartext_url_for_an_https_service_is_no_service() {
        // The header would travel in the clear to whoever answers port 80.
        let seed = seed_with_store();
        let of =
            |method: &str, url: &str| service_in(&seed, method, &url::Url::parse(url).unwrap());
        assert_eq!(of("POST", "http://gw.example/object/k"), None);
        assert_eq!(of("POST", "http://link.example/rooms/r/auth"), None);
        assert_eq!(of("POST", "http://relay.example/v1/login"), None);
        assert_eq!(
            of("PUT", "http://ids.example/v1/agents/did:key:z6Mkabc"),
            None
        );
    }

    #[test]
    fn a_link_server_write_without_a_pass_goes_out_and_the_server_decides() {
        // A member signs in without a pass, so the store being away or a member who is not
        // vouched must not stop the write.
        for reason in [STORE_UNREACHABLE, "not-vouched"] {
            assert_eq!(
                without_pass(Service::LinkServer, reason.into()),
                Membrane::Bare(reason.into())
            );
        }
    }

    #[test]
    fn a_gateway_agent_record_or_relay_login_write_without_a_pass_does_not_go_out() {
        for service in [
            Service::Gateway,
            Service::IdentityStore,
            Service::RelayLogin,
        ] {
            assert_eq!(
                without_pass(service, "not-vouched".into()),
                Membrane::Refused("not-vouched".into())
            );
        }
    }

    #[test]
    fn a_non_http_seed_entry_is_no_service() {
        let mut seed = seed_with_store();
        seed.bootstrap_store_gateway = "ws://gw.example".into();
        assert_eq!(
            service_in(
                &seed,
                "POST",
                &url::Url::parse("http://gw.example/").unwrap()
            ),
            None
        );
    }

    #[test]
    fn authority_keeps_a_port_that_is_not_the_default() {
        let of = |text: &str| authority(&url::Url::parse(text).unwrap());
        assert_eq!(of("https://g.example/x").as_deref(), Some("g.example"));
        assert_eq!(of("https://g.example:443/x").as_deref(), Some("g.example"));
        assert_eq!(
            of("http://127.0.0.1:8787/").as_deref(),
            Some("127.0.0.1:8787")
        );
    }

    #[test]
    fn the_gateway_token_replaces_the_membrane_only_at_the_gateway() {
        assert_eq!(
            operator_credential(true, Some("t0k")),
            Some(Membrane::Authorization("Bearer t0k".into()))
        );
        assert_eq!(operator_credential(true, None), None);
        assert_eq!(operator_credential(true, Some("")), None);
        assert_eq!(operator_credential(false, Some("t0k")), None);
    }

    #[tokio::test]
    async fn a_read_and_a_foreign_host_get_no_header() {
        let agent = AgentContext::main_agent();
        assert_eq!(
            header_for(&agent, "GET", "https://example.org/x", b"").await,
            Membrane::Unsigned
        );
        assert_eq!(
            header_for(&agent, "POST", "https://example.org/x", b"{}").await,
            Membrane::Unsigned
        );
        assert_eq!(
            header_for(&agent, "POST", "not a url", b"{}").await,
            Membrane::Unsigned
        );
    }
}
