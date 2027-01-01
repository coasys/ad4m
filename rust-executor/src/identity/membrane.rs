//! The membrane header of a language's write to the universe's own services.
//!
//! One rule: a write (any method but `GET`, `HEAD` and `OPTIONS`) to a service that the active
//! seed names ([`crate::runtime_service::BootstrapSeed::service_urls`]: same scheme and authority) carries
//! `X-Coasys-Membrane` (`ad4m_identity_core::membrane`) when the agent can get a pass. The header
//! holds a pass that the identity store signed for a vouched identity, and a request signature by
//! the device key the pass names. Any language may write to these services, so the rule does not
//! name one. A service that needs no pass for a route ignores the header. A language does not
//! build the header: the fetch of every language runtime asks [`header_for`] for each write
//! (`js_core/language_bootstrap.js`), so the bundles of the bootstrap languages stay as they are.
//!
//! A pass opens a door; it is never a login. It shows that a vouched identity stands behind a
//! write, and nothing more: any language signs through this fetch, also one that came with a
//! joined space, so no service may take a pass in place of its own proof of who may act.
//!
//! Whose key signs:
//!
//! - the agent the call runs for, when it is bound to an identity through a device key valid
//!   at the trusted seq, a bot key included ([`IdentityService::pass_position`]);
//! - the main agent (the host), for a guest: a managed agent bound to no identity;
//! - nobody, for an agent bound to no identity, whose key is no valid device key, or whose key
//!   is a sign-in key (the store gives it no pass): the write goes out as it is
//!   ([`Membrane::Unsigned`]).
//!
//! A pass comes from `POST /v1/pass` at the identity store, kept for each signing agent and
//! asked again [`RENEW_BEFORE_S`] before it ends. That request goes out from this module, not
//! through [`header_for`], so it never asks for a pass. When the store refuses (`not-vouched`,
//! `sign-in-key`, `denied`), or gives no answer it can read ([`STORE_UNREACHABLE`]), the write
//! still goes out, without the header, as [`Membrane::Bare`] with that reason. The service
//! decides: one that needs a pass answers `401 membrane-required`, and the fetch gives that
//! answer the store's reason in place of `missing`
//! (`js_core/language_bootstrap.js`). A service that needs none takes the write, so a person who
//! is not vouched yet can still attach a vouching note or revoke a device, and a store that is
//! away stops no write that needs no pass. An agent that still holds a pass that has not ended
//! uses it when the store is away; only a refusal drops it. The wait for a pass is at most
//! [`PASS_TIMEOUT`], and a store that did not answer is not asked again for
//! [`UNREACHABLE_FOR_S`]. A refusal is kept for the key it was given for, for [`REFUSED_FOR_S`]:
//! every write in that time answers `Bare` with its reason, without a request to the store.
//! [`forget_refusal`] drops it when this executor appends events to the identity's log (a
//! vouching note), so a person who was just vouched does not wait.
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

/// After the store refused a key a pass, the store is not asked again for this key for this many
/// seconds, and every write answers with the refusal's reason. Short: a person who was just
/// vouched must not wait long ([`forget_refusal`] ends the wait at once for a note this executor
/// attaches).
const REFUSED_FOR_S: u64 = 60;

/// The reason of a write that goes out bare because the identity store gave no pass and no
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
    /// Send the write as it is: it goes to no service of the seed, or this agent has no key that
    /// can ask for a pass, so there is no reason to give.
    Unsigned,
    /// Send the write without a header, and let the service decide: the identity store gave no
    /// pass, for this reason. When the service answers `membrane-required`, the answer carries
    /// this reason.
    Bare(String),
}

#[derive(Clone)]
struct Held {
    pass: MembranePass,
    sig: String,
}

/// A refusal of the store, kept for the key it was given for.
struct Refused {
    reason: String,
    key: ad4m_identity_core::Multikey,
    until: u64,
}

/// What one signing agent holds: its pass, the refusal of the store that is still kept, and
/// until when the store is taken as unreachable.
#[derive(Default)]
struct Holding {
    held: Option<Held>,
    refused: Option<Refused>,
    unreachable_until: u64,
}

type Slot = Arc<tokio::sync::Mutex<Holding>>;

/// The passes held, one slot for each signing agent. A slot's lock covers the fetch of its
/// pass, so concurrent writes of one agent ask the store once.
fn slots() -> &'static Mutex<HashMap<String, Slot>> {
    static SLOTS: OnceLock<Mutex<HashMap<String, Slot>>> = OnceLock::new();
    SLOTS.get_or_init(Default::default)
}

/// Drops the refusal that is kept for the identity `did`, so the next write asks the store for a
/// pass. Called when this executor appends events to the log of `did` (a vouching note, a new
/// device key), which can change the store's answer.
pub async fn forget_refusal(did: &str) {
    let slot = slots().lock().unwrap().get(did).cloned();
    if let Some(slot) = slot {
        slot.lock().await.refused = None;
    }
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

/// True when `url` is a service that `seed` names ([`crate::runtime_service::BootstrapSeed::service_urls`]).
fn is_seed_service(seed: &crate::runtime_service::BootstrapSeed, url: &url::Url) -> bool {
    seed.service_urls().any(|service| names(service, url))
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

/// The device position of the key that signs for `agent` ([`signing_agent`]): `None` when it
/// speaks for no identity.
async fn signing_position(
    identity: &IdentityService,
    agent: &AgentContext,
) -> Result<Option<DevicePosition>, String> {
    let signer = signing_agent(agent)?;
    identity.pass_position(&signer).await.map_err(|e| e.message)
}

/// The identity (`did`) whose pass the membrane of a write of `agent` carries: the one
/// [`header_for`] signs for. `Ok(None)` when no key of it speaks for an identity, or the identity
/// module is not up; `Err` when its position could not be read (a cache or database failure),
/// which is no answer about the identity.
pub async fn identity_for(agent: &AgentContext) -> Result<Option<String>, String> {
    let Ok(identity) = super::service() else {
        return Ok(None);
    };
    Ok(signing_position(&identity, agent)
        .await?
        .map(|position| position.did))
}

/// What a write of `agent` to `url` carries, for the active seed ([`header_in`]).
pub async fn header_for(agent: &AgentContext, method: &str, url: &str, body: &[u8]) -> Membrane {
    header_in(
        &crate::runtime_service::active_seed(),
        super::service().map_err(|e| e.message),
        std::env::var(GATEWAY_TOKEN_ENV).ok().as_deref(),
        agent,
        method,
        url,
        body,
    )
    .await
}

/// What a write of `agent` to `url` carries, for `seed`, the identity module `identity` and the
/// gateway's operator token `gateway_token`. `Unsigned` for any URL that is no service of the
/// seed, and for a read.
async fn header_in(
    seed: &crate::runtime_service::BootstrapSeed,
    identity: Result<Arc<IdentityService>, String>,
    gateway_token: Option<&str>,
    agent: &AgentContext,
    method: &str,
    url: &str,
    body: &[u8],
) -> Membrane {
    let Ok(url) = url::Url::parse(url) else {
        return Membrane::Unsigned;
    };
    if matches!(
        method.to_ascii_uppercase().as_str(),
        "GET" | "HEAD" | "OPTIONS"
    ) || !is_seed_service(seed, &url)
    {
        return Membrane::Unsigned;
    }
    if let Some(credential) =
        operator_credential(names(&seed.bootstrap_store_gateway, &url), gateway_token)
    {
        return credential;
    }
    let signed = match identity {
        Ok(identity) => sign(&identity, agent, method, &url, body).await,
        Err(why) => Err(why),
    };
    match signed {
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
    let Some(position) = signing_position(identity, agent).await? else {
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
        holding.refused = holding.refused.take().filter(|refused| refused.until > now);
        if let Some(refused) = holding
            .refused
            .as_ref()
            .filter(|refused| refused.key == position.key)
        {
            return Ok(Membrane::Bare(refused.reason.clone()));
        }
        let renew = holding
            .held
            .as_ref()
            .is_none_or(|held| held.pass.exp <= now + RENEW_BEFORE_S);
        if renew && holding.unreachable_until <= now {
            match fetch_pass(&store, &position).await {
                Ok(Fetched::Pass(pass)) => holding.held = Some(pass),
                Ok(Fetched::Refused(reason)) => {
                    holding.held = None;
                    holding.refused = Some(Refused {
                        reason: reason.clone(),
                        key: position.key.clone(),
                        until: now + REFUSED_FOR_S,
                    });
                    return Ok(Membrane::Bare(reason));
                }
                Err(why) => {
                    log::warn!("membrane: no pass for {}: {why}", position.did);
                    holding.unreachable_until = now + UNREACHABLE_FOR_S;
                }
            }
        }
        match holding.held.clone() {
            Some(held) => held,
            None => return Ok(Membrane::Bare(STORE_UNREACHABLE.into())),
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
    async fn a_store_refusal_gives_bare_with_its_reason() {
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
        assert_eq!(answer, Membrane::Bare("not-vouched".into()));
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
        assert_eq!(answer, Membrane::Bare(STORE_UNREACHABLE.into()));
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
        assert_eq!(answer, Membrane::Bare(STORE_UNREACHABLE.into()));
        // Well inside the 10 s that `httpFetch` gives the whole write, so a bare write still
        // has time to reach its service.
        assert!(started.elapsed() < Duration::from_secs(5));
        let again = std::time::Instant::now();
        let answer = sign(&world.service, &world.agent, "POST", &url, b"{}")
            .await
            .unwrap();
        assert_eq!(answer, Membrane::Bare(STORE_UNREACHABLE.into()));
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
        assert_eq!(refused, Membrane::Bare("denied".into()));
        // The refusal ends: the dropped pass does not come back while the store is away.
        let position = world
            .service
            .device_position(&world.agent)
            .await
            .unwrap()
            .unwrap();
        forget_refusal(&position.did).await;
        let (down, _) = mock_store("500 Internal Server Error", "oops".into()).await;
        use_store(&mut world, down);
        let after = sign(&world.service, &world.agent, "POST", &url, b"{}")
            .await
            .unwrap();
        assert_eq!(after, Membrane::Bare(STORE_UNREACHABLE.into()));
    }

    /// The slot of the identity at `position`.
    fn slot_of(position: &DevicePosition) -> Slot {
        slots().lock().unwrap()[&position.did].clone()
    }

    #[tokio::test]
    async fn a_refusal_is_kept_so_that_the_next_writes_do_not_ask_the_store() {
        let mut world = Bound::new(87).await;
        let (store, seen) = mock_store(
            "403 Forbidden",
            r#"{"error":"not-vouched","detail":"no note"}"#.into(),
        )
        .await;
        use_store(&mut world, store);
        let url = url::Url::parse("http://g.example/").unwrap();
        for _ in 0..2 {
            let answer = sign(&world.service, &world.agent, "POST", &url, b"{}")
                .await
                .unwrap();
            assert_eq!(answer, Membrane::Bare("not-vouched".into()));
        }
        assert_eq!(
            seen.lock().unwrap().len(),
            1,
            "one pass request for two writes"
        );
    }

    #[tokio::test]
    async fn a_forgotten_refusal_and_an_ended_one_are_asked_again() {
        let mut world = Bound::new(88).await;
        let (store, seen) = mock_store(
            "403 Forbidden",
            r#"{"error":"not-vouched","detail":"no note"}"#.into(),
        )
        .await;
        use_store(&mut world, store);
        let url = url::Url::parse("http://g.example/").unwrap();
        let position = world
            .service
            .device_position(&world.agent)
            .await
            .unwrap()
            .unwrap();
        let write = || sign(&world.service, &world.agent, "POST", &url, b"{}");
        write().await.unwrap();
        write().await.unwrap();
        assert_eq!(seen.lock().unwrap().len(), 1);

        forget_refusal(&position.did).await;
        assert_eq!(write().await.unwrap(), Membrane::Bare("not-vouched".into()));
        assert_eq!(
            seen.lock().unwrap().len(),
            2,
            "asked again after the forget"
        );

        let slot = slot_of(&position);
        slot.lock().await.refused.as_mut().unwrap().until = now() - 1;
        write().await.unwrap();
        assert_eq!(
            seen.lock().unwrap().len(),
            3,
            "asked again after REFUSED_FOR_S"
        );

        // A refusal given for another key does not stand for this one.
        let other = "z6MkAnotherKey".to_string();
        slot.lock().await.refused.as_mut().unwrap().key = other;
        write().await.unwrap();
        assert_eq!(
            seen.lock().unwrap().len(),
            4,
            "asked again for a changed key"
        );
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
        seed.identity_services = Some("https://services.example".into());
        seed.relay_login = Some("https://relay.example".into());
        seed
    }

    /// Every service URL of `seed_with_store`, with a write path of each.
    const SERVICE_WRITES: [&str; 7] = [
        "https://gw.example/object/k",
        "https://link.example/rooms/r/auth",
        "https://ids.example/v1/notes/EKYabc",
        "https://ids.example/v1/agents/did:key:z6Mkabc",
        "https://services.example/api/vouch",
        "https://services.example/api/unyt/join",
        "https://relay.example/v1/login",
    ];

    #[test]
    fn every_service_url_of_the_seed_is_a_service_and_no_other_url() {
        let seed = seed_with_store();
        let is = |url: &str| is_seed_service(&seed, &url::Url::parse(url).unwrap());
        for url in SERVICE_WRITES {
            assert!(is(url), "{url}");
        }
        // Another host or port is another service.
        assert!(!is("https://link.example:8443/x"));
        assert!(!is("https://relay-other.example/v1/login"));
        assert!(!is("https://example.org/v1/agents/did:key:z6Mkabc"));
        // The header would travel in the clear to whoever answers port 80.
        assert!(!is("http://gw.example/object/k"));
        assert!(!is("http://ids.example/v1/notes/EKYabc"));
        assert!(!is("http://relay.example/v1/login"));
    }

    #[test]
    fn a_service_that_the_seed_does_not_name_is_no_service() {
        let mut seed = seed_with_store();
        seed.relay_login = None;
        seed.identity_services = None;
        let is = |url: &str| is_seed_service(&seed, &url::Url::parse(url).unwrap());
        assert!(!is("https://relay.example/v1/login"));
        assert!(!is("https://services.example/api/vouch"));
        assert!(is("https://gw.example/object/k"));
        seed.bootstrap_store_gateway = "ws://gw.example".into();
        assert!(!is_seed_service(
            &seed,
            &url::Url::parse("http://gw.example/").unwrap()
        ));
    }

    /// `header_in` of `world`'s agent for a `POST` to `url`, with `token` as the gateway token.
    async fn post(world: &Bound, url: &str, token: Option<&str>) -> Membrane {
        header_in(
            &seed_with_store(),
            Ok(world.service.clone()),
            token,
            &world.agent,
            "POST",
            url,
            b"{}",
        )
        .await
    }

    #[tokio::test]
    async fn a_write_to_any_service_of_the_seed_carries_a_header_when_the_agent_has_a_pass() {
        let mut world = Bound::new(87).await;
        let store = store_with_pass(&world, now() + 3300).await;
        use_store(&mut world, store);
        for url in SERVICE_WRITES {
            assert!(
                matches!(post(&world, url, None).await, Membrane::Header(_)),
                "{url}"
            );
        }
        // A `PUT` too, and a store write that carries its own signed request.
        let put = header_in(
            &seed_with_store(),
            Ok(world.service.clone()),
            None,
            &world.agent,
            "put",
            "https://ids.example/v1/agents/did:key:z6Mkabc",
            b"{}",
        )
        .await;
        assert!(matches!(put, Membrane::Header(_)));
    }

    #[tokio::test]
    async fn a_write_to_another_url_and_a_read_get_no_header() {
        let mut world = Bound::new(88).await;
        let store = store_with_pass(&world, now() + 3300).await;
        use_store(&mut world, store);
        for url in [
            "https://example.org/object/k",
            "http://gw.example/object/k",
            "https://link.example:8443/rooms/r/auth",
        ] {
            assert_eq!(post(&world, url, None).await, Membrane::Unsigned, "{url}");
        }
        for method in ["GET", "head", "OPTIONS"] {
            let answer = header_in(
                &seed_with_store(),
                Ok(world.service.clone()),
                None,
                &world.agent,
                method,
                "https://gw.example/object/k",
                b"",
            )
            .await;
            assert_eq!(answer, Membrane::Unsigned, "{method}");
        }
    }

    #[tokio::test]
    async fn a_refusal_gives_bare_with_the_reason_for_every_service() {
        let mut world = Bound::new(89).await;
        let (store, _) = mock_store(
            "403 Forbidden",
            r#"{"error":"not-vouched","detail":"no note"}"#.into(),
        )
        .await;
        use_store(&mut world, store);
        for url in SERVICE_WRITES {
            assert_eq!(
                post(&world, url, None).await,
                Membrane::Bare("not-vouched".into()),
                "{url}"
            );
        }
    }

    #[tokio::test]
    async fn a_store_that_is_away_gives_bare_store_unreachable_for_every_service() {
        let mut world = Bound::new(90).await;
        let (store, _) = mock_store("500 Internal Server Error", "oops".into()).await;
        use_store(&mut world, store);
        for url in SERVICE_WRITES {
            assert_eq!(
                post(&world, url, None).await,
                Membrane::Bare(STORE_UNREACHABLE.into()),
                "{url}"
            );
        }
    }

    /// A store that answers every pass request with a pass for the key of `world`, whatever
    /// its marks.
    async fn store_with_pass_for_key(world: &Bound) -> (String, Arc<Mutex<Vec<String>>>) {
        let pass = MembranePass {
            did: ad4m_identity_core::did_of(&world.log.scid()),
            key: world.key.clone(),
            exp: now() + 3300,
        };
        let sig = sign_pass(&pass, |bytes| store_key().sign(bytes).to_bytes()).unwrap();
        mock_store(
            "200 OK",
            serde_json::json!({ "pass": pass, "sig": sig }).to_string(),
        )
        .await
    }

    /// The store gives a bot key of a vouched identity a pass, so a bot's write carries the
    /// header; the bot still speaks for no person.
    #[tokio::test]
    async fn a_bot_key_gets_a_pass_and_its_write_a_header() {
        let mut world = Bound::with_life(93, ad4m_identity_core::KeyLife::Bot).await;
        assert!(
            world
                .service
                .device_position(&world.agent)
                .await
                .unwrap()
                .is_none(),
            "a bot does not write for the person"
        );
        let (store, seen) = store_with_pass_for_key(&world).await;
        use_store(&mut world, store);
        let url = url::Url::parse("http://g.example/object/k").unwrap();
        let answer = sign(&world.service, &world.agent, "POST", &url, b"{}")
            .await
            .unwrap();
        let Membrane::Header(header) = answer else {
            panic!("a bot of a vouched identity gets a header, not {answer:?}");
        };
        let store_keys = [ad4m_hash_chain::encode_ed25519_multikey(
            store_key().verifying_key().as_bytes(),
        )];
        let verified = verify_header(
            &header,
            &Expected {
                aud: "g.example",
                method: "POST",
                path: "/object/k",
                body: b"{}",
                now: now(),
                store_keys: &store_keys,
            },
        )
        .unwrap();
        assert_eq!(verified.did, ad4m_identity_core::did_of(&world.log.scid()));
        assert_eq!(verified.key, world.key);
        let asked = seen.lock().unwrap().clone();
        assert_eq!(asked.len(), 1);
        let sent = base64::engine::general_purpose::URL_SAFE_NO_PAD
            .decode(&asked[0])
            .unwrap();
        let sent: serde_json::Value = serde_json::from_slice(&sent).unwrap();
        assert_eq!(sent["req"]["path"], "/v1/pass");
        assert_eq!(sent["req"]["keyId"], "d2");
    }

    /// A sign-in key gets no pass from the store, so the executor does not ask: the write goes
    /// out unsigned.
    #[tokio::test]
    async fn a_sign_in_key_asks_for_no_pass() {
        let mut world = Bound::with_life(94, ad4m_identity_core::KeyLife::SignIn).await;
        let (store, seen) = store_with_pass_for_key(&world).await;
        use_store(&mut world, store);
        let url = url::Url::parse("http://g.example/object/k").unwrap();
        let answer = sign(&world.service, &world.agent, "POST", &url, b"{}")
            .await
            .unwrap();
        assert_eq!(answer, Membrane::Unsigned);
        assert!(seen.lock().unwrap().is_empty(), "the store is not asked");
    }

    #[tokio::test]
    async fn no_identity_module_means_no_reason_and_an_unsigned_write() {
        let world = Bound::new(91).await;
        let answer = header_in(
            &seed_with_store(),
            Err("unavailable".into()),
            None,
            &world.agent,
            "POST",
            "https://gw.example/object/k",
            b"{}",
        )
        .await;
        assert_eq!(answer, Membrane::Unsigned);
    }

    #[tokio::test]
    async fn the_gateway_token_applies_only_to_a_write_to_the_gateway() {
        let mut world = Bound::new(92).await;
        let store = store_with_pass(&world, now() + 3300).await;
        use_store(&mut world, store);
        assert_eq!(
            post(&world, "https://gw.example/object/k", Some("t0k")).await,
            Membrane::Authorization("Bearer t0k".into())
        );
        for url in SERVICE_WRITES.into_iter().filter(|u| !u.contains("gw.")) {
            assert!(
                matches!(post(&world, url, Some("t0k")).await, Membrane::Header(_)),
                "{url}"
            );
        }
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
