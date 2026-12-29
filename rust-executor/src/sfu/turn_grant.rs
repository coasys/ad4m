//! TURN credentials from the relay-login service.
//!
//! An executor without `sfu_ice_servers` does not hold a relay secret. The relay-login service of
//! the universe (the seed's `relayLogin`) does, and answers `POST /v1/login` to a request that
//! carries a membrane (`ad4m_identity_core::turn::TurnGrant`). [`TurnGrants`] makes that request
//! for an agent and keeps the answer until shortly before it expires, so `sfu.getConfig` sends
//! one request per agent and login, not one per call. A login lasts 12 hours. An agent that is
//! refused is asked again after one minute.
//!
//! Every failure gives an empty list, and the SDK then uses public STUN. A call never fails
//! because the service did: the cause goes to the log (never the credentials).

use std::collections::HashMap;
use std::future::Future;
use std::sync::{Mutex, PoisonError};
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use ad4m_identity_core::turn::{TurnGrant, TURN_CREDENTIAL_LIFETIME};

use super::types::IceServer;
use crate::agent::AgentContext;
use crate::identity::membrane::{self, Membrane, STORE_UNREACHABLE};

/// A cached grant is used until this long before its `expires_at`: the SDK keeps the
/// credentials of a session for its ICE restarts, so a grant that is about to expire is not
/// handed out.
const REFRESH_BEFORE_EXPIRY: Duration = Duration::from_secs(5 * 60);
/// How long the service may take to answer. `sfu.getConfig` waits for it.
const LOGIN_TIMEOUT: Duration = Duration::from_secs(5);
/// How long an agent that has no pass is left alone: the identity store decided it is not
/// vouched, and asking it again at every call would only repeat the answer. It is short: a person
/// who was refused, checks the email and tries again must get a relay soon.
const NO_PASS_ASK_AGAIN: Duration = Duration::from_secs(60);
/// The route, and the path the request is signed for.
const LOGIN_PATH: &str = "/v1/login";
/// The header of a request that carries a membrane.
const MEMBRANE_HEADER: &str = "x-coasys-membrane";
/// The cache key of the main agent.
const MAIN_AGENT: &str = "main";

/// The grants the relay-login service gave to the agents of this executor.
pub struct TurnGrants {
    /// Per agent (the DID of a managed agent, `main` for the main agent): its last grant.
    cached: Mutex<HashMap<String, TurnGrant>>,
    client: reqwest::Client,
}

impl Default for TurnGrants {
    fn default() -> Self {
        TurnGrants {
            cached: Mutex::default(),
            client: reqwest::Client::builder()
                .timeout(LOGIN_TIMEOUT)
                .redirect(reqwest::redirect::Policy::none())
                .build()
                .unwrap_or_default(),
        }
    }
}

fn unix(time: SystemTime) -> u64 {
    time.duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_secs()
}

impl TurnGrants {
    /// The relay entries `agent` may use at `now`: its login from the relay-login service of the
    /// seed, or none when the seed names no such service, the agent has no pass, the service
    /// does not admit it to the relay, or the service cannot be reached.
    pub async fn ice_servers(&self, agent: &AgentContext, now: SystemTime) -> Vec<IceServer> {
        let seed = crate::runtime_service::active_seed();
        self.ice_servers_from(seed.relay_login.as_deref(), agent, now, |url| async move {
            membrane::header_for(agent, "POST", &url, &[]).await
        })
        .await
    }

    /// [`Self::ice_servers`] for the relay-login service at `base`; `sign` gives the membrane of
    /// a `POST` to the URL it is called with.
    async fn ice_servers_from<S, F>(
        &self,
        base: Option<&str>,
        agent: &AgentContext,
        now: SystemTime,
        sign: S,
    ) -> Vec<IceServer>
    where
        S: FnOnce(String) -> F,
        F: Future<Output = Membrane>,
    {
        let Some(base) = base else {
            return Vec::new();
        };
        let key = agent.managed_did().unwrap_or(MAIN_AGENT);
        if let Some(grant) = self.fresh(key, now) {
            return into_ice_servers(grant);
        }
        let url = format!("{}{LOGIN_PATH}", base.trim_end_matches('/'));
        let header = match sign(url.clone()).await {
            Membrane::Header(header) => header,
            Membrane::Refused(reason) if reason == STORE_UNREACHABLE => {
                // No decision about the agent: the membrane backs off, and the next call asks.
                log::warn!("sfu: no TURN login: no pass, the identity store is unreachable");
                return Vec::new();
            }
            other => {
                // The store decided this agent has no pass (or it has no key that could get
                // one): an empty answer that holds like a short grant.
                log::debug!("sfu: no TURN login: the agent has no pass ({other:?})");
                let empty = TurnGrant {
                    ice_servers: Vec::new(),
                    // The refresh margin comes off a cached grant, so add it back: the empty
                    // answer holds for `NO_PASS_ASK_AGAIN`.
                    expires_at: unix(now + REFRESH_BEFORE_EXPIRY + NO_PASS_ASK_AGAIN),
                };
                self.cached
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner)
                    .insert(key.to_string(), empty);
                return Vec::new();
            }
        };
        match self.fetch(&url, &header).await {
            Ok(None) => {
                // No URL in a log line: a configured service URL may hold credentials.
                log::debug!("sfu: the relay-login service runs no TURN relay");
                Vec::new()
            }
            Ok(Some(mut grant)) => {
                // No answer is kept past the life of a login: an `expiresAt` far ahead would pin
                // this grant against every later one.
                grant.expires_at = grant.expires_at.min(unix(now + TURN_CREDENTIAL_LIFETIME));
                // Two fetches of one agent can cross: the grant that lasts longer stays, so an
                // older empty answer never replaces a newer relay login.
                let mut cached = self.cached.lock().unwrap_or_else(PoisonError::into_inner);
                let kept = cached
                    .entry(key.to_string())
                    .or_insert_with(|| grant.clone());
                if grant.expires_at > kept.expires_at {
                    *kept = grant;
                }
                into_ice_servers(kept.clone())
            }
            Err(cause) => {
                log::warn!("sfu: no TURN login from the relay-login service: {cause}");
                Vec::new()
            }
        }
    }

    /// The cached grant of `key`, when it holds for at least [`REFRESH_BEFORE_EXPIRY`] more.
    fn fresh(&self, key: &str, now: SystemTime) -> Option<TurnGrant> {
        self.cached
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .get(key)
            .filter(|grant| grant.expires_at > unix(now + REFRESH_BEFORE_EXPIRY))
            .cloned()
    }

    /// `POST` to the login `url` with the membrane `header`. `None`: the service runs no relay
    /// (`404`).
    async fn fetch(&self, url: &str, header: &str) -> Result<Option<TurnGrant>, String> {
        let reply = self
            .client
            .post(url)
            .header(MEMBRANE_HEADER, header)
            .send()
            .await
            .map_err(|e| e.without_url().to_string())?;
        let status = reply.status();
        if status == reqwest::StatusCode::NOT_FOUND {
            return Ok(None);
        }
        if !status.is_success() {
            return Err(format!("it answered {status}"));
        }
        reply
            .json::<TurnGrant>()
            .await
            .map(Some)
            .map_err(|e| format!("its answer cannot be read: {}", e.without_url()))
    }
}

fn into_ice_servers(grant: TurnGrant) -> Vec<IceServer> {
    grant
        .ice_servers
        .into_iter()
        .map(|server| IceServer {
            urls: server.urls,
            username: Some(server.username),
            credential: Some(server.credential),
        })
        .collect()
}

/// The warning at start for an executor that holds a relay secret in `sfu_ice_servers` and whose
/// seed also names a relay-login service: any entry in that list keeps the service from being
/// asked, so every member gets a relay login from the executor and the service's check of the
/// vouched identity never runs. None otherwise. It names no URL: a configured URL may hold
/// credentials.
pub fn relay_secret_warning(
    relay_login: Option<&str>,
    ice_servers: &[super::ice_servers::IceServerSetting],
) -> Option<String> {
    relay_login?;
    ice_servers
        .iter()
        .any(|server| server.secret.is_some())
        .then(|| {
            "sfu: sfu_ice_servers holds a relay secret, so this executor gives every member a \
             TURN login and the relay-login service never checks that the identity is vouched. \
             Clear sfu_ice_servers to use the relay-login service: any entry in it, a STUN \
             entry too, keeps the service from being asked."
                .to_string()
        })
}

#[cfg(test)]
mod tests {
    use super::*;
    use ad4m_identity_core::turn::RelayServer;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::Arc;
    use tokio::io::{AsyncReadExt, AsyncWriteExt};

    const URLS: [&str; 2] = [
        "turn:turn.example.org:3478?transport=udp",
        "turns:turn.example.org:443?transport=tcp",
    ];

    fn grant_expiring(expires_at: u64, password: &str) -> TurnGrant {
        TurnGrant {
            ice_servers: vec![RelayServer {
                urls: URLS.iter().map(|u| u.to_string()).collect(),
                username: format!("{expires_at}:did:example"),
                credential: password.into(),
            }],
            expires_at,
        }
    }

    type Seen = Vec<(String, Option<String>, Option<String>)>;

    /// A relay-login service on loopback that answers every request with `status` and `body`,
    /// and keeps the request line, the `X-Coasys-Membrane` and the `X-Coasys-Request` header of
    /// each.
    struct Service {
        base: String,
        seen: Arc<Mutex<Seen>>,
    }

    impl Service {
        async fn start(status: &'static str, body: String) -> Service {
            let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
            let base = format!("http://{}", listener.local_addr().unwrap());
            let seen = Arc::new(Mutex::new(Vec::new()));
            let log = seen.clone();
            tokio::spawn(async move {
                while let Ok((mut socket, _)) = listener.accept().await {
                    let mut head = Vec::new();
                    let mut buf = [0u8; 4096];
                    while !head.windows(4).any(|w| w == b"\r\n\r\n") {
                        match socket.read(&mut buf).await {
                            Ok(0) | Err(_) => break,
                            Ok(n) => head.extend_from_slice(&buf[..n]),
                        }
                    }
                    let text = String::from_utf8_lossy(&head).to_string();
                    let header = |name: &str| {
                        text.lines().find_map(|line| {
                            let (key, value) = line.split_once(':')?;
                            key.eq_ignore_ascii_case(name)
                                .then(|| value.trim().to_string())
                        })
                    };
                    log.lock().unwrap().push((
                        text.lines().next().unwrap_or_default().to_string(),
                        header("x-coasys-membrane"),
                        header("x-coasys-request"),
                    ));
                    let answer = format!(
                        "HTTP/1.1 {status}\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
                        body.len()
                    );
                    let _ = socket.write_all(answer.as_bytes()).await;
                    let _ = socket.shutdown().await;
                }
            });
            Service { base, seen }
        }

        async fn granting(grant: &TurnGrant) -> Service {
            Service::start("200 OK", serde_json::to_string(grant).unwrap()).await
        }

        fn requests(&self) -> usize {
            self.seen.lock().unwrap().len()
        }
    }

    /// A signer that answers `membrane`, counts its calls and keeps the URLs it was asked for.
    #[derive(Clone)]
    struct Signer {
        membrane: Membrane,
        asked: Arc<Mutex<Vec<String>>>,
        calls: Arc<AtomicUsize>,
    }

    impl Signer {
        fn answering(membrane: Membrane) -> Signer {
            Signer {
                membrane,
                asked: Arc::default(),
                calls: Arc::default(),
            }
        }

        fn passing() -> Signer {
            Signer::answering(Membrane::Header("pass-header".into()))
        }

        fn calls(&self) -> usize {
            self.calls.load(Ordering::SeqCst)
        }

        async fn sign(&self, url: String) -> Membrane {
            self.calls.fetch_add(1, Ordering::SeqCst);
            self.asked.lock().unwrap().push(url);
            self.membrane.clone()
        }
    }

    fn at(secs: u64) -> SystemTime {
        UNIX_EPOCH + Duration::from_secs(secs)
    }

    async fn ask(
        grants: &TurnGrants,
        base: Option<&str>,
        signer: &Signer,
        now: SystemTime,
    ) -> Vec<IceServer> {
        grants
            .ice_servers_from(base, &AgentContext::main_agent(), now, |url| {
                signer.sign(url)
            })
            .await
    }

    #[test]
    fn a_relay_secret_beside_a_relay_login_service_warns_at_start() {
        let setting = |secret: Option<&str>| super::super::ice_servers::IceServerSetting {
            urls: vec![URLS[0].into()],
            username: None,
            credential: None,
            secret: secret.map(Into::into),
        };
        let relay = Some("https://user:pass@relay.example/?token=marker");
        let warning = relay_secret_warning(relay, &[setting(None), setting(Some("s3cret"))])
            .expect("a warning");
        for part in ["relay.example", "user:pass", "token=marker"] {
            assert!(
                !warning.contains(part),
                "the warning names no URL: {warning}"
            );
        }
        assert!(
            !warning.contains("s3cret"),
            "the warning never quotes the secret"
        );
        assert_eq!(relay_secret_warning(None, &[setting(Some("s3cret"))]), None);
        assert_eq!(relay_secret_warning(relay, &[setting(None)]), None);
        assert_eq!(relay_secret_warning(relay, &[]), None);
    }

    #[tokio::test]
    async fn the_login_of_the_service_becomes_the_ice_servers_and_is_kept_until_shortly_before_it_expires(
    ) {
        let service = Service::granting(&grant_expiring(100_000, "relay-password")).await;
        let signer = Signer::passing();
        let grants = TurnGrants::default();

        let first = ask(&grants, Some(&service.base), &signer, at(20_000)).await;
        assert_eq!(first.len(), 1);
        assert_eq!(first[0].urls, URLS);
        assert_eq!(first[0].username.as_deref(), Some("100000:did:example"));
        assert_eq!(first[0].credential.as_deref(), Some("relay-password"));
        assert_eq!(service.requests(), 1);
        // One POST of the login route, with the membrane the signer gave, and no store-signed
        // request.
        assert_eq!(
            *service.seen.lock().unwrap(),
            vec![(
                "POST /v1/login HTTP/1.1".to_string(),
                Some("pass-header".to_string()),
                None
            )]
        );
        assert_eq!(
            *signer.asked.lock().unwrap(),
            vec![format!("{}/v1/login", service.base)]
        );

        // Still good more than five minutes before it expires: no second request.
        let again = ask(&grants, Some(&service.base), &signer, at(99_000)).await;
        assert_eq!(again[0].credential.as_deref(), Some("relay-password"));
        assert_eq!(service.requests(), 1);
        assert_eq!(signer.calls(), 1);

        // Within five minutes of its expiry: the service is asked again.
        ask(&grants, Some(&service.base), &signer, at(100_000 - 299)).await;
        assert_eq!(service.requests(), 2);
    }

    #[tokio::test]
    async fn a_base_with_a_trailing_slash_names_the_same_route() {
        let service = Service::granting(&grant_expiring(100_000, "x")).await;
        let signer = Signer::passing();
        let base = format!("{}/", service.base);
        ask(&TurnGrants::default(), Some(&base), &signer, at(10)).await;
        assert_eq!(
            *signer.asked.lock().unwrap(),
            vec![format!("{}/v1/login", service.base)]
        );
    }

    /// Two fetches of one agent cross: an answer that ends sooner than the kept grant (an older
    /// decision) does not replace it.
    #[tokio::test]
    async fn an_answer_that_ends_sooner_does_not_replace_the_kept_grant() {
        let older = TurnGrant {
            ice_servers: Vec::new(),
            expires_at: 50_000,
        };
        let service = Service::granting(&older).await;
        let signer = Signer::passing();
        let grants = TurnGrants::default();
        grants.cached.lock().unwrap().insert(
            MAIN_AGENT.to_string(),
            grant_expiring(100_000, "relay-password"),
        );

        // Within five minutes of the kept grant's expiry, so the service is asked.
        let servers = ask(&grants, Some(&service.base), &signer, at(100_000 - 200)).await;
        assert_eq!(service.requests(), 1);
        assert_eq!(servers.len(), 1);
        assert_eq!(servers[0].credential.as_deref(), Some("relay-password"));
    }

    #[tokio::test]
    async fn an_answer_that_ends_after_a_login_lifetime_is_kept_only_for_that_lifetime() {
        let far = TurnGrant {
            ice_servers: Vec::new(),
            expires_at: u64::MAX,
        };
        let service = Service::granting(&far).await;
        let grants = TurnGrants::default();
        let now = at(10);
        ask(&grants, Some(&service.base), &Signer::passing(), now).await;
        let kept = grants
            .cached
            .lock()
            .unwrap()
            .values()
            .next()
            .unwrap()
            .expires_at;
        assert_eq!(kept, unix(now + TURN_CREDENTIAL_LIFETIME));
    }

    #[tokio::test]
    async fn a_service_that_fails_gives_an_empty_list_and_is_asked_again() {
        let service = Service::start("500 Internal Server Error", String::new()).await;
        let signer = Signer::passing();
        let grants = TurnGrants::default();
        for asked in 1..=2 {
            let servers = ask(&grants, Some(&service.base), &signer, at(10)).await;
            assert!(servers.is_empty());
            assert_eq!(service.requests(), asked);
        }
    }

    #[tokio::test]
    async fn a_service_without_a_relay_or_with_a_garbled_answer_gives_an_empty_list() {
        for (status, body) in [
            ("404 Not Found", "{\"error\":\"no-relay\"}"),
            ("200 OK", "<html>"),
        ] {
            let service = Service::start(status, body.into()).await;
            let servers = ask(
                &TurnGrants::default(),
                Some(&service.base),
                &Signer::passing(),
                at(10),
            )
            .await;
            assert!(servers.is_empty(), "{status}");
            assert_eq!(service.requests(), 1);
        }
    }

    /// The service refuses a pass it cannot check (`401`): no relay, asked again later.
    #[tokio::test]
    async fn a_membrane_the_service_refuses_gives_an_empty_list() {
        let service = Service::start(
            "401 Unauthorized",
            "{\"error\":\"membrane-required\",\"reason\":\"pass-expired\"}".into(),
        )
        .await;
        let servers = ask(
            &TurnGrants::default(),
            Some(&service.base),
            &Signer::passing(),
            at(10),
        )
        .await;
        assert!(servers.is_empty());
        assert_eq!(service.requests(), 1);
    }

    #[tokio::test]
    async fn an_unreachable_service_gives_an_empty_list() {
        let servers = ask(
            &TurnGrants::default(),
            Some("http://127.0.0.1:9"),
            &Signer::passing(),
            at(10),
        )
        .await;
        assert!(servers.is_empty());
    }

    /// An identity that is not vouched gets no pass: the relay-login service is not asked, and
    /// the empty answer holds for one minute.
    #[tokio::test]
    async fn a_refused_or_unsigned_agent_asks_nobody_and_is_asked_again_after_a_minute() {
        for membrane in [
            Membrane::Refused("not-vouched".into()),
            Membrane::Refused("denied".into()),
            Membrane::Unsigned,
        ] {
            let service = Service::granting(&grant_expiring(100_000, "x")).await;
            let signer = Signer::answering(membrane.clone());
            let grants = TurnGrants::default();

            assert!(ask(&grants, Some(&service.base), &signer, at(1_000))
                .await
                .is_empty());
            assert_eq!(signer.calls(), 1, "{membrane:?}");
            // The empty answer holds for one minute.
            assert!(ask(&grants, Some(&service.base), &signer, at(1_000 + 30))
                .await
                .is_empty());
            assert_eq!(signer.calls(), 1, "{membrane:?}: kept");
            assert!(ask(&grants, Some(&service.base), &signer, at(1_000 + 70))
                .await
                .is_empty());
            assert_eq!(signer.calls(), 2, "{membrane:?}: asked again");
            assert_eq!(service.requests(), 0, "{membrane:?}: no request goes out");
        }
    }

    /// A store that is away is no decision about the identity: the next call asks again.
    #[tokio::test]
    async fn a_pass_that_could_not_be_asked_for_is_not_kept() {
        let service = Service::granting(&grant_expiring(100_000, "x")).await;
        let signer = Signer::answering(Membrane::Refused(STORE_UNREACHABLE.into()));
        let grants = TurnGrants::default();
        for calls in 1..=2 {
            assert!(ask(&grants, Some(&service.base), &signer, at(1_000))
                .await
                .is_empty());
            assert_eq!(signer.calls(), calls);
        }
        assert_eq!(service.requests(), 0);
    }

    #[tokio::test]
    async fn a_seed_without_a_relay_login_asks_nobody() {
        let signer = Signer::passing();
        assert!(ask(&TurnGrants::default(), None, &signer, at(10))
            .await
            .is_empty());
        assert_eq!(signer.calls(), 0);
    }

    #[tokio::test]
    async fn each_agent_has_its_own_grant() {
        let service = Service::granting(&grant_expiring(100_000, "relay-password")).await;
        let signer = Signer::passing();
        let grants = TurnGrants::default();
        let guest = AgentContext::Managed {
            did: "did:key:guest".into(),
        };
        let main = AgentContext::main_agent();
        for agent in [&main, &guest, &main, &guest] {
            let servers = grants
                .ice_servers_from(Some(&service.base), agent, at(10), |url| signer.sign(url))
                .await;
            assert_eq!(servers.len(), 1);
        }
        assert_eq!(service.requests(), 2);
    }
}
