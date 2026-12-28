//! TURN credentials from the identity store.
//!
//! An executor without `sfu_ice_servers` does not hold a relay secret. The identity store of the
//! network does, and answers `POST /v1/turn` to a request signed by an identity's device key
//! (`ad4m_identity_core::turn::TurnGrant`). [`TurnGrants`] makes that request for an agent and
//! keeps the answer until shortly before it expires, so `sfu.getConfig` sends one request per
//! agent and day, not one per call.
//!
//! Every failure gives an empty list, and the SDK then uses public STUN. A call never fails
//! because the store did: the cause goes to the log (never the credentials).

use std::collections::HashMap;
use std::sync::{Mutex, PoisonError};
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use ad4m_identity_core::turn::{TurnGrant, TURN_CREDENTIAL_LIFETIME};

use super::types::IceServer;
use crate::agent::AgentContext;
use crate::identity::service::{store_base, IdentityService};

/// A cached grant is used until this long before its `expires_at`: the SDK keeps the
/// credentials of a session for its ICE restarts, so a grant that is about to expire is not
/// handed out.
const REFRESH_BEFORE_EXPIRY: Duration = Duration::from_secs(5 * 60);
/// How long the store may take to answer. `sfu.getConfig` waits for it.
const STORE_TIMEOUT: Duration = Duration::from_secs(5);
/// The route, and the path the request is signed for.
const TURN_PATH: &str = "/v1/turn";
/// The header of a signed store request.
const REQUEST_HEADER: &str = "X-Coasys-Request";

/// The grants the identity store gave to the agents of this executor.
pub struct TurnGrants {
    /// Per identity (SCID): its last grant.
    cached: Mutex<HashMap<String, TurnGrant>>,
    client: reqwest::Client,
}

impl Default for TurnGrants {
    fn default() -> Self {
        TurnGrants {
            cached: Mutex::default(),
            client: reqwest::Client::builder()
                .timeout(STORE_TIMEOUT)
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
    /// The relay entries `agent` may use at `now`: the identity's grant from the store, or none
    /// when the agent speaks for no identity, the universe has no store, the store does not
    /// admit it to the relay, or the store cannot be reached.
    pub async fn ice_servers(
        &self,
        identity: &IdentityService,
        agent: &AgentContext,
        now: SystemTime,
    ) -> Vec<IceServer> {
        let Some(base) = identity.store_url.as_deref() else {
            return Vec::new();
        };
        let position = match identity.device_position(agent).await {
            Ok(Some(position)) => position,
            Ok(None) => return Vec::new(),
            Err(e) => {
                log::warn!("sfu: no TURN grant: the agent's identity is unreadable: {e:?}");
                return Vec::new();
            }
        };
        if let Some(grant) = self.fresh(&position.scid, now) {
            return into_ice_servers(grant);
        }
        match self.fetch(base, &position).await {
            Ok(None) => {
                // No URL in a log line: a configured store URL may hold credentials.
                log::debug!("sfu: the identity store runs no TURN relay");
                Vec::new()
            }
            Ok(Some(mut grant)) => {
                // No answer is kept past the life of a login: an `expiresAt` far ahead would pin
                // this grant against every later one.
                grant.expires_at = grant.expires_at.min(unix(now + TURN_CREDENTIAL_LIFETIME));
                // Two fetches of one identity can cross: the grant that lasts longer stays, so an
                // older empty answer never replaces a newer relay login.
                let mut cached = self.cached.lock().unwrap_or_else(PoisonError::into_inner);
                let kept = cached
                    .entry(position.scid.clone())
                    .or_insert_with(|| grant.clone());
                if grant.expires_at > kept.expires_at {
                    *kept = grant;
                }
                into_ice_servers(kept.clone())
            }
            Err(cause) => {
                log::warn!("sfu: no TURN grant from the identity store: {cause}");
                Vec::new()
            }
        }
    }

    /// The cached grant of `scid`, when it holds for at least [`REFRESH_BEFORE_EXPIRY`] more.
    fn fresh(&self, scid: &str, now: SystemTime) -> Option<TurnGrant> {
        self.cached
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .get(scid)
            .filter(|grant| grant.expires_at > unix(now + REFRESH_BEFORE_EXPIRY))
            .cloned()
    }

    /// `POST /v1/turn` at the store `base`, signed by the agent's device key. `None`: the store
    /// runs no relay (`404`).
    async fn fetch(
        &self,
        base: &str,
        position: &crate::identity::record::DevicePosition,
    ) -> Result<Option<TurnGrant>, String> {
        let signed = position
            .request("POST", TURN_PATH, &[])
            .map_err(|e| format!("the request cannot be signed: {e:?}"))?;
        let req = serde_json::to_value(&signed.req).map_err(|e| e.to_string())?;
        let header = ad4m_identity_core::device::request_header(&req, &signed.sig)
            .map_err(|e| format!("the request header cannot be built: {e:?}"))?;
        let reply = self
            .client
            .post(format!("{}{TURN_PATH}", store_base(base)))
            .header(REQUEST_HEADER, header)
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

/// The warning at start for an executor that holds a relay secret in `sfu_ice_servers` and also
/// has an identity store: any entry in that list keeps the store from being asked, so every
/// member gets a relay login from the executor and the store's check of the vouched identity
/// never runs. None otherwise. It names no URL: a configured store URL may hold credentials.
pub fn relay_secret_warning(
    store_url: Option<&str>,
    ice_servers: &[super::ice_servers::IceServerSetting],
) -> Option<String> {
    store_url?;
    ice_servers
        .iter()
        .any(|server| server.secret.is_some())
        .then(|| {
            "sfu: sfu_ice_servers holds a relay secret, so this executor gives every member a \
             TURN login and the identity store never checks that the identity is vouched. Clear \
             sfu_ice_servers to use the identity store's relay logins: any entry in it, a STUN \
             entry too, keeps the store from being asked."
                .to_string()
        })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::identity::record::tests::Bound;
    use crate::identity::src_fetch::test_host::{response, TestHost};
    use ad4m_identity_core::turn::RelayServer;
    use std::sync::Arc;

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

    /// A store that answers `status` with `body` to every request.
    async fn store(status: &'static str, body: String) -> TestHost {
        TestHost::start(move |_| {
            response(
                status,
                &[("Content-Type", "application/json")],
                body.as_bytes(),
            )
        })
        .await
    }

    async fn bound_to(host: &TestHost) -> Bound {
        let mut world = Bound::new(81).await;
        Arc::get_mut(&mut world.service).unwrap().store_url =
            Some(format!("http://127.0.0.1:{}", host.port));
        world
    }

    fn at(secs: u64) -> SystemTime {
        UNIX_EPOCH + Duration::from_secs(secs)
    }

    #[test]
    fn a_relay_secret_beside_an_identity_store_warns_at_start() {
        let setting = |secret: Option<&str>| super::super::ice_servers::IceServerSetting {
            urls: vec![URLS[0].into()],
            username: None,
            credential: None,
            secret: secret.map(Into::into),
        };
        let store = Some("https://user:pass@store.example/?token=marker");
        let warning = relay_secret_warning(store, &[setting(None), setting(Some("s3cret"))])
            .expect("a warning");
        for part in ["store.example", "user:pass", "token=marker"] {
            assert!(
                !warning.contains(part),
                "the warning names no store URL: {warning}"
            );
        }
        assert!(
            !warning.contains("s3cret"),
            "the warning never quotes the secret"
        );
        assert_eq!(relay_secret_warning(None, &[setting(Some("s3cret"))]), None);
        assert_eq!(relay_secret_warning(store, &[setting(None)]), None);
        assert_eq!(relay_secret_warning(store, &[]), None);
    }

    #[tokio::test]
    async fn the_stores_grant_becomes_the_ice_servers_and_is_kept_until_shortly_before_it_expires()
    {
        let grant = grant_expiring(100_000, "relay-password");
        let host = store("200 OK", serde_json::to_string(&grant).unwrap()).await;
        let world = bound_to(&host).await;
        let grants = TurnGrants::default();

        let first = grants
            .ice_servers(&world.service, &world.agent, at(20_000))
            .await;
        assert_eq!(first.len(), 1);
        assert_eq!(first[0].urls, URLS);
        assert_eq!(first[0].username.as_deref(), Some("100000:did:example"));
        assert_eq!(first[0].credential.as_deref(), Some("relay-password"));
        assert_eq!(host.connections(), 1);

        // Still good more than five minutes before it expires: no second request.
        let again = grants
            .ice_servers(&world.service, &world.agent, at(99_000))
            .await;
        assert_eq!(again[0].credential.as_deref(), Some("relay-password"));
        assert_eq!(host.connections(), 1);

        // Within five minutes of its expiry: the store is asked again.
        grants
            .ice_servers(&world.service, &world.agent, at(100_000 - 299))
            .await;
        assert_eq!(host.connections(), 2);
    }

    /// Two fetches of one identity cross: an answer that ends sooner than the kept grant (an
    /// older decision) does not replace it.
    #[tokio::test]
    async fn an_answer_that_ends_sooner_does_not_replace_the_kept_grant() {
        let older = TurnGrant {
            ice_servers: Vec::new(),
            expires_at: 50_000,
        };
        let host = store("200 OK", serde_json::to_string(&older).unwrap()).await;
        let world = bound_to(&host).await;
        let grants = TurnGrants::default();
        let scid = world
            .service
            .device_position(&world.agent)
            .await
            .unwrap()
            .unwrap()
            .scid;
        grants
            .cached
            .lock()
            .unwrap()
            .insert(scid, grant_expiring(100_000, "relay-password"));

        // Within five minutes of the kept grant's expiry, so the store is asked.
        let servers = grants
            .ice_servers(&world.service, &world.agent, at(100_000 - 200))
            .await;
        assert_eq!(host.connections(), 1);
        assert_eq!(servers.len(), 1);
        assert_eq!(servers[0].credential.as_deref(), Some("relay-password"));
    }

    #[tokio::test]
    async fn an_answer_that_ends_after_a_login_lifetime_is_kept_only_for_that_lifetime() {
        let far = TurnGrant {
            ice_servers: Vec::new(),
            expires_at: u64::MAX,
        };
        let host = store("200 OK", serde_json::to_string(&far).unwrap()).await;
        let world = bound_to(&host).await;
        let grants = TurnGrants::default();
        let now = at(10);
        grants.ice_servers(&world.service, &world.agent, now).await;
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
    async fn a_store_that_fails_gives_an_empty_list_and_is_asked_again() {
        let host = store("500 Internal Server Error", String::new()).await;
        let world = bound_to(&host).await;
        let grants = TurnGrants::default();
        for asked in 1..=2 {
            let servers = grants
                .ice_servers(&world.service, &world.agent, at(10))
                .await;
            assert!(servers.is_empty());
            assert_eq!(host.connections(), asked);
        }
    }

    #[tokio::test]
    async fn a_store_without_a_relay_or_with_a_garbled_answer_gives_an_empty_list() {
        for (status, body) in [("404 Not Found", ""), ("200 OK", "<html>")] {
            let host = store(status, body.into()).await;
            let world = bound_to(&host).await;
            let servers = TurnGrants::default()
                .ice_servers(&world.service, &world.agent, at(10))
                .await;
            assert!(servers.is_empty(), "{status}");
            assert_eq!(host.connections(), 1);
        }
    }

    #[tokio::test]
    async fn an_unreachable_store_gives_an_empty_list() {
        let mut world = Bound::new(82).await;
        Arc::get_mut(&mut world.service).unwrap().store_url = Some("http://127.0.0.1:9".into());
        let servers = TurnGrants::default()
            .ice_servers(&world.service, &world.agent, at(10))
            .await;
        assert!(servers.is_empty());
    }

    #[tokio::test]
    async fn an_agent_without_an_identity_or_a_universe_without_a_store_asks_nobody() {
        let host = store(
            "200 OK",
            serde_json::to_string(&grant_expiring(100_000, "x")).unwrap(),
        )
        .await;
        let mut world = bound_to(&host).await;
        let grants = TurnGrants::default();

        // An agent bound to no identity.
        crate::test_utils::setup_agent();
        let user = crate::test_utils::create_test_user(&format!(
            "free-{}@example.org",
            uuid::Uuid::new_v4().simple()
        ));
        let guest = AgentContext::managed(user);
        assert!(grants
            .ice_servers(&world.service, &guest, at(10))
            .await
            .is_empty());

        // A universe with no store.
        Arc::get_mut(&mut world.service).unwrap().store_url = None;
        assert!(grants
            .ice_servers(&world.service, &world.agent, at(10))
            .await
            .is_empty());
        assert_eq!(host.connections(), 0);
    }
}
