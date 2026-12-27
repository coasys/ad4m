//! The entitlement gate of `host.join`: a host that is configured with the platform's public keys
//! admits a join only for a person whose account has a current entitlement
//! ([`super::entitlement`]). With no key set the host has no gate and `host.join` is as before.
//!
//! One check ([`check`]) serves both shapes of a host. They differ in where the entitlement
//! comes from, and the config says which shape this host is:
//!
//! | Shape | Config | The entitlement comes from |
//! |---|---|---|
//! | Pool: one executor, many accounts | `entitlement_jwks` | the joiner: `host.join`'s `entitlement`, which the client got from the platform's `GET /v1/entitlement` with the person's session |
//! | Fleet: one executor, one hosted account | `entitlement_jwks`, `billing_url` and `internal_api_token` | the executor itself: [`FleetEntitlement`] fetches `GET <billing_url>/v1/internal/entitlement` with the instance's token and holds the newest valid answer; a presented token is ignored |
//!
//! Neither shape holds a secret of its own: the keys are public, and the instance token is the
//! one the executor already has for the platform.
//!
//! A join is admitted when the entitlement verifies, has not expired, names the joiner (`sub` is
//! the person's identity DID, the `didScid` of the join), and its status is `active` or
//! `past_due`, with an executor tier other than `free`. `past_due` is a card that failed and is
//! retried: the platform blocks nothing for it (no rule exists there to hold such an account), so
//! the host does not either. `held` and `closed` are the platform saying the account may not be
//! served. Tier `free` is the platform's plan with no hosted executor (`planAllowsExecutor`): a
//! cancel sets the plan to `free` and leaves the account `active`.
//!
//! A pool host keeps the `exp` of the token it admitted for each tenant. After it the tenant's
//! calls answer 403 `entitlement-invalid: expired` ([`super::tenants::admit_call`]) until the
//! tenant presents a fresh token with `host.renew`, which is checked as `host.join` checks it.
//! The rule of the held tenant limits what still works: reads, exports, usage and leave.
//!
//! Refusals ([`HostRefusal`]): `entitlement-required` (no token presented, or the fleet holds
//! no valid one), `entitlement-invalid` (the token does not verify, expired, or names another
//! person; the reason follows the code) and `entitlement-refused` (`held`, `closed` or
//! `free-tier`).

use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::{Arc, Mutex, OnceLock};
use std::time::Duration;

use serde::Deserialize;

use super::entitlement::{
    verify_entitlement, Entitlement, EntitlementStatus, JwkSet, DEFAULT_SKEW_SECS,
};
use super::HostRefusal;
use crate::config::Ad4mConfig;
use crate::secret::Secret;

/// The path of the platform's internal entitlement route, below the billing service URL.
pub const FLEET_ENDPOINT_PATH: &str = "/v1/internal/entitlement";
/// How long before `exp` the fleet asks for a new token (a token lives 10 minutes).
pub const REFRESH_BEFORE_EXP_SECS: u64 = 200;
/// The wait after the first failed fetch; it doubles for each failure after, up to the maximum.
pub const BACKOFF_FIRST_SECS: u64 = 5;
pub const BACKOFF_MAX_SECS: u64 = 60;
const FETCH_TIMEOUT: Duration = Duration::from_secs(10);

/// Whole seconds since the epoch.
pub type Clock = Arc<dyn Fn() -> u64 + Send + Sync>;

fn system_clock() -> Clock {
    Arc::new(|| chrono::Utc::now().timestamp().max(0) as u64)
}

/// The executor tier of a plan with no hosted executor (the platform's `FREE_PLAN`; its
/// `planAllowsExecutor` gives no executor to it).
pub const FREE_TIER: &str = "free";

/// Whether `entitlement` admits `did_scid` to join at `now`. The same for both shapes.
pub fn check(entitlement: &Entitlement, did_scid: &str, now: u64) -> Result<(), HostRefusal> {
    if entitlement.exp <= now {
        return Err(HostRefusal::EntitlementInvalid("expired".into()));
    }
    if entitlement.sub != did_scid {
        return Err(HostRefusal::EntitlementInvalid("sub".into()));
    }
    if entitlement.executor_tier == FREE_TIER {
        return Err(HostRefusal::EntitlementRefused("free-tier"));
    }
    match entitlement.status {
        EntitlementStatus::Active | EntitlementStatus::PastDue => Ok(()),
        EntitlementStatus::Held => Err(HostRefusal::EntitlementRefused("held")),
        EntitlementStatus::Closed => Err(HostRefusal::EntitlementRefused("closed")),
    }
}

/// The wait after the `failures`-th failed fetch in a row (1 or more).
pub fn backoff_secs(failures: u32) -> u64 {
    let doublings = failures.saturating_sub(1).min(16);
    (BACKOFF_FIRST_SECS << doublings).min(BACKOFF_MAX_SECS)
}

/// What a host that is configured to ask for an entitlement checks at `host.join`.
pub struct EntitlementGate {
    keys: JwkSet,
    fleet: Option<Arc<FleetEntitlement>>,
}

impl EntitlementGate {
    /// A pool host: the joiner presents the token.
    pub fn pool(keys: JwkSet) -> Self {
        EntitlementGate { keys, fleet: None }
    }

    /// A fleet host: `holder` has the entitlement of the one account.
    pub fn fleet(keys: JwkSet, holder: Arc<FleetEntitlement>) -> Self {
        EntitlementGate {
            keys,
            fleet: Some(holder),
        }
    }

    /// The gate the config asks for: none without `entitlement_jwks`; a fleet gate when
    /// `billing_url` is set (it then needs the `internal_api_token` to ask the platform with);
    /// else a pool gate. A setting that cannot be used is an error, never an open gate.
    pub fn from_config(config: &Ad4mConfig) -> Result<Option<Self>, String> {
        let Some(raw) = &config.entitlement_jwks else {
            if config.billing_url.is_some() {
                log::warn!(
                    "billing_url is set without entitlement_jwks: no entitlement is asked for"
                );
            }
            return Ok(None);
        };
        let keys = parse_keys(raw)?;
        let Some(billing_url) = &config.billing_url else {
            return Ok(Some(Self::pool(keys)));
        };
        let parsed =
            url::Url::parse(billing_url).map_err(|e| format!("billing_url is not a URL: {e}"))?;
        if !matches!(parsed.scheme(), "http" | "https") {
            return Err("billing_url must be an http or https URL".into());
        }
        let token = config
            .internal_api_token
            .as_ref()
            .filter(|t| !t.is_empty())
            .ok_or("billing_url needs internal_api_token to ask the platform with")?;
        let holder = Arc::new(FleetEntitlement::new(
            keys.clone(),
            billing_url,
            Secret::new(token.expose()),
            system_clock(),
        ));
        Ok(Some(Self::fleet(keys, holder)))
    }

    /// Whether `did_scid` may join at `now`. `presented` is the token of the request: a pool
    /// host checks it, a fleet host ignores it.
    pub fn admit(
        &self,
        presented: Option<&str>,
        did_scid: &str,
        now: u64,
    ) -> Result<(), HostRefusal> {
        self.admit_with_exp(presented, did_scid, now).map(|_| ())
    }

    /// [`admit`](Self::admit), and the `exp` of the presented token on a pool host. A fleet host
    /// answers none: it holds the one entitlement itself and refreshes it.
    pub fn admit_with_exp(
        &self,
        presented: Option<&str>,
        did_scid: &str,
        now: u64,
    ) -> Result<Option<u64>, HostRefusal> {
        let (entitlement, presented_exp) = match &self.fleet {
            Some(holder) => (
                holder
                    .current_at(now)
                    .ok_or(HostRefusal::EntitlementRequired)?,
                false,
            ),
            None => {
                let token = presented.ok_or(HostRefusal::EntitlementRequired)?;
                (
                    verify_entitlement(token, &self.keys, now, DEFAULT_SKEW_SECS)
                        .map_err(|e| HostRefusal::EntitlementInvalid(e.kind().into()))?,
                    true,
                )
            }
        };
        check(&entitlement, did_scid, now)?;
        Ok(presented_exp.then_some(entitlement.exp))
    }

    /// Whether tenants present their own tokens (a pool host), and so have an `exp` to keep.
    pub fn is_pool(&self) -> bool {
        self.fleet.is_none()
    }
}

fn parse_keys(raw: &serde_json::Value) -> Result<JwkSet, String> {
    // The environment gives text; a config file may give the set itself or its text.
    let set: JwkSet = match raw {
        serde_json::Value::String(text) => serde_json::from_str(text),
        other => serde_json::from_value(other.clone()),
    }
    .map_err(|e| format!("entitlement_jwks is not a JWK Set: {e}"))?;
    if set.keys.is_empty() {
        return Err("entitlement_jwks lists no key".into());
    }
    Ok(set)
}

/// The newest valid entitlement of the fleet's one account, and the fetch that keeps it fresh.
pub struct FleetEntitlement {
    keys: JwkSet,
    endpoint: String,
    token: Secret,
    client: reqwest::Client,
    clock: Clock,
    current: Mutex<Option<Entitlement>>,
    failures: AtomicU32,
}

#[derive(Deserialize)]
struct EntitlementAnswer {
    token: String,
}

enum Fetched {
    Token(String),
    UnknownAccount,
}

impl FleetEntitlement {
    /// `billing_url` is the base URL of the billing service; `token` is the instance's
    /// `internal_api_token`.
    pub fn new(keys: JwkSet, billing_url: &str, token: Secret, clock: Clock) -> Self {
        FleetEntitlement {
            keys,
            endpoint: format!("{}{FLEET_ENDPOINT_PATH}", billing_url.trim_end_matches('/')),
            token,
            client: reqwest::Client::builder()
                .timeout(FETCH_TIMEOUT)
                .build()
                .expect("a client with a timeout builds"),
            clock,
            current: Mutex::new(None),
            failures: AtomicU32::new(0),
        }
    }

    /// The held entitlement while it has not expired at `now`.
    pub fn current_at(&self, now: u64) -> Option<Entitlement> {
        self.current
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .clone()
            .filter(|e| e.exp > now)
    }

    /// Verifies `token` and keeps it when it is the newest valid one (a later `iat`, then a later
    /// `exp`); answers what is kept.
    pub fn accept(&self, token: &str) -> Result<Entitlement, HostRefusal> {
        let now = (self.clock)();
        let fresh = verify_entitlement(token, &self.keys, now, DEFAULT_SKEW_SECS)
            .map_err(|e| HostRefusal::EntitlementInvalid(e.kind().into()))?;
        let mut current = self.current.lock().unwrap_or_else(|e| e.into_inner());
        let newer = match current.as_ref().filter(|held| held.exp > now) {
            Some(held) => (fresh.iat, fresh.exp) >= (held.iat, held.exp),
            None => true,
        };
        if newer {
            *current = Some(fresh);
        }
        Ok(current.clone().expect("set above or valid before"))
    }

    async fn fetch(&self) -> Result<Fetched, String> {
        let response = self
            .client
            .get(&self.endpoint)
            .bearer_auth(self.token.expose())
            .send()
            .await
            .map_err(|e| format!("the platform did not answer: {e}"))?;
        match response.status().as_u16() {
            200 => response
                .json::<EntitlementAnswer>()
                .await
                .map(|a| Fetched::Token(a.token))
                .map_err(|e| format!("unreadable answer: {e}")),
            404 => Ok(Fetched::UnknownAccount),
            status => Err(format!("the platform answered {status}")),
        }
    }

    /// One fetch. A valid token is kept (the newest one); `404` drops the held one (the account
    /// is unknown or closed there); any other answer, or none, keeps what is held, which stays
    /// valid until its own `exp`. Answers how long to wait before the next fetch: until shortly
    /// before `exp` after a success, the backoff after anything else.
    pub async fn refresh_once(&self) -> Duration {
        let outcome = match self.fetch().await {
            Ok(Fetched::Token(token)) => self.accept(&token).map_err(|e| e.to_string()),
            Ok(Fetched::UnknownAccount) => {
                *self.current.lock().unwrap_or_else(|e| e.into_inner()) = None;
                Err("the platform knows no account for this instance".to_string())
            }
            Err(e) => Err(e),
        };
        let wait = match outcome {
            Ok(held) => {
                self.failures.store(0, Ordering::SeqCst);
                let until = held
                    .exp
                    .saturating_sub(REFRESH_BEFORE_EXP_SECS)
                    .saturating_sub((self.clock)());
                until.max(BACKOFF_FIRST_SECS)
            }
            Err(reason) => {
                let failures = self
                    .failures
                    .fetch_add(1, Ordering::SeqCst)
                    .saturating_add(1);
                log::warn!("entitlement fetch failed ({failures} in a row): {reason}");
                backoff_secs(failures)
            }
        };
        Duration::from_secs(wait)
    }

    /// Starts the refresher: fetch, wait as `refresh_once` says, fetch again. It sleeps between
    /// fetches and runs until the task is aborted or the runtime stops.
    pub fn spawn(self: Arc<Self>) -> tokio::task::JoinHandle<()> {
        tokio::spawn(async move {
            loop {
                let wait = self.refresh_once().await;
                tokio::time::sleep(wait).await;
            }
        })
    }
}

static INSTALLED: OnceLock<Option<EntitlementGate>> = OnceLock::new();

/// Builds the gate the config asks for, starts its refresher when it is a fleet gate, and keeps
/// it for [`installed`]. Called once at start, inside the runtime.
pub fn install(config: &Ad4mConfig) -> Result<(), String> {
    let gate = EntitlementGate::from_config(config)?;
    if let Some(holder) = gate.as_ref().and_then(|g| g.fleet.clone()) {
        holder.spawn();
    }
    log::info!(
        "entitlement gate: {}",
        match &gate {
            None => "off",
            Some(g) if g.fleet.is_some() => "fleet",
            Some(_) => "pool",
        }
    );
    INSTALLED
        .set(gate)
        .map_err(|_| "the entitlement gate is installed already".to_string())
}

/// The gate of this executor; none when the config asks for no entitlement.
pub fn installed() -> Option<&'static EntitlementGate> {
    INSTALLED.get().and_then(Option::as_ref)
}

/// Whether this executor runs a pool gate: its tenants present their own entitlements, and the
/// host keeps each one's `exp` and refuses the tenant's calls after it.
pub fn pool_gate_installed() -> bool {
    #[cfg(test)]
    if test_support::POOL_FORCED.load(Ordering::SeqCst) {
        return true;
    }
    installed().is_some_and(EntitlementGate::is_pool)
}

#[cfg(test)]
pub(crate) mod test_support {
    use super::super::entitlement::JwkSet;
    use base64::engine::general_purpose::URL_SAFE_NO_PAD;
    use base64::Engine;
    use ed25519_dalek::{Signer, SigningKey};

    pub(crate) const NOW: u64 = 1_800_000_000;

    /// Tests of the dispatcher turn the pool gate on without installing one (the installed gate
    /// is set once per process).
    pub(crate) static POOL_FORCED: std::sync::atomic::AtomicBool =
        std::sync::atomic::AtomicBool::new(false);

    /// A throwaway platform: an Ed25519 key made at run time and the JWK set that lists it.
    pub(crate) struct Platform {
        pub(crate) signing: SigningKey,
        pub(crate) kid: &'static str,
    }

    impl Platform {
        pub(crate) fn new(kid: &'static str) -> Self {
            Platform {
                signing: SigningKey::from_bytes(&rand::random::<[u8; 32]>()),
                kid,
            }
        }

        pub(crate) fn keys(&self) -> JwkSet {
            serde_json::from_value(serde_json::json!({ "keys": [{
                "kty": "OKP",
                "crv": "Ed25519",
                "kid": self.kid,
                "x": URL_SAFE_NO_PAD.encode(self.signing.verifying_key().to_bytes()),
            }]}))
            .unwrap()
        }

        pub(crate) fn keys_json(&self) -> String {
            serde_json::to_string(&serde_json::json!({ "keys": [{
                "kty": "OKP",
                "crv": "Ed25519",
                "kid": self.kid,
                "x": URL_SAFE_NO_PAD.encode(self.signing.verifying_key().to_bytes()),
            }]}))
            .unwrap()
        }

        pub(crate) fn token(&self, sub: &str, status: &str, iat: u64, exp: u64) -> String {
            let header = serde_json::json!({
                "alg": "EdDSA", "typ": "coasys-entitlement+jwt", "kid": self.kid,
            });
            let payload = serde_json::json!({
                "v": 1, "sub": sub, "accountId": "acc_test", "plan": "pro",
                "executorTier": "standard", "status": status,
                "limits": { "maxSpaces": 20, "storageBytes": 1000, "aiCreditsPerPeriod": 5 },
                "balanceEpoch": 3, "iat": iat, "exp": exp,
            });
            let input = format!(
                "{}.{}",
                URL_SAFE_NO_PAD.encode(header.to_string()),
                URL_SAFE_NO_PAD.encode(payload.to_string())
            );
            let sig = self.signing.sign(input.as_bytes());
            format!("{input}.{}", URL_SAFE_NO_PAD.encode(sig.to_bytes()))
        }

        /// A token of `status` that lives 10 minutes from `NOW`.
        pub(crate) fn live(&self, sub: &str, status: &str) -> String {
            self.token(sub, status, NOW, NOW + 600)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use axum::extract::State;
    use axum::http::{HeaderMap, StatusCode};
    use axum::routing::get;
    use std::sync::atomic::{AtomicU64, Ordering};
    use std::sync::{Arc, Mutex};

    use super::test_support::{Platform, NOW};

    const SUB: &str = "did:scid:coasys:1:alice";
    const INSTANCE_TOKEN: &str = "instance-token-made-at-run-time";

    fn entitlement(status: EntitlementStatus, exp: u64) -> Entitlement {
        Entitlement {
            v: 1,
            sub: SUB.into(),
            account_id: "acc_test".into(),
            plan: "pro".into(),
            executor_tier: "standard".into(),
            status,
            limits: crate::hosting::entitlement::Limits {
                max_spaces: 1,
                storage_bytes: 1,
                ai_credits_per_period: 1,
            },
            balance_epoch: 0,
            iat: NOW,
            exp,
        }
    }

    // ---- The check ---------------------------------------------------------------------

    #[test]
    fn an_active_entitlement_of_the_joiner_admits() {
        assert_eq!(
            check(&entitlement(EntitlementStatus::Active, NOW + 1), SUB, NOW),
            Ok(())
        );
    }

    #[test]
    fn a_past_due_entitlement_admits_because_the_platform_blocks_nothing_for_it() {
        assert_eq!(
            check(&entitlement(EntitlementStatus::PastDue, NOW + 1), SUB, NOW),
            Ok(())
        );
    }

    #[test]
    fn a_held_or_closed_entitlement_is_refused_with_its_status() {
        assert_eq!(
            check(&entitlement(EntitlementStatus::Held, NOW + 1), SUB, NOW),
            Err(HostRefusal::EntitlementRefused("held"))
        );
        assert_eq!(
            check(&entitlement(EntitlementStatus::Closed, NOW + 1), SUB, NOW),
            Err(HostRefusal::EntitlementRefused("closed"))
        );
    }

    #[test]
    fn the_free_tier_is_refused_because_it_has_no_hosted_executor() {
        let mut ent = entitlement(EntitlementStatus::Active, NOW + 1);
        ent.plan = "free".into();
        ent.executor_tier = FREE_TIER.into();
        assert_eq!(
            check(&ent, SUB, NOW),
            Err(HostRefusal::EntitlementRefused("free-tier"))
        );
    }

    #[test]
    fn an_entitlement_is_invalid_at_its_exp_and_after() {
        let ent = entitlement(EntitlementStatus::Active, NOW);
        assert_eq!(
            check(&ent, SUB, NOW),
            Err(HostRefusal::EntitlementInvalid("expired".into()))
        );
        assert_eq!(
            check(&ent, SUB, NOW + 5),
            Err(HostRefusal::EntitlementInvalid("expired".into()))
        );
        assert_eq!(check(&ent, SUB, NOW - 1), Ok(()));
    }

    #[test]
    fn an_entitlement_of_another_person_is_invalid() {
        assert_eq!(
            check(
                &entitlement(EntitlementStatus::Active, NOW + 1),
                "did:scid:coasys:1:mallory",
                NOW
            ),
            Err(HostRefusal::EntitlementInvalid("sub".into()))
        );
    }

    // ---- The gate: pool -----------------------------------------------------------------

    #[test]
    fn a_pool_gate_refuses_a_join_with_no_token() {
        let gate = EntitlementGate::pool(Platform::new("k1").keys());
        assert_eq!(
            gate.admit(None, SUB, NOW),
            Err(HostRefusal::EntitlementRequired)
        );
    }

    #[test]
    fn a_pool_gate_admits_a_valid_token_of_the_joiner() {
        let p = Platform::new("k1");
        let gate = EntitlementGate::pool(p.keys());
        assert_eq!(gate.admit(Some(&p.live(SUB, "active")), SUB, NOW), Ok(()));
    }

    #[test]
    fn a_pool_gate_refuses_by_the_reason_of_the_token() {
        let p = Platform::new("k1");
        let gate = EntitlementGate::pool(p.keys());
        let invalid = |kind: &str| Err(HostRefusal::EntitlementInvalid(kind.into()));
        assert_eq!(
            gate.admit(Some("not.a-token"), SUB, NOW),
            invalid("malformed")
        );
        let stranger = Platform::new("other-kid");
        assert_eq!(
            gate.admit(Some(&stranger.live(SUB, "active")), SUB, NOW),
            invalid("unknown-key")
        );
        let forged = Platform::new("k1");
        assert_eq!(
            gate.admit(Some(&forged.live(SUB, "active")), SUB, NOW),
            invalid("bad-signature")
        );
        assert_eq!(
            gate.admit(
                Some(&p.token(SUB, "active", NOW - 700, NOW - 100)),
                SUB,
                NOW
            ),
            invalid("expired")
        );
        assert_eq!(
            gate.admit(Some(&p.live("did:scid:coasys:1:bob", "active")), SUB, NOW),
            invalid("sub")
        );
        assert_eq!(
            gate.admit(Some(&p.live(SUB, "closed")), SUB, NOW),
            Err(HostRefusal::EntitlementRefused("closed"))
        );
    }

    #[test]
    fn the_refusals_have_stable_codes() {
        assert_eq!(
            HostRefusal::EntitlementRequired.code(),
            "entitlement-required"
        );
        assert_eq!(
            HostRefusal::EntitlementInvalid("sub".into()).code(),
            "entitlement-invalid"
        );
        assert_eq!(
            HostRefusal::EntitlementRefused("held").code(),
            "entitlement-refused"
        );
        assert_eq!(
            HostRefusal::EntitlementInvalid("sub".into()).to_string(),
            "entitlement-invalid: sub"
        );
        assert_eq!(HostRefusal::EntitlementRequired.status(), 403);
    }

    // ---- The config ---------------------------------------------------------------------

    /// A config with the three settings and nothing else (no environment read).
    fn config(
        keys: Option<String>,
        url: Option<&str>,
        token: Option<&str>,
    ) -> crate::config::Ad4mConfig {
        let mut c = crate::config::Ad4mConfig::unprepared();
        c.entitlement_jwks = keys.map(serde_json::Value::String);
        c.billing_url = url.map(str::to_owned);
        c.internal_api_token = token.map(crate::secret::Secret::new);
        c
    }

    #[test]
    fn no_key_set_means_no_gate_whatever_else_is_set() {
        assert!(EntitlementGate::from_config(&config(None, None, None))
            .unwrap()
            .is_none());
        assert!(EntitlementGate::from_config(&config(
            None,
            Some("http://billing.test"),
            Some("t")
        ))
        .unwrap()
        .is_none());
    }

    #[test]
    fn a_key_set_alone_is_a_pool_and_with_billing_and_token_a_fleet() {
        let keys = Platform::new("k1").keys_json();
        let pool = EntitlementGate::from_config(&config(Some(keys.clone()), None, Some("t")))
            .unwrap()
            .unwrap();
        assert!(pool.fleet.is_none());
        let fleet = EntitlementGate::from_config(&config(
            Some(keys),
            Some("http://billing.test/"),
            Some("t"),
        ))
        .unwrap()
        .unwrap();
        assert!(fleet.fleet.is_some());
        // The set as an object of a config file, not its text.
        let mut as_object = config(None, None, None);
        as_object.entitlement_jwks =
            Some(serde_json::from_str(&Platform::new("k1").keys_json()).unwrap());
        assert!(EntitlementGate::from_config(&as_object).unwrap().is_some());
    }

    #[test]
    fn a_bad_setting_is_an_error_not_an_open_gate() {
        let keys = Platform::new("k1").keys_json();
        for bad in [
            config(Some("not json".into()), None, None),
            config(Some(r#"{"keys":[]}"#.into()), None, None),
            // A billing service with no token to ask it with.
            config(Some(keys), Some("http://billing.test"), None),
        ] {
            assert!(EntitlementGate::from_config(&bad).is_err());
        }
    }

    // ---- The fleet ----------------------------------------------------------------------

    #[test]
    fn the_wait_after_a_failure_doubles_up_to_a_minute() {
        let waits: Vec<u64> = (1..=6).map(backoff_secs).collect();
        assert_eq!(waits, [5, 10, 20, 40, 60, 60]);
        assert_eq!(backoff_secs(u32::MAX), 60);
    }

    #[derive(Clone)]
    enum Reply {
        Token(String),
        Status(u16, &'static str),
    }

    struct Stub {
        reply: Mutex<Reply>,
        auths: Mutex<Vec<String>>,
    }

    struct Server {
        stub: Arc<Stub>,
        url: String,
        task: tokio::task::JoinHandle<()>,
    }

    impl Server {
        async fn start(reply: Reply) -> Server {
            let stub = Arc::new(Stub {
                reply: Mutex::new(reply),
                auths: Mutex::new(vec![]),
            });
            async fn handler(
                State(stub): State<Arc<Stub>>,
                headers: HeaderMap,
            ) -> (StatusCode, String) {
                let auth = headers
                    .get("authorization")
                    .and_then(|v| v.to_str().ok())
                    .unwrap_or("")
                    .to_owned();
                stub.auths.lock().unwrap().push(auth.clone());
                if auth != format!("Bearer {INSTANCE_TOKEN}") {
                    return (
                        StatusCode::UNAUTHORIZED,
                        r#"{"error":"unauthorized"}"#.into(),
                    );
                }
                match stub.reply.lock().unwrap().clone() {
                    Reply::Token(token) => (
                        StatusCode::OK,
                        serde_json::json!({ "token": token, "expiresAt": 0, "claims": {} })
                            .to_string(),
                    ),
                    Reply::Status(code, body) => {
                        (StatusCode::from_u16(code).unwrap(), body.to_owned())
                    }
                }
            }
            let app = axum::Router::new()
                .route("/v1/internal/entitlement", get(handler))
                .with_state(stub.clone());
            let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
            let url = format!("http://{}", listener.local_addr().unwrap());
            let task = tokio::spawn(async move {
                axum::serve(listener, app).await.unwrap();
            });
            Server { stub, url, task }
        }

        fn reply(&self, reply: Reply) {
            *self.stub.reply.lock().unwrap() = reply;
        }

        /// Stops the server and waits until its socket is closed.
        async fn stop(self) {
            self.task.abort();
            let _ = self.task.await;
        }
    }

    fn clock(start: u64) -> (Arc<AtomicU64>, Arc<dyn Fn() -> u64 + Send + Sync>) {
        let now = Arc::new(AtomicU64::new(start));
        let reader = now.clone();
        (now, Arc::new(move || reader.load(Ordering::SeqCst)))
    }

    fn fleet(
        p: &Platform,
        url: &str,
        now: Arc<dyn Fn() -> u64 + Send + Sync>,
    ) -> Arc<FleetEntitlement> {
        Arc::new(FleetEntitlement::new(
            p.keys(),
            url,
            crate::secret::Secret::new(INSTANCE_TOKEN),
            now,
        ))
    }

    #[tokio::test]
    async fn a_200_gives_a_current_entitlement_that_admits() {
        let p = Platform::new("k1");
        let server = Server::start(Reply::Token(p.live(SUB, "active"))).await;
        let (_, now) = clock(NOW);
        let holder = fleet(&p, &server.url, now);
        let gate = EntitlementGate::fleet(p.keys(), holder.clone());

        assert_eq!(
            gate.admit(None, SUB, NOW),
            Err(HostRefusal::EntitlementRequired),
            "nothing fetched yet"
        );
        holder.refresh_once().await;
        assert_eq!(gate.admit(None, SUB, NOW), Ok(()));
        // The instance's token went out as the bearer.
        assert_eq!(
            *server.stub.auths.lock().unwrap(),
            vec![format!("Bearer {INSTANCE_TOKEN}")]
        );
        // A fleet tenant is the account owner's: another person's join is refused, and a
        // token the joiner presents is not what decides.
        assert_eq!(
            gate.admit(
                Some(&p.live("did:scid:coasys:1:bob", "active")),
                "did:scid:coasys:1:bob",
                NOW
            ),
            Err(HostRefusal::EntitlementInvalid("sub".into()))
        );
    }

    #[tokio::test]
    async fn a_held_entitlement_from_the_platform_refuses() {
        let p = Platform::new("k1");
        let server = Server::start(Reply::Token(p.live(SUB, "held"))).await;
        let (_, now) = clock(NOW);
        let holder = fleet(&p, &server.url, now);
        let gate = EntitlementGate::fleet(p.keys(), holder.clone());
        holder.refresh_once().await;
        assert_eq!(
            gate.admit(None, SUB, NOW),
            Err(HostRefusal::EntitlementRefused("held"))
        );
    }

    #[tokio::test]
    async fn a_404_unknown_account_refuses_and_drops_the_token_held() {
        let p = Platform::new("k1");
        let server = Server::start(Reply::Token(p.live(SUB, "active"))).await;
        let (_, now) = clock(NOW);
        let holder = fleet(&p, &server.url, now);
        let gate = EntitlementGate::fleet(p.keys(), holder.clone());
        holder.refresh_once().await;
        assert_eq!(gate.admit(None, SUB, NOW), Ok(()));

        server.reply(Reply::Status(404, r#"{"error":"unknown-account"}"#));
        holder.refresh_once().await;
        assert_eq!(
            gate.admit(None, SUB, NOW),
            Err(HostRefusal::EntitlementRequired)
        );
    }

    #[tokio::test]
    async fn a_wrong_instance_token_gets_a_401_and_no_entitlement() {
        let p = Platform::new("k1");
        let server = Server::start(Reply::Token(p.live(SUB, "active"))).await;
        let (_, now) = clock(NOW);
        let holder = Arc::new(FleetEntitlement::new(
            p.keys(),
            &server.url,
            crate::secret::Secret::new("someone-elses"),
            now,
        ));
        let gate = EntitlementGate::fleet(p.keys(), holder.clone());
        holder.refresh_once().await;
        assert_eq!(
            gate.admit(None, SUB, NOW),
            Err(HostRefusal::EntitlementRequired)
        );
    }

    #[tokio::test]
    async fn with_the_platform_down_the_last_valid_token_admits_until_its_exp() {
        let p = Platform::new("k1");
        let server = Server::start(Reply::Token(p.live(SUB, "active"))).await;
        let (clock_now, now) = clock(NOW);
        let holder = fleet(&p, &server.url, now);
        let gate = EntitlementGate::fleet(p.keys(), holder.clone());
        holder.refresh_once().await;

        server.stop().await;
        holder.refresh_once().await;

        clock_now.store(NOW + 599, Ordering::SeqCst);
        assert_eq!(gate.admit(None, SUB, NOW + 599), Ok(()));
        clock_now.store(NOW + 600, Ordering::SeqCst);
        assert_eq!(
            gate.admit(None, SUB, NOW + 600),
            Err(HostRefusal::EntitlementRequired)
        );
    }

    #[tokio::test]
    async fn a_503_or_a_forged_token_keeps_the_last_valid_one() {
        let p = Platform::new("k1");
        let server = Server::start(Reply::Token(p.live(SUB, "active"))).await;
        let (_, now) = clock(NOW);
        let holder = fleet(&p, &server.url, now);
        let gate = EntitlementGate::fleet(p.keys(), holder.clone());
        holder.refresh_once().await;

        server.reply(Reply::Status(503, r#"{"error":"no-signing-key"}"#));
        holder.refresh_once().await;
        assert_eq!(gate.admit(None, SUB, NOW), Ok(()));

        let forger = Platform::new("k1");
        server.reply(Reply::Token(forger.live(SUB, "active")));
        holder.refresh_once().await;
        assert_eq!(gate.admit(None, SUB, NOW), Ok(()));
        assert_eq!(holder.current_at(NOW).unwrap().exp, NOW + 600);
    }

    #[tokio::test]
    async fn the_newest_valid_token_is_the_one_kept() {
        let p = Platform::new("k1");
        let server =
            Server::start(Reply::Token(p.token(SUB, "active", NOW + 100, NOW + 700))).await;
        let (_, now) = clock(NOW + 100);
        let holder = fleet(&p, &server.url, now);
        holder.refresh_once().await;
        // An older token (a stale answer) does not replace it.
        server.reply(Reply::Token(p.token(SUB, "active", NOW, NOW + 600)));
        holder.refresh_once().await;
        assert_eq!(holder.current_at(NOW + 100).unwrap().exp, NOW + 700);
        // A newer one does, even when it says the account is held.
        server.reply(Reply::Token(p.token(SUB, "held", NOW + 150, NOW + 800)));
        holder.refresh_once().await;
        assert_eq!(
            holder.current_at(NOW + 100).unwrap().status,
            EntitlementStatus::Held
        );
    }

    #[tokio::test]
    async fn the_next_refresh_is_before_exp_and_a_failure_backs_off() {
        let p = Platform::new("k1");
        let server = Server::start(Reply::Token(p.live(SUB, "active"))).await;
        let (_, now) = clock(NOW);
        let holder = fleet(&p, &server.url, now);
        assert_eq!(
            holder.refresh_once().await,
            std::time::Duration::from_secs(600 - REFRESH_BEFORE_EXP_SECS)
        );
        server.reply(Reply::Status(503, "{}"));
        assert_eq!(
            holder.refresh_once().await,
            std::time::Duration::from_secs(5)
        );
        assert_eq!(
            holder.refresh_once().await,
            std::time::Duration::from_secs(10)
        );
        server.reply(Reply::Token(p.live(SUB, "active")));
        holder.refresh_once().await;
        server.reply(Reply::Status(503, "{}"));
        assert_eq!(
            holder.refresh_once().await,
            std::time::Duration::from_secs(5),
            "a success resets the backoff"
        );
    }

    #[tokio::test]
    async fn the_refresher_loop_fetches_the_entitlement() {
        let p = Platform::new("k1");
        let server = Server::start(Reply::Token(p.live(SUB, "active"))).await;
        let (_, now) = clock(NOW);
        let holder = fleet(&p, &server.url, now);
        let task = holder.clone().spawn();
        tokio::time::timeout(std::time::Duration::from_secs(10), async {
            while holder.current_at(NOW).is_none() {
                tokio::time::sleep(std::time::Duration::from_millis(10)).await;
            }
        })
        .await
        .expect("the refresher fetched a token within 10 s");
        task.abort();
    }
}
