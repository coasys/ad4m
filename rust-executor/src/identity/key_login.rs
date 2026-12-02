//! Login with a device key, and the end of the sessions of a key that stops being valid.
//!
//! A native app asks `user.sessionChallenge` for a one-use challenge, signs a [`KeyStatement`]
//! with one of its person's device keys under `coasys:session`, and sends it to
//! `user.loginWithKey`. The executor checks, in order: the challenge (consumed whatever
//! follows), the audience (its own DID, an `audience` origin it answers at ([`Audiences`]),
//! `issuedAt` within [`CLOCK_SKEW`] of its clock), the signature, the key (a device key of the
//! named log, valid at the log's trusted seq, without the bot mark, read at most [`LOGIN_MAX_AGE`] ago), then the role:
//!
//! - the identity is the operator record's: the operator role ([`KeyGrant::Operator`]);
//! - a local agent speaks for the identity (`identity_agents`, its own device key valid in the
//!   log at the trusted seq): a grant on that agent, the main agent first;
//! - otherwise `not-known`.
//!
//! A refusal answers one stable reason ([`KeyLoginError::code`]) and leaves no state but the
//! consumed challenge. A login mints a grant bound to the key for [`KEY_SESSION_TTL`];
//! `user.renewSession` moves its expiry on a fresh verdict, keeping its id. A key that stops
//! being valid ends its grants: at once on the cache's [`VerdictChange`], and on the re-check
//! every [`KEY_RECHECK_INTERVAL`], which also ends grants whose key could not be read for
//! [`STORE_OUTAGE_GRACE`] (fail closed).

use std::collections::{BTreeMap, HashMap};
use std::net::{IpAddr, Ipv4Addr, Ipv6Addr};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use ad4m_identity_core::{did_of, signing_bytes, SESSION_DOMAIN};
use base64::Engine;
use rand::RngCore;

use super::cache::scid_from;
use super::connect;
use super::resolver::{multikey_of, SessionKey, SessionKeyError};
use super::service::IdentityService;
use super::types::{
    EndedSessions, KeyPurpose, KeySessionResult, KeyStatement, LoginWithKeyParams,
    LoginWithKeyResult, RedeemCodeParams, RenewedSession, SessionChallenge, SessionClient,
    SessionInfo, SessionRole, SignedKeyStatement, UnsignedKeyStatement, WebLoginCode,
};
use super::verdict::{KeyVerdict, VerdictChange};
use crate::agent::capabilities::{
    get_user_default_capabilities, grant_caps_for, AuthInfo, AGENT_AUTH_CAPABILITY,
    AGENT_UPDATE_CAPABILITY, TOKEN_EXPIRY_LEEWAY_SECONDS,
};
use crate::agent::grants::{self, Grants, KeyBinding, KeyGrant, LiveGrant};
use crate::agent::session::{Principal, Session};
use crate::agent::{did_for_context, AgentContext};
use crate::api::ws_handler::WsRpcError;

/// How long a key session's grant lives after its login or its last renewal.
pub const KEY_SESSION_TTL: u64 = 60 * 60;
/// How long a challenge stays open.
pub const CHALLENGE_TTL: u64 = 60;
/// The most challenges open at once for callers other than key sessions renewing (each of
/// those has its own slot).
pub const MAX_OPEN_CHALLENGES: usize = 10_000;
/// The most challenges one address holds open at once.
pub const CHALLENGES_PER_SOURCE: usize = 100;
/// How far a statement's `issuedAt` may be from the executor's clock.
pub const CLOCK_SKEW: u64 = 120;
/// The oldest read of a key's log a login takes; an older one goes to the store. A renewal
/// always reads the store.
pub const LOGIN_MAX_AGE: u64 = 5 * 60;
/// How often the keys of live key-bound grants are read again from the store: the longest a
/// revocation the store holds leaves a session open when the cache's change missed it. It
/// is also one re-check pass's deadline.
pub const KEY_RECHECK_INTERVAL: Duration = Duration::from_secs(5 * 60);
/// The most one store read of a re-check may take: longer counts as the outage it is, so a
/// stuck read cannot hold the interval's revocation window open. A pass fits
/// [`KEY_RECHECK_INTERVAL`] / [`KEY_READ_TIMEOUT`] sequential reads per slot.
pub const KEY_READ_TIMEOUT: Duration = Duration::from_secs(60);
/// The least store reads of one re-check that run at once; a pass widens it to
/// ⌈keys × [`KEY_READ_TIMEOUT`] / [`KEY_RECHECK_INTERVAL`]⌉ when more keys are live.
/// With every read stalled to its timeout, every key's read then still starts within the
/// pass's one deadline ([`KEY_RECHECK_INTERVAL`]), so a readable revoked key waits at most
/// an interval, not a pass per batch.
pub const KEY_RECHECK_READS_AT_ONCE: usize = 8;
/// How long a key-bound grant lasts on its last valid verdict while the store cannot be read:
/// a renewal proceeds, and the re-check keeps it, until then.
pub const STORE_OUTAGE_GRACE: u64 = 60 * 60;
/// The most a renewal's store read takes before the cached-verdict fallback answers:
/// under the SDK's call timeout (30 s), so the answer still reaches the caller. Each
/// renewal caps it further by what is left of the grant's validity — the call is a
/// child of the session's end — less [`RENEW_ANSWER_MARGIN`], so the fallback and the
/// answer run before that end cancels the call.
pub const RENEW_READ_TIMEOUT: Duration = Duration::from_secs(20);
/// What a renewal leaves between the end of its read's budget and the grant's last
/// valid moment (its expiry plus the token leeway, when `Session::over` fires and
/// cancels the call): the fallback and the answer fit in it.
const RENEW_ANSWER_MARGIN: Duration = Duration::from_secs(2);

/// Why a key login, a renewal or a statement signature was refused.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum KeyLoginError {
    /// The challenge is unknown, used or expired.
    Challenge,
    /// The statement names another executor (its DID, or an `audience` origin that does not
    /// name this executor), or its `issuedAt` is off the executor's clock.
    Audience,
    /// The statement's `audience` names an origin this executor does not accept key
    /// statements for: none of the configured `public_origins`, and without any set none of
    /// its own loopback origins. It restricts what the statement is signed for, not where
    /// the caller is.
    NoPublicOrigin,
    /// This executor accepts no key statement at all: it listens on the network (TLS, or
    /// `localhost` off) and `public_origins` is unset, so a remote caller could sign a
    /// loopback audience just as easily as any other and no origin is an accepted audience.
    /// The refusal names the setting that opens it.
    NoAudience,
    /// The signature does not hold under the statement's key.
    Signature,
    /// The key is not a valid device key of the named log at its trusted seq, or a bot's.
    Key,
    /// The identity has no role on this executor.
    NotKnown,
    /// The store did not answer, and no recent enough read of the log is cached.
    StoreUnavailable,
    /// A renewal names another grant or another key than the session's.
    Grant,
    /// A web statement's origin is not one of the origins the registry lists for its app (or
    /// the registry does not know the app).
    Origin,
    /// The registry of apps did not answer, so a web login cannot be checked.
    RegistryUnavailable,
    /// `user.redeemCode`: the code is unknown, used, expired, or the verifier is not the one
    /// of the login's `codeChallenge`. The code is spent either way.
    Code,
    /// Too many challenges are open.
    TooManyChallenges,
    /// The session may not do this: the message says what it lacks.
    Forbidden(String),
    /// The call does not fit the session (no key-bound grant, no identity to sign for) or the
    /// statement's shape: the message says which.
    BadRequest(String),
    Internal(String),
}

impl KeyLoginError {
    /// The stable reason a refusal answers.
    pub fn code(&self) -> &'static str {
        match self {
            KeyLoginError::Challenge => "challenge",
            KeyLoginError::Audience => "audience",
            KeyLoginError::NoPublicOrigin => "no-public-origin",
            KeyLoginError::NoAudience => "no-audience",
            KeyLoginError::Signature => "signature",
            KeyLoginError::Key => "key",
            KeyLoginError::NotKnown => "not-known",
            KeyLoginError::StoreUnavailable => "store-unavailable",
            KeyLoginError::Grant => "grant",
            KeyLoginError::Origin => "origin",
            KeyLoginError::RegistryUnavailable => "registry-unavailable",
            KeyLoginError::Code => "code",
            KeyLoginError::TooManyChallenges => "too-many-challenges",
            KeyLoginError::Forbidden(_) => "forbidden",
            KeyLoginError::BadRequest(_) => "bad-request",
            KeyLoginError::Internal(_) => "internal",
        }
    }
}

impl From<KeyLoginError> for WsRpcError {
    fn from(e: KeyLoginError) -> Self {
        let code = e.code();
        match e {
            KeyLoginError::Challenge
            | KeyLoginError::Audience
            | KeyLoginError::Signature
            | KeyLoginError::Key
            | KeyLoginError::NotKnown
            | KeyLoginError::Origin
            | KeyLoginError::Code
            | KeyLoginError::Grant => WsRpcError::forbidden(code),
            KeyLoginError::NoPublicOrigin => WsRpcError::forbidden(format!(
                "{code}: the statement's audience is no origin this executor takes key \
                 statements for (without public_origins, only its own loopback origins). \
                 Set public_origins (--public-origin) to the origin clients reach it at"
            )),
            KeyLoginError::NoAudience => WsRpcError::forbidden(format!(
                "{code}: key login on a network listener needs public_origins \
                 (--public-origin): the origins clients reach this executor at"
            )),
            KeyLoginError::StoreUnavailable | KeyLoginError::RegistryUnavailable => WsRpcError {
                code: 503,
                message: code.into(),
                data: None,
            },
            KeyLoginError::TooManyChallenges => WsRpcError::too_many_requests(code),
            KeyLoginError::Forbidden(m) => WsRpcError::forbidden(m),
            KeyLoginError::BadRequest(m) => WsRpcError::bad_request(m),
            KeyLoginError::Internal(m) => WsRpcError::internal(m),
        }
    }
}

/// Who a challenge is for, which decides the budget it draws from.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum ChallengeSource {
    /// A key session renewing: its grant's one slot, outside the shared pool. A new challenge
    /// for the grant replaces the one still open.
    Grant(String),
    /// Any other caller, by the address it connects from ([`ChallengeSource::peer`]): at most
    /// [`CHALLENGES_PER_SOURCE`] open, all of them together at most [`MAX_OPEN_CHALLENGES`].
    /// `None` when the address is unknown (a server without connect info, in-process calls).
    Peer(Option<IpAddr>),
}

impl ChallengeSource {
    /// The source of a `user.sessionChallenge` call: the grant of a key session, else the
    /// address the caller connects from. A grant that inherited its binding from the
    /// approving session (`KeyBinding::delegated`) renews nothing, so it draws from the
    /// caller's pool like every other caller.
    pub fn of(session: &Session, peer: Option<IpAddr>) -> ChallengeSource {
        match session.grant() {
            Some(grant) if grant.key.as_ref().is_some_and(|k| !k.delegated()) => {
                ChallengeSource::Grant(grant.id.0.clone())
            }
            _ => ChallengeSource::peer(peer),
        }
    }

    /// The budget of the address `peer`: every loopback address is one source (127.0.0.1), an
    /// IPv4-mapped IPv6 address is its IPv4 address, and an IPv6 address counts by its /64,
    /// the block one host gets.
    pub fn peer(peer: Option<IpAddr>) -> ChallengeSource {
        ChallengeSource::Peer(peer.map(|ip| {
            let ip = match ip {
                IpAddr::V6(v6) => v6.to_ipv4_mapped().map_or(IpAddr::V6(v6), IpAddr::V4),
                v4 => v4,
            };
            match ip {
                ip if ip.is_loopback() => IpAddr::V4(Ipv4Addr::LOCALHOST),
                IpAddr::V6(v6) => {
                    let s = v6.segments();
                    IpAddr::V6(Ipv6Addr::new(s[0], s[1], s[2], s[3], 0, 0, 0, 0))
                }
                v4 => v4,
            }
        }))
    }
}

struct OpenChallenge {
    expires: u64,
    source: ChallengeSource,
}

#[derive(Default)]
struct Open {
    challenges: HashMap<String, OpenChallenge>,
    /// How many challenges each address holds; their sum is the shared pool's use.
    per_peer: HashMap<Option<IpAddr>, usize>,
    /// The open challenge of each grant.
    slots: HashMap<String, String>,
}

impl Open {
    fn pool(&self) -> usize {
        self.challenges.len() - self.slots.len()
    }

    fn take(&mut self, challenge: &str) -> Option<u64> {
        let open = self.challenges.remove(challenge)?;
        match &open.source {
            ChallengeSource::Grant(grant) => {
                self.slots.remove(grant);
            }
            ChallengeSource::Peer(peer) => {
                if let Some(held) = self.per_peer.get_mut(peer) {
                    *held -= 1;
                    if *held == 0 {
                        self.per_peer.remove(peer);
                    }
                }
            }
        }
        Some(open.expires)
    }
}

/// The open challenges, each with its expiry (Unix seconds) and source. In memory only: a
/// restart drops them, and a challenge never outlives [`CHALLENGE_TTL`] anyway.
#[derive(Default)]
pub struct Challenges {
    open: Mutex<Open>,
}

impl Challenges {
    /// A new challenge for `source`, open until the expiry it answers with. Expired challenges
    /// go first. An address at its [`CHALLENGES_PER_SOURCE`], or a full pool, gets
    /// `TooManyChallenges`; a grant always gets one, and its previous one closes.
    pub fn issue(
        &self,
        source: &ChallengeSource,
        now: u64,
    ) -> Result<(String, u64), KeyLoginError> {
        let mut open = self
            .open
            .lock()
            .map_err(|_| KeyLoginError::Internal("the challenge store is poisoned".into()))?;
        let expired: Vec<String> = open
            .challenges
            .iter()
            .filter(|(_, c)| c.expires < now)
            .map(|(challenge, _)| challenge.clone())
            .collect();
        for challenge in expired {
            open.take(&challenge);
        }
        match source {
            ChallengeSource::Grant(grant) => {
                if let Some(previous) = open.slots.get(grant).cloned() {
                    open.take(&previous);
                }
            }
            ChallengeSource::Peer(peer) => {
                if open.pool() >= MAX_OPEN_CHALLENGES
                    || open.per_peer.get(peer).copied().unwrap_or(0) >= CHALLENGES_PER_SOURCE
                {
                    return Err(KeyLoginError::TooManyChallenges);
                }
            }
        }
        let mut bytes = [0u8; 32];
        rand::rngs::OsRng.fill_bytes(&mut bytes);
        let challenge = base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(bytes);
        let expires = now + CHALLENGE_TTL;
        match source {
            ChallengeSource::Grant(grant) => {
                open.slots.insert(grant.clone(), challenge.clone());
            }
            ChallengeSource::Peer(peer) => *open.per_peer.entry(*peer).or_default() += 1,
        }
        open.challenges.insert(
            challenge.clone(),
            OpenChallenge {
                expires,
                source: source.clone(),
            },
        );
        Ok((challenge, expires))
    }

    /// Uses `challenge` up: true when it was open and has not expired. It is gone afterwards,
    /// whatever the answer.
    pub fn consume(&self, challenge: &str, now: u64) -> bool {
        self.open
            .lock()
            .ok()
            .and_then(|mut open| open.take(challenge))
            .is_some_and(|expires| now <= expires)
    }

    #[cfg(test)]
    fn len(&self) -> usize {
        self.open.lock().unwrap().challenges.len()
    }
}

/// The executor's DID: the `executor` of every statement it accepts.
pub fn executor_did() -> Result<String, KeyLoginError> {
    crate::agent::capabilities::token::issuer_did()
        .map_err(|e| KeyLoginError::Internal(e.to_string()))
}

/// Whether `session` may ask for a challenge: a key session may, whatever its capabilities
/// (its grant's key binding is the proof, and its challenge is its grant's own slot); every
/// other caller needs AGENT_AUTH, which the anonymous set holds too.
pub fn may_ask_challenge(session: &Session) -> bool {
    session.key_binding().is_some() || session.may(&AGENT_AUTH_CAPABILITY)
}

/// `user.sessionChallenge`, for `source` ([`ChallengeSource::of`]). Refused when no
/// statement's audience can pass ([`Audiences::None`]): a challenge could only be spent.
pub fn challenge(
    service: &IdentityService,
    source: &ChallengeSource,
    now: u64,
) -> Result<SessionChallenge, KeyLoginError> {
    service.audiences.admit()?;
    let executor = executor_did()?;
    let (challenge, expires_at) = service.challenges.issue(source, now)?;
    Ok(SessionChallenge {
        challenge,
        executor,
        expires_at,
    })
}

/// The shape every statement this executor takes has: version 1, a `did:scid:coasys:1`
/// identity and an Ed25519 device key; a `grant` exactly on a renewal; no PKCE for a native
/// client; for a web client (`allow_web`) the PKCE `codeChallenge` of a login and none on a
/// renewal.
fn check_shape(
    v: u8,
    purpose: KeyPurpose,
    client: &SessionClient,
    code_challenge: Option<&String>,
    grant: Option<&String>,
    expected: KeyPurpose,
    allow_web: bool,
) -> Result<(), KeyLoginError> {
    let bad = |m: &str| Err(KeyLoginError::BadRequest(m.to_string()));
    if v != 1 {
        return bad("a key statement has v 1");
    }
    if purpose != expected {
        return match expected {
            KeyPurpose::Login => bad("user.loginWithKey takes a statement with purpose login"),
            KeyPurpose::Renew => bad("user.renewSession takes a statement with purpose renew"),
        };
    }
    match (client, expected, code_challenge) {
        (SessionClient::Native, _, Some(_)) => {
            return bad("a native statement carries no codeChallenge")
        }
        (SessionClient::Native, _, None) => {}
        (SessionClient::Web { .. }, _, _) if !allow_web => {
            return bad("this call takes a native statement")
        }
        (SessionClient::Web { origin }, _, _)
            if normalise_origin(origin).as_deref() != Ok(origin.as_str()) =>
        {
            return bad("a web statement's origin is scheme://host[:port], normalised")
        }
        (SessionClient::Web { .. }, KeyPurpose::Login, Some(challenge))
            if connect::is_s256_challenge(challenge) => {}
        (SessionClient::Web { .. }, KeyPurpose::Login, _) => {
            return bad("a web login carries the S256 codeChallenge of its verifier")
        }
        (SessionClient::Web { .. }, KeyPurpose::Renew, None) => {}
        (SessionClient::Web { .. }, KeyPurpose::Renew, Some(_)) => {
            return bad("a renewal carries no codeChallenge")
        }
    }
    match (expected, grant) {
        (KeyPurpose::Login, Some(_)) => bad("a login statement names no grant"),
        (KeyPurpose::Renew, None) => bad("a renew statement names the grant it renews"),
        _ => Ok(()),
    }
}

fn check_identity(statement: &KeyStatement) -> Result<(), KeyLoginError> {
    if ad4m_identity_core::scid_of(&statement.scid).is_none() {
        return Err(KeyLoginError::BadRequest(format!(
            "{} is not a did:scid:coasys:1 identity",
            statement.scid
        )));
    }
    if !ad4m_identity_core::is_ed25519_multikey(&statement.key) {
        return Err(KeyLoginError::BadRequest(format!(
            "{} is not an Ed25519 multikey",
            statement.key
        )));
    }
    Ok(())
}

fn check_audience(
    statement: &KeyStatement,
    executor: &str,
    audiences: &Audiences,
    now: u64,
) -> Result<(), KeyLoginError> {
    if statement.executor != executor || now.abs_diff(statement.issued_at) > CLOCK_SKEW {
        return Err(KeyLoginError::Audience);
    }
    audiences.check(&statement.audience)
}

/// `origin` as `scheme://host[:port]`: `ws`/`wss` read as `http`/`https`, the host lowercase
/// (IDNA), a default port left out, a trailing `/` dropped. Anything else (another scheme, a
/// path, a query, credentials) is not an origin.
pub fn normalise_origin(origin: &str) -> Result<String, String> {
    let not = |why: &str| format!("{origin} is not an http(s) origin: {why}");
    let trimmed = origin.trim();
    // The parser drops `.` and `..`, so a path, a query or a fragment is refused on the
    // supplied text.
    if supplied_origin_has_path(trimmed) {
        return Err(not("it is not scheme://host[:port]"));
    }
    let mut url = url::Url::parse(trimmed).map_err(|e| not(&e.to_string()))?;
    let scheme = match url.scheme() {
        "http" | "ws" => "http",
        "https" | "wss" => "https",
        _ => return Err(not("the scheme is not http, https, ws or wss")),
    };
    if url.host().is_none() {
        return Err(not("no host"));
    }
    if !url.username().is_empty() || url.password().is_some() {
        return Err(not("it carries credentials"));
    }
    // A default port of the old scheme is already gone; `ws` and `http` share theirs.
    url.set_scheme(scheme)
        .map_err(|_| not("the scheme cannot change"))?;
    Ok(url.origin().ascii_serialization())
}

/// `true` unless the supplied `origin` is `scheme://authority` with at most a trailing `/`.
/// The parser also takes a special scheme without `//` and `\` as a separator, and drops dot
/// segments, so only the supplied text shows a path.
fn supplied_origin_has_path(origin: &str) -> bool {
    let Some((_, rest)) = origin.split_once("://") else {
        return true;
    };
    let authority = rest.strip_suffix('/').unwrap_or(rest);
    authority.contains(['/', '\\', '?', '#'])
}

/// Whether the normalised origin `origin` names this machine: `localhost` (or a name under
/// it), `127.0.0.0/8` or `::1`.
fn is_loopback_origin(origin: &str) -> bool {
    match url::Url::parse(origin)
        .ok()
        .and_then(|u| u.host().map(|h| h.to_owned()))
    {
        Some(url::Host::Domain(name)) => name == "localhost" || name.ends_with(".localhost"),
        Some(url::Host::Ipv4(ip)) => ip.is_loopback(),
        Some(url::Host::Ipv6(ip)) => ip.is_loopback(),
        None => false,
    }
}

/// The origins a key statement's `audience` may name on this executor.
///
/// Only configuration decides them, never the request: the `Host` a connection sends is the
/// caller's to choose, and a server that relays a person's statement sends whichever one the
/// statement names. The app signs the origin it dialed, so a statement it signed for another
/// server's origin is refused here. On a loopback-only listener without `public_origins` the
/// executor's own loopback origins are the audiences; on a listener the network reaches,
/// none — accepting a loopback audience there would take a statement from anywhere, so key
/// login is refused until `public_origins` names origins.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Audiences {
    /// `public_origins`, normalised: these and no other.
    Public(Vec<String>),
    /// No `public_origins`: only this executor's own loopback origins on its API port
    /// ([`Audiences::loopback`]). That restricts the origin the statement is signed
    /// for, not where the caller is: a caller anywhere signs for a loopback origin
    /// just the same.
    Loopback(Vec<String>),
    /// No `public_origins` on a listener the network reaches (TLS, or `localhost`
    /// off): no origin at all. A remote caller signs a statement for a loopback
    /// origin just as easily as for any other, so accepting it accepts statements
    /// from anywhere. Key login is refused until `public_origins` names the origins
    /// clients reach this executor at.
    None,
}

impl Default for Audiences {
    /// No origin at all: an executor whose API port is unknown accepts no key statement.
    fn default() -> Self {
        Audiences::Loopback(vec![])
    }
}

impl Audiences {
    /// The configured `public_origins` when there are any, else the loopback origins of
    /// `api_port` — and none at all ([`Audiences::None`]) on a listener the network
    /// reaches (`network_listener`: TLS, or `localhost` off) without `public_origins`,
    /// since a remote caller signs a loopback audience just as easily. Fails on a
    /// configured value that is not an origin ([`normalise_origin`]).
    pub fn new(
        public_origins: &[String],
        api_port: Option<u16>,
        network_listener: bool,
    ) -> Result<Self, String> {
        if public_origins.is_empty() {
            return Ok(if network_listener {
                Audiences::None
            } else {
                api_port.map(Audiences::loopback).unwrap_or_default()
            });
        }
        public_origins
            .iter()
            .map(|origin| normalise_origin(origin).map_err(|e| format!("public_origins: {e}")))
            .collect::<Result<_, _>>()
            .map(Audiences::Public)
    }

    /// `http://127.0.0.1:<port>`, `http://localhost:<port>` and `http://[::1]:<port>`.
    pub fn loopback(port: u16) -> Self {
        Audiences::Loopback(
            ["127.0.0.1", "localhost", "[::1]"]
                .iter()
                .filter_map(|host| normalise_origin(&format!("http://{host}:{port}")).ok())
                .collect(),
        )
    }

    /// `Err` when the executor accepts no origin at all ([`Audiences::None`]), for
    /// `user.sessionChallenge` too: a challenge there could only be spent on a refusal.
    pub fn admit(&self) -> Result<(), KeyLoginError> {
        match self {
            Audiences::None => Err(KeyLoginError::NoAudience),
            _ => Ok(()),
        }
    }

    /// `Ok` when `audience` is one of these origins. Otherwise `Audience`; or, with no
    /// `public_origins` and an audience beyond this machine, `NoPublicOrigin`, which names the
    /// setting; or `NoAudience` when there is no accepted origin at all.
    pub fn check(&self, audience: &str) -> Result<(), KeyLoginError> {
        self.admit()?;
        let Ok(audience) = normalise_origin(audience) else {
            return Err(KeyLoginError::Audience);
        };
        match self {
            Audiences::Public(origins) | Audiences::Loopback(origins)
                if origins.contains(&audience) =>
            {
                Ok(())
            }
            Audiences::Loopback(_) if !is_loopback_origin(&audience) => {
                Err(KeyLoginError::NoPublicOrigin)
            }
            _ => Err(KeyLoginError::Audience),
        }
    }
}

/// Whether `proof.sig` is the statement key's signature over
/// `signing_bytes("coasys:session", statement)`.
pub fn signature_holds(proof: &SignedKeyStatement) -> bool {
    let Some(sig) = ad4m_hash_chain::decode_proof_value(&proof.sig) else {
        return false;
    };
    ad4m_identity_core::verify_signed(SESSION_DOMAIN, &proof.statement, &proof.statement.key, &sig)
}

/// The verdict of the statement's key in the statement's log, at most [`LOGIN_MAX_AGE`] old.
async fn admitted_key(
    service: &IdentityService,
    statement: &KeyStatement,
) -> Result<SessionKey, KeyLoginError> {
    let found = service
        .resolver
        .session_key(&statement.scid, &statement.key, LOGIN_MAX_AGE)
        .await
        .map_err(|e| match e {
            SessionKeyError::NotListed => KeyLoginError::Key,
            SessionKeyError::StoreUnavailable => KeyLoginError::StoreUnavailable,
        })?;
    if !found.admits() {
        return Err(KeyLoginError::Key);
    }
    Ok(found)
}

fn db<R>(
    f: impl FnOnce(&dyn crate::db_backend::DbBackend) -> crate::db::Ad4mDbResult<R>,
) -> Result<R, KeyLoginError> {
    f(crate::db_backend::db_backend()).map_err(|e| KeyLoginError::Internal(e.to_string()))
}

/// Who a key login of the identity `did` (whose key `key` the log admits) acts as here: the
/// operator role for the operator record's identity, else the local agent that speaks for it.
async fn role_for(
    service: &IdentityService,
    did: &str,
    key: &SessionKey,
    operator_allowed: bool,
) -> Result<Role, KeyLoginError> {
    if operator_allowed && db(|db| db.operator_record())?.is_some_and(|record| record.scid == did) {
        return Ok(Role::Operator);
    }
    let mut agents = db(|db| db.agents_of_identity(&key.scid))?;
    let main = did_for_context(&AgentContext::main_agent()).ok();
    // The main agent first, then the managed agents in their order.
    agents.sort_by_key(|agent| Some(agent) != main.as_ref());
    for agent_did in agents {
        // The agent speaks for the identity only while its own device key is valid there.
        let Some(agent_key) = multikey_of(&agent_did) else {
            continue;
        };
        let speaks = service
            .resolver
            .cached_session_key(&key.scid, agent_key)
            .await
            .is_ok_and(|k| k.admits());
        if !speaks {
            continue;
        }
        return Ok(if Some(&agent_did) == main.as_ref() {
            Role::Agent(AgentContext::main_agent())
        } else {
            Role::Agent(AgentContext::managed(agent_did))
        });
    }
    Err(KeyLoginError::NotKnown)
}

enum Role {
    Operator,
    Agent(AgentContext),
}

/// Whether `grant`'s agent still speaks for the identity `scid` its key is bound to,
/// as `role_for` asked at the mint: still bound to it in `identity_agents`, its own
/// device key still admitted at the log's trusted seq. An operator-role grant names
/// no agent. The check reads only the cache and the database: it holds in an outage.
async fn agent_speaks(service: &IdentityService, grant: &LiveGrant, scid: &str) -> bool {
    if grant.is_operator() {
        return true;
    }
    // A binding the grant inherited from the approving session names that session's
    // identity — not one the grant's agent had to speak for at the mint (the operator
    // approves for any agent). The grant lives and dies with the bound key alone.
    if grant.key.as_ref().is_some_and(|k| k.delegated()) {
        return true;
    }
    let Ok(agent_did) = did_for_context(&grant.agent) else {
        return false;
    };
    // An agent bound to another identity cannot speak for this one; an agent the
    // table does not bind at all keeps the grant — the table binds, it does not
    // revoke. A key the trusted log does not list is a verdict (`NotListed`), as
    // `role_for` reads it at login; only a cache that cannot judge keeps it —
    // unreadable, or holding no log of the identity at all: a check that cannot
    // read is no revocation, as for the bound key's own outage.
    // `identity_agents` holds the bare SCID; a grant's binding names the identity's DID.
    let bound = db(|db| db.agent_identity(&agent_did)).unwrap_or_default();
    if bound.is_some_and(|s| scid_from(&s) != scid_from(scid)) {
        return false;
    }
    match multikey_of(&agent_did) {
        Some(agent_key) => match service.resolver.cached_session_key(scid, agent_key).await {
            Ok(key) => key.admits(),
            Err(SessionKeyError::NotListed) => false,
            Err(SessionKeyError::StoreUnavailable) => true,
        },
        None => false,
    }
}

/// `user.loginWithKey`: checks the statement (see the module doc) and mints a key-bound grant.
pub async fn login(
    service: &IdentityService,
    params: LoginWithKeyParams,
    now: u64,
) -> Result<LoginWithKeyResult, KeyLoginError> {
    let LoginWithKeyParams { proof, app, app_id } = params;
    let statement = &proof.statement;
    if !service.challenges.consume(&statement.challenge, now) {
        return Err(KeyLoginError::Challenge);
    }
    check_shape(
        statement.v,
        statement.purpose,
        &statement.client,
        statement.code_challenge.as_ref(),
        statement.grant.as_ref(),
        KeyPurpose::Login,
        true,
    )?;
    check_identity(statement)?;
    let mut auth = AuthInfo::try_from(app).map_err(KeyLoginError::BadRequest)?;
    check_audience(statement, &executor_did()?, &service.audiences, now)?;
    if !signature_holds(&proof) {
        return Err(KeyLoginError::Signature);
    }
    // A web login: the registry says whether this origin is the app's and whether the app is
    // first-party. Only a first-party app holds the operator role; any other web app gets
    // the grant of the agent that speaks for the identity, within what it asked for.
    let web = match &statement.client {
        SessionClient::Native => None,
        SessionClient::Web { origin } => {
            let app_id = app_id
                .as_deref()
                .ok_or_else(|| KeyLoginError::BadRequest("a web login names its appId".into()))?;
            let registered = service.connect.registry.app(app_id).await?;
            if !registered.has_origin(origin) {
                return Err(KeyLoginError::Origin);
            }
            // The grant names the page it was made for; a renewal holds it to that origin.
            auth.app_url = Some(origin.clone());
            Some((origin.clone(), registered.first_party))
        }
    };
    let key = admitted_key(service, statement).await?;
    let operator_allowed = web.as_ref().map_or(true, |(_, first_party)| *first_party);
    let role = role_for(service, &statement.scid, &key, operator_allowed).await?;

    let (what, session_role) = match role {
        Role::Operator => (KeyGrant::Operator, SessionRole::Operator),
        Role::Agent(agent) => {
            let requested = auth
                .capabilities
                .clone()
                .unwrap_or_else(get_user_default_capabilities);
            let caps = grant_caps_for(&agent, &requested);
            let role = if agent.is_main_agent() {
                SessionRole::App
            } else {
                SessionRole::Tenant
            };
            (KeyGrant::Agent { agent, caps }, role)
        }
    };
    let binding = KeyBinding::new(
        statement.scid.clone(),
        statement.key.clone(),
        key.key_id.clone(),
        key.head_seq,
        // The store's last successful check, not this login's time: the outage grace of
        // renewals and the watcher runs from the check, whichever read admitted the login.
        key.checked_at,
    );
    let (token, grant) = grants::mint_key_grant(what, auth, binding, KEY_SESSION_TTL)
        .map_err(KeyLoginError::Internal)?;
    // A login dropped after the mint — the caller cancelled, or its socket went
    // away — leaves no live grant without an answer.
    let grant = EndUnlessAnswered(Some(grant));
    // The grant is in the map now, so a revocation that lands after here ends it
    // (`Grants::revoke_key` on the change, else the re-check). One that landed between the
    // key's verdict and the insert is caught by one fresh read of the store; a store that
    // does not answer leaves the trusted verdict the cache already holds to decide — a
    // revocation it processed while the grant went in still ends the grant, and a cache
    // that cannot judge at all fails closed. The read is bounded: a stalled store counts
    // as the outage it is, not a login that hangs.
    let read = match tokio::time::timeout(
        KEY_READ_TIMEOUT,
        service
            .resolver
            .session_key(&statement.scid, &statement.key, 0),
    )
    .await
    {
        Ok(read) => read,
        Err(_) => Err(SessionKeyError::StoreUnavailable),
    };
    let admitted = !grant.is_ended()
        && match read {
            Ok(key) => key.admits(),
            Err(SessionKeyError::StoreUnavailable) => match service
                .resolver
                .cached_session_key(&statement.scid, &statement.key)
                .await
            {
                Ok(key) => key.admits(),
                Err(_) => {
                    return Err(KeyLoginError::StoreUnavailable);
                }
            },
            Err(SessionKeyError::NotListed) => false,
        };
    if !admitted {
        return Err(KeyLoginError::Key);
    }
    // The fresh read can also age the selected agent's own key out: it is read again
    // as `role_for` read it, or the grant would act as an agent that no longer speaks
    // for the identity. An operator-role grant names no agent.
    if !grant.is_operator() {
        let agent_did =
            did_for_context(&grant.agent).map_err(|e| KeyLoginError::Internal(e.to_string()))?;
        let speaks = match multikey_of(&agent_did) {
            Some(agent_key) => service
                .resolver
                .cached_session_key(&statement.scid, &agent_key)
                .await
                .is_ok_and(|k| k.admits()),
            None => false,
        };
        if !speaks {
            return Err(KeyLoginError::NotKnown);
        }
    }
    let did = did_for_context(&grant.agent).map_err(|e| KeyLoginError::Internal(e.to_string()))?;
    let session = KeySessionResult {
        token,
        expires_at: grant.expires_at(),
        grant_id: grant.id.0.clone(),
        role: session_role,
        did,
        scid: statement.scid.clone(),
    };
    let Some((origin, _)) = web else {
        grant.keep();
        return Ok(LoginWithKeyResult::Session(session));
    };
    // A web login answers a code; the token waits for the app's verifier. The code's store
    // holds the grant now, and ends it unless the code is redeemed.
    let code_challenge = statement.code_challenge.clone().unwrap_or_default();
    let (code, expires_at) =
        service
            .connect
            .codes
            .issue(session, grant, code_challenge, origin, now)?;
    Ok(LoginWithKeyResult::Code(WebLoginCode { code, expires_at }))
}

/// `user.redeemCode`: the session that `code` opened, for the app that holds the verifier of
/// the login's `codeChallenge`.
pub fn redeem_code(
    service: &IdentityService,
    params: RedeemCodeParams,
    now: u64,
) -> Result<KeySessionResult, KeyLoginError> {
    service
        .connect
        .codes
        .redeem(&params.code, &params.code_verifier, now)
}

/// `user.renewSession`: one more [`KEY_SESSION_TTL`] for the caller's key-bound grant, on a
/// `renew` statement of the grant's own key naming the grant. The key is read again: a key no
/// longer valid ends the grant. While the store cannot be read, a grant whose key was found
/// valid less than [`STORE_OUTAGE_GRACE`] ago renews on the cached log.
pub async fn renew(
    service: &IdentityService,
    session: &Session,
    proof: SignedKeyStatement,
    now: u64,
) -> Result<RenewedSession, KeyLoginError> {
    let grant = key_grant(session)?;
    let binding = grant.key.as_ref().ok_or_else(not_a_key_session)?;
    let statement = &proof.statement;
    if !service.challenges.consume(&statement.challenge, now) {
        return Err(KeyLoginError::Challenge);
    }
    check_shape(
        statement.v,
        statement.purpose,
        &statement.client,
        statement.code_challenge.as_ref(),
        statement.grant.as_ref(),
        KeyPurpose::Renew,
        true,
    )?;
    // A web statement renews only a grant made for its origin.
    if let SessionClient::Web { origin } = &statement.client {
        if grant.auth.app_url.as_deref() != Some(origin.as_str()) {
            return Err(KeyLoginError::Grant);
        }
    }
    if statement.grant.as_deref() != Some(grant.id.0.as_str())
        || statement.key != binding.key
        || statement.scid != binding.scid
    {
        return Err(KeyLoginError::Grant);
    }
    check_audience(statement, &executor_did()?, &service.audiences, now)?;
    if !signature_holds(&proof) {
        return Err(KeyLoginError::Signature);
    }
    // The store is read whatever the cache's age: a failed refresh also marks the log as read
    // (backoff), and a renewal on that cached log would count as a check. On the cached log, the
    // key was not checked: the grace keeps running from the last real check, so a device
    // revoked on the store during the outage cannot renew past it.
    // The read's budget is the grant's own: the call it answers is a child of the
    // session's end, which fires when the grant's expiry plus the token leeway runs
    // out, so the read may hold at most that long less the margin the fallback and
    // the answer take — else the end cancels the call before either runs. No room
    // even to try decides on the cache at once.
    let started = tokio::time::Instant::now();
    let left = grant
        .expires_at()
        .saturating_add(TOKEN_EXPIRY_LEEWAY_SECONDS)
        .saturating_sub(now.saturating_add(RENEW_ANSWER_MARGIN.as_secs()));
    let read = if left == 0 {
        Err(SessionKeyError::StoreUnavailable)
    } else {
        match tokio::time::timeout(
            RENEW_READ_TIMEOUT.min(Duration::from_secs(left)),
            service.resolver.session_key(&binding.scid, &binding.key, 0),
        )
        .await
        {
            // The wait on the identity's lock counts too: a renewal queued behind a
            // stalled read still reaches the cached-verdict fallback inside the bound.
            Ok(read) => read,
            Err(_) => Err(SessionKeyError::StoreUnavailable),
        }
    };
    let (read, from_cache) = match read {
        Err(SessionKeyError::StoreUnavailable)
            if now.saturating_sub(binding.checked_at()) < STORE_OUTAGE_GRACE =>
        {
            let cached = service
                .resolver
                .cached_session_key(&binding.scid, &binding.key)
                .await;
            (cached, true)
        }
        other => (other, false),
    };
    let checked_at = if from_cache {
        binding.checked_at()
    } else {
        now
    };
    let key = match read {
        Ok(key) if key.admits() => key,
        Ok(_) | Err(SessionKeyError::NotListed) => {
            end(&grant);
            return Err(KeyLoginError::Key);
        }
        Err(SessionKeyError::StoreUnavailable) => return Err(KeyLoginError::StoreUnavailable),
    };
    // The grant's agent must still speak for the identity, as `role_for` asked at
    // the mint: a grant never renews as an agent whose binding or key is gone.
    if !agent_speaks(service, &grant, &binding.scid).await {
        end(&grant);
        return Err(KeyLoginError::NotKnown);
    }
    // A renewal on the cached log checks the grace at the commit, after its last wait: the
    // store read may have run its whole timeout, and the agent's lookup waits on the cache,
    // past the end of a grace that had begun to run out.
    if from_cache
        && now
            .saturating_add(started.elapsed().as_secs())
            .saturating_sub(binding.checked_at())
            >= STORE_OUTAGE_GRACE
    {
        return Err(KeyLoginError::StoreUnavailable);
    }
    let until = now + KEY_SESSION_TTL;
    let grant = Grants::global()
        .renew(&grant.id, until, key.head_seq, checked_at)
        .map_err(|e| match e {
            grants::GrantError::NotFound => KeyLoginError::Grant,
            grants::GrantError::Store(e) => KeyLoginError::Internal(e),
        })?;
    // The expiry is read once: a concurrent renewal may move it between the token's
    // signing and the answer, and the two must agree.
    let expires_at = grant.expires_at();
    let token = grants::renewed_token(&grant, expires_at).map_err(KeyLoginError::Internal)?;
    #[cfg(test)]
    renew_during(&grant);
    Ok(RenewedSession { token, expires_at })
}

/// Test seam for `renew`: a concurrent renewal that lands between the token's signing and
/// the answer, moving the grant's expiry on ([`RENEWAL_LATER`]).
#[cfg(test)]
fn renew_during(grant: &Arc<LiveGrant>) {
    use std::sync::atomic::Ordering;
    let later = RENEWAL_LATER.swap(0, Ordering::SeqCst);
    if later > 0 {
        let key = grant.key.as_ref().unwrap();
        Grants::global()
            .renew(&grant.id, later, key.head_seq(), key.checked_at())
            .unwrap();
    }
}

/// The expiry a concurrent renewal moves the grant to in [`renew_during`].
#[cfg(test)]
static RENEWAL_LATER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

fn not_a_key_session() -> KeyLoginError {
    KeyLoginError::BadRequest(
        "user.renewSession renews a session that a key login opened; this session is not one"
            .into(),
    )
}

/// `Ok` when a key login opened `session`: the one kind of session `user.renewSession` renews.
pub fn require_key_session(session: &Session) -> Result<(), KeyLoginError> {
    key_grant(session).map(|_| ())
}

fn key_grant(session: &Session) -> Result<Arc<LiveGrant>, KeyLoginError> {
    session
        .grant()
        .filter(|g| g.key.as_ref().is_some_and(|k| !k.delegated()))
        .cloned()
        .ok_or_else(not_a_key_session)
}

/// Ends `grant` on drop unless [`EndUnlessAnswered::keep`] takes it out: a login
/// abandoned after the mint — the caller cancelled, or its socket went away —
/// leaves no live grant without an answer.
pub(super) struct EndUnlessAnswered(Option<Arc<LiveGrant>>);

impl EndUnlessAnswered {
    pub(super) fn keep(mut self) -> Arc<LiveGrant> {
        self.0.take().expect("kept once")
    }
}

impl std::ops::Deref for EndUnlessAnswered {
    type Target = Arc<LiveGrant>;
    fn deref(&self) -> &Arc<LiveGrant> {
        self.0.as_ref().expect("the grant outlives the guard")
    }
}

impl Drop for EndUnlessAnswered {
    fn drop(&mut self) {
        if let Some(grant) = self.0.take() {
            end(&grant);
        }
    }
}

/// Revokes `grant`; a failed write is logged (the grant has ended in memory).
fn end(grant: &Arc<LiveGrant>) {
    if let Err(e) = Grants::global().revoke(std::slice::from_ref(grant)) {
        log::error!("key session {}: {e}", grant.id.0);
    }
}

/// `user.currentSession`: the caller's own session.
pub fn session_info(session: &Session) -> SessionInfo {
    let role = match &session.principal {
        Principal::Operator => SessionRole::Operator,
        Principal::Custody => SessionRole::Custody,
        Principal::Agent(AgentContext::Managed { .. }) => SessionRole::Tenant,
        Principal::Agent(AgentContext::Main) => SessionRole::App,
        Principal::Anonymous => SessionRole::Anonymous,
    };
    let binding = session.key_binding();
    SessionInfo {
        role,
        did: session.acts_as_did(),
        scid: binding.map(|b| b.scid.clone()),
        key_id: binding.map(|b| b.key_id.clone()),
        grant_id: session.grant_id().map(|id| id.0.clone()),
        expires_at: session.grant().map(|g| g.expires_at()),
        operator_source: session.operator_source().map(|s| s.as_str().to_string()),
    }
}

/// `user.endAllSessions`: ends every grant bound to a key of the caller's identity and, for a
/// session on a managed agent, every grant on that agent (password logins and approved apps
/// included). `keep_current` keeps the caller's own grant; `before` ends only grants made
/// before it.
pub fn end_all_sessions(
    session: &Session,
    keep_current: bool,
    before: Option<u64>,
) -> Result<EndedSessions, KeyLoginError> {
    let binding = session.key_binding();
    let managed = session
        .grant()
        .and_then(|_| session.managed_did())
        .map(|did| AgentContext::managed(did.to_string()));
    if binding.is_none() && managed.is_none() {
        return Err(KeyLoginError::BadRequest(
            "user.endAllSessions needs a session that a key login opened, or a session on a managed agent"
                .into(),
        ));
    }
    // Ending the agent's other grants (its logins, its approved apps) takes AGENT_UPDATE, as
    // `user.revokeAllSessions` does: an app the user approved with read capabilities only must
    // not log the user out everywhere. A key-bound session ends its identity's grants whatever
    // its capabilities: the device key is the proof.
    let managed = match managed {
        Some(_) if !session.may(&AGENT_UPDATE_CAPABILITY) && binding.is_none() => {
            return Err(KeyLoginError::Forbidden(
                "user.endAllSessions on a managed agent needs the AGENT UPDATE capability".into(),
            ));
        }
        Some(_) if !session.may(&AGENT_UPDATE_CAPABILITY) => None,
        other => other,
    };
    let keep = keep_current.then(|| session.grant_id()).flatten();
    let store = |e: grants::GrantError| KeyLoginError::Internal(e.to_string());
    let mut ended = 0;
    let mut first_err = None;
    // Both revocations run: a grant's write that fails must not spare the other set
    // (the grants are ended in memory either way — the error is the caller's, about
    // persistence). The first error is what answers.
    if let Some(binding) = binding {
        match Grants::global().revoke_identity(&binding.scid, keep, before) {
            Ok(n) => ended += n,
            Err(e) => first_err = Some(store(e)),
        }
    }
    if let Some(agent) = managed {
        match Grants::global().revoke_agent_except(&agent, keep, before) {
            Ok(n) => ended += n,
            Err(e) => {
                if first_err.is_none() {
                    first_err = Some(store(e));
                }
            }
        }
    }
    if let Some(e) = first_err {
        return Err(e);
    }
    Ok(EndedSessions {
        ended: u32::try_from(ended).unwrap_or(u32::MAX),
    })
}

/// `agent.signSessionStatement`: signs `unsigned` with the main agent's device key, as the main
/// agent's identity, under `coasys:session`; only a native statement without PKCE. Who may call
/// it is the method's: `.local_only()`, the operator on this machine (the shell), never an
/// operator from a key login (`Session::is_operator_on_this_machine`).
pub fn sign_statement(unsigned: UnsignedKeyStatement) -> Result<SignedKeyStatement, KeyLoginError> {
    check_shape(
        unsigned.v,
        unsigned.purpose,
        &unsigned.client,
        unsigned.code_challenge.as_ref(),
        unsigned.grant.as_ref(),
        unsigned.purpose,
        false,
    )?;
    normalise_origin(&unsigned.audience).map_err(KeyLoginError::BadRequest)?;
    let main = AgentContext::main_agent();
    let main_did = did_for_context(&main).map_err(|e| KeyLoginError::Internal(e.to_string()))?;
    let scid = db(|db| db.agent_identity(&main_did))?.ok_or_else(|| {
        KeyLoginError::BadRequest(
            "no-identity: this executor's device key speaks for no identity yet".into(),
        )
    })?;
    let key = multikey_of(&main_did)
        .ok_or_else(|| KeyLoginError::Internal(format!("{main_did} is not an Ed25519 did:key")))?
        .to_string();
    let statement = KeyStatement {
        v: unsigned.v,
        purpose: unsigned.purpose,
        scid: did_of(scid_from(&scid)),
        key,
        executor: unsigned.executor,
        audience: unsigned.audience,
        challenge: unsigned.challenge,
        client: unsigned.client,
        code_challenge: None,
        grant: unsigned.grant,
        issued_at: unsigned.issued_at,
    };
    let bytes = signing_bytes(SESSION_DOMAIN, &statement)
        .map_err(|e| KeyLoginError::Internal(e.to_string()))?;
    let sig = crate::agent::sign_for_context(&bytes, &main)
        .map_err(|e| KeyLoginError::Internal(e.to_string()))?;
    let sig: [u8; 64] = sig.as_slice().try_into().map_err(|_| {
        KeyLoginError::Internal(format!("the wallet gave a {}-byte signature", sig.len()))
    })?;
    Ok(SignedKeyStatement {
        statement,
        sig: ad4m_hash_chain::encode_proof_value(&sig),
    })
}

/// A verdict change for a key the cache learnt: a key no longer valid ends the grants bound to
/// it in that identity at once.
/// Returns how many active grants ended.
pub fn on_verdict_change(change: &VerdictChange) -> usize {
    if change.verdict == KeyVerdict::Valid {
        return 0;
    }
    let mut ended = end_revoked_bot(&change.scid, &change.key, change.verdict);
    ended += match Grants::global().revoke_key(&did_of(&change.scid), &change.key) {
        Ok(ended) => {
            if ended > 0 {
                log::info!(
                    "identity: ended {ended} key session(s) of did:key:{}: {:?} in {}",
                    change.key,
                    change.verdict,
                    did_of(&change.scid)
                );
            }
            ended
        }
        Err(e) => {
            log::error!(
                "identity: ending the sessions of did:key:{}: {e}",
                change.key
            );
            0
        }
    };
    // The changed key can be an agent's own device key, not a grant's: a grant acting
    // as an agent whose key fell in its identity's log ends with it — the binding
    // `role_for` asked at the mint holds no more.
    let to_end: Vec<Arc<LiveGrant>> = Grants::global()
        .key_bound()
        .into_iter()
        .filter(|grant| {
            !grant.is_operator()
                && grant
                    .key
                    .as_ref()
                    .is_some_and(|b| !b.delegated() && b.scid == did_of(&change.scid))
                && did_for_context(&grant.agent)
                    .ok()
                    .is_some_and(|did| multikey_of(&did) == Some(change.key.as_str()))
        })
        .collect();
    if !to_end.is_empty() {
        let active = to_end.iter().filter(|g| !g.is_ended()).count();
        match Grants::global().revoke(&to_end) {
            Ok(()) => {
                log::info!(
                    "identity: ended {active} key session(s) acting as did:key:{}: {:?} in {}",
                    change.key,
                    change.verdict,
                    did_of(&change.scid)
                );
                ended += active;
            }
            Err(e) => log::error!(
                "identity: ending the sessions acting as did:key:{}: {e}",
                change.key
            ),
        }
    }
    ended
}

/// Ends the sessions of the local bot whose key is `key` (a multikey) when its owner's log
/// ended the key (`verdict` [`KeyVerdict::Revoked`] or [`KeyVerdict::Unlinked`], or
/// [`KeyVerdict::NotInLog`]: the log no longer lists it). `scid` is the identity whose log gave the verdict: only the bot's
/// owner speaks for its key. One key can sit in more than one log this executor reads, and a
/// revocation in another identity's log says nothing about the key in the owner's, where it may
/// still be valid. A bot's token is not bound to its key (a bot's key never logs in), so
/// [`Grants::revoke_key`] does not reach it; the bot's agent does. An expired key ends
/// nothing here: its owner may extend the scope, and each call and event checks the key
/// anyway (`crate::bots::decide_key`). Returns how many active grants ended.
fn end_revoked_bot(scid: &str, key: &str, verdict: KeyVerdict) -> usize {
    if !matches!(
        verdict,
        KeyVerdict::Revoked | KeyVerdict::Unlinked | KeyVerdict::NotInLog
    ) {
        return 0;
    }
    let did = format!("did:key:{key}");
    let Some(bot) = crate::bots::registered(&did) else {
        return 0;
    };
    // Owners and verdicts both name the identity by its bare SCID; comparing the bare forms
    // keeps a DID-form name on either side from reading as another identity.
    if scid_from(&bot.owner) != scid_from(scid) {
        return 0;
    }
    match Grants::global().revoke_agent(&AgentContext::managed(did.clone())) {
        Ok(ended) => {
            if ended > 0 {
                log::info!(
                    "identity: ended {ended} session(s) of the bot {did}: its key is {verdict:?} in {}",
                    did_of(scid_from(scid))
                );
            }
            ended
        }
        Err(e) => {
            log::error!("identity: ending the sessions of the bot {did}: {e}");
            0
        }
    }
}

/// When each key's store read in a re-check last began, by `(scid, key)`: each pass reads
/// the least-recently-attempted first — a read that stalls until its timeout moves its
/// key to the back — and sizes its reads-at-once to the key count
/// ([`KEY_RECHECK_READS_AT_ONCE`]), so every live key's read starts within the pass's one
/// deadline. Entries go when their keys do ([`RecheckAttempts::retain`]). In memory only —
/// it is the watcher's, and a restart asks every key again in its own order.
#[derive(Default)]
pub struct RecheckAttempts(Mutex<HashMap<(String, String), tokio::time::Instant>>);

impl RecheckAttempts {
    /// `key`'s last attempt; `None` — first in the pass's order — when no pass began a
    /// read for it yet.
    fn last(&self, scid: &str, key: &str) -> Option<tokio::time::Instant> {
        self.0
            .lock()
            .ok()
            .and_then(|last| last.get(&(scid.to_string(), key.to_string())).copied())
    }

    /// Marks `key`'s read as begun: an attempt, whatever it answers or however it stalls.
    fn mark(&self, scid: &str, key: &str) {
        if let Ok(mut last) = self.0.lock() {
            last.insert(
                (scid.to_string(), key.to_string()),
                tokio::time::Instant::now(),
            );
        }
    }

    /// Drops the attempts of keys `live` does not hold: a key whose grants are gone leaves
    /// the map, which is then bounded by the keys now live, not by every key a pass ever
    /// marked.
    fn retain<V>(&self, live: &BTreeMap<(String, String), V>) {
        if let Ok(mut last) = self.0.lock() {
            last.retain(|key, _| live.contains_key(key));
        }
    }
}

/// Reads the key of every live bot of this executor in its owner's log again (at most
/// [`KEY_RECHECK_INTERVAL`] old) and ends the sessions of each whose key was revoked: what a
/// verdict change the subscription missed cannot end. A revoked bot holds no session already.
/// An expired key scope ends the bot's live queries too: its reads are refused while the
/// scope is out, so no query work keeps running for it.
///
/// One sweep, run by [`run_key_session_watch`] as its own task beside each pass — the pass
/// does not await it, so a stalled owner's store holds neither the pass's end nor the next
/// pass's start. The reads run together under one deadline — the interval, as the key-bound
/// reads' — and in the same way: least-recently-attempted first (`attempts`: a read that
/// stalls to its [`KEY_READ_TIMEOUT`] moves its bot to the back of the next sweep, so owners
/// that stall cannot starve the registry's tail), `reads_at_once` at a time sized to the bot
/// count ([`KEY_RECHECK_READS_AT_ONCE`] the least). A bot whose read the sweep does not
/// reach counts as unread, as a timed-out one does — and, never marked, goes first next time.
async fn recheck_bot_keys(service: &IdentityService, attempts: &RecheckAttempts) -> usize {
    use futures::StreamExt;
    let key_of = |bot: &crate::db::BotRow| {
        bot.did
            .strip_prefix("did:key:")
            .unwrap_or(&bot.did)
            .to_string()
    };
    let mut bots: Vec<crate::db::BotRow> = crate::bots::all()
        .into_iter()
        .filter(|bot| bot.grant.state != crate::bots::GrantState::Revoked.as_str())
        .collect();
    attempts.retain(
        &bots
            .iter()
            .map(|bot| ((bot.owner.clone(), key_of(bot)), ()))
            .collect::<BTreeMap<_, _>>(),
    );
    bots.sort_by_key(|bot| attempts.last(&bot.owner, &key_of(bot)));
    // Sized to the bot count, as the key reads' is to the key count: with every read
    // stalled, every live bot's read still starts within the sweep's one deadline.
    let reads_at_once = KEY_RECHECK_READS_AT_ONCE.max(
        (bots.len() * KEY_READ_TIMEOUT.as_secs() as usize)
            .div_ceil(KEY_RECHECK_INTERVAL.as_secs() as usize),
    );
    let reads = futures::stream::iter(
        bots.into_iter()
            .map(|bot| async move {
                let key = key_of(&bot);
                attempts.mark(&bot.owner, &key);
                let read =
                    match tokio::time::timeout(KEY_READ_TIMEOUT, service.bot_key(&bot.owner, &key))
                        .await
                    {
                        Ok(read) => read,
                        Err(_) => Err(crate::identity::bot_key::BotKeyError::StoreUnavailable),
                    };
                (bot, key, read)
            })
            .collect::<Vec<_>>(),
    )
    .buffer_unordered(reads_at_once);
    let mut reads = Box::pin(reads);
    let mut ended = 0;
    let _ = tokio::time::timeout(KEY_RECHECK_INTERVAL, async {
        while let Some((bot, key, read)) = reads.next().await {
            let Ok(found) = read else { continue };
            if found.verdict == KeyVerdict::Expired {
                for perspective in crate::perspectives::all_perspectives() {
                    perspective
                        .end_agent_subscriptions(&bot.did, crate::bots::BOT_EXPIRED)
                        .await;
                }
            }
            ended += end_revoked_bot(&bot.owner, &key, found.verdict);
        }
    })
    .await;
    ended
}

/// Ends the grants of `grants` that `ends` selects, ended on a verdict of `key` (or its
/// outage-grace expiry). Returns how many were active.
fn end_on_verdict(
    grants: &[Arc<LiveGrant>],
    key: &str,
    ends: impl Fn(&LiveGrant) -> bool,
) -> usize {
    match Grants::global().end_if(grants, ends) {
        Ok(active) => {
            log::info!("identity: ended {active} key session(s) of did:key:{key} on the re-check");
            active
        }
        Err(e) => {
            log::error!("identity: ending the sessions of did:key:{key}: {e}");
            0
        }
    }
}

/// Revokes every grant bound to `key` of `scid`, ended on a definitive verdict that the key
/// is no longer valid. Unlike [`end_on_verdict`] it also ends a grant minted after the pass
/// listed its grants (an approval redeemed meanwhile), and the approvals still waiting for
/// their code. Returns how many were active.
fn end_key_on_verdict(scid: &str, key: &str) -> usize {
    match Grants::global().revoke_key(scid, key) {
        Ok(active) => {
            log::info!("identity: ended {active} key session(s) of did:key:{key} on the re-check");
            active
        }
        Err(e) => {
            log::error!("identity: ending the sessions of did:key:{key}: {e}");
            0
        }
    }
}

/// What the cached log says about one key at start. Unavailable is not a verdict.
#[derive(Clone, Copy)]
enum CachedVerdict {
    Admits,
    Refused,
    Unavailable,
}

/// Grants of one key still undecided when the re-check's deadline drops the pass.
/// Drop puts them back so the outage fallback still sees them.
struct UndecidedGrants<'a> {
    map: &'a mut BTreeMap<(String, String), Vec<Arc<LiveGrant>>>,
    id: (String, String),
    left: Vec<Arc<LiveGrant>>,
}

impl Drop for UndecidedGrants<'_> {
    fn drop(&mut self) {
        if !self.left.is_empty() {
            self.map
                .insert(self.id.clone(), std::mem::take(&mut self.left));
        }
    }
}

/// Reads the key of every live key-bound grant again from the store, whatever the cache's age
/// (a cached read up to an interval old would let a revocation the cache missed stand for two
/// intervals): a key no longer valid ends its grants; a valid one records the
/// check. While the store cannot be read, grants whose last valid check is
/// [`STORE_OUTAGE_GRACE`] old end — those outage decisions do not wait on the bot sweep,
/// which the watcher runs as its own task beside this pass, so a stalled owner's log holds
/// neither them nor the next pass. The sessions of a local bot whose key was revoked end in
/// that sweep ([`recheck_bot_keys`], under its own deadline, at a width sized to the bot
/// count, least-recently-attempted first).
/// Returns how many active grants ended.
pub async fn recheck_key_grants(
    service: &IdentityService,
    now: u64,
    attempts: &RecheckAttempts,
) -> usize {
    // The grace is decided when the fallback judges a key's grants. A stalled read or
    // lookup makes that later than `now`, which is the pass's start. Tests pass `now` and do not
    // advance time, so the two agree there.
    let started = tokio::time::Instant::now();
    let mut by_key: BTreeMap<(String, String), Vec<Arc<LiveGrant>>> = BTreeMap::new();
    for grant in Grants::global().key_bound() {
        if let Some(binding) = &grant.key {
            by_key
                .entry((binding.scid.clone(), binding.key.clone()))
                .or_default()
                .push(grant.clone());
        }
    }
    // The reads run together under one deadline for the pass — the interval —
    // least-recently-attempted first: a read that stalls until its timeout moves its key
    // to the back, holds its slot at most [`KEY_READ_TIMEOUT`], and frees it for the
    // next key then, so a slot starts [`KEY_RECHECK_INTERVAL`] / [`KEY_READ_TIMEOUT`]
    // reads in a pass. `reads_at_once` is sized to the key count so their product covers
    // every key — with every read stalled, every live key's read still starts within one
    // interval. A key the pass does not reach counts as unread, as a timed-out read does.
    use futures::StreamExt;
    attempts.retain(&by_key);
    let mut keys: Vec<(String, String)> = by_key.keys().cloned().collect();
    keys.sort_by_key(|(scid, key)| attempts.last(scid, key));
    let reads_at_once = KEY_RECHECK_READS_AT_ONCE.max(
        (keys.len() * KEY_READ_TIMEOUT.as_secs() as usize)
            .div_ceil(KEY_RECHECK_INTERVAL.as_secs() as usize),
    );
    let reads = futures::stream::iter(
        keys.into_iter()
            .map(|(scid, key)| {
                let resolver = service.resolver.clone();
                async move {
                    attempts.mark(&scid, &key);
                    let read = match tokio::time::timeout(
                        KEY_READ_TIMEOUT,
                        resolver.session_key(&scid, &key, 0),
                    )
                    .await
                    {
                        Ok(read) => read,
                        Err(_) => Err(SessionKeyError::StoreUnavailable),
                    };
                    ((scid, key), read)
                }
            })
            .collect::<Vec<_>>(),
    )
    .buffer_unordered(reads_at_once);
    let mut reads = Box::pin(reads);
    let mut ended = 0;
    let db = crate::db_backend::db_backend();
    // A key whose read came back not-admitting ends its grants as soon as that
    // verdict arrives — another key's read stalled to the deadline holds them
    // open no longer. An unavailable read's grants wait for the pass's end: the
    // cached verdict and the outage grace decide them below, once.
    let _ = tokio::time::timeout(KEY_RECHECK_INTERVAL, async {
        while let Some(((scid, key), read)) = reads.next().await {
            let Some(grants) = by_key.remove(&(scid.clone(), key.clone())) else {
                continue;
            };
            match read {
                Ok(found) if found.admits() => {
                    // A deadline drops this future. Grants not yet decided go back
                    // into `by_key` so the fallback still sees them; a grant already
                    // found ineligible is ended before the next await.
                    let mut pending = UndecidedGrants {
                        map: &mut by_key,
                        id: (scid.clone(), key.clone()),
                        left: grants,
                    };
                    let mut i = 0;
                    while i < pending.left.len() {
                        let grant = pending.left[i].clone();
                        if let Some(binding) = &grant.key {
                            binding.checked(found.head_seq, now);
                            // The check is kept in the row too, so a restart reads when the key
                            // was last seen valid, not when the grant started. The expiry does
                            // not move.
                            if let Err(e) = db.note_key_check(&grant.id.0, found.head_seq, now) {
                                log::warn!(
                                    "identity: noting the check of {} failed: {e}",
                                    grant.id.0
                                );
                            }
                        }
                        // The grant's agent must still speak for the identity, as
                        // `role_for` asked at the mint.
                        if !agent_speaks(service, &grant, &scid).await {
                            let grant = pending.left.remove(i);
                            ended += end_on_verdict(&[grant], &key, |_| true);
                        } else {
                            i += 1;
                        }
                    }
                    pending.left.clear();
                }
                Ok(_) | Err(SessionKeyError::NotListed) => {
                    ended += end_key_on_verdict(&scid, &key);
                }
                // The outage pass below decides it.
                Err(SessionKeyError::StoreUnavailable) => {
                    by_key.insert((scid, key), grants);
                }
            }
        }
    })
    .await;
    // The outage decisions do not wait on the bot sweep — a stalled owner's log must not
    // hold them past the pass's deadline. The sweep is the watcher's own task beside this
    // pass (`run_key_session_watch`), under its own deadline.
    for ((scid, key), grants) in by_key {
        // A read that did not answer in [`KEY_READ_TIMEOUT`], or that the pass did not
        // reach within it, counts as the outage it is: the grant's own last check
        // decides, bounded by [`STORE_OUTAGE_GRACE`].
        match service.resolver.cached_session_key(&scid, &key).await {
            // A cached negative verdict is as definitive as a read's: every grant of
            // the key ends, not only the ones this pass listed.
            Ok(cached) if !cached.admits() => {
                ended += end_key_on_verdict(&scid, &key);
                continue;
            }
            Err(SessionKeyError::NotListed) => {
                ended += end_key_on_verdict(&scid, &key);
                continue;
            }
            // The cached verdict first: a revocation it already holds ends the
            // grant now, as does a trusted log that does not list the key at
            // all (a reset or repair moved the cache onto a branch without
            // it) — the `NotListed` verdict the live read and `agent_speaks`
            // end grants on too. A valid one is no fresh check — the outage
            // grace still runs from the grant's own last check, for a key the
            // log lists whose read only failed. A cache that cannot judge —
            // unreadable, or holding no log of the identity at all — is no
            // verdict either: the same grace holds it.
            Ok(_) | Err(SessionKeyError::StoreUnavailable) => {
                let mut silent = Vec::new();
                for g in &grants {
                    if !agent_speaks(service, g, &scid).await {
                        silent.push(g.id.clone());
                    }
                }
                // The grace is judged after the last wait, on each grant's check as it
                // stands then, and in the same step as the end (`Grants::end_if`): a
                // renewal that checked the key during the waits keeps its grant, a
                // grace that ran out during them ends it, and a renewal racing the
                // end is refused.
                // The time is read inside the predicate, under the lock, so a wait for the
                // lock counts too.
                ended += end_on_verdict(&grants, &key, |g| {
                    let decided = now.saturating_add(started.elapsed().as_secs());
                    silent.contains(&g.id)
                        || g.key.as_ref().is_some_and(|b| {
                            decided.saturating_sub(b.checked_at()) >= STORE_OUTAGE_GRACE
                        })
                });
            }
        }
    }
    ended
}

/// The one pass of live key-bound grants against the log the cache last trusted, run at
/// start after the grants load and before the API serves: `cached_session_key` reads no
/// store — it may be down. A key the cached log shows revoked, or does not list at its
/// trusted seq, ends its grants here — the revocation the cache persisted ends its
/// sessions even when the write that ended them never landed (a failed pending note and
/// a failed revocation), and before the watcher's first pass could run.
/// A cache that cannot judge is not a verdict: the grant stays while its last
/// successful check is inside [`STORE_OUTAGE_GRACE`], the same bound the re-check uses.
/// Returns how many active grants ended.
pub async fn end_key_grants_revoked_in_cache(service: &IdentityService, grants: &Grants) -> usize {
    let now = super::service::now();
    let mut checked: HashMap<(String, String), CachedVerdict> = HashMap::new();
    let mut to_end: Vec<Arc<LiveGrant>> = Vec::new();
    for grant in grants.key_bound() {
        let Some(binding) = &grant.key else {
            continue;
        };
        let verdict = match checked.entry((binding.scid.clone(), binding.key.clone())) {
            std::collections::hash_map::Entry::Occupied(entry) => *entry.get(),
            std::collections::hash_map::Entry::Vacant(entry) => {
                let verdict = match service
                    .resolver
                    .cached_session_key(&binding.scid, &binding.key)
                    .await
                {
                    Ok(found) if found.admits() => CachedVerdict::Admits,
                    Ok(_) | Err(SessionKeyError::NotListed) => CachedVerdict::Refused,
                    Err(SessionKeyError::StoreUnavailable) => CachedVerdict::Unavailable,
                };
                *entry.insert(verdict)
            }
        };
        let end = match verdict {
            CachedVerdict::Refused => true,
            CachedVerdict::Admits => !agent_speaks(service, &grant, &binding.scid).await,
            CachedVerdict::Unavailable => {
                now.saturating_sub(binding.checked_at()) >= STORE_OUTAGE_GRACE
                    || !agent_speaks(service, &grant, &binding.scid).await
            }
        };
        if end {
            to_end.push(grant);
        }
    }
    if to_end.is_empty() {
        return 0;
    }
    let active = to_end.iter().filter(|g| !g.is_ended()).count();
    match grants.revoke(&to_end) {
        Ok(()) => {
            log::info!("identity: ended {active} key session(s) on the cached verdicts at start");
            active
        }
        Err(e) => {
            log::error!("identity: ending key sessions on the cached verdicts at start: {e}");
            0
        }
    }
}

/// Ends key sessions whose key stops being valid: on each verdict change the cache publishes,
/// and every [`KEY_RECHECK_INTERVAL`] for what a change cannot carry (a store that was down, a
/// key that gained the bot mark). Started by `identity::init`, which makes `changes` before it
/// spawns this: a change fired while the task waited to run — a replay of the identities at
/// start — is buffered on it, not lost.
///
/// `init` runs before `AgentService` is initialised and the agent loaded, and a change's and
/// a pass's `agent_speaks` read the main agent's DID — an error before it ("AgentService not
/// initialized"), so the watcher waits on `agent_ready` first. Nothing is lost while it
/// waits: `changes` holds what the subscription buffered (a lag overflows into a full pass).
pub async fn run_key_session_watch(
    service: Arc<IdentityService>,
    mut changes: tokio::sync::broadcast::Receiver<VerdictChange>,
    mut agent_ready: tokio::sync::watch::Receiver<bool>,
) {
    use tokio::sync::broadcast::error::RecvError;
    let _ = agent_ready.wait_for(|ready| *ready).await;
    let mut tick = tokio::time::interval(KEY_RECHECK_INTERVAL);
    tick.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
    // A re-check runs in its own task: however long its store reads take, a verdict change
    // is handled as it arrives. The first `due` is the interval's first tick, at once:
    // grants loaded at start are checked then.
    let mut rechecking: Option<tokio::task::JoinHandle<()>> = None;
    // The bots' key sweep is its own task beside each pass — the pass does not await it,
    // so a stalled owner's store holds neither the pass's end nor the next pass's start —
    // and it never overlaps itself: a pass dispatched while one is still running starts
    // none (the running one still covers every bot live at its start, and the next pass
    // after it ends sweeps fresh).
    let mut sweeping: Option<tokio::task::JoinHandle<()>> = None;
    let mut due = true;
    let attempts = Arc::new(RecheckAttempts::default());
    let bot_attempts = Arc::new(RecheckAttempts::default());
    loop {
        tokio::select! {
            change = changes.recv() => match change {
                Ok(change) => {
                    on_verdict_change(&change);
                }
                // Changes were missed: read every key again.
                Err(RecvError::Lagged(_)) => due = true,
                Err(RecvError::Closed) => return,
            },
            _ = tick.tick() => due = true,
            // A pass made due while one runs starts when the running pass ends:
            // without this branch the loop would wait for the next select event —
            // the next tick — so a revocation a stalled pass missed could stand
            // for almost another interval. A pass that already ended arms it too:
            // awaiting a finished handle returns at once and the dispatch check
            // replaces it, so a pass that ends between the check and this guard is
            // still dispatched past, not waited out to the next tick.
            _ = async { rechecking.as_mut().unwrap().await }, if wakes_on_pass_end(due, rechecking.as_ref()) => {}
        }
        if due && rechecking.as_ref().is_none_or(|r| r.is_finished()) {
            due = false;
            rechecking = Some(tokio::spawn({
                let (service, attempts) = (service.clone(), attempts.clone());
                async move {
                    recheck_key_grants(&service, super::service::now(), &attempts).await;
                }
            }));
            if sweeping.as_ref().is_none_or(|s| s.is_finished()) {
                let (service, attempts) = (service.clone(), bot_attempts.clone());
                sweeping = Some(tokio::spawn(async move {
                    recheck_bot_keys(&service, &attempts).await;
                }));
            }
        }
    }
}

/// Whether the watch's wait wakes when the re-check pass `pass` ends: while a
/// pass is due and one is in flight. A pass that already finished counts too —
/// awaiting its handle returns at once and the dispatch check replaces it, so
/// the due pass starts on this step rather than at the next event.
fn wakes_on_pass_end(due: bool, pass: Option<&tokio::task::JoinHandle<()>>) -> bool {
    due && pass.is_some()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::session::{AuthError, OperatorSource};
    use crate::identity::backend::IdentityBackend;
    use crate::identity::cache::tests::{
        accept_signed, on_file, store_key, trusting, FakeStore, TestLog,
    };
    use crate::identity::device::{enc_key_of, multikey_of as device_multikey};
    use crate::identity::resolver::Resolver;
    use crate::types::{AuthInfoInput, CapabilityInput, ResourceInput};
    use ad4m_identity_core::build::{add_unsigned, cosign, revoke, sign_domain, unlink, Signer};
    use ad4m_identity_core::{BotScope, DeviceKey, KeyLife};
    use ed25519_dalek::SigningKey;
    use std::sync::atomic::Ordering;

    /// The test-only rows (the operator record, cleared identities) are `Ad4mDb` methods
    /// outside `DbBackend`.
    fn test_db<R>(
        f: impl FnOnce(&crate::db::Ad4mDb) -> crate::db::Ad4mDbResult<R>,
    ) -> crate::db::Ad4mDbResult<R> {
        crate::db::Ad4mDb::with_global_instance(f)
    }

    /// A person's log on a store: master m0, d1 (`log.device`), a second device d2, and a bot
    /// key d3; the cache holds it under a head the store signed at its last event.
    struct World {
        service: IdentityService,
        store: Arc<FakeStore>,
        log: TestLog,
        phone: SigningKey,
        bot: SigningKey,
        did: String,
        /// Held for the test: the operator record and `identity_agents` are global,
        /// so a world that reads or writes them shares them with no other test.
        _op: tokio::sync::MutexGuard<'static, ()>,
    }

    fn add_key(log: &mut TestLog, sign: String, enc: String, life: KeyLife) {
        let chain = log.chain();
        let device = DeviceKey {
            id: chain.state().next_device_id(),
            sign,
            enc,
            life,
        };
        let mut event = add_unsigned(&chain, device, "offer", "co-sig").unwrap();
        cosign(&mut event, "m0", &log.master).unwrap();
        log.events.push(event);
    }

    fn signing_key(seed: u8) -> SigningKey {
        SigningKey::from_bytes(&[seed; 32])
    }

    async fn world(seed: u8) -> World {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        crate::test_utils::ensure_test_db();
        end_leftover_key_grants();
        let _op = crate::test_utils::OPERATOR_RECORD.lock().await;
        let mut log = TestLog::new(seed);
        let phone = signing_key(seed.wrapping_add(1));
        let bot = signing_key(seed.wrapping_add(2));
        let enc = |s: u8| ad4m_identity_core::encode_x25519_multikey(&[s; 32]);
        add_key(
            &mut log,
            phone.key(),
            enc(seed.wrapping_add(1)),
            KeyLife::Standing,
        );
        add_key(
            &mut log,
            bot.key(),
            enc(seed.wrapping_add(2)),
            KeyLife::Bot(BotScope {
                can: vec!["read".into()],
                expires: 4_000_000_000,
            }),
        );
        let did = did_of(&log.scid());
        let world = World {
            service: service(log.events.clone()),
            store: Arc::new(FakeStore::new(vec![])),
            log,
            phone,
            bot,
            did,
            _op,
        };
        accept_signed(&world.service.cache, &world.log.events).await;
        world.with_store()
    }

    fn service(events: Vec<ad4m_identity_core::Event>) -> IdentityService {
        let store = Arc::new(FakeStore::new(events));
        let backend: Arc<dyn IdentityBackend> = store;
        let cache = Arc::new(trusting());
        IdentityService {
            resolver: Arc::new(Resolver::new(cache.clone(), backend.clone(), None, false)),
            backend,
            cache,
            store_url: None,
            challenges: Default::default(),
            inbox: Default::default(),
            audiences: Audiences::loopback(LOCAL_PORT),
            connect: Default::default(),
            store_keys_source: crate::identity::StoreSource::Config,
            main_identity: Default::default(),
        }
    }

    impl World {
        /// The world whose `store` is the service's backend, holding the world's log.
        fn with_store(mut self) -> World {
            let store = Arc::new(FakeStore::new(self.log.events.clone()));
            let backend: Arc<dyn IdentityBackend> = store.clone();
            self.service = IdentityService {
                resolver: Arc::new(Resolver::new(
                    self.service.cache.clone(),
                    backend.clone(),
                    None,
                    false,
                )),
                backend,
                cache: self.service.cache.clone(),
                store_url: None,
                challenges: Default::default(),
                inbox: Default::default(),
                audiences: Audiences::loopback(LOCAL_PORT),
                connect: Default::default(),
                store_keys_source: crate::identity::StoreSource::Config,
                main_identity: Default::default(),
            };
            self.store = store;
            self
        }

        fn challenge(&self) -> SessionChallenge {
            challenge(&self.service, &ChallengeSource::peer(None), now()).unwrap()
        }

        /// A login statement of `key` for this executor on a fresh challenge.
        fn statement(&self, key: &SigningKey) -> KeyStatement {
            let challenge = self.challenge();
            KeyStatement {
                v: 1,
                purpose: KeyPurpose::Login,
                scid: self.did.clone(),
                key: key.key(),
                executor: challenge.executor,
                audience: LOCAL_ORIGIN.into(),
                challenge: challenge.challenge,
                client: SessionClient::Native,
                code_challenge: None,
                grant: None,
                issued_at: now(),
            }
        }

        async fn login_as(&self, key: &SigningKey) -> Result<KeySessionResult, KeyLoginError> {
            let statement = self.statement(key);
            login(&self.service, params(signed(statement, key)), now()).await
        }

        /// Records the operator record as this world's identity.
        fn operate(&self) {
            test_db(|db| db.set_operator_record_for_test(Some(&self.did))).unwrap();
        }
    }

    /// The world whose key-log cache is the file at `path`: a restart re-opens the same
    /// logs and heads, as the executor's `ad4m_db.sqlite` does.
    async fn world_on_file(seed: u8, path: &std::path::Path) -> World {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        crate::test_utils::ensure_test_db();
        end_leftover_key_grants();
        let _op = crate::test_utils::OPERATOR_RECORD.lock().await;
        let mut log = TestLog::new(seed);
        let phone = signing_key(seed.wrapping_add(1));
        let bot = signing_key(seed.wrapping_add(2));
        let enc = |s: u8| ad4m_identity_core::encode_x25519_multikey(&[s; 32]);
        add_key(
            &mut log,
            phone.key(),
            enc(seed.wrapping_add(1)),
            KeyLife::Standing,
        );
        add_key(
            &mut log,
            bot.key(),
            enc(seed.wrapping_add(2)),
            KeyLife::Bot(BotScope {
                can: vec!["read".into()],
                expires: 4_000_000_000,
            }),
        );
        let did = did_of(&log.scid());
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let backend: Arc<dyn IdentityBackend> = store.clone();
        let cache = Arc::new(on_file(path, vec![store_key().multikey()]));
        let service = IdentityService {
            resolver: Arc::new(Resolver::new(cache.clone(), backend.clone(), None, false)),
            backend,
            cache,
            store_url: None,
            challenges: Default::default(),
            audiences: Audiences::loopback(LOCAL_PORT),
            connect: Default::default(),
            store_keys_source: crate::identity::StoreSource::Config,
            inbox: Default::default(),
            main_identity: Default::default(),
        };
        let world = World {
            service,
            store,
            log,
            phone,
            bot,
            did,
            _op,
        };
        accept_signed(&world.service.cache, &world.log.events).await;
        world
    }

    fn now() -> u64 {
        super::super::service::now()
    }

    fn signed(statement: KeyStatement, key: &SigningKey) -> SignedKeyStatement {
        let sig = sign_domain(SESSION_DOMAIN, &statement, key).unwrap();
        SignedKeyStatement {
            statement,
            sig: ad4m_hash_chain::encode_proof_value(&sig),
        }
    }

    /// The loopback origin the tests' local client dials, and how its connection arrives.
    const LOCAL_ORIGIN: &str = "http://127.0.0.1:12000";
    const LOCAL_PORT: u16 = 12000;

    fn app() -> AuthInfoInput {
        AuthInfoInput {
            app_name: "phone".into(),
            app_desc: "the phone app".into(),
            app_domain: "coasys.org".into(),
            capabilities: Some(vec![CapabilityInput {
                with: ResourceInput {
                    domain: "*".into(),
                    pointers: vec!["*".into()],
                },
                can: vec!["*".into()],
            }]),
            ..AuthInfoInput::default()
        }
    }

    fn params(proof: SignedKeyStatement) -> LoginWithKeyParams {
        LoginWithKeyParams {
            proof,
            app: app(),
            app_id: None,
        }
    }

    /// A native login: the session it opened.
    async fn login(
        service: &IdentityService,
        params: LoginWithKeyParams,
        now: u64,
    ) -> Result<KeySessionResult, KeyLoginError> {
        match super::login(service, params, now).await? {
            LoginWithKeyResult::Session(session) => Ok(session),
            LoginWithKeyResult::Code(_) => panic!("a native login answered a code"),
        }
    }

    fn open(token: &str) -> Result<Session, AuthError> {
        Session::open(
            token,
            &Some("the-admin-credential".into()),
            crate::agent::capabilities::ListenerReach::Network,
        )
    }

    /// `entered` fires when the paused store read began; a login that never reaches it
    /// would hang the test — the bound turns that into a failure.
    async fn entered_store(entered: &tokio::sync::Notify) {
        tokio::time::timeout(Duration::from_secs(60), entered.notified())
            .await
            .expect("the read reached the paused store");
    }

    /// Records the operator record as this world's identity.
    fn no_operator() {
        test_db(|db| db.set_operator_record_for_test(None)).unwrap();
    }

    /// Binds the main agent to `scid` in the shared database until dropped.
    struct MainBound(String);

    impl MainBound {
        fn to(scid: &str) -> MainBound {
            let main = did_for_context(&AgentContext::main_agent()).unwrap();
            test_db(|db| db.clear_agent_identity_for_test(&main)).unwrap();
            db(|db| db.set_agent_identity(&main, scid, 1)).unwrap();
            MainBound(main)
        }
    }

    impl Drop for MainBound {
        fn drop(&mut self) {
            let _ = test_db(|db| db.clear_agent_identity_for_test(&self.0));
        }
    }

    /// The global agent service taken out until dropped, as `run` finds it before
    /// `AgentService::init_global_instance`. A panic inside its lock poisons the mutex,
    /// cleared on restore so the panic under test does not take every later test with it.
    struct AgentServiceAside(Option<crate::agent::AgentService>);

    impl AgentServiceAside {
        fn take() -> Self {
            let global = crate::agent::AgentService::global_instance();
            let mut service = global
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner());
            AgentServiceAside(service.take())
        }
    }

    impl Drop for AgentServiceAside {
        fn drop(&mut self) {
            let global = crate::agent::AgentService::global_instance();
            {
                let mut service = global
                    .lock()
                    .unwrap_or_else(|poisoned| poisoned.into_inner());
                *service = self.0.take();
            }
            global.clear_poison();
        }
    }

    /// Ends every live key-bound grant, so a re-check's reads and its count of ended
    /// grants — and every other pass's — are this test's alone: `Grants` is global,
    /// and another test's leftovers would be read, ended and counted here.
    fn end_leftover_key_grants() {
        let leftovers = Grants::global().key_bound();
        if !leftovers.is_empty() {
            Grants::global().revoke(&leftovers).unwrap();
        }
    }

    /// The number of grants the executor holds bound to `key`.
    fn grants_of(key: &SigningKey) -> usize {
        let key = key.key();
        crate::db::Ad4mDb::with_global_instance(|db| db.grants())
            .unwrap()
            .into_iter()
            .filter(|row| row.key.as_ref().is_some_and(|k| k.signing_key == key))
            .count()
    }

    /// The grants bound to `key` that still work (`grants_of` also counts ended rows).
    fn live_grants_of(key: &SigningKey) -> usize {
        let key = key.key();
        Grants::global()
            .key_bound()
            .iter()
            .filter(|g| g.key.as_ref().is_some_and(|b| b.key == key))
            .count()
    }

    // ---- web login: a code, then a token for the holder of the PKCE verifier ----

    const WEB_ORIGIN: &str = "https://coasys.app";
    /// RFC 7636 appendix B: its S256 is the statement's `codeChallenge`.
    const VERIFIER: &str = "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk";

    /// A registry on a loopback port answering `{appId, name, origins, firstParty}` for each of
    /// `apps` (id, origins, first party), 404 for any other id. Returns its base URL.
    async fn registry(apps: Vec<(&'static str, Vec<&'static str>, bool)>) -> String {
        use axum::extract::Path;
        use axum::http::StatusCode;
        use axum::response::IntoResponse;
        let router = axum::Router::new().route(
            "/v1/connect/apps/{id}",
            axum::routing::get(move |Path(id): Path<String>| {
                let found = apps.iter().find(|(known, _, _)| *known == id).cloned();
                async move {
                    match found {
                        Some((id, origins, first_party)) => axum::Json(serde_json::json!({
                            "appId": id,
                            "name": id,
                            "origins": origins,
                            "firstParty": first_party,
                        }))
                        .into_response(),
                        None => StatusCode::NOT_FOUND.into_response(),
                    }
                }
            }),
        );
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let url = format!("http://{}", listener.local_addr().unwrap());
        tokio::spawn(async move { axum::serve(listener, router).await.unwrap() });
        url
    }

    impl World {
        /// The world reading its app registry at `url`.
        fn with_registry(mut self, url: &str) -> World {
            self.service.connect = connect::Connect::new(Some(url));
            self
        }

        /// A web login statement of `key` for `origin`, bound to `VERIFIER`.
        fn web_statement(&self, key: &SigningKey, origin: &str) -> KeyStatement {
            let mut statement = self.statement(key);
            statement.client = SessionClient::Web {
                origin: origin.into(),
            };
            statement.code_challenge = Some(connect::s256(VERIFIER));
            statement
        }

        /// A web login as `app_id`, for the origin `WEB_ORIGIN`.
        async fn web_login(
            &self,
            app_id: Option<&str>,
        ) -> Result<LoginWithKeyResult, KeyLoginError> {
            let proof = signed(self.web_statement(&self.phone, WEB_ORIGIN), &self.phone);
            let mut params = params(proof);
            params.app_id = app_id.map(str::to_string);
            super::login(&self.service, params, now()).await
        }

        /// A web login that must answer a code.
        async fn web_code(&self) -> WebLoginCode {
            match self.web_login(Some("coasys-app")).await.unwrap() {
                LoginWithKeyResult::Code(code) => code,
                LoginWithKeyResult::Session(_) => panic!("a web login answered a token"),
            }
        }
    }

    fn redeem(
        world: &World,
        code: &str,
        verifier: &str,
        at: u64,
    ) -> Result<KeySessionResult, KeyLoginError> {
        redeem_code(
            &world.service,
            RedeemCodeParams {
                code: code.into(),
                code_verifier: verifier.into(),
            },
            at,
        )
    }

    /// A world whose identity the main agent speaks for (no operator record).
    async fn main_agent_world(seed: u8, first_party: bool) -> (World, MainBound) {
        let mut world = world(seed).await;
        no_operator();
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        let key = device_multikey(&main).unwrap();
        add_key(
            &mut world.log,
            key.clone(),
            enc_key_of(&key).unwrap(),
            KeyLife::Standing,
        );
        let world = world.with_store();
        accept_signed(&world.service.cache, &world.log.events).await;
        let bound = MainBound::to(&world.log.scid());
        let url = registry(vec![("coasys-app", vec![WEB_ORIGIN], first_party)]).await;
        (world.with_registry(&url), bound)
    }

    #[tokio::test]
    async fn a_web_login_answers_a_code_and_the_verifier_redeems_it_once() {
        let world = world(150).await;
        world.operate();
        let url = registry(vec![("coasys-app", vec![WEB_ORIGIN], true)]).await;
        let world = world.with_registry(&url);

        let code = world.web_code().await;
        assert!(code.expires_at.abs_diff(now() + connect::CODE_TTL) <= 2);
        assert_eq!(
            world.service.connect.codes.origin_of(&code.code).as_deref(),
            Some(WEB_ORIGIN)
        );

        let session = redeem(&world, &code.code, VERIFIER, now()).unwrap();
        assert_eq!(session.role, SessionRole::Operator);
        assert_eq!(session.scid, world.did);
        let opened = open(&session.token).unwrap();
        assert_eq!(opened.grant_id().unwrap().0, session.grant_id);
        assert!(session.expires_at.abs_diff(now() + KEY_SESSION_TTL) <= 2);

        assert_eq!(
            redeem(&world, &code.code, VERIFIER, now()).unwrap_err(),
            KeyLoginError::Code,
            "a code opens one session"
        );
        assert!(open(&session.token).is_ok(), "a second try ends nothing");
        no_operator();
    }

    #[tokio::test]
    async fn a_wrong_verifier_spends_the_code_and_ends_the_grant() {
        let world = world(152).await;
        world.operate();
        let url = registry(vec![("coasys-app", vec![WEB_ORIGIN], true)]).await;
        let world = world.with_registry(&url);

        let code = world.web_code().await;
        assert_eq!(
            live_grants_of(&world.phone),
            1,
            "the grant exists while the code is open"
        );
        let wrong = "a".repeat(43);
        for verifier in [wrong.as_str(), "short", ""] {
            // Each refusal needs its own code: the first one spends it.
            let code = world.web_code().await;
            assert_eq!(
                redeem(&world, &code.code, verifier, now()).unwrap_err(),
                KeyLoginError::Code,
                "{verifier:?}"
            );
            assert_eq!(
                redeem(&world, &code.code, VERIFIER, now()).unwrap_err(),
                KeyLoginError::Code,
                "the right verifier comes too late"
            );
        }
        // The code that nobody tried keeps its grant, the three spent ones ended theirs.
        assert_eq!(live_grants_of(&world.phone), 1);
        assert!(redeem(&world, &code.code, VERIFIER, now()).is_ok());
        no_operator();
    }

    #[tokio::test]
    async fn a_code_expires_after_sixty_seconds_and_a_made_up_code_is_refused() {
        let world = world(154).await;
        world.operate();
        let url = registry(vec![("coasys-app", vec![WEB_ORIGIN], true)]).await;
        let world = world.with_registry(&url);

        let code = world.web_code().await;
        assert_eq!(
            redeem(&world, &code.code, VERIFIER, code.expires_at + 1).unwrap_err(),
            KeyLoginError::Code
        );
        assert_eq!(
            live_grants_of(&world.phone),
            0,
            "the expired code's grant ended"
        );
        let fresh = world.web_code().await;
        assert_eq!(
            redeem(&world, &fresh.code, VERIFIER, fresh.expires_at).map(|s| s.role),
            Ok(SessionRole::Operator),
            "the last second still counts"
        );
        assert_eq!(
            redeem(&world, "not-a-code", VERIFIER, now()).unwrap_err(),
            KeyLoginError::Code
        );
        no_operator();
    }

    #[tokio::test]
    async fn a_web_login_for_an_origin_the_registry_does_not_list_is_refused() {
        let world = world(156).await;
        world.operate();
        let url = registry(vec![("coasys-app", vec![WEB_ORIGIN], true)]).await;
        let world = world.with_registry(&url);

        let attempt = |origin: &'static str, app_id: Option<&'static str>| {
            let world = &world;
            async move {
                let proof = signed(world.web_statement(&world.phone, origin), &world.phone);
                let mut params = params(proof);
                params.app_id = app_id.map(str::to_string);
                super::login(&world.service, params, now())
                    .await
                    .map(|_| ())
            }
        };
        assert_eq!(
            attempt("https://evil.example", Some("coasys-app"))
                .await
                .unwrap_err(),
            KeyLoginError::Origin
        );
        assert_eq!(
            attempt(WEB_ORIGIN, Some("unknown-app")).await.unwrap_err(),
            KeyLoginError::Origin,
            "an app the registry does not know"
        );
        assert!(matches!(
            attempt(WEB_ORIGIN, None).await.unwrap_err(),
            KeyLoginError::BadRequest(_)
        ));
        assert!(matches!(
            attempt(WEB_ORIGIN, Some("../x")).await.unwrap_err(),
            KeyLoginError::BadRequest(_)
        ));
        assert_eq!(live_grants_of(&world.phone), 0, "no refusal leaves a grant");

        let down = world.with_registry("http://127.0.0.1:1");
        assert_eq!(
            down.web_login(Some("coasys-app")).await.err(),
            Some(KeyLoginError::RegistryUnavailable)
        );
        no_operator();
    }

    #[tokio::test]
    async fn a_web_statement_needs_a_challenge_and_a_native_one_takes_none() {
        let world = world(158).await;
        world.operate();
        let url = registry(vec![("coasys-app", vec![WEB_ORIGIN], true)]).await;
        let world = world.with_registry(&url);
        let refused = |statement: KeyStatement| {
            let world = &world;
            async move {
                let mut params = params(signed(statement, &world.phone));
                params.app_id = Some("coasys-app".into());
                super::login(&world.service, params, now()).await.err()
            }
        };
        let bad = |e: Option<KeyLoginError>| matches!(e, Some(KeyLoginError::BadRequest(_)));

        let mut none = world.web_statement(&world.phone, WEB_ORIGIN);
        none.code_challenge = None;
        assert!(bad(refused(none).await), "a web login without a challenge");
        let mut not_s256 = world.web_statement(&world.phone, WEB_ORIGIN);
        not_s256.code_challenge = Some("not-a-sha256".into());
        assert!(bad(refused(not_s256).await), "a challenge that is no S256");
        let mut native = world.statement(&world.phone);
        native.code_challenge = Some(connect::s256(VERIFIER));
        assert!(bad(refused(native).await), "a native login with one");
        let loose = world.web_statement(&world.phone, "https://Coasys.app/");
        assert!(
            bad(refused(loose).await),
            "an origin that is not normalised"
        );
        assert_eq!(live_grants_of(&world.phone), 0);
        no_operator();
    }

    #[tokio::test]
    async fn only_a_first_party_app_on_an_operators_identity_gets_the_operator_role() {
        {
            // First party and the operator record: the operator role.
            let (world, _bound) = main_agent_world(160, true).await;
            world.operate();
            let code = world.web_code().await;
            assert_eq!(
                redeem(&world, &code.code, VERIFIER, now()).unwrap().role,
                SessionRole::Operator
            );
            // First party without the record: an app grant on the agent that speaks for the
            // person.
            no_operator();
            let code = world.web_code().await;
            let session = redeem(&world, &code.code, VERIFIER, now()).unwrap();
            assert_eq!(session.role, SessionRole::App);
            assert!(!open(&session.token).unwrap().is_operator());
        }

        // The record but no first-party flag: an app grant too, never the operator.
        let (world, _bound) = main_agent_world(162, false).await;
        world.operate();
        let code = world.web_code().await;
        let session = redeem(&world, &code.code, VERIFIER, now()).unwrap();
        assert_eq!(session.role, SessionRole::App);
        assert!(!open(&session.token).unwrap().is_operator());
        no_operator();
    }

    #[tokio::test]
    async fn a_web_grant_renews_for_its_own_origin_only() {
        let world = world(164).await;
        world.operate();
        let url = registry(vec![("coasys-app", vec![WEB_ORIGIN], true)]).await;
        let world = world.with_registry(&url);
        let code = world.web_code().await;
        let session = redeem(&world, &code.code, VERIFIER, now()).unwrap();
        let opened = open(&session.token).unwrap();
        let renewal = |origin: &str| {
            let mut statement = world.statement(&world.phone);
            statement.purpose = KeyPurpose::Renew;
            statement.grant = Some(session.grant_id.clone());
            statement.client = SessionClient::Web {
                origin: origin.into(),
            };
            statement
        };

        assert_eq!(
            renew(
                &world.service,
                &opened,
                signed(renewal("https://evil.example"), &world.phone),
                now(),
            )
            .await
            .unwrap_err(),
            KeyLoginError::Grant
        );
        let mut with_challenge = renewal(WEB_ORIGIN);
        with_challenge.code_challenge = Some(connect::s256(VERIFIER));
        assert!(matches!(
            renew(
                &world.service,
                &opened,
                signed(with_challenge, &world.phone),
                now(),
            )
            .await
            .unwrap_err(),
            KeyLoginError::BadRequest(_)
        ));
        let renewed = renew(
            &world.service,
            &opened,
            signed(renewal(WEB_ORIGIN), &world.phone),
            now() + 10,
        )
        .await
        .unwrap();
        assert!(open(&renewed.token).is_ok());
        no_operator();
    }

    #[test]
    fn a_challenge_works_once_and_not_after_a_minute() {
        let challenges = Challenges::default();
        let here = ChallengeSource::peer(None);
        let (c, expires) = challenges.issue(&here, 1_000).unwrap();
        assert_eq!(expires, 1_000 + CHALLENGE_TTL);
        assert!(challenges.consume(&c, 1_010));
        assert!(!challenges.consume(&c, 1_010), "a second use");

        let (late, _) = challenges.issue(&here, 1_000).unwrap();
        assert!(
            !challenges.consume(&late, 1_000 + CHALLENGE_TTL + 1),
            "after 60 s"
        );
        assert!(!challenges.consume(&late, 1_000), "gone after the late use");
        assert!(!challenges.consume("never-issued", 1_000));

        let (a, _) = challenges.issue(&here, 1_000).unwrap();
        let (b, _) = challenges.issue(&here, 1_000).unwrap();
        assert_ne!(a, b);
        assert_eq!(
            base64::engine::general_purpose::URL_SAFE_NO_PAD
                .decode(&a)
                .unwrap()
                .len(),
            32
        );
    }

    #[test]
    fn at_most_ten_thousand_challenges_are_open_and_expired_ones_make_room() {
        let challenges = Challenges::default();
        for i in 0..MAX_OPEN_CHALLENGES {
            challenges
                .issue(&address(i / CHALLENGES_PER_SOURCE), 1_000)
                .unwrap();
        }
        assert_eq!(
            challenges
                .issue(&address(MAX_OPEN_CHALLENGES), 1_000)
                .unwrap_err(),
            KeyLoginError::TooManyChallenges
        );
        // A grant's slot is outside the pool.
        assert!(challenges
            .issue(&ChallengeSource::Grant("g".into()), 1_000)
            .is_ok());
        assert!(challenges
            .issue(&address(0), 1_000 + CHALLENGE_TTL + 1)
            .is_ok());
        assert_eq!(challenges.len(), 1);
    }

    /// A distinct public IPv4 address for each `n`.
    fn address(n: usize) -> ChallengeSource {
        ChallengeSource::peer(Some(IpAddr::V4(Ipv4Addr::from(0xc633_6400 + n as u32))))
    }

    // Expired challenges go on every issue, not only at the cap: an address's budget frees as
    // its challenges expire.
    #[test]
    fn expired_challenges_go_on_every_issue() {
        let challenges = Challenges::default();
        challenges.issue(&address(1), 1_000).unwrap();
        challenges.issue(&address(2), 1_000).unwrap();
        challenges
            .issue(&ChallengeSource::Grant("g".into()), 1_000)
            .unwrap();
        challenges
            .issue(&address(3), 1_000 + CHALLENGE_TTL + 1)
            .unwrap();
        assert_eq!(challenges.len(), 1);

        for _ in 0..CHALLENGES_PER_SOURCE {
            challenges.issue(&address(4), 2_000).unwrap();
        }
        assert_eq!(
            challenges.issue(&address(4), 2_000).unwrap_err(),
            KeyLoginError::TooManyChallenges
        );
        assert!(challenges
            .issue(&address(4), 2_000 + CHALLENGE_TTL + 1)
            .is_ok());
    }

    // Every loopback address is one source, an IPv4-mapped address is its IPv4 address, and an
    // IPv6 address counts by its /64. A key session's challenge comes from its grant's slot,
    // and a new one for the grant closes the one before.
    #[test]
    fn challenges_are_budgeted_by_address_and_by_grant() {
        let peer = |s: &str| ChallengeSource::peer(Some(s.parse().unwrap()));
        for local in ["127.0.0.2", "::1", "::ffff:127.0.0.1"] {
            assert_eq!(peer(local), peer("127.0.0.1"), "{local}");
        }
        assert_eq!(peer("::ffff:198.51.100.7"), peer("198.51.100.7"));
        assert_eq!(peer("2001:db8:1:2::1"), peer("2001:db8:1:2:ffff::9"));
        assert_ne!(peer("2001:db8:1:2::1"), peer("2001:db8:1:3::1"));
        assert_ne!(peer("198.51.100.7"), peer("198.51.100.8"));
        assert_ne!(peer("127.0.0.1"), ChallengeSource::peer(None));

        let challenges = Challenges::default();
        for _ in 0..CHALLENGES_PER_SOURCE {
            challenges.issue(&peer("127.0.0.1"), 1_000).unwrap();
        }
        assert_eq!(
            challenges.issue(&peer("::1"), 1_000).unwrap_err(),
            KeyLoginError::TooManyChallenges,
            "loopback is one source"
        );

        let grant = ChallengeSource::Grant("g".into());
        let (first, _) = challenges.issue(&grant, 1_000).unwrap();
        let (second, _) = challenges.issue(&grant, 1_000).unwrap();
        assert!(!challenges.consume(&first, 1_000), "replaced on reissue");
        assert!(challenges.consume(&second, 1_000));
        assert_eq!(challenges.len(), CHALLENGES_PER_SOURCE);

        let anonymous = Session::for_test(Principal::Anonymous);
        assert_eq!(
            ChallengeSource::of(&anonymous, Some("::1".parse().unwrap())),
            peer("127.0.0.1")
        );
    }

    // A key session's challenge is dispatched to its grant's own slot — the binding, not
    // its capabilities, decides — while every other session counts by its address.
    #[test]
    fn a_key_sessions_challenge_is_dispatched_to_its_grant() {
        let grant = crate::agent::grants::LiveGrant::for_test(
            "key-session",
            crate::agent::AgentContext::main_agent(),
            u64::MAX,
        )
        .bound_to(crate::agent::grants::KeyBinding::new(
            "did:scid:coasys:1:QmS".into(),
            "z6Mk".into(),
            "z6Mk#1".into(),
            1,
            0,
        ));
        let session = Session::for_test(Principal::Agent(AgentContext::main_agent()))
            .with_grant(std::sync::Arc::new(grant));
        assert!(may_ask_challenge(&session), "the binding is the proof");
        assert_eq!(
            ChallengeSource::of(&session, Some("127.0.0.1".parse().unwrap())),
            ChallengeSource::Grant("key-session".into())
        );
        let app = Session::for_test(Principal::Agent(AgentContext::main_agent()));
        assert_eq!(
            ChallengeSource::of(&app, Some("127.0.0.1".parse().unwrap())),
            ChallengeSource::peer(Some("127.0.0.1".parse().unwrap())),
            "a session with no key binding keeps the address's pool"
        );
    }

    // One address that asks for challenges and never uses them runs out of its own budget
    // only: a caller from another address still gets a challenge and logs in.
    #[tokio::test]
    async fn one_address_exhausting_its_budget_does_not_block_another_login() {
        let world = world(205).await;
        world.operate();
        let greedy = ChallengeSource::peer(Some("203.0.113.9".parse().unwrap()));
        for _ in 0..CHALLENGES_PER_SOURCE {
            challenge(&world.service, &greedy, now()).unwrap();
        }
        assert_eq!(
            challenge(&world.service, &greedy, now()).unwrap_err(),
            KeyLoginError::TooManyChallenges
        );

        let other = ChallengeSource::peer(Some("198.51.100.20".parse().unwrap()));
        let mut statement = world.statement(&world.phone);
        statement.challenge = challenge(&world.service, &other, now()).unwrap().challenge;
        let result = login(
            &world.service,
            params(signed(statement, &world.phone)),
            now(),
        )
        .await;
        assert!(result.is_ok(), "{result:?}");
        no_operator();
    }

    // A key session's renewal challenge comes from its grant's slot: a pool that anonymous
    // callers filled does not stop the renewal.
    #[tokio::test]
    async fn a_full_pool_does_not_stop_a_renewal() {
        let world = world(215).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        // The statement's own challenge (from the pool) is replaced below.
        let mut statement = world.statement(&world.phone);
        statement.purpose = KeyPurpose::Renew;
        statement.grant = Some(result.grant_id.clone());
        for i in 0..MAX_OPEN_CHALLENGES - 1 {
            challenge(&world.service, &address(i / CHALLENGES_PER_SOURCE), now()).unwrap();
        }
        let from = Some("198.51.100.30".parse().unwrap());
        assert_eq!(
            challenge(&world.service, &ChallengeSource::peer(from), now()).unwrap_err(),
            KeyLoginError::TooManyChallenges,
            "the pool is full"
        );

        let source = ChallengeSource::of(&session, from);
        assert_eq!(source, ChallengeSource::Grant(result.grant_id.clone()));
        statement.challenge = challenge(&world.service, &source, now()).unwrap().challenge;
        let renewed = renew(
            &world.service,
            &session,
            signed(statement, &world.phone),
            now(),
        )
        .await;
        assert!(renewed.is_ok(), "{renewed:?}");
        no_operator();
    }

    // A device key of the operator record's identity gets the operator role: the token opens an
    // operator session within a grant bound to the key.
    #[tokio::test]
    async fn a_device_key_of_the_operators_identity_gets_the_operator_role() {
        let world = world(120).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        assert_eq!(result.role, SessionRole::Operator);
        assert_eq!(result.scid, world.did);
        assert_eq!(
            result.did,
            did_for_context(&AgentContext::main_agent()).unwrap()
        );
        assert!(result.expires_at.abs_diff(now() + KEY_SESSION_TTL) <= 2);

        let session = open(&result.token).unwrap();
        assert!(session.is_operator());
        assert_eq!(session.operator_source(), Some(OperatorSource::Key));
        assert!(session.may(&crate::agent::capabilities::ALL_CAPABILITY));
        let binding = session.key_binding().expect("a key-bound grant");
        assert_eq!(
            (
                binding.scid.as_str(),
                binding.key.as_str(),
                binding.key_id.as_str()
            ),
            (world.did.as_str(), world.phone.key().as_str(), "d2")
        );
        assert_eq!(binding.head_seq(), 2);
        assert_eq!(session.grant_id().unwrap().0, result.grant_id);

        let info = session_info(&session);
        assert_eq!(info.role, SessionRole::Operator);
        assert_eq!(info.operator_source.as_deref(), Some("key"));
        assert_eq!(info.key_id.as_deref(), Some("d2"));

        // The grant reads back with its role and key after a restart.
        let reloaded = Grants::default();
        reloaded.load(crate::db_backend::db_backend()).unwrap();
        let grant = reloaded
            .get(&crate::agent::session::TokenId(result.grant_id))
            .unwrap();
        assert!(grant.is_operator());
        assert_eq!(grant.key.as_ref().unwrap().key, world.phone.key());
        no_operator();
    }

    // A device key of an identity a managed agent speaks for gets that agent: a session on it
    // with a user's capabilities, never more.
    #[tokio::test]
    async fn a_device_key_of_a_bound_identity_gets_that_agent() {
        let mut world = world(130).await;
        no_operator();
        let user = crate::test_utils::create_test_user(&format!(
            "key-login-{}@example.org",
            uuid::Uuid::new_v4().simple()
        ));
        let key = device_multikey(&user).unwrap();
        add_key(
            &mut world.log,
            key.clone(),
            enc_key_of(&key).unwrap(),
            KeyLife::Standing,
        );
        let world = world.with_store();
        accept_signed(&world.service.cache, &world.log.events).await;
        db(|db| db.set_agent_identity(&user, &world.log.scid(), 1)).unwrap();

        let result = world.login_as(&world.phone).await.unwrap();
        assert_eq!(result.role, SessionRole::Tenant);
        assert_eq!(result.did, user);
        let session = open(&result.token).unwrap();
        assert_eq!(
            session.principal,
            Principal::Agent(AgentContext::managed(user.clone()))
        );
        assert!(!session.is_operator());
        assert!(!session.may(&crate::agent::capabilities::ALL_CAPABILITY));
        assert!(session.may(&crate::agent::capabilities::AGENT_UPDATE_CAPABILITY));
        assert_eq!(session_info(&session).role, SessionRole::Tenant);

        // The agent still speaks for the identity (bound by its bare SCID, the grant naming
        // the identity's DID): the re-check keeps the grant and a renewal renews it.
        recheck_key_grants(&world.service, now(), &RecheckAttempts::default()).await;
        assert!(
            session.check().is_ok(),
            "the re-check keeps a bound agent's grant"
        );
        let mut statement = world.statement(&world.phone);
        statement.purpose = KeyPurpose::Renew;
        statement.grant = Some(result.grant_id.clone());
        statement.challenge = world
            .service
            .challenges
            .issue(&ChallengeSource::Grant(result.grant_id.clone()), now())
            .unwrap()
            .0;
        renew(
            &world.service,
            &session,
            signed(statement, &world.phone),
            now(),
        )
        .await
        .expect("a bound agent's grant renews");
        assert!(session.check().is_ok());
    }

    // The main agent speaking for the identity, without an operator record: a grant on the
    // main agent with the capabilities the app asked for.
    #[tokio::test]
    async fn a_device_key_of_the_main_agents_identity_gets_the_main_agent() {
        let mut world = world(135).await;
        no_operator();
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        let key = device_multikey(&main).unwrap();
        add_key(
            &mut world.log,
            key.clone(),
            enc_key_of(&key).unwrap(),
            KeyLife::Standing,
        );
        let world = world.with_store();
        accept_signed(&world.service.cache, &world.log.events).await;
        let _bound = MainBound::to(&world.log.scid());
        let result = world.login_as(&world.phone).await.unwrap();
        assert_eq!(result.role, SessionRole::App);
        let session = open(&result.token).unwrap();
        assert_eq!(
            session.principal,
            Principal::Agent(AgentContext::main_agent())
        );
        assert!(!session.is_operator());
    }

    // Each refusal has its stable reason and leaves no grant behind.
    #[tokio::test]
    async fn every_refused_login_answers_its_reason_and_leaves_no_grant() {
        let mut world = world(140).await;
        world.operate();
        let stranger = signing_key(141 + 100);

        // A key of an identity whose log does not list it.
        assert_eq!(
            world.login_as(&stranger).await.unwrap_err(),
            KeyLoginError::Key
        );
        // The master key: it signs the log, never for the person.
        let master = world.log.master.clone();
        assert_eq!(
            world.login_as(&master).await.unwrap_err(),
            KeyLoginError::Key
        );
        // A bot key.
        let bot = world.bot.clone();
        assert_eq!(world.login_as(&bot).await.unwrap_err(), KeyLoginError::Key);

        // A bad signature: signed by another key.
        let statement = world.statement(&world.phone);
        let forged = signed(statement, &stranger);
        assert_eq!(
            login(&world.service, params(forged), now())
                .await
                .unwrap_err(),
            KeyLoginError::Signature
        );
        // A statement for another executor, and one two minutes off the clock.
        let mut other = world.statement(&world.phone);
        other.executor = "did:key:z6MkpTHR8VNsBxYAAWHut2Geadd9jSwuBV8xRoAnwWsdvktH".into();
        assert_eq!(
            login(&world.service, params(signed(other, &world.phone)), now())
                .await
                .unwrap_err(),
            KeyLoginError::Audience
        );
        let mut late = world.statement(&world.phone);
        late.issued_at = now() - CLOCK_SKEW - 1;
        assert_eq!(
            login(&world.service, params(signed(late, &world.phone)), now())
                .await
                .unwrap_err(),
            KeyLoginError::Audience
        );
        // A replayed challenge, also after a failed first use.
        let statement = world.statement(&world.phone);
        let proof = signed(statement, &world.phone);
        let first = login(&world.service, params(proof.clone()), now()).await;
        assert!(first.is_ok(), "{first:?}");
        assert_eq!(
            login(&world.service, params(proof), now())
                .await
                .unwrap_err(),
            KeyLoginError::Challenge
        );
        let mut failed = world.statement(&world.phone);
        failed.executor = "did:key:another".into();
        let failed = signed(failed, &world.phone);
        let _ = login(&world.service, params(failed.clone()), now()).await;
        assert_eq!(
            login(&world.service, params(failed), now())
                .await
                .unwrap_err(),
            KeyLoginError::Challenge
        );
        // A web statement, and a native one with PKCE.
        let mut web = world.statement(&world.phone);
        web.client = SessionClient::Web {
            origin: "https://app.example".into(),
        };
        assert!(matches!(
            login(&world.service, params(signed(web, &world.phone)), now())
                .await
                .unwrap_err(),
            KeyLoginError::BadRequest(_)
        ));
        let mut pkce = world.statement(&world.phone);
        pkce.code_challenge = Some("abc".into());
        assert!(matches!(
            login(&world.service, params(signed(pkce, &world.phone)), now())
                .await
                .unwrap_err(),
            KeyLoginError::BadRequest(_)
        ));

        // A revoked key.
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        let world = world.with_store();
        accept_signed(&world.service.cache, &world.log.events).await;
        assert_eq!(
            world.login_as(&world.phone).await.unwrap_err(),
            KeyLoginError::Key
        );

        // Only the one login above made a grant.
        assert_eq!(grants_of(&world.phone), 1);
        for (name, key) in [("stranger", &stranger), ("master", &master), ("bot", &bot)] {
            assert_eq!(grants_of(key), 0, "{name}");
        }
        no_operator();
    }

    // A key the log lists only past its store-signed head does not speak yet.
    #[tokio::test]
    async fn a_key_listed_only_past_the_trusted_seq_is_refused() {
        let mut world = world(150).await;
        world.operate();
        let laptop = signing_key(153);
        add_key(
            &mut world.log,
            laptop.key(),
            ad4m_identity_core::encode_x25519_multikey(&[153; 32]),
            KeyLife::Standing,
        );
        let scid = world.log.scid();
        world
            .service
            .cache
            .ingest(&scid, &world.log.events[3..])
            .await
            .unwrap();
        // The store answered the read just now: no refresh brings the store's newer head.
        world.service.cache.note_read(&scid, now());
        assert_eq!(
            world.login_as(&laptop).await.unwrap_err(),
            KeyLoginError::Key
        );
        assert_eq!(grants_of(&laptop), 0);
        no_operator();
    }

    // An identity with no role here, and a store that does not answer.
    #[tokio::test]
    async fn an_identity_without_a_role_is_not_known_and_a_store_outage_fails_closed() {
        let world = world(160).await;
        no_operator();
        assert_eq!(
            world.login_as(&world.phone).await.unwrap_err(),
            KeyLoginError::NotKnown
        );

        world.operate();
        world.store.store_down.store(true, Ordering::SeqCst);
        // The log was read when the world was made, but a login takes no read older than
        // five minutes: an older one goes to the store, which is down.
        world
            .service
            .cache
            .note_read(&world.log.scid(), now() - LOGIN_MAX_AGE - 1);
        assert_eq!(
            world.login_as(&world.phone).await.unwrap_err(),
            KeyLoginError::StoreUnavailable
        );
        let error: WsRpcError = KeyLoginError::StoreUnavailable.into();
        assert_eq!(
            (error.code, error.message.as_str()),
            (503, "store-unavailable")
        );
        assert_eq!(grants_of(&world.phone), 0);
        no_operator();
    }

    // A revocation the cache learns ends the key's sessions at once: the grant ends, the
    // sockets' token fires, `Session::over` completes, and the token opens no session again,
    // after a restart too.
    #[tokio::test]
    async fn revoking_the_key_ends_its_session() {
        let mut world = world(170).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let socket = session.ended();
        let over = session.over();

        let mut changes = world.service.cache.subscribe();
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        accept_signed(&world.service.cache, &world.log.events).await;
        let mut ended = 0;
        while let Ok(change) = changes.try_recv() {
            ended += on_verdict_change(&change);
        }
        assert_eq!(ended, 1);
        assert!(socket.is_cancelled(), "the session's sockets close");
        tokio::time::timeout(Duration::from_secs(1), over)
            .await
            .expect("Session::over completes");
        assert_eq!(session.check(), Err(AuthError::Revoked));
        assert_eq!(open(&result.token).unwrap_err(), AuthError::Revoked);

        let reloaded = Grants::default();
        reloaded.load(crate::db_backend::db_backend()).unwrap();
        assert!(reloaded
            .get(&crate::agent::session::TokenId(result.grant_id))
            .is_none());
        no_operator();
    }

    // Lal #1671 P1: a bot's token is not bound to its key, so revoking the key in the owner's
    // log ends the bot's sessions through its agent: when the cache publishes the change, and
    // on the re-check when the subscription missed it.
    #[tokio::test]
    async fn revoking_a_bots_key_ends_the_bots_sessions() {
        // The owner revokes or unlinks the bot's key: either ends its sessions.
        for (seed, via_recheck, unlinks) in [
            (190u8, false, false),
            (195u8, true, false),
            (197u8, false, true),
        ] {
            let mut world = world(seed).await;
            let did = format!("did:key:{}", world.bot.key());
            crate::bots::remember(crate::db::BotRow {
                did: did.clone(),
                username: format!("bot-{seed}@bots.ad4m"),
                name: "revoked".into(),
                owner: world.log.scid(),
                offer_id: "offer".into(),
                created_at: 1,
                grant: crate::db::BotGrantRow {
                    spaces: vec![],
                    can: vec!["read".into()],
                    expires: None,
                    state: "active".into(),
                    version: 1,
                    updated_at: 1,
                },
            });
            let (_, grant) = grants::mint(
                AgentContext::managed(did.clone()),
                crate::agent::capabilities::AuthInfo::default(),
                None,
                3600,
                None,
            )
            .unwrap();

            // Valid: the re-check keeps it.
            world.service.cache.note_refreshed(&world.log.scid(), 0);
            recheck_bot_keys(&world.service, &RecheckAttempts::default()).await;
            assert!(!grant.is_ended(), "a valid bot key keeps its sessions");

            let bot_id = "d3".to_string();
            let end_bot = if unlinks {
                unlink(&world.log.chain(), &world.log.master, &bot_id).unwrap()
            } else {
                revoke(&world.log.chain(), &world.log.master, &[bot_id], None).unwrap()
            };
            world.log.events.push(end_bot);
            if via_recheck {
                *world.store.events.lock().unwrap() = world.log.events.clone();
                // Stale for both the refresh and the session read, so the re-check reads the
                // store again (#1617 counts only a successful read as fresh).
                world.service.cache.note_refreshed(&world.log.scid(), 0);
                world.service.cache.note_read(&world.log.scid(), 0);
                assert_eq!(
                    recheck_bot_keys(&world.service, &RecheckAttempts::default()).await,
                    1
                );
            } else {
                let mut changes = world.service.cache.subscribe();
                accept_signed(&world.service.cache, &world.log.events).await;
                let mut ended = 0;
                while let Ok(change) = changes.try_recv() {
                    ended += on_verdict_change(&change);
                }
                assert_eq!(ended, 1);
            }
            assert!(
                grant.is_ended(),
                "the bot's session ended (re-check: {via_recheck})"
            );
        }
        no_operator();
    }

    // One key can sit in more than one log this executor reads. A revocation in
    // another identity's log leaves the bot's sessions alone (the key may still be valid in
    // its owner's); only the owner's verdict ends them, whichever form names the owner.
    #[tokio::test]
    async fn only_the_owners_verdict_ends_a_bots_sessions() {
        let world = world(198).await;
        let key = world.bot.key().to_string();
        let did = format!("did:key:{key}");
        let owner = world.log.scid();
        crate::bots::remember(crate::db::BotRow {
            did: did.clone(),
            username: "bot-198@bots.ad4m".into(),
            name: "shared key".into(),
            owner: owner.clone(),
            offer_id: "offer".into(),
            created_at: 1,
            grant: crate::db::BotGrantRow {
                spaces: vec![],
                can: vec!["read".into()],
                expires: None,
                state: "active".into(),
                version: 1,
                updated_at: 1,
            },
        });
        let (_, grant) = grants::mint(
            AgentContext::managed(did.clone()),
            crate::agent::capabilities::AuthInfo::default(),
            None,
            3600,
            None,
        )
        .unwrap();

        // Another identity's log that lists the same key: its verdicts name its own SCID.
        let foreign = format!("{owner}x");
        for verdict in [KeyVerdict::Revoked, KeyVerdict::NotInLog] {
            for scid in [foreign.clone(), did_of(&foreign)] {
                let change = VerdictChange {
                    key: key.clone(),
                    scid,
                    verdict,
                };
                assert_eq!(on_verdict_change(&change), 0, "{verdict:?}");
                assert!(
                    !grant.is_ended(),
                    "another identity's {verdict:?} leaves the bot's session alive"
                );
            }
        }

        // The owner, named as a DID: the same identity, so its revocation ends the bot.
        let change = VerdictChange {
            key: key.clone(),
            scid: did_of(&owner),
            verdict: KeyVerdict::Revoked,
        };
        assert_eq!(on_verdict_change(&change), 1, "the owner's revocation");
        assert!(grant.is_ended(), "the owner's revocation ends the bot");
        no_operator();
    }

    // A revocation the persisted key log holds ends the grant at start even when no
    // grant-table write ever landed: the pending note and the revocation write both
    // failed, so the row reads active again — the cached verdict refuses the token
    // before the API serves it (the watcher's first pass may still be waiting, and the
    // store may be down).
    #[tokio::test]
    async fn a_revoked_keys_grant_is_refused_at_start_when_its_end_never_wrote() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("ad4m_db.sqlite");
        let mut world = world_on_file(133, &path).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        assert!(open(&result.token).is_ok());
        let grant_id = crate::agent::session::TokenId(result.grant_id.clone());

        // The key's revocation is accepted into the cache: persisted on the file a
        // restart re-opens.
        let mut changes = world.service.cache.subscribe();
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        accept_signed(&world.service.cache, &world.log.events).await;
        let mut change = None;
        while let Ok(c) = changes.try_recv() {
            if c.key == world.phone.key() {
                change = Some(c);
            }
        }
        let change = change.expect("the revocation's verdict change");

        // Both writes of the end fail: no pending note lands and the row stays active,
        // so a restart forgets the in-memory end too.
        Grants::global().retry_pending();
        crate::db::grants::FAIL_NEXT_GRANT_NOTE.store(true, Ordering::SeqCst);
        crate::db::grants::FAIL_NEXT_GRANT_WRITE.store(true, Ordering::SeqCst);
        on_verdict_change(&change);
        assert_eq!(open(&result.token).unwrap_err(), AuthError::Revoked);

        // The restart: grants load from the table (the row still active), the cache
        // re-opens on the same file, the store is down and the watcher has not run.
        let reloaded = Grants::default();
        reloaded.load(crate::db_backend::db_backend()).unwrap();
        let restarted = Arc::new(on_file(&path, vec![store_key().multikey()]));
        let down = Arc::new(FakeStore::new(vec![]));
        down.store_down.store(true, Ordering::SeqCst);
        let backend: Arc<dyn IdentityBackend> = down;
        let service = IdentityService {
            resolver: Arc::new(Resolver::new(
                restarted.clone(),
                backend.clone(),
                None,
                false,
            )),
            backend,
            cache: restarted,
            store_url: None,
            challenges: Default::default(),
            audiences: Audiences::loopback(LOCAL_PORT),
            connect: Default::default(),
            store_keys_source: crate::identity::StoreSource::Config,
            inbox: Default::default(),
            main_identity: Default::default(),
        };
        assert!(
            reloaded.get(&grant_id).is_some(),
            "the row still reads active: no write ever landed"
        );
        end_key_grants_revoked_in_cache(&service, &reloaded).await;
        assert!(
            reloaded.get(&grant_id).is_none(),
            "the cached verdict ends it before the API serves"
        );
        no_operator();
    }

    // The start-up pass asks each grant's agent's DID (`agent_speaks`), which the agent
    // service answers only once `init_global_instance` ran. Before it the read is an error
    // (`did_for_context`, which no longer panics: RPC sessions ask it too), and a grant whose
    // agent has no DID cannot be vouched for, so the pass ends it. That is why `run` calls
    // the pass after the agent is initialised and loaded, never before the service exists;
    // the read must neither panic nor poison the singleton's lock.
    #[tokio::test]
    async fn the_start_up_pass_errors_before_the_agent_service() {
        let world = world(131).await;
        // A grant on the main agent bound to a key the log admits.
        Grants::global()
            .insert(
                LiveGrant::for_test("pre-service", AgentContext::main_agent(), now() + 3600)
                    .bound_to(KeyBinding::new(
                        world.did.clone(),
                        world.phone.key(),
                        "d2".into(),
                        1,
                        now(),
                    )),
            )
            .unwrap();
        let _aside = AgentServiceAside::take();
        let ended = end_key_grants_revoked_in_cache(&world.service, Grants::global()).await;
        assert_eq!(
            ended, 1,
            "a grant whose agent has no DID yet is not vouched for"
        );
        assert!(
            !crate::agent::AgentService::global_instance().is_poisoned(),
            "the read took the singleton's lock without panicking"
        );
        no_operator();
    }

    // `run` reads the agent file in first: a grant on the main agent asks its DID, which an
    // initialised service that has not loaded has no answer for — it would end a grant the
    // agent still speaks for. The ordered step loads, then the cached verdicts end only
    // what they refuse, still before the API serves.
    #[tokio::test]
    async fn the_start_up_pass_runs_once_the_agent_loaded() {
        let mut world = world(141).await;
        no_operator();
        // Persisted main agent on `dir`, as a start would find it: keys and file.
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(dir.path().join("ad4m")).unwrap();
        crate::agent::AgentService::init_global_instance(dir.path().to_string_lossy().into_owned());
        let main = crate::agent::AgentService::with_mutable_global_instance(|service| {
            service.create_new_keys();
            service.passphrase = Some("startup".into());
            service.store_agent_profile();
            service.save("startup".into());
            service.did.clone().unwrap()
        });
        // The service `run` calls the step on: initialised, the agent file unread.
        crate::agent::AgentService::init_global_instance(dir.path().to_string_lossy().into_owned());
        assert!(crate::agent::AgentService::with_global_instance(
            |service| service.did.is_none()
        ));
        // The main agent speaks for the identity: bound, its device key listed.
        add_key(
            &mut world.log,
            device_multikey(&main).unwrap(),
            enc_key_of(&device_multikey(&main).unwrap()).unwrap(),
            KeyLife::Standing,
        );
        world.log.revoke_d1();
        let world = world.with_store();
        accept_signed(&world.service.cache, &world.log.events).await;
        // `MainBound::to` reads the DID, which is not loaded yet: bind it directly.
        test_db(|db| db.clear_agent_identity_for_test(&main)).unwrap();
        db(|db| db.set_agent_identity(&main, &world.log.scid(), 1)).unwrap();
        let _bound = MainBound(main.clone());
        let kept = Grants::global()
            .insert(
                LiveGrant::for_test("startup-kept", AgentContext::main_agent(), now() + 3600)
                    .bound_to(KeyBinding::new(
                        world.did.clone(),
                        world.phone.key(),
                        "d2".into(),
                        1,
                        now(),
                    )),
            )
            .unwrap();
        let ended = Grants::global()
            .insert(
                LiveGrant::for_test("startup-ended", AgentContext::main_agent(), now() + 3600)
                    .bound_to(KeyBinding::new(
                        world.did.clone(),
                        world.log.device.key(),
                        "d1".into(),
                        1,
                        now(),
                    )),
            )
            .unwrap();
        crate::load_agent_and_end_revoked_key_grants(Some(&world.service)).await;
        assert_eq!(
            did_for_context(&AgentContext::main_agent()).ok().as_deref(),
            Some(main.as_str()),
            "the step read the agent file in"
        );
        assert!(!kept.is_ended(), "the loaded main agent still speaks");
        assert!(ended.is_ended(), "the cached revocation ends it");
        crate::test_utils::setup_agent();
        no_operator();
    }

    // `agent_ready` releases the key watcher: a first run marks it where `create_new_keys`
    // makes the agent, a restart where `load` reads the agent file in, its wallet still
    // locked. Before either the start-up step neither panics nor marks, so the watcher waits.
    #[tokio::test]
    async fn the_agent_is_ready_once_generated_or_loaded() {
        // A panic below must not leave the flag down: every later watcher would wait on it.
        struct Restore;
        impl Drop for Restore {
            fn drop(&mut self) {
                crate::test_utils::setup_wallet();
                crate::test_utils::setup_agent();
            }
        }
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let _restore = Restore;
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(dir.path().join("ad4m")).unwrap();
        let path = dir.path().to_string_lossy().into_owned();
        // A fresh executor: no agent file, so nothing to load and no DID yet.
        crate::agent::AgentService::init_global_instance(path.clone());
        crate::agent::unmark_agent_ready_for_test();
        crate::load_agent_and_end_revoked_key_grants(None).await;
        assert!(!*crate::agent::agent_ready().borrow(), "no agent yet");
        // `agent.generate`.
        crate::agent::AgentService::with_mutable_global_instance(|service| {
            service.create_new_keys();
            service.passphrase = Some("ready".into());
            service.store_agent_profile();
            service.save("ready".into());
        });
        assert!(*crate::agent::agent_ready().borrow(), "generating marks it");
        // A restart: the agent file is there, the wallet locked.
        crate::agent::AgentService::with_mutable_global_instance(|service| {
            service.lock("ready".into())
        });
        crate::agent::AgentService::init_global_instance(path);
        crate::agent::unmark_agent_ready_for_test();
        crate::load_agent_and_end_revoked_key_grants(None).await;
        assert!(crate::agent::AgentService::with_global_instance(
            |service| { service.did.is_some() && !service.is_unlocked() }
        ));
        assert!(
            *crate::agent::agent_ready().borrow(),
            "loading a locked agent marks it"
        );
    }

    // The re-check reads each key again from the store: a revocation the subscription missed
    // ends the session, however fresh the cache; a valid key records the check; a store
    // outage ends only grants whose last valid check is an hour old.
    #[tokio::test]
    async fn the_recheck_ends_the_sessions_of_keys_no_longer_valid() {
        let mut world = world(180).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let binding = session.key_binding().unwrap();

        // Valid: the check is recorded.
        let t = now();
        let attempts = RecheckAttempts::default();
        recheck_key_grants(&world.service, t + 10, &attempts).await;
        assert!(session.check().is_ok());
        assert_eq!(binding.checked_at(), t + 10);

        // The store is down: kept within the hour, ended after it.
        world.store.store_down.store(true, Ordering::SeqCst);
        recheck_key_grants(&world.service, t + 20, &attempts).await;
        assert!(session.check().is_ok(), "kept on the last valid verdict");
        recheck_key_grants(&world.service, t + 10 + STORE_OUTAGE_GRACE, &attempts).await;
        assert_eq!(session.check(), Err(AuthError::Revoked), "fail closed");

        // A login takes a read up to LOGIN_MAX_AGE old: with an older one, the outage fails it.
        world.service.cache.note_read(&world.log.scid(), 0);
        let again = world.login_as(&world.phone).await;
        assert_eq!(again.unwrap_err(), KeyLoginError::StoreUnavailable);
        world.store.store_down.store(false, Ordering::SeqCst);
        // The failed reads back off a few seconds per identity; the store is up again.
        world.service.resolver.forget_admission_failures();
        let fresh = world.login_as(&world.phone).await.unwrap();
        let fresh_session = open(&fresh.token).unwrap();
        // A revocation on the store, never published to this executor's subscribers, right
        // after that login read the log: the re-check reads the store all the same.
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        *world.store.events.lock().unwrap() = world.log.events.clone();
        assert_eq!(
            recheck_key_grants(&world.service, now(), &attempts).await,
            1
        );
        assert_eq!(fresh_session.check(), Err(AuthError::Revoked));
        no_operator();
    }

    // A failed admission read backs off per identity for a few seconds: the next login of
    // the same identity answers StoreUnavailable without asking the store again.
    #[tokio::test]
    async fn a_failed_admission_read_backs_off_per_identity() {
        let world = world(90).await;
        world.operate();
        world.service.cache.note_read(&world.log.scid(), 0);
        world.store.store_down.store(true, Ordering::SeqCst);
        assert_eq!(
            world.login_as(&world.phone).await.unwrap_err(),
            KeyLoginError::StoreUnavailable
        );
        let reads = world.store.log_calls.load(Ordering::SeqCst);
        assert!(reads > 0);
        assert_eq!(
            world.login_as(&world.phone).await.unwrap_err(),
            KeyLoginError::StoreUnavailable
        );
        assert_eq!(
            world.store.log_calls.load(Ordering::SeqCst),
            reads,
            "the backoff answers without another store read"
        );
        world.store.store_down.store(false, Ordering::SeqCst);
        world.service.resolver.forget_admission_failures();
        assert!(world.login_as(&world.phone).await.is_ok());
        no_operator();
    }

    // Several logins of one identity behind a store that stalls then fails pay one read
    // between them: the first caller's failure backs the identity off for every caller
    // waiting on its read. Another identity's read is not blocked by this one's.
    #[tokio::test]
    async fn concurrent_admission_reads_share_one_failed_read() {
        use tokio::sync::Notify;
        let world = world(95).await;
        world.operate();
        let scid = world.log.scid();
        // The log's last store read is old: every `session_key` asks the store again.
        world.service.cache.note_read(&scid, 0);
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        world.store.store_down.store(true, Ordering::SeqCst);
        let key = world.phone.key();
        let reads: Vec<_> = (0..4)
            .map(|_| {
                let resolver = world.service.resolver.clone();
                let (scid, key) = (scid.clone(), key.clone());
                tokio::spawn(async move { resolver.session_key(&scid, &key, LOGIN_MAX_AGE).await })
            })
            .collect();
        entered_store(&entered).await;
        // A second identity's read proceeds while the first's is stalled in the store.
        assert_eq!(
            world
                .service
                .resolver
                .session_key("0-other-scid", &key, LOGIN_MAX_AGE)
                .await
                .unwrap_err(),
            SessionKeyError::StoreUnavailable
        );
        release.notify_one();
        for read in reads {
            assert_eq!(
                read.await.unwrap().unwrap_err(),
                SessionKeyError::StoreUnavailable
            );
        }
        assert_eq!(
            world.store.log_calls.load(Ordering::SeqCst),
            2,
            "one stalled read failed for all four callers, one for the other identity"
        );
        no_operator();
    }

    // A renewal keeps the grant's id and moves its expiry, so a socket opened before it stays
    // open past the old expiry; a statement for another grant or by another key is refused; a
    // key no longer valid ends the grant instead.
    #[tokio::test]
    async fn a_renewal_keeps_the_grant_and_moves_its_expiry() {
        let mut world = world(190).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let renew_statement = |world: &World, key: &SigningKey, grant: &str| {
            let mut statement = world.statement(key);
            statement.purpose = KeyPurpose::Renew;
            statement.grant = Some(grant.to_string());
            statement
        };

        // Another grant, another key: refused.
        let other = renew_statement(&world, &world.phone, "another-grant");
        assert_eq!(
            renew(&world.service, &session, signed(other, &world.phone), now())
                .await
                .unwrap_err(),
            KeyLoginError::Grant
        );
        let by_d1 = renew_statement(&world, &world.log.device, &result.grant_id);
        assert_eq!(
            renew(
                &world.service,
                &session,
                signed(by_d1, &world.log.device),
                now(),
            )
            .await
            .unwrap_err(),
            KeyLoginError::Grant
        );
        // A login statement is no renewal.
        let login_statement = world.statement(&world.phone);
        assert!(matches!(
            renew(
                &world.service,
                &session,
                signed(login_statement, &world.phone),
                now(),
            )
            .await
            .unwrap_err(),
            KeyLoginError::BadRequest(_)
        ));

        // Renewed half an hour on: the expiry moves by the session's life from then.
        let later = now() + 30 * 60;
        let mut statement = renew_statement(&world, &world.phone, &result.grant_id);
        statement.challenge = world
            .service
            .challenges
            .issue(&ChallengeSource::Grant(result.grant_id.clone()), later)
            .unwrap()
            .0;
        statement.issued_at = later;
        let renewed = renew(
            &world.service,
            &session,
            signed(statement, &world.phone),
            later,
        )
        .await
        .unwrap();
        assert_eq!(renewed.expires_at, later + KEY_SESSION_TTL);
        let grant = session.grant().unwrap();
        assert_eq!(grant.expires_at(), later + KEY_SESSION_TTL);
        let claims = crate::agent::capabilities::decode_jwt(renewed.token.clone()).unwrap();
        assert_eq!(claims.nonce(), result.grant_id, "the same grant");
        assert!(open(&renewed.token).is_ok());
        // The socket opened before the renewal is still open past the old expiry.
        assert!(!grant.is_expired_at(result.expires_at + 600));
        let over = session.over();
        assert!(
            tokio::time::timeout(Duration::from_millis(100), over)
                .await
                .is_err(),
            "Session::over waits for the new expiry"
        );

        // The key is revoked: a renewal ends the grant.
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        *world.store.events.lock().unwrap() = world.log.events.clone();
        world.service.cache.note_refreshed(&world.log.scid(), 0);
        let statement = renew_statement(&world, &world.phone, &result.grant_id);
        assert_eq!(
            renew(
                &world.service,
                &session,
                signed(statement, &world.phone),
                now(),
            )
            .await
            .unwrap_err(),
            KeyLoginError::Key
        );
        assert_eq!(session.check(), Err(AuthError::Revoked));
        no_operator();
    }

    // A session that no key login opened cannot renew.
    #[tokio::test]
    async fn only_a_key_session_renews() {
        let world = world(200).await;
        let statement = world.statement(&world.phone);
        let operator = Session::for_test(Principal::Operator);
        assert!(matches!(
            renew(
                &world.service,
                &operator,
                signed(statement, &world.phone),
                now(),
            )
            .await
            .unwrap_err(),
            KeyLoginError::BadRequest(_)
        ));
    }

    // Log out everywhere ends every grant of the caller's identity; `keepCurrent` keeps the
    // caller's own, and `before` keeps grants made since.
    #[tokio::test]
    async fn ending_all_sessions_ends_the_identitys_grants() {
        let world = world(210).await;
        world.operate();
        let first = world.login_as(&world.phone).await.unwrap();
        let second = world.login_as(&world.log.device).await.unwrap();
        let caller = open(&first.token).unwrap();

        // Grants made at or after `before` stay.
        let created = caller.grant().unwrap().created_at;
        let kept = end_all_sessions(&caller, true, Some(created)).unwrap();
        assert_eq!(kept.ended, 0);
        assert!(open(&second.token).is_ok());

        let ended = end_all_sessions(&caller, true, None).unwrap();
        assert_eq!(ended.ended, 1);
        assert_eq!(open(&second.token).unwrap_err(), AuthError::Revoked);
        assert!(
            caller.check().is_ok(),
            "keepCurrent keeps the caller's grant"
        );
        assert_eq!(end_all_sessions(&caller, false, None).unwrap().ended, 1);
        assert_eq!(caller.check(), Err(AuthError::Revoked));

        // The admin credential has no identity to end.
        assert!(matches!(
            end_all_sessions(&Session::for_test(Principal::Operator), false, None),
            Err(KeyLoginError::BadRequest(_))
        ));
        no_operator();
    }

    // The executor's own device key signs a native statement for its identity under
    // `coasys:session`, for the operator on this machine only.
    #[tokio::test]
    async fn the_executor_signs_a_native_statement_for_the_operator_on_this_machine_only() {
        let world = world(220).await;
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        let unsigned = UnsignedKeyStatement {
            v: 1,
            purpose: KeyPurpose::Login,
            executor: "did:key:z6MkTarget".into(),
            audience: "WSS://Target.Example:443".into(),
            challenge: "c".into(),
            client: SessionClient::Native,
            code_challenge: None,
            grant: None,
            issued_at: 5,
        };
        test_db(|db| db.clear_agent_identity_for_test(&main)).unwrap();
        assert!(matches!(
            sign_statement(unsigned.clone()),
            Err(KeyLoginError::BadRequest(m)) if m.starts_with("no-identity")
        ));
        let _bound = MainBound::to(&world.log.scid());
        let signed = sign_statement(unsigned.clone()).unwrap();
        assert_eq!(signed.statement.scid, world.did);
        assert_eq!(signed.statement.key, multikey_of(&main).unwrap());
        assert!(signature_holds(&signed));
        assert_eq!(
            signed.statement.audience, "WSS://Target.Example:443",
            "signed as given"
        );
        let no_origin = UnsignedKeyStatement {
            audience: "target.example/api".into(),
            ..unsigned.clone()
        };
        assert!(matches!(
            sign_statement(no_origin),
            Err(KeyLoginError::BadRequest(_))
        ));

        let web = UnsignedKeyStatement {
            client: SessionClient::Web {
                origin: "https://app.example".into(),
            },
            ..unsigned.clone()
        };
        assert!(matches!(
            sign_statement(web),
            Err(KeyLoginError::BadRequest(_))
        ));
        let pkce = UnsignedKeyStatement {
            code_challenge: Some("x".into()),
            ..unsigned.clone()
        };
        assert!(matches!(
            sign_statement(pkce),
            Err(KeyLoginError::BadRequest(_))
        ));

        // The method is `.local_only()`: the operator on this machine signs; an operator from a
        // key login (even on a loopback listener, as through a forwarded port) and the admin
        // credential on a network listener get 403 local-only, an app the operator refusal.
        let mut map = crate::api::ws_handler::HandlerMap::new();
        crate::api::key_login_ws::register_ws_handlers(&mut map);
        let call = |session: Session| {
            map.dispatch(
                "agent.signSessionStatement",
                serde_json::json!({ "statement": unsigned.clone() }),
                Arc::new(crate::types::RequestContext::for_session(session)),
            )
        };
        let reply = call(Session::for_test(Principal::Operator)).await.unwrap();
        let signed: SignedKeyStatement = serde_json::from_value(reply).unwrap();
        assert!(signature_holds(&signed));

        world.operate();
        let token = world.login_as(&world.phone).await.unwrap().token;
        let key_operator = Session::open(
            &token,
            &Some("the-admin-credential".into()),
            crate::agent::capabilities::ListenerReach::Loopback,
        )
        .unwrap();
        assert_eq!(key_operator.operator_source(), Some(OperatorSource::Key));
        for refused in [
            key_operator,
            Session::for_test(Principal::Operator).on_network(),
        ] {
            let refused = call(refused).await.unwrap_err();
            assert_eq!(
                (refused.code, refused.message.as_str()),
                (403, crate::api::guards::LOCAL_ONLY)
            );
        }
        let app = Session::for_test(Principal::Agent(AgentContext::main_agent()));
        assert_eq!(call(app).await.unwrap_err().code, 403);
        no_operator();
    }

    #[test]
    fn the_anonymous_caller_has_the_anonymous_role() {
        let info = session_info(&Session::for_test(Principal::Anonymous));
        assert_eq!(info.role, SessionRole::Anonymous);
        assert_eq!(info.did, None);
        let operator = session_info(&Session::for_test(Principal::Operator));
        assert_eq!(operator.operator_source.as_deref(), Some("credential"));
        assert_eq!(operator.grant_id, None);
    }

    #[test]
    fn origins_are_normalised_and_anything_else_is_refused() {
        for (given, origin) in [
            ("https://ad4m.example.org", "https://ad4m.example.org"),
            ("https://AD4M.Example.org/", "https://ad4m.example.org"),
            ("wss://ad4m.example.org:443", "https://ad4m.example.org"),
            ("ws://127.0.0.1:12000", "http://127.0.0.1:12000"),
            ("http://localhost:80", "http://localhost"),
            (
                "https://ad4m.example.org:8443",
                "https://ad4m.example.org:8443",
            ),
            ("http://[::1]:12000", "http://[::1]:12000"),
        ] {
            assert_eq!(normalise_origin(given).as_deref(), Ok(origin), "{given}");
        }
        for bad in [
            "ad4m.example.org",
            "ftp://ad4m.example.org",
            "https://ad4m.example.org/api/v1/ws",
            "https://ad4m.example.org/settings/..",
            "https://ad4m.example.org/.",
            // The parser takes a special scheme without `//` and `\` as a separator.
            "https:ad4m.example.org/settings/..",
            "https://ad4m.example.org\\settings\\..",
            "https://ad4m.example.org\\",
            "https://ad4m.example.org?x=1",
            "https://user:pw@ad4m.example.org",
            "",
        ] {
            assert!(normalise_origin(bad).is_err(), "{bad}");
        }
    }

    // Only configuration decides which audience names this executor: the configured
    // `public_origins`, and without them its own loopback origins on its API port —
    // on a loopback-only listener. On a listener the network reaches (TLS, or
    // `localhost` off) with no `public_origins` there is no accepted audience: a
    // remote caller signs a loopback audience just as easily, so key login is
    // refused outright until `public_origins` names origins.
    #[test]
    fn an_audience_is_a_configured_origin_or_else_an_own_loopback_origin() {
        let public =
            Audiences::new(&["https://A.example/".into()], Some(LOCAL_PORT), false).unwrap();
        assert_eq!(public, Audiences::Public(vec!["https://a.example".into()]));
        assert_eq!(public.check("https://a.example"), Ok(()));
        assert_eq!(public.check("wss://a.example:443"), Ok(()));
        for refused in [
            "https://e.example",
            "https://a.example:8443",
            "http://a.example",
            LOCAL_ORIGIN,
            "not an origin",
        ] {
            assert_eq!(
                public.check(refused),
                Err(KeyLoginError::Audience),
                "{refused}"
            );
        }
        assert!(Audiences::new(&["a.example".into()], None, false)
            .unwrap_err()
            .starts_with("public_origins: "));

        let loopback = Audiences::new(&[], Some(LOCAL_PORT), false).unwrap();
        assert_eq!(loopback, Audiences::loopback(LOCAL_PORT));
        for own in [
            LOCAL_ORIGIN,
            "ws://127.0.0.1:12000",
            "http://localhost:12000",
            "http://[::1]:12000",
        ] {
            assert_eq!(loopback.check(own), Ok(()), "{own}");
        }
        for (refused, why) in [
            ("https://e.example", KeyLoginError::NoPublicOrigin),
            ("http://192.168.1.2:12000", KeyLoginError::NoPublicOrigin),
            ("http://127.0.0.1:12001", KeyLoginError::Audience),
            ("https://127.0.0.1:12000", KeyLoginError::Audience),
            ("http://localhost:12001", KeyLoginError::Audience),
        ] {
            assert_eq!(loopback.check(refused), Err(why), "{refused}");
        }
        assert_eq!(
            Audiences::default().check(LOCAL_ORIGIN),
            Err(KeyLoginError::Audience),
            "no API port, no origin"
        );
        let message = WsRpcError::from(KeyLoginError::NoPublicOrigin).message;
        assert!(message.starts_with("no-public-origin: "), "{message}");
        assert!(
            message.contains("public_origins (--public-origin)"),
            "{message}"
        );

        // On a network listener (TLS, or `localhost` off) without `public_origins` no
        // origin is accepted — a loopback one least of all, since a remote caller
        // signs it just as easily. `no-audience` names the setting that opens it.
        let none = Audiences::new(&[], Some(LOCAL_PORT), true).unwrap();
        assert_eq!(none, Audiences::None);
        for refused in [LOCAL_ORIGIN, "https://a.example", "not an origin"] {
            assert_eq!(
                none.check(refused),
                Err(KeyLoginError::NoAudience),
                "{refused}"
            );
        }
        let message = WsRpcError::from(KeyLoginError::NoAudience).message;
        assert!(message.starts_with("no-audience: "), "{message}");
        assert!(message.contains("public_origins"), "{message}");

        // With `public_origins` they alone are the audiences, on a network listener too.
        let public = Audiences::new(&["https://a.example".into()], Some(LOCAL_PORT), true).unwrap();
        assert_eq!(public.check("https://a.example"), Ok(()));
        assert_eq!(public.check(LOCAL_ORIGIN), Err(KeyLoginError::Audience));
    }

    // The relay: a server E the person added takes a fresh challenge from the person's own
    // executor A and hands A's challenge and A's DID to the person's app, which signs. The app
    // names the origin it dialed, E's, so A refuses the statement and the challenge is used up.
    // A statement for A's own origin logs in.
    #[tokio::test]
    async fn a_statement_for_another_origin_is_refused_so_a_relay_gets_no_session() {
        let mut world = world(225).await;
        world.operate();
        world.service.audiences =
            Audiences::new(&["https://a.example".into()], None, true).unwrap();
        let for_origin = |world: &World, audience: &str| {
            let mut statement = world.statement(&world.phone);
            statement.audience = audience.into();
            statement
        };

        for audience in ["https://e.example", "wss://e.example", LOCAL_ORIGIN] {
            let statement = for_origin(&world, audience);
            let proof = signed(statement.clone(), &world.phone);
            assert!(signature_holds(&proof), "the person's key signed it");
            assert_eq!(
                login(&world.service, params(proof), now())
                    .await
                    .unwrap_err(),
                KeyLoginError::Audience,
                "{audience}"
            );
            let mut retry = statement;
            retry.audience = "https://a.example".into();
            assert_eq!(
                login(&world.service, params(signed(retry, &world.phone)), now())
                    .await
                    .unwrap_err(),
                KeyLoginError::Challenge,
                "the challenge is used up"
            );
        }
        assert_eq!(grants_of(&world.phone), 0, "no session from a relay");

        let session = login(
            &world.service,
            params(signed(
                for_origin(&world, "https://a.example"),
                &world.phone,
            )),
            now(),
        )
        .await
        .unwrap();
        assert_eq!(session.role, SessionRole::Operator);

        // Without public_origins, a loopback-only A takes key logins only on its own
        // loopback origins.
        world.service.audiences = Audiences::new(&[], Some(LOCAL_PORT), false).unwrap();
        assert_eq!(
            login(
                &world.service,
                params(signed(
                    for_origin(&world, "https://e.example"),
                    &world.phone
                )),
                now(),
            )
            .await
            .unwrap_err(),
            KeyLoginError::NoPublicOrigin
        );
        assert!(world.login_as(&world.phone).await.is_ok());
        no_operator();
    }

    // The same for a renewal: E relays a renew statement the app signed for E's origin.
    #[tokio::test]
    async fn a_renewal_for_another_origin_is_refused() {
        let mut world = world(245).await;
        world.operate();
        world.service.audiences =
            Audiences::new(&["https://a.example".into()], None, true).unwrap();
        let mut first = world.statement(&world.phone);
        first.audience = "https://a.example".into();
        let result = login(&world.service, params(signed(first, &world.phone)), now())
            .await
            .unwrap();
        let session = open(&result.token).unwrap();
        let renewal = |audience: &str| {
            let mut statement = world.statement(&world.phone);
            statement.purpose = KeyPurpose::Renew;
            statement.grant = Some(result.grant_id.clone());
            statement.audience = audience.into();
            statement
        };

        let relayed = renewal("https://e.example");
        assert_eq!(
            renew(
                &world.service,
                &session,
                signed(relayed.clone(), &world.phone),
                now(),
            )
            .await
            .unwrap_err(),
            KeyLoginError::Audience
        );
        let mut retry = relayed;
        retry.audience = "https://a.example".into();
        assert_eq!(
            renew(&world.service, &session, signed(retry, &world.phone), now())
                .await
                .unwrap_err(),
            KeyLoginError::Challenge,
            "the challenge is used up"
        );
        assert!(
            session.check().is_ok(),
            "a refused renewal leaves the grant"
        );

        let renewed = renew(
            &world.service,
            &session,
            signed(renewal("https://a.example"), &world.phone),
            now(),
        )
        .await
        .unwrap();
        assert!(open(&renewed.token).is_ok());
        no_operator();
    }

    // On a listener the network reaches without `public_origins` there is no accepted
    // audience at all: `user.sessionChallenge` refuses already, so no challenge is
    // spent on a refusal, and `user.loginWithKey` and `user.renewSession` answer the
    // same `no-audience`, which names the setting that opens key login there.
    #[tokio::test]
    async fn on_a_network_listener_without_public_origins_key_login_is_refused() {
        let mut world = world(85).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let login_statement = world.statement(&world.phone);
        let mut renewal = world.statement(&world.phone);
        renewal.purpose = KeyPurpose::Renew;
        renewal.grant = Some(result.grant_id.clone());

        // The executor answers on the network (TLS, or `localhost` off) with no
        // `public_origins`: `Audiences::new` gives none.
        world.service.audiences = Audiences::new(&[], Some(LOCAL_PORT), true).unwrap();

        for source in [
            ChallengeSource::peer(None),
            ChallengeSource::Grant(result.grant_id.clone()),
        ] {
            assert_eq!(
                challenge(&world.service, &source, now()).unwrap_err(),
                KeyLoginError::NoAudience,
                "{source:?}"
            );
        }
        assert_eq!(
            login(
                &world.service,
                params(signed(login_statement, &world.phone)),
                now(),
            )
            .await
            .unwrap_err(),
            KeyLoginError::NoAudience
        );
        assert_eq!(
            renew(
                &world.service,
                &session,
                signed(renewal, &world.phone),
                now()
            )
            .await
            .unwrap_err(),
            KeyLoginError::NoAudience
        );
        assert!(session.check().is_ok(), "the grant stays until its hour");
        no_operator();
    }

    // While the store is down, a renewal proceeds on the cached log only for STORE_OUTAGE_GRACE
    // after the last REAL check. The fallback renewal is no check: it must not move
    // `checked_at`, or a device revoked on the store during the outage renews for ever.
    #[tokio::test]
    async fn an_outage_renewal_does_not_extend_the_outage_grace() {
        let world = world(230).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let binding = session.key_binding().unwrap();
        let checked = binding.checked_at();
        let renewal = |world: &World, at: u64| {
            let mut statement = world.statement(&world.phone);
            statement.purpose = KeyPurpose::Renew;
            statement.grant = Some(result.grant_id.clone());
            statement.challenge = world
                .service
                .challenges
                .issue(&ChallengeSource::Grant(result.grant_id.clone()), at)
                .unwrap()
                .0;
            statement.issued_at = at;
            signed(statement, &world.phone)
        };

        // The store goes down right after the login; the cached log is what there is.
        world.store.store_down.store(true, Ordering::SeqCst);

        // Fifty minutes on: renewed on the cached log, within the grace of the login's check.
        let first = checked + 50 * 60;
        world.service.cache.note_refreshed(&world.log.scid(), 0);
        renew(&world.service, &session, renewal(&world, first), first)
            .await
            .unwrap();
        assert_eq!(
            binding.checked_at(),
            checked,
            "a renewal on the cached log is no check of the key"
        );

        // A hundred minutes on: the last real check is past the grace, so a renewal fails closed.
        let second = checked + 100 * 60;
        world.service.cache.note_refreshed(&world.log.scid(), 0);
        assert_eq!(
            renew(&world.service, &session, renewal(&world, second), second)
                .await
                .unwrap_err(),
            KeyLoginError::StoreUnavailable,
            "the outage grace is measured from the last real check, not the last renewal"
        );
        assert_eq!(binding.checked_at(), checked);
        world.store.store_down.store(false, Ordering::SeqCst);
        no_operator();
    }

    // A failed refresh marks the log as read (backoff), so a renewal that took a recent read
    // from the cache would renew on the stale log as if the store had answered, and move
    // `checked_at` on through the outage. A renewal reads the store whatever the cache's age.
    #[tokio::test]
    async fn a_renewal_after_a_failed_refresh_is_no_check_of_the_key() {
        let world = world(250).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let binding = session.key_binding().unwrap();
        let checked = binding.checked_at();
        let renewal = |world: &World, at: u64| {
            let mut statement = world.statement(&world.phone);
            statement.purpose = KeyPurpose::Renew;
            statement.grant = Some(result.grant_id.clone());
            statement.challenge = world
                .service
                .challenges
                .issue(&ChallengeSource::Grant(result.grant_id.clone()), at)
                .unwrap()
                .0;
            statement.issued_at = at;
            signed(statement, &world.phone)
        };

        world.store.store_down.store(true, Ordering::SeqCst);
        for minutes in [20, 40, 59] {
            let at = checked + minutes * 60;
            // A read that just failed (a link check, say) noted the log as refreshed.
            world.service.cache.note_refreshed(&world.log.scid(), now());
            renew(&world.service, &session, renewal(&world, at), at)
                .await
                .unwrap();
            assert_eq!(
                binding.checked_at(),
                checked,
                "a renewal while the store is down is no check, after {minutes} minutes"
            );
        }
        let past = checked + STORE_OUTAGE_GRACE + 60;
        world.service.cache.note_refreshed(&world.log.scid(), now());
        assert_eq!(
            renew(&world.service, &session, renewal(&world, past), past)
                .await
                .unwrap_err(),
            KeyLoginError::StoreUnavailable
        );
        world.store.store_down.store(false, Ordering::SeqCst);
        no_operator();
    }

    // A session on a managed agent ends the agent's other grants only with AGENT_UPDATE, as
    // `user.revokeAllSessions` requires: an app the user approved with read capabilities only
    // must not log the user out everywhere.
    #[tokio::test]
    async fn a_read_only_app_cannot_end_its_owners_sessions() {
        let _op = crate::test_utils::OPERATOR_RECORD.lock().await;
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        crate::test_utils::ensure_test_db();
        let user = AgentContext::managed("did:key:z6MkReadOnlyOwner".into());
        let auth = |name: &str, caps: Vec<crate::agent::capabilities::Capability>| AuthInfo {
            app_name: name.into(),
            capabilities: Some(caps),
            ..AuthInfo::default()
        };
        // The sessions as `Session::open` builds them from a managed agent's grant: its agent,
        // its grant and its capabilities (the wallet holds no key for this test agent).
        let session_on = |grant: Arc<LiveGrant>| {
            Session::for_test(Principal::Agent(user.clone()))
                .with_caps(grant.caps.clone())
                .with_grant(grant)
        };
        let (_, login_grant) = grants::mint(
            user.clone(),
            auth("login", get_user_default_capabilities()),
            None,
            3600,
            None,
        )
        .unwrap();
        let (_, app_grant) = grants::mint(
            user.clone(),
            auth(
                "reader",
                vec![crate::agent::capabilities::AGENT_READ_CAPABILITY.clone()],
            ),
            None,
            3600,
            None,
        )
        .unwrap();
        let login_session = session_on(login_grant);
        let app = session_on(app_grant);
        assert!(!app.may(&crate::agent::capabilities::AGENT_UPDATE_CAPABILITY));

        // The read-only app: refused, and the owner's login stands.
        assert!(
            matches!(
                end_all_sessions(&app, true, None),
                Err(KeyLoginError::Forbidden(_))
            ),
            "a read-only app must not end the owner's sessions"
        );
        assert!(login_session.check().is_ok(), "the owner's login stands");

        // The owner's login (AGENT_UPDATE) ends the app's grant.
        assert_eq!(
            end_all_sessions(&login_session, true, None).unwrap().ended,
            1
        );
        assert_eq!(app.check(), Err(AuthError::Revoked));
        assert!(login_session.check().is_ok());
    }

    // A revocation the store learns between the login's verdict and the grant's insert must
    // not leave a live grant: the insert checks the key against the store again, and it ends
    // there.
    #[tokio::test]
    async fn a_revocation_between_the_verdict_and_the_grant_ends_it() {
        // Not 255: the phone's enc key would be [0; 32], a small-order point the log refuses.
        let mut world = world(252).await;
        world.operate();
        // A fresh read admits the key: the login's `session_key` serves it from the cache.
        let key = world
            .service
            .resolver
            .session_key(&world.log.scid(), &world.phone.key(), LOGIN_MAX_AGE)
            .await
            .unwrap();
        assert!(key.admits());
        // The store learns the revocation; the cache does not (the change is on its way).
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        *world.store.events.lock().unwrap() = world.log.events.clone();
        assert_eq!(
            world.login_as(&world.phone).await.unwrap_err(),
            KeyLoginError::Key
        );
        // No live grant bound to the revoked key escaped the revocation.
        assert!(Grants::global()
            .key_bound()
            .iter()
            .all(|g| g.key.as_ref().is_none_or(|b| b.key != world.phone.key())));
        no_operator();
    }

    // A revocation the cache learns between the login's verdict and the grant's insert ends
    // the grant even when the post-mint store read cannot answer: the trusted cached verdict
    // decides then, not the login's stale one.
    #[tokio::test]
    async fn a_revocation_the_cache_knows_ends_the_grant_when_the_store_read_fails() {
        use tokio::sync::Notify;
        let mut world = world(45).await;
        world.operate();
        // A fresh read admits the key: the login's `session_key` serves it from the cache.
        let key = world
            .service
            .resolver
            .session_key(&world.log.scid(), &world.phone.key(), LOGIN_MAX_AGE)
            .await
            .unwrap();
        assert!(key.admits());
        let statement = world.statement(&world.phone);
        // The post-mint read pauses inside the store: between the verdict and the read the
        // cache learns the revocation, and the store stops answering.
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let service = Arc::new(world.service);
        let attempt = {
            let service = service.clone();
            let proof = signed(statement, &world.phone);
            tokio::spawn(async move { login(&service, params(proof), now()).await })
        };
        entered_store(&entered).await;
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        accept_signed(&service.cache, &world.log.events).await;
        world.store.store_down.store(true, Ordering::SeqCst);
        release.notify_one();

        assert_eq!(attempt.await.unwrap().unwrap_err(), KeyLoginError::Key);
        assert!(Grants::global()
            .key_bound()
            .iter()
            .all(|g| g.key.as_ref().is_none_or(|b| b.key != world.phone.key())));
        no_operator();
    }

    // A failed refresh marks the log as read (backoff): a link check's attempt. A session
    // admission counts only reads the store answered, or that attempt would admit a revoked
    // device from a stale head.
    #[tokio::test]
    async fn a_failed_refresh_attempt_is_no_successful_read_for_a_login() {
        let world = world(235).await;
        world.operate();
        world.store.store_down.store(true, Ordering::SeqCst);
        let _ = world
            .service
            .cache
            .refresh(world.service.backend.as_ref(), &world.did)
            .await;
        world.service.cache.note_refreshed(&world.log.scid(), now());
        assert_eq!(
            world.login_as(&world.phone).await.unwrap_err(),
            KeyLoginError::StoreUnavailable
        );
        world.store.store_down.store(false, Ordering::SeqCst);
        no_operator();
    }

    // A re-check's store read is bounded: a `log` call that never answers counts as the
    // outage it is, so the re-check ends and the grant is kept on its fresh check.
    #[tokio::test(start_paused = true)]
    async fn a_stuck_store_read_is_counted_as_the_outage_it_is() {
        use tokio::sync::Notify;
        let world = world(238).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let service = Arc::new(world.service);
        let recheck = tokio::spawn(async move {
            recheck_key_grants(&service, now(), &RecheckAttempts::default()).await;
        });
        entered_store(&entered).await;
        tokio::time::advance(KEY_READ_TIMEOUT + Duration::from_secs(1)).await;
        recheck.await.unwrap();
        assert!(session.check().is_ok(), "kept on its fresh check");
        release.notify_one();
        no_operator();
    }

    // A store answer behind the cached head is no fresh read of it: the head stays
    // unconfirmed, and no session is admitted on it.
    #[tokio::test]
    async fn a_store_behind_the_cached_head_is_no_fresh_read_of_it() {
        let world = world(95).await;
        world.operate();
        let (scid, key) = (world.log.scid(), world.phone.key());
        let key_state = world
            .service
            .resolver
            .session_key(&scid, &key, LOGIN_MAX_AGE)
            .await
            .unwrap();
        assert!(key_state.admits());
        // The store falls behind the cached head: it serves the log's older prefix now.
        let shorter = world.log.events.len() - 1;
        *world.store.events.lock().unwrap() = world.log.events[..shorter].to_vec();
        world.service.cache.note_read(&scid, 0);
        assert_eq!(
            world
                .service
                .resolver
                .session_key(&scid, &key, 0)
                .await
                .unwrap_err(),
            SessionKeyError::StoreUnavailable
        );
        // And a behind answer is no fresh read of the head: a later admission read does
        // not take the stale head as confirmed by the store.
        assert_eq!(
            world
                .service
                .resolver
                .session_key(&scid, &key, LOGIN_MAX_AGE)
                .await
                .unwrap_err(),
            SessionKeyError::StoreUnavailable,
            "a behind answer is no fresh read: the head stays unconfirmed"
        );
        no_operator();
    }

    // A re-check whose store read fails consults the cached verdict first: a revocation the
    // cache already holds ends the grant now — the outage grace does not hold it.
    #[tokio::test]
    async fn a_recheck_ends_the_grant_on_a_cached_revocation() {
        let mut world = world(105).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        // The cache's trusted log learns the revocation; the store cannot be read.
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        accept_signed(&world.service.cache, &world.log.events).await;
        world.store.store_down.store(true, Ordering::SeqCst);
        world.service.cache.note_read(&world.log.scid(), 0);
        recheck_key_grants(&world.service, now(), &RecheckAttempts::default()).await;
        assert_eq!(
            session.check(),
            Err(AuthError::Revoked),
            "the cached verdict ends it now"
        );
        no_operator();
    }

    // A re-check whose store read fails asks the cached verdict next: a trusted log
    // that does not list the key at all — a reset or repair moved the cache onto a
    // branch without it — is the `NotListed` verdict the live read and `agent_speaks`
    // end grants on, so the grant ends now. The outage grace holds only a key the
    // log lists.
    #[tokio::test]
    async fn a_recheck_ends_the_grant_of_a_key_the_cached_log_does_not_list() {
        let world = world(44).await;
        world.operate();
        // An operator grant (it can name no agent) bound to a key the world's log
        // never listed, checked just now.
        let grant = Grants::global()
            .insert(
                LiveGrant::for_test("never-listed", AgentContext::main_agent(), now() + 3600)
                    .operator_role()
                    .bound_to(KeyBinding::new(
                        world.did.clone(),
                        signing_key(99).key(),
                        "d9".into(),
                        0,
                        now(),
                    )),
            )
            .unwrap();
        world.store.store_down.store(true, Ordering::SeqCst);
        recheck_key_grants(&world.service, now(), &RecheckAttempts::default()).await;
        assert!(
            grant.is_ended(),
            "a key the trusted log does not list ends its grants, outage or not"
        );
        no_operator();
    }

    // A definitive verdict ends every grant of the key, not only the pass's snapshot: a grant
    // that went in while the read was pending (an approval redeemed) ends with it.
    #[tokio::test]
    async fn a_definitive_verdict_ends_a_grant_made_while_the_read_was_pending() {
        use tokio::sync::Notify;
        let world = world(46).await;
        world.operate();
        let binding = |id: &str| {
            LiveGrant::for_test(id, AgentContext::main_agent(), now() + 3600)
                .operator_role()
                .bound_to(KeyBinding::new(
                    world.did.clone(),
                    signing_key(99).key(),
                    "d9".into(),
                    0,
                    now(),
                ))
        };
        let listed = Grants::global().insert(binding("listed-before")).unwrap();
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        world.store.store_down.store(true, Ordering::SeqCst);
        let service = Arc::new(world.service);
        let recheck = tokio::spawn({
            let service = service.clone();
            async move { recheck_key_grants(&service, now(), &RecheckAttempts::default()).await }
        });
        entered_store(&entered).await;
        let later = Grants::global()
            .insert(binding("made-during-read"))
            .unwrap();
        release.notify_one();
        recheck.await.unwrap();
        assert!(listed.is_ended());
        assert!(
            later.is_ended(),
            "the grant made while the read was pending ends with the key"
        );
        world.store.store_down.store(false, Ordering::SeqCst);
        no_operator();
    }

    // A re-check whose store read fails asks the cached verdict next — but a cache
    // that holds no log for the identity at all is no verdict either, as an
    // `identity.resetLog` while the store is down leaves: the grant keeps its
    // outage grace, as it does on an unreadable cache.
    #[tokio::test]
    async fn a_recheck_keeps_the_grant_of_an_identity_the_cache_has_no_log_for() {
        let world = world(45).await;
        world.operate();
        // Bound to an identity the cache never read: no head, no log, nothing.
        let unknown = did_of(&TestLog::new(77).scid());
        let grant = Grants::global()
            .insert(
                LiveGrant::for_test("no-cached-log", AgentContext::main_agent(), now() + 3600)
                    .bound_to(KeyBinding::new(
                        unknown,
                        signing_key(98).key(),
                        "d9".into(),
                        0,
                        now(),
                    )),
            )
            .unwrap();
        world.store.store_down.store(true, Ordering::SeqCst);
        recheck_key_grants(&world.service, now(), &RecheckAttempts::default()).await;
        assert!(
            !grant.is_ended(),
            "no cached log is no verdict: the outage grace keeps the grant"
        );
        end_leftover_key_grants();
        no_operator();
    }

    // The fresh read the post-mint check takes can age the selected agent's own key out too:
    // the login is refused, and no grant acts as an agent that no longer speaks for the
    // identity.
    #[tokio::test]
    async fn an_agents_revocation_seen_at_the_post_mint_read_refuses_the_login() {
        let mut world = world(115).await;
        no_operator();
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        let main_key = device_multikey(&main).unwrap();
        let agent_key_id = world.log.chain().state().next_device_id();
        add_key(
            &mut world.log,
            main_key,
            enc_key_of(&device_multikey(&main).unwrap()).unwrap(),
            KeyLife::Standing,
        );
        let mut world = world.with_store();
        accept_signed(&world.service.cache, &world.log.events).await;
        let _bound = MainBound::to(&world.log.scid());
        // A fresh read admits the phone's key and the agent's: the login's `session_key`
        // serves them from the cache.
        assert!(world
            .service
            .resolver
            .session_key(&world.log.scid(), &world.phone.key(), LOGIN_MAX_AGE)
            .await
            .unwrap()
            .admits());
        // The store learns the agent's revocation; the cache does not.
        let revoke_agent =
            revoke(&world.log.chain(), &world.log.master, &[agent_key_id], None).unwrap();
        world.log.events.push(revoke_agent);
        *world.store.events.lock().unwrap() = world.log.events.clone();
        assert_eq!(
            world.login_as(&world.phone).await.unwrap_err(),
            KeyLoginError::NotKnown
        );
        assert_eq!(grants_of(&world.phone), 1, "only the ended mint's row");
        assert!(Grants::global()
            .key_bound()
            .iter()
            .all(|g| g.key.as_ref().is_none_or(|b| b.key != world.phone.key())));
        no_operator();
    }

    // A login whose caller goes away while its post-mint read stalls leaves no live grant:
    // the dropped future ends the minted grant.
    #[tokio::test(start_paused = true)]
    async fn a_login_dropped_after_the_mint_leaves_no_live_grant() {
        use tokio::sync::Notify;
        let world = world(125).await;
        world.operate();
        // The admission read is fresh, so the login reaches the mint and stalls at the
        // post-mint read.
        assert!(world
            .service
            .resolver
            .session_key(&world.log.scid(), &world.phone.key(), LOGIN_MAX_AGE)
            .await
            .unwrap()
            .admits());
        let statement = world.statement(&world.phone);
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let service = Arc::new(world.service);
        let attempt = {
            let service = service.clone();
            let proof = signed(statement, &world.phone);
            tokio::spawn(async move { login(&service, params(proof), now()).await })
        };
        entered_store(&entered).await;
        attempt.abort();
        assert!(attempt.await.is_err(), "the caller went away");
        assert!(Grants::global()
            .key_bound()
            .iter()
            .all(|g| g.key.as_ref().is_none_or(|b| b.key != world.phone.key())));
        release.notify_one();
        no_operator();
    }

    // A change the cache fired before the watcher's task first ran still reaches it: the
    // watcher is handed a subscription made before the replay it watches for (`init`
    // subscribes, `load_local_identities` replays, then the task runs).
    #[tokio::test]
    async fn a_change_fired_before_the_watch_started_still_ends_the_session() {
        let mut world = world(75).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        // Subscribed before the change fired, as `init` subscribes before it spawns.
        let changes = world.service.cache.subscribe();
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        accept_signed(&world.service.cache, &world.log.events).await;
        // The store cannot confirm it. Hold the re-check's read so that pass cannot
        // reach the cached revocation before the assertion: only the change the
        // watcher buffered ends the session.
        world.store.store_down.store(true, Ordering::SeqCst);
        let stalled = Arc::new(tokio::sync::Notify::new());
        world
            .store
            .stall_for
            .lock()
            .unwrap()
            .insert(world.did.clone(), stalled);
        let service = Arc::new(world.service);
        let watch = tokio::spawn(run_key_session_watch(
            service.clone(),
            changes,
            crate::agent::agent_ready(),
        ));
        for _ in 0..10 {
            tokio::task::yield_now().await;
            if session.check().is_err() {
                break;
            }
        }
        assert_eq!(session.check(), Err(AuthError::Revoked));
        world.store.stall_for.lock().unwrap().clear();
        watch.abort();
        no_operator();
    }

    // `init` spawns the watcher before the agent service is initialised and the agent
    // loaded: a change's and a pass's `agent_speaks` read the main agent's DID and fail
    // before it. The watcher holds its first pass — and the changes its subscription
    // buffered — until the DID reads.
    #[tokio::test]
    async fn the_watch_waits_for_the_main_agents_did() {
        let mut world = world(76).await;
        no_operator();
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        add_key(
            &mut world.log,
            device_multikey(&main).unwrap(),
            enc_key_of(&device_multikey(&main).unwrap()).unwrap(),
            KeyLife::Standing,
        );
        let mut world = world.with_store();
        accept_signed(&world.service.cache, &world.log.events).await;
        let _bound = MainBound::to(&world.log.scid());
        // A grant on the main agent, bound to the phone's key.
        let grant = Grants::global()
            .insert(
                LiveGrant::for_test("watch-waits", AgentContext::main_agent(), now() + 3600)
                    .bound_to(KeyBinding::new(
                        world.did.clone(),
                        world.phone.key(),
                        "d2".into(),
                        1,
                        now(),
                    )),
            )
            .unwrap();
        // Subscribed before the change, as `init` subscribes before it spawns; the agent's
        // DID is not ready.
        let changes = world.service.cache.subscribe();
        let (ready, readiness) = tokio::sync::watch::channel(false);
        let service = Arc::new(world.service);
        let watch = tokio::spawn(run_key_session_watch(service.clone(), changes, readiness));
        // A revocation the subscription receives before the agent's DID is ready: the
        // watcher runs no pass and ends nothing yet.
        let calls = world.store.log_calls.load(Ordering::SeqCst);
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        accept_signed(&service.cache, &world.log.events).await;
        for _ in 0..10 {
            tokio::task::yield_now().await;
        }
        assert!(!grant.is_ended(), "the change waits for the agent's DID");
        assert_eq!(
            world.store.log_calls.load(Ordering::SeqCst),
            calls,
            "no pass ran"
        );
        // Once the DID reads, the buffered change ends the session.
        ready.send_replace(true);
        for _ in 0..10 {
            tokio::task::yield_now().await;
            if grant.is_ended() {
                break;
            }
        }
        assert!(
            grant.is_ended(),
            "the buffered change ran once the DID read"
        );
        watch.abort();
        no_operator();
    }

    // A re-check parked on a store read does not hold back a verdict change: the watcher
    // ends the session while the read still waits.
    #[tokio::test(start_paused = true)]
    async fn a_verdict_change_during_a_stuck_recheck_still_ends_the_session() {
        use tokio::sync::Notify;
        let mut world = world(110).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let service = Arc::new(world.service);
        let watch = tokio::spawn(run_key_session_watch(
            service.clone(),
            service.cache.subscribe(),
            crate::agent::agent_ready(),
        ));
        entered_store(&entered).await;
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        accept_signed(&service.cache, &world.log.events).await;
        for _ in 0..10 {
            tokio::task::yield_now().await;
            if session.check().is_err() {
                break;
            }
        }
        assert_eq!(session.check(), Err(AuthError::Revoked));
        release.notify_one();
        watch.abort();
        no_operator();
    }

    // Stalled reads ahead of a key in the re-check's order must not hold it back: the keys
    // are read together under one bound, so a key whose revocation notice was missed is
    // still ended within the read timeout, not after every stalled read's own.
    #[tokio::test(start_paused = true)]
    async fn stalled_reads_do_not_hold_back_another_keys_recheck() {
        use tokio::sync::Notify;
        let mut world = world(65).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        // Two key-bound grants whose store reads stall, sorted ahead of the session's key.
        let entered: Vec<Arc<Notify>> = ["0-stall-a", "0-stall-b"]
            .iter()
            .map(|scid| {
                let notify = Arc::new(Notify::new());
                world
                    .store
                    .stall_for
                    .lock()
                    .unwrap()
                    .insert(format!("did:scid:coasys:1:{scid}"), notify.clone());
                Grants::global()
                    .insert(
                        LiveGrant::for_test(
                            &format!("stalled-{scid}"),
                            AgentContext::main_agent(),
                            now() + 3600,
                        )
                        .operator_role()
                        .bound_to(KeyBinding::new(
                            scid.to_string(),
                            format!("z6Mk{scid}"),
                            "d1".into(),
                            0,
                            now(),
                        )),
                    )
                    .unwrap();
                notify
            })
            .collect();
        // The session's key is revoked on the store; no change ever reached this executor.
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        *world.store.events.lock().unwrap() = world.log.events.clone();

        let service = Arc::new(world.service);
        let started = tokio::time::Instant::now();
        let recheck = tokio::spawn(async move {
            recheck_key_grants(&service, now(), &RecheckAttempts::default()).await
        });
        for notify in &entered {
            entered_store(notify).await;
        }
        tokio::time::advance(KEY_READ_TIMEOUT + Duration::from_secs(1)).await;
        let ended = recheck.await.unwrap();
        assert!(
            started.elapsed() <= KEY_READ_TIMEOUT + Duration::from_secs(5),
            "the pass took {:?}",
            started.elapsed()
        );
        assert_eq!(
            ended, 1,
            "only the session's grant: the stalled reads kept theirs"
        );
        assert_eq!(session.check(), Err(AuthError::Revoked));
        // The stalled grants' keys name no cached log at all: no verdict — the
        // outage grace holds them, as an unreadable cache does.
        for scid in ["0-stall-a", "0-stall-b"] {
            assert!(
                Grants::global()
                    .get(&crate::agent::session::TokenId(format!("stalled-{scid}")))
                    .is_some(),
                "{scid}: no cached log is no verdict — the grace keeps it"
            );
        }
        world.store.stall_for.lock().unwrap().clear();
        end_leftover_key_grants();
        no_operator();
    }

    // Lal #1671 P3: the bot sweep is not ahead of the outage decisions and is not
    // unbounded: bots whose owners' logs stall when read hold neither the key-bound
    // decisions — a cached revocation ends the grant on time — nor the pass's end.
    #[tokio::test(start_paused = true)]
    async fn a_stalled_bot_sweep_delays_neither_the_outage_decisions_nor_the_pass() {
        use tokio::sync::Notify;
        let mut world = world(67).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        // Many bots whose owners' logs stall when read — more stalled owners than any
        // sweep's width, so its second wave still runs when the pass's own work is done:
        // each read is bounded, and the sweep itself answers by the deadline rather than
        // reading them one by one.
        for i in 0..4
            * KEY_RECHECK_READS_AT_ONCE
            * (KEY_RECHECK_INTERVAL.as_secs() / KEY_READ_TIMEOUT.as_secs()) as usize
        {
            crate::bots::remember(crate::db::BotRow {
                did: format!("did:key:zBot{i}"),
                username: format!("sweep-bot-{i}@bots.ad4m"),
                name: "stalled".into(),
                owner: format!("0-bot-owner-{i}"),
                offer_id: "offer".into(),
                created_at: 1,
                grant: crate::db::BotGrantRow {
                    spaces: vec![],
                    can: vec!["read".into()],
                    expires: None,
                    state: "active".into(),
                    version: 1,
                    updated_at: 1,
                },
            });
            world.store.stall_for.lock().unwrap().insert(
                format!("did:scid:coasys:1:0-bot-owner-{i}"),
                Arc::new(Notify::new()),
            );
        }
        // The grant's own read stalls too, so its decision is the outage path's: a
        // revocation the cache already holds ends it now, sweep or no sweep.
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        accept_signed(&world.service.cache, &world.log.events).await;
        world
            .store
            .stall_for
            .lock()
            .unwrap()
            .insert(world.did.clone(), Arc::new(Notify::new()));
        world.service.cache.note_read(&world.log.scid(), 0);

        let service = Arc::new(world.service);
        let started = tokio::time::Instant::now();
        let recheck = tokio::spawn({
            let service = service.clone();
            async move { recheck_key_grants(&service, now(), &RecheckAttempts::default()).await }
        });
        // The bots' sweep, run the way the watcher runs it: its own task beside the pass.
        let sweep =
            tokio::spawn(
                async move { recheck_bot_keys(&service, &RecheckAttempts::default()).await },
            );
        // The order: one read timeout in, the grant's read has timed out and its outage
        // decision ended it, while the sweep's stalled reads still run. A sweep ahead of
        // the decisions would hold the grant open until its own reads time out — and the
        // pass that awaited the sweep would still be open too.
        while started.elapsed() < KEY_READ_TIMEOUT + Duration::from_secs(20) {
            tokio::time::advance(Duration::from_secs(10)).await;
            tokio::task::yield_now().await;
        }
        assert!(!sweep.is_finished(), "the sweep's stalled reads still run");
        assert_eq!(
            session.check(),
            Err(AuthError::Revoked),
            "the outage decision ran while the sweep runs"
        );
        assert!(
            recheck.is_finished(),
            "the pass ended without waiting for the sweep"
        );
        // The grant's stalled read times out and its outage decision runs; the sweep's
        // stalled reads each time out under the sweep's own deadline — the pass ends on
        // the key phase's deadline, the sweep on its own.
        while !sweep.is_finished() && started.elapsed() <= KEY_RECHECK_INTERVAL + KEY_READ_TIMEOUT {
            tokio::time::advance(Duration::from_secs(10)).await;
            tokio::task::yield_now().await;
        }
        assert!(
            sweep.is_finished(),
            "the sweep returned inside its deadline (elapsed {:?})",
            started.elapsed()
        );
        assert!(
            started.elapsed() <= KEY_RECHECK_INTERVAL + Duration::from_secs(30),
            "the sweep took {:?}",
            started.elapsed()
        );
        assert_eq!(
            session.check(),
            Err(AuthError::Revoked),
            "the cached revocation ended the grant on time"
        );
        world.store.stall_for.lock().unwrap().clear();
        no_operator();
    }

    // Lal #1671 P3-1: the bot sweep is the watcher's own task beside the pass, not a
    // phase of it — the next pass starts on the next tick, not after the sweep's own
    // budget. With stalled reads keeping both the key phase and the sweep busy, the
    // pass ends on its key phase's deadline and the following pass reads the store
    // again on schedule.
    #[tokio::test(start_paused = true)]
    async fn a_stalled_bot_sweep_does_not_hold_the_next_pass_back() {
        use tokio::sync::Notify;
        let world = world(201).await;
        world.operate();
        world.login_as(&world.phone).await.unwrap();
        // A stalled read keeps the pass's key phase busy for its deadline; stalled
        // owners' reads keep a sweep busy for its own — more than one wave's worth.
        let stalled_scid = "0-next-pass-stall";
        world.store.stall_for.lock().unwrap().insert(
            format!("did:scid:coasys:1:{stalled_scid}"),
            Arc::new(Notify::new()),
        );
        Grants::global()
            .insert(
                LiveGrant::for_test("next-pass-stall", AgentContext::main_agent(), now() + 3600)
                    .operator_role()
                    .bound_to(KeyBinding::new(
                        stalled_scid.into(),
                        format!("z6Mk{stalled_scid}"),
                        "d1".into(),
                        0,
                        now(),
                    )),
            )
            .unwrap();
        for i in 0..4
            * KEY_RECHECK_READS_AT_ONCE
            * (KEY_RECHECK_INTERVAL.as_secs() / KEY_READ_TIMEOUT.as_secs()) as usize
        {
            crate::bots::remember(crate::db::BotRow {
                did: format!("did:key:zNextPassStall{i}"),
                username: format!("next-pass-stall-{i}@bots.ad4m"),
                name: "stalled".into(),
                owner: format!("0-next-pass-owner-{i}"),
                offer_id: "offer".into(),
                created_at: 1,
                grant: crate::db::BotGrantRow {
                    spaces: vec![],
                    can: vec!["read".into()],
                    expires: None,
                    state: "active".into(),
                    version: 1,
                    updated_at: 1,
                },
            });
            world.store.stall_for.lock().unwrap().insert(
                format!("did:scid:coasys:1:0-next-pass-owner-{i}"),
                Arc::new(Notify::new()),
            );
        }
        // Each pass asks the stalled grant's log once more — its read stalls inside the
        // call and times out under its own bound, leaving no backoff, so the count of
        // `log` calls on it is the count of passes that ran.
        let (store, stalled_did) = (
            world.store.clone(),
            format!("did:scid:coasys:1:{stalled_scid}"),
        );
        let passes = || {
            store
                .log_calls_for
                .lock()
                .unwrap()
                .get(&stalled_did)
                .copied()
                .unwrap_or(0)
        };
        let before = passes();
        let service = Arc::new(world.service);
        let changes = service.cache.subscribe();
        tokio::spawn(run_key_session_watch(
            service,
            changes,
            crate::agent::agent_ready(),
        ));
        let started = tokio::time::Instant::now();
        let mut second_pass_at = None;
        while started.elapsed() < 2 * KEY_RECHECK_INTERVAL {
            tokio::time::advance(Duration::from_secs(5)).await;
            tokio::task::yield_now().await;
            if passes() >= before + 2 {
                second_pass_at = Some(started.elapsed());
                break;
            }
        }
        let at = second_pass_at.expect("a second pass ran");
        assert!(
            at <= KEY_RECHECK_INTERVAL + Duration::from_secs(30),
            "the next pass started at {at:?} — it waited out the sweep's own budget"
        );
        world.store.stall_for.lock().unwrap().clear();
        end_leftover_key_grants();
        no_operator();
    }

    // Lal #1671 P3-2: a revoked bot marked least-recently-read — strictly last in the
    // sweep's order — behind more stalled owners than a key-counted width could read
    // still ends within a bounded number of sweeps: the sweep's width is sized to the
    // bot count, so every live bot's read starts within the deadline.
    #[tokio::test(start_paused = true)]
    async fn a_revoked_bot_past_a_sweep_of_stalled_owners_is_reached() {
        use tokio::sync::Notify;
        let mut world = world(202).await;
        world.operate();
        let attempts = RecheckAttempts::default();
        // More stalled owners than a sweep of [`KEY_RECHECK_READS_AT_ONCE`] reads at
        // once could read within its deadline.
        let stalled = 2
            * KEY_RECHECK_READS_AT_ONCE
            * (KEY_RECHECK_INTERVAL.as_secs() / KEY_READ_TIMEOUT.as_secs()) as usize;
        for i in 0..stalled {
            crate::bots::remember(crate::db::BotRow {
                did: format!("did:key:zTailStall{i}"),
                username: format!("tail-stall-{i}@bots.ad4m"),
                name: "stalled".into(),
                owner: format!("0-tail-owner-{i}"),
                offer_id: "offer".into(),
                created_at: 1,
                grant: crate::db::BotGrantRow {
                    spaces: vec![],
                    can: vec!["read".into()],
                    expires: None,
                    state: "active".into(),
                    version: 1,
                    updated_at: 1,
                },
            });
            world.store.stall_for.lock().unwrap().insert(
                format!("did:scid:coasys:1:0-tail-owner-{i}"),
                Arc::new(Notify::new()),
            );
            // Read before: never first in the sweep's least-recently-attempted order.
            attempts.mark(&format!("0-tail-owner-{i}"), &format!("zTailStall{i}"));
        }
        // The revoked bot: the world's own bot key, revoked on the store without a
        // verdict change reaching this executor — and marked most recently of all, so
        // it is strictly the tail of the order.
        let did = format!("did:key:{}", world.bot.key());
        crate::bots::remember(crate::db::BotRow {
            did: did.clone(),
            username: "tail-bot@bots.ad4m".into(),
            name: "revoked".into(),
            owner: world.log.scid(),
            offer_id: "offer".into(),
            created_at: 1,
            grant: crate::db::BotGrantRow {
                spaces: vec![],
                can: vec!["read".into()],
                expires: None,
                state: "active".into(),
                version: 1,
                updated_at: 1,
            },
        });
        let (_, grant) = grants::mint(
            AgentContext::managed(did.clone()),
            crate::agent::capabilities::AuthInfo::default(),
            None,
            3600,
            None,
        )
        .unwrap();
        let revoke_bot = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d3".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_bot);
        *world.store.events.lock().unwrap() = world.log.events.clone();
        world.service.cache.note_refreshed(&world.log.scid(), 0);
        world.service.cache.note_read(&world.log.scid(), 0);
        tokio::time::advance(Duration::from_secs(1)).await;
        attempts.mark(&world.log.scid(), &world.bot.key());

        let service = Arc::new(world.service);
        let attempts = Arc::new(attempts);
        let (service2, attempts2) = (service.clone(), attempts.clone());
        let sweep = tokio::spawn(async move { recheck_bot_keys(&service2, &attempts2).await });
        let at = tokio::time::Instant::now();
        while !sweep.is_finished() && at.elapsed() <= 2 * KEY_RECHECK_INTERVAL {
            tokio::time::advance(Duration::from_secs(10)).await;
            tokio::task::yield_now().await;
        }
        assert!(
            sweep.is_finished(),
            "the sweep returned inside its deadline"
        );
        sweep.await.unwrap();
        // The tail was read in the one sweep, as every live bot was.
        assert!(
            grant.is_ended(),
            "the revoked bot at the tail was reached in one sweep"
        );
        for bot in crate::bots::all() {
            if bot.grant.state == crate::bots::GrantState::Revoked.as_str() {
                continue;
            }
            let key = bot.did.strip_prefix("did:key:").unwrap_or(&bot.did);
            assert!(
                attempts.last(&bot.owner, key).is_some(),
                "bot {} was read",
                bot.did
            );
        }
        world.store.stall_for.lock().unwrap().clear();
        no_operator();
    }

    // The reads that stall until their own timeout free their slots for the rest of the
    // pass: under the pass's one deadline — the interval — a slot starts a read per
    // KEY_READ_TIMEOUT, and the reads-at-once is sized to the key count, so a key starved
    // behind them is read in the same pass, not a later one.
    #[tokio::test(start_paused = true)]
    async fn stalled_reads_hold_the_starved_key_back_only_a_wave() {
        use tokio::sync::Notify;
        let mut world = world(64).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        // Two full batches of key-bound grants whose store reads stall, all sorted ahead
        // of the session's key: the first batch holds the slots until the read timeout,
        // the second fills them for the next wave — then the session's key is read.
        for i in 0..2 * KEY_RECHECK_READS_AT_ONCE {
            let scid = format!("0-stall-{i}");
            world
                .store
                .stall_for
                .lock()
                .unwrap()
                .insert(format!("did:scid:coasys:1:{scid}"), Arc::new(Notify::new()));
            Grants::global()
                .insert(
                    LiveGrant::for_test(
                        &format!("starved-stall-{i}"),
                        AgentContext::main_agent(),
                        now() + 3600,
                    )
                    .bound_to(KeyBinding::new(
                        scid.clone(),
                        format!("z6Mk{scid}"),
                        "d1".into(),
                        0,
                        now(),
                    )),
                )
                .unwrap();
        }
        // The session's key is revoked on the store; no verdict change reached this
        // executor.
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        *world.store.events.lock().unwrap() = world.log.events.clone();

        let service = Arc::new(world.service);
        let attempts = Arc::new(RecheckAttempts::default());
        let recheck = tokio::spawn({
            let (service, attempts) = (service.clone(), attempts.clone());
            async move { recheck_key_grants(&service, now(), &attempts).await }
        });
        // Two stalled waves, then the starved key's read: the pass is done well inside
        // the interval.
        tokio::time::advance(3 * KEY_READ_TIMEOUT + Duration::from_secs(5)).await;
        recheck.await.unwrap();
        assert_eq!(
            session.check(),
            Err(AuthError::Revoked),
            "reached in the same pass"
        );
        for i in 0..2 * KEY_RECHECK_READS_AT_ONCE {
            assert!(
                attempts
                    .last(&format!("0-stall-{i}"), &format!("z6Mk0-stall-{i}"))
                    .is_some(),
                "key 0-stall-{i} was attempted"
            );
        }
        world.store.stall_for.lock().unwrap().clear();
        no_operator();
    }

    // So many stalled reads ahead of a revoked key that a pass reading only
    // [`KEY_RECHECK_READS_AT_ONCE`] at a time would need passes — whole intervals — to
    // reach it. The pass sizes its reads-at-once to the key count instead, so the revoked
    // key's read starts within one interval and its session ends within it and one read
    // timeout of the watch starting.
    #[tokio::test(start_paused = true)]
    async fn a_revoked_key_behind_many_stalled_reads_is_ended_within_the_interval() {
        use tokio::sync::Notify;
        let mut world = world(66).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        // Enough key-bound grants that their stalled reads outnumber four full batches:
        // the pass marks the batch it reads and the batch the deadline frees the slots
        // for, so the revoked key — sorted last ('0' sorts before 'did:scid:…') — waited
        // passes, one whole interval each.
        let entered: Vec<Arc<Notify>> = (0..4 * KEY_RECHECK_READS_AT_ONCE + 1)
            .map(|i| {
                let scid = format!("0-crowd-{i}");
                let notify = Arc::new(Notify::new());
                world
                    .store
                    .stall_for
                    .lock()
                    .unwrap()
                    .insert(format!("did:scid:coasys:1:{scid}"), notify.clone());
                Grants::global()
                    .insert(
                        LiveGrant::for_test(
                            &format!("crowd-stall-{i}"),
                            AgentContext::main_agent(),
                            now() + 3600,
                        )
                        .bound_to(KeyBinding::new(
                            scid.clone(),
                            format!("z6Mk{scid}"),
                            "d1".into(),
                            0,
                            now(),
                        )),
                    )
                    .unwrap();
                notify
            })
            .collect();
        // The session's key is revoked on the store; no verdict change reached this
        // executor.
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        *world.store.events.lock().unwrap() = world.log.events.clone();

        let service = Arc::new(world.service);
        let started = tokio::time::Instant::now();
        let watch = tokio::spawn(run_key_session_watch(
            service.clone(),
            service.cache.subscribe(),
            crate::agent::agent_ready(),
        ));
        entered_store(&entered[0]).await;
        while session.check().is_ok()
            && started.elapsed() <= KEY_RECHECK_INTERVAL + KEY_READ_TIMEOUT
        {
            tokio::time::advance(Duration::from_secs(10)).await;
            tokio::task::yield_now().await;
        }
        assert!(
            started.elapsed() <= KEY_RECHECK_INTERVAL + KEY_READ_TIMEOUT,
            "the revoked key's read started within the interval; the session ended after {:?}",
            started.elapsed()
        );
        assert_eq!(session.check(), Err(AuthError::Revoked));
        watch.abort();
        world.store.stall_for.lock().unwrap().clear();
        no_operator();
    }

    // A revocation that lands just after the pass read the key valid is judged by the pass
    // the tick made due — and that pass starts when the stalled pass ends, not a tick
    // later: the grant ends within the interval and one read timeout of the revocation.
    #[tokio::test(start_paused = true)]
    async fn a_revocation_just_after_its_read_is_judged_when_the_stalled_pass_ends() {
        use tokio::sync::Notify;
        let mut world = world(68).await;
        world.operate();
        // Earlier tests' leftover key-bound grants go, so the pass's reads and
        // reads-at-once are this test's alone (`world` just did the same).
        end_leftover_key_grants();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        // Stalled reads in the same pass, sorted after the session's DID so its key is
        // read first: five waves of them hold the pass running past the next tick.
        for i in 0..4 * KEY_RECHECK_READS_AT_ONCE + 1 {
            let scid = format!("z-due-{i}");
            world
                .store
                .stall_for
                .lock()
                .unwrap()
                .insert(format!("did:scid:coasys:1:{scid}"), Arc::new(Notify::new()));
            Grants::global()
                .insert(
                    LiveGrant::for_test(
                        &format!("due-stall-{i}"),
                        AgentContext::main_agent(),
                        now() + 3600,
                    )
                    .bound_to(KeyBinding::new(
                        scid.clone(),
                        format!("z6Mk{scid}"),
                        "d1".into(),
                        0,
                        now(),
                    )),
                )
                .unwrap();
        }
        // The pass's successful read of the session's log marks it read fresh: stale
        // until then, so the read's end is observable before the revocation lands.
        let scid = world.log.scid();
        world.service.cache.note_read(&scid, 0);
        let service = Arc::new(world.service);
        let watch = tokio::spawn(run_key_session_watch(
            service.clone(),
            service.cache.subscribe(),
            crate::agent::agent_ready(),
        ));
        watcher_read_the_log(&service, &scid).await;
        // The key is revoked on the store just after that read: no verdict change
        // reaches this executor.
        let revoked_at = tokio::time::Instant::now();
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        *world.store.events.lock().unwrap() = world.log.events.clone();
        while session.check().is_ok()
            && revoked_at.elapsed() <= KEY_RECHECK_INTERVAL + KEY_READ_TIMEOUT
        {
            tokio::time::advance(Duration::from_secs(10)).await;
            tokio::task::yield_now().await;
        }
        assert!(
            revoked_at.elapsed() <= KEY_RECHECK_INTERVAL + KEY_READ_TIMEOUT,
            "the due pass started when the stalled pass ended, not a tick later: {:?}",
            revoked_at.elapsed()
        );
        assert_eq!(session.check(), Err(AuthError::Revoked));
        watch.abort();
        world.store.stall_for.lock().unwrap().clear();
        end_leftover_key_grants();
        no_operator();
    }

    // A pass that already ended but was not yet dispatched past does not hold a due
    // pass back to the next tick: the watcher's arm on the finished handle returns at
    // once and the dispatch check replaces it, so the pass the tick made due starts
    // in the same step.
    #[tokio::test(start_paused = true)]
    async fn a_due_pass_starts_once_the_finished_pass_is_dispatched_past() {
        let world = world(95).await;
        world.operate();
        let _result = world.login_as(&world.phone).await.unwrap();
        let scid = world.log.scid();
        world.service.cache.note_read(&scid, 0);
        let calls = || world.store.log_calls.load(Ordering::SeqCst);
        let service = Arc::new(world.service);
        let watch = tokio::spawn(run_key_session_watch(
            service.clone(),
            service.cache.subscribe(),
            crate::agent::agent_ready(),
        ));
        // The first pass runs at once and ends: its read of the key lands, then its
        // handle finishes while the watcher is parked — ended, not dispatched past.
        let before = calls();
        watcher_read_the_log(&service, &scid).await;
        for _ in 0..5 {
            tokio::task::yield_now().await;
        }
        assert!(calls() > before, "the first pass read the key");
        // The tick makes a pass due; it starts on this one, not one tick later.
        let before = calls();
        tokio::time::advance(KEY_RECHECK_INTERVAL + Duration::from_secs(1)).await;
        for _ in 0..10 {
            tokio::task::yield_now().await;
            if calls() > before {
                break;
            }
        }
        assert!(
            calls() > before,
            "the due pass started on the tick, not one tick later"
        );
        watch.abort();
        no_operator();
    }

    // The interleaving the old `!r.is_finished()` guard got wrong: a pass that
    // has already finished — its handle not yet dispatched past — while a pass
    // is due. The wait must still wake on it: awaiting the finished handle
    // returns at once and the dispatch check replaces it, instead of parking
    // the due pass to the next event.
    #[tokio::test]
    async fn a_finished_pass_still_wakes_a_due_recheck() {
        let pass = tokio::spawn(async {});
        while !pass.is_finished() {
            tokio::task::yield_now().await;
        }
        assert!(wakes_on_pass_end(true, Some(&pass)));
        assert!(!wakes_on_pass_end(false, Some(&pass)));
        assert!(!wakes_on_pass_end(true, None));
    }

    // A key whose grants are gone leaves the re-check's attempts: the next pass retains
    // only the keys of the live snapshot, so the map is bounded by the live keys, not by
    // every key a pass ever marked.
    #[tokio::test]
    async fn a_key_whose_grants_are_gone_leaves_the_rechecks_attempts() {
        let world = world(67).await;
        let attempts = RecheckAttempts::default();
        let grant = Grants::global()
            .insert(
                LiveGrant::for_test("gone-key-grant", AgentContext::main_agent(), now() + 3600)
                    .bound_to(KeyBinding::new(
                        "0-0gone".into(),
                        "z6Mk0-0gone".into(),
                        "d1".into(),
                        0,
                        now(),
                    )),
            )
            .unwrap();
        recheck_key_grants(&world.service, now(), &attempts).await;
        assert!(
            attempts.last("0-0gone", "z6Mk0-0gone").is_some(),
            "the pass marked the key's read"
        );
        Grants::global().revoke(&[grant]).unwrap();
        recheck_key_grants(&world.service, now(), &attempts).await;
        assert_eq!(attempts.last("0-0gone", "z6Mk0-0gone"), None);
    }

    // A successful periodic check is persisted: the row's `checked_at` moves to the check's
    // time, and the grant's expiry does not.
    #[tokio::test]
    async fn a_recheck_persists_the_check_time() {
        let world = world(111).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let t = now() + 60;
        recheck_key_grants(&world.service, t, &RecheckAttempts::default()).await;
        let row = crate::db::Ad4mDb::with_global_instance(|db| db.grants())
            .unwrap()
            .into_iter()
            .find(|r| r.id == result.grant_id)
            .unwrap();
        let key = row.key.unwrap();
        assert_eq!(key.checked_at, t);
        assert_eq!(
            row.expires_at, result.expires_at,
            "the check moves no expiry"
        );
        no_operator();
    }

    // A renewed token carries the same expiry the answer does: the grant's own.
    #[tokio::test]
    async fn a_renewed_token_expires_at_the_answered_expiry() {
        let world = world(112).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let at = now() + 30;
        let mut statement = world.statement(&world.phone);
        statement.purpose = KeyPurpose::Renew;
        statement.grant = Some(result.grant_id.clone());
        statement.challenge = world
            .service
            .challenges
            .issue(&ChallengeSource::Grant(result.grant_id.clone()), at)
            .unwrap()
            .0;
        statement.issued_at = at;
        let renewed = renew(
            &world.service,
            &session,
            signed(statement, &world.phone),
            at,
        )
        .await
        .unwrap();
        let claims = crate::agent::capabilities::decode_jwt(renewed.token).unwrap();
        assert_eq!(claims.expires_at(), renewed.expires_at);
        no_operator();
    }

    // A concurrent renewal can move the grant's expiry between the token's signing and the
    // answer: what is answered must be what the token carries.
    #[tokio::test]
    async fn a_renewal_between_the_signing_and_the_answer_keeps_them_agreed() {
        let world = world(55).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let at = now() + 30;
        let mut statement = world.statement(&world.phone);
        statement.purpose = KeyPurpose::Renew;
        statement.grant = Some(result.grant_id.clone());
        statement.challenge = world
            .service
            .challenges
            .issue(&ChallengeSource::Grant(result.grant_id.clone()), at)
            .unwrap()
            .0;
        statement.issued_at = at;
        // The concurrent renewal lands between the token's signing and the answer.
        RENEWAL_LATER.store(at + 2 * KEY_SESSION_TTL, Ordering::SeqCst);
        let renewed = renew(
            &world.service,
            &session,
            signed(statement, &world.phone),
            at,
        )
        .await
        .unwrap();
        let claims = crate::agent::capabilities::decode_jwt(renewed.token).unwrap();
        assert_eq!(claims.expires_at(), renewed.expires_at);
        no_operator();
    }

    // A key-bound session on a managed agent ends its identity's grants whatever its
    // capabilities: the device key is the proof. Ending the agent's own other grants (a
    // password login, an approved app) still takes AGENT_UPDATE.
    #[tokio::test]
    async fn a_key_session_ends_its_identitys_grants_whatever_its_capabilities() {
        let _op = crate::test_utils::OPERATOR_RECORD.lock().await;
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        crate::test_utils::ensure_test_db();
        let user = AgentContext::managed("did:key:z6MkKeyLogout".into());
        let scid = "did:scid:coasys:1:QmKeyLogout";
        let insert_key =
            |key: &str, id: &str| {
                Grants::global()
                    .insert(
                        LiveGrant::for_test(id, user.clone(), now() + 3600).bound_to(
                            KeyBinding::new(scid.into(), key.into(), "d2".into(), 1, now()),
                        ),
                    )
                    .unwrap()
            };
        let key_grant = insert_key("z6MkPhone", "key-session-grant");
        let other = insert_key("z6MkLaptop", "other-device-grant");
        let (_, login_grant) = grants::mint(
            user.clone(),
            AuthInfo {
                app_name: "login".into(),
                capabilities: Some(vec![]),
                ..AuthInfo::default()
            },
            None,
            3600,
            None,
        )
        .unwrap();
        let session = Session::for_test(Principal::Agent(user.clone()))
            .with_caps(vec![
                crate::agent::capabilities::AGENT_READ_CAPABILITY.clone()
            ])
            .with_grant(key_grant);
        assert!(!session.may(&AGENT_UPDATE_CAPABILITY));

        let ended = end_all_sessions(&session, true, None).unwrap();
        assert_eq!(ended.ended, 1, "the identity's other key grant only");
        assert!(other.is_ended());
        assert!(login_grant.holds().is_ok(), "the agent's login stands");
        end_leftover_key_grants();
    }

    // A challenge is a key session's own, whatever its capabilities (the binding proves the
    // key); every other caller needs AGENT_AUTH, which the anonymous set holds too.
    #[test]
    fn a_challenge_is_a_key_sessions_or_an_agent_auth_callers() {
        let key_session = Session::for_test(Principal::Agent(AgentContext::managed(
            "did:key:z6MkKeyChallenge".into(),
        )))
        .with_caps(vec![])
        .with_grant(Arc::new(
            LiveGrant::for_test(
                "challenge-grant",
                AgentContext::managed("did:key:z6MkKeyChallenge".into()),
                u64::MAX,
            )
            .bound_to(KeyBinding::new(
                "scid".into(),
                "z6Mk".into(),
                "d2".into(),
                1,
                1,
            )),
        ));
        let no_auth = Session::for_test(Principal::Agent(AgentContext::managed(
            "did:key:z6MkNoAuth".into(),
        )))
        .with_caps(vec![]);
        let anonymous = Session::for_test(Principal::Anonymous).with_caps(
            crate::agent::capabilities::anonymous_capabilities_when(false),
        );
        assert!(may_ask_challenge(&key_session));
        assert!(!may_ask_challenge(&no_auth));
        assert!(may_ask_challenge(&anonymous));
    }

    // A renewal that falls back on the cached verdict while the store is down must not
    // end the grant when the CACHE cannot read the log either: a storage error is an
    // outage, not a verdict — the renewal answers StoreUnavailable and the grant stands.
    #[tokio::test]
    async fn a_renewal_on_an_unreadable_cache_keeps_the_grant() {
        let world = world(42).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let at = now() + 30;
        let mut statement = world.statement(&world.phone);
        statement.purpose = KeyPurpose::Renew;
        statement.grant = Some(result.grant_id.clone());
        statement.challenge = world
            .service
            .challenges
            .issue(&ChallengeSource::Grant(result.grant_id.clone()), at)
            .unwrap()
            .0;
        statement.issued_at = at;
        world.store.store_down.store(true, Ordering::SeqCst);
        crate::identity::cache::tests::FAIL_TRUSTED.store(true, Ordering::SeqCst);
        assert_eq!(
            renew(
                &world.service,
                &session,
                signed(statement, &world.phone),
                at
            )
            .await
            .unwrap_err(),
            KeyLoginError::StoreUnavailable,
            "an unreadable cache is an outage, not a verdict"
        );
        assert!(session.check().is_ok(), "the grant was not revoked");
        world.store.store_down.store(false, Ordering::SeqCst);
        no_operator();
    }

    // A cache that holds no log is not a verdict. A grant checked inside the outage
    // grace stays; one whose check is already past the grace ends. A key the cached
    // log refuses still ends (covered by the restart test above).
    #[tokio::test]
    async fn a_startup_pass_keeps_a_recent_grant_when_the_cache_cannot_judge() {
        let world = world(236).await;
        world.operate();
        let recent = Grants::global()
            .insert(
                LiveGrant::for_test("startup-recent", AgentContext::main_agent(), now() + 3600)
                    .operator_role()
                    .bound_to(KeyBinding::new(
                        "0-nolog".into(),
                        "z6Mk0-nolog".into(),
                        "d1".into(),
                        0,
                        now(),
                    )),
            )
            .unwrap();
        let stale = Grants::global()
            .insert(
                LiveGrant::for_test("startup-stale", AgentContext::main_agent(), now() + 3600)
                    .operator_role()
                    .bound_to(KeyBinding::new(
                        "0-nolog".into(),
                        "z6Mk0-nolog".into(),
                        "d1".into(),
                        0,
                        now() - STORE_OUTAGE_GRACE - 5,
                    )),
            )
            .unwrap();
        end_key_grants_revoked_in_cache(&world.service, Grants::global()).await;
        assert!(
            !recent.is_ended(),
            "an unreadable cache ended a grant still inside the outage grace"
        );
        assert!(
            stale.is_ended(),
            "a grant past the outage grace stayed open with no cached verdict"
        );
        end_leftover_key_grants();
        no_operator();
    }

    // The outage grace is decided when the fallback runs, not when the pass started.
    // A read that stalls past the grace ends the grant at that decision.
    #[tokio::test(start_paused = true)]
    async fn an_outage_grace_that_ends_during_a_stalled_read_ends_the_grant() {
        use tokio::sync::Notify;
        let mut world = world(237).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let checked = session.key_binding().unwrap().checked_at();
        let pass_now = checked + STORE_OUTAGE_GRACE - 30;
        let stalled = Arc::new(Notify::new());
        world
            .store
            .stall_for
            .lock()
            .unwrap()
            .insert(world.did.clone(), stalled.clone());
        let service = Arc::new(world.service);
        let recheck = tokio::spawn(async move {
            recheck_key_grants(&service, pass_now, &RecheckAttempts::default()).await
        });
        entered_store(&stalled).await;
        tokio::time::advance(Duration::from_secs(90)).await;
        recheck.await.unwrap();
        assert_eq!(
            session.check(),
            Err(AuthError::Revoked),
            "the grace expired while the read was stalled"
        );
        world.store.stall_for.lock().unwrap().clear();
        end_leftover_key_grants();
        no_operator();
    }

    /// A grant of the phone key on the main agent, last checked at `checked_at`, whose
    /// agent-speaks lookup the outage fallback waits on: the lookup stays paused until
    /// `release`. The store is down, so the fallback decides the grant.
    async fn grant_the_fallback_waits_on(
        world: &mut World,
        checked_at: u64,
    ) -> (
        MainBound,
        Arc<LiveGrant>,
        Arc<tokio::sync::Notify>,
        Arc<tokio::sync::Notify>,
    ) {
        let bound = MainBound::to(&world.log.scid());
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        let agent_key = device_multikey(&main).unwrap();
        add_key(
            &mut world.log,
            agent_key.to_string(),
            enc_key_of(&agent_key).unwrap(),
            KeyLife::Standing,
        );
        accept_signed(&world.service.cache, &world.log.events).await;
        world.store.store_down.store(true, Ordering::SeqCst);
        let grant = Grants::global()
            .insert(
                LiveGrant::for_test("a-waiting", AgentContext::main_agent(), now() + 7200)
                    .bound_to(KeyBinding::new(
                        world.did.clone(),
                        world.phone.key(),
                        "d2".into(),
                        1,
                        checked_at,
                    )),
            )
            .unwrap();
        let (entered, release) = (
            Arc::new(tokio::sync::Notify::new()),
            Arc::new(tokio::sync::Notify::new()),
        );
        *crate::identity::resolver::tests::PAUSE_CACHED_KEY
            .lock()
            .unwrap() = Some((agent_key.to_string(), entered.clone(), release.clone()));
        (bound, grant, entered, release)
    }

    /// Waits for the watcher's first pass to mark the log of `scid` read fresh, and fails
    /// the test when the watcher never dispatches it.
    async fn watcher_read_the_log(service: &IdentityService, scid: &str) {
        for _ in 0..1000 {
            if service.cache.read_ok_within(scid, now(), 60) {
                return;
            }
            tokio::task::yield_now().await;
        }
        panic!("the watcher's first pass did not read the log");
    }

    // The grace is measured when the fallback judges the grant, after the waits on the
    // cache: a grace that runs out during one still ends the grant.
    #[tokio::test(start_paused = true)]
    async fn an_outage_grace_that_ends_during_an_agent_lookup_ends_the_grant() {
        let mut world = world(240).await;
        world.operate();
        let (_bound, grant, entered, release) =
            grant_the_fallback_waits_on(&mut world, now() - STORE_OUTAGE_GRACE + 30).await;
        let service = Arc::new(world.service);
        let recheck = tokio::spawn(async move {
            recheck_key_grants(&service, now(), &RecheckAttempts::default()).await
        });
        entered_store(&entered).await;
        tokio::time::advance(Duration::from_secs(60)).await;
        release.notify_one();
        recheck.await.unwrap();
        assert!(
            grant.is_ended(),
            "the grace expired while the lookup waited"
        );
        end_leftover_key_grants();
        no_operator();
    }

    // A renewal that checks the key while the fallback waits keeps the grant: the grace is
    // judged on the check the grant holds when the batch ends, not on the one it held when
    // the fallback queued it.
    #[tokio::test(start_paused = true)]
    async fn a_renewal_during_the_outage_pass_keeps_the_grant() {
        let mut world = world(241).await;
        world.operate();
        let (_bound, grant, entered, release) =
            grant_the_fallback_waits_on(&mut world, now() - STORE_OUTAGE_GRACE - 10).await;
        let service = Arc::new(world.service);
        let recheck = tokio::spawn(async move {
            recheck_key_grants(&service, now(), &RecheckAttempts::default()).await
        });
        entered_store(&entered).await;
        let binding = grant.key.as_ref().unwrap();
        binding.checked(binding.head_seq(), now());
        release.notify_one();
        recheck.await.unwrap();
        assert!(!grant.is_ended(), "a live renewal had checked the key");
        end_leftover_key_grants();
        no_operator();
    }

    // A renewal that reaches its publish while the outage end holds the lock waits for the
    // decision and the end, then is refused: it never publishes a token for the grant the end
    // judged on its old check. The renewal reports when it finds the publish's lock held
    // (`RENEW_LOCK_CONTENDED`), and the end, holding the lock, waits for that report.
    // Without the lock the renewal never contends, and the report never comes.
    #[tokio::test(start_paused = true)]
    async fn a_renewal_that_publishes_while_the_outage_end_holds_the_lock_is_refused() {
        use std::sync::mpsc::channel;
        let mut world = world(242).await;
        world.operate();
        let (_bound, grant, entered, release) =
            grant_the_fallback_waits_on(&mut world, now() - STORE_OUTAGE_GRACE - 10).await;
        let service = Arc::new(world.service);
        let recheck = tokio::spawn(async move {
            recheck_key_grants(&service, now(), &RecheckAttempts::default()).await
        });
        entered_store(&entered).await;
        // The renewal writes the table, then waits at its publish until the end holds the lock.
        let (parked_tx, parked) = channel();
        let (go_tx, go) = channel::<()>();
        let (contended_tx, contended) = channel();
        *grants::BEFORE_RENEW_PUBLISH.lock().unwrap() = Some((
            grant.id.clone(),
            Box::new(move || {
                parked_tx.send(()).unwrap();
                go.recv().unwrap();
            }),
        ));
        *grants::RENEW_LOCK_CONTENDED.lock().unwrap() = Some((
            grant.id.clone(),
            Box::new(move || contended_tx.send(()).unwrap()),
        ));
        let id = grant.id.clone();
        let renewal =
            std::thread::spawn(move || Grants::global().renew(&id, now() + 7200, 1, now()));
        parked.recv().unwrap();
        // Under the end's lock, before the decision: the renewal goes on, and the end waits
        // until the renewal found the lock held.
        let contended_under_lock = Arc::new(std::sync::atomic::AtomicBool::new(false));
        *grants::UNDER_GRANT_END_LOCK.lock().unwrap() = Some((
            grant.id.clone(),
            Box::new({
                let contended_under_lock = contended_under_lock.clone();
                move || {
                    go_tx.send(()).unwrap();
                    let seen = contended.recv_timeout(Duration::from_secs(5)).is_ok();
                    contended_under_lock.store(seen, Ordering::SeqCst);
                }
            }),
        ));
        release.notify_one();
        recheck.await.unwrap();
        let renewal = renewal.join().unwrap();
        assert!(
            contended_under_lock.load(Ordering::SeqCst),
            "the renewal did not find the publish's lock held by the end"
        );
        assert!(
            matches!(renewal, Err(grants::GrantError::NotFound)) && grant.is_ended(),
            "a renewal that tried to publish under the end's lock was published: {:?}",
            renewal.map(|_| ())
        );
        end_leftover_key_grants();
        no_operator();
    }

    // The grace is judged at the decision, under the end's lock: time that passes before it,
    // such as a wait for that lock, counts. A grace that runs out then ends the grant.
    // Real time: the paused clock does not move while a thread waits.
    #[tokio::test]
    async fn an_outage_grace_that_ends_before_the_decision_under_the_lock_ends_the_grant() {
        let mut world = world(243).await;
        world.operate();
        let start = now();
        let (_bound, grant, entered, release) =
            grant_the_fallback_waits_on(&mut world, start - STORE_OUTAGE_GRACE + 1).await;
        *grants::UNDER_GRANT_END_LOCK.lock().unwrap() = Some((
            grant.id.clone(),
            Box::new(|| std::thread::sleep(Duration::from_millis(1100))),
        ));
        let service = Arc::new(world.service);
        let recheck = tokio::spawn(async move {
            recheck_key_grants(&service, start, &RecheckAttempts::default()).await
        });
        entered_store(&entered).await;
        release.notify_one();
        recheck.await.unwrap();
        assert!(
            grant.is_ended(),
            "the grace ran out before the decision under the lock"
        );
        end_leftover_key_grants();
        no_operator();
    }

    // A grant already found ineligible is ended before the pass waits on the next
    // grant of the same key. A deadline during that wait must not drop the decision.
    #[tokio::test(start_paused = true)]
    async fn an_ineligible_grant_ends_before_the_next_lookup_of_its_key() {
        use tokio::sync::Notify;
        let mut world = world(239).await;
        world.operate();
        let _bound = MainBound::to(&world.log.scid());
        let binding = KeyBinding::new(world.did.clone(), world.phone.key(), "d2".into(), 1, now());
        let silent = Grants::global()
            .insert(
                LiveGrant::for_test(
                    "a-silent",
                    AgentContext::managed("did:key:z6MkSilent239".into()),
                    now() + 3600,
                )
                .bound_to(KeyBinding::new(
                    binding.scid.clone(),
                    binding.key.clone(),
                    binding.key_id.clone(),
                    binding.head_seq(),
                    binding.checked_at(),
                )),
            )
            .unwrap();
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        let agent_key = device_multikey(&main).unwrap();
        add_key(
            &mut world.log,
            agent_key.to_string(),
            enc_key_of(&agent_key).unwrap(),
            KeyLife::Standing,
        );
        accept_signed(&world.service.cache, &world.log.events).await;
        *world.store.events.lock().unwrap() = world.log.events.clone();
        Grants::global()
            .insert(
                LiveGrant::for_test("b-paused", AgentContext::main_agent(), now() + 3600)
                    .bound_to(binding),
            )
            .unwrap();
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *crate::identity::resolver::tests::PAUSE_CACHED_KEY
            .lock()
            .unwrap() = Some((agent_key.to_string(), entered.clone(), release.clone()));
        let service = Arc::new(world.service);
        let recheck = tokio::spawn(async move {
            recheck_key_grants(&service, now(), &RecheckAttempts::default()).await
        });
        entered_store(&entered).await;
        tokio::time::advance(KEY_RECHECK_INTERVAL + Duration::from_secs(1)).await;
        recheck.await.unwrap();
        assert!(
            silent.is_ended(),
            "the ineligible grant was still open after the pass deadline"
        );
        release.notify_one();
        *crate::identity::resolver::tests::PAUSE_CACHED_KEY
            .lock()
            .unwrap() = None;
        end_leftover_key_grants();
        no_operator();
    }

    // A key whose read came back revoked ends its grant when that result arrives, not
    // at the pass's deadline: another key's read stalled to the deadline holds nothing.
    #[tokio::test(start_paused = true)]
    async fn a_revoked_keys_grant_ends_when_its_read_answers_not_at_the_deadline() {
        use tokio::sync::Notify;
        let mut world = world(47).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        // A second key-bound grant whose store read stalls forever.
        let stalled = Arc::new(Notify::new());
        world
            .store
            .stall_for
            .lock()
            .unwrap()
            .insert("did:scid:coasys:1:0-stall".into(), stalled.clone());
        Grants::global()
            .insert(
                LiveGrant::for_test("stall-grant", AgentContext::main_agent(), now() + 3600)
                    .operator_role()
                    .bound_to(KeyBinding::new(
                        "0-stall".into(),
                        "z6Mk0-stall".into(),
                        "d1".into(),
                        0,
                        now(),
                    )),
            )
            .unwrap();
        // The session's key is revoked on the store.
        let revoke_phone = revoke(
            &world.log.chain(),
            &world.log.master,
            &["d2".to_string()],
            None,
        )
        .unwrap();
        world.log.events.push(revoke_phone);
        *world.store.events.lock().unwrap() = world.log.events.clone();
        let service = Arc::new(world.service);
        let recheck = tokio::spawn(async move {
            recheck_key_grants(&service, now(), &RecheckAttempts::default()).await
        });
        entered_store(&stalled).await;
        // The revoked key's read answered while the stalled read still runs: its grant
        // ends now, well before the pass's deadline.
        for _ in 0..20 {
            tokio::task::yield_now().await;
            if session.check().is_err() {
                break;
            }
        }
        assert_eq!(
            session.check(),
            Err(AuthError::Revoked),
            "ended when its read answered"
        );
        tokio::time::advance(KEY_RECHECK_INTERVAL + Duration::from_secs(1)).await;
        recheck.await.unwrap();
        assert!(
            Grants::global()
                .get(&crate::agent::session::TokenId("stall-grant".into()))
                .is_some(),
            "the cache holds no log of the stalled grant's identity: no verdict, \
             so the outage grace keeps it"
        );
        world.store.stall_for.lock().unwrap().clear();
        end_leftover_key_grants();
        no_operator();
    }

    // A verdict change names an identity and a key: it ends the grants bound to both, not
    // a grant bound to the same key under another identity (one more store could log it).
    #[tokio::test]
    async fn a_verdict_change_ends_only_the_grants_of_its_identity() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        crate::test_utils::ensure_test_db();
        let _op = crate::test_utils::OPERATOR_RECORD.lock().await;
        let user = AgentContext::managed("did:key:z6MkVerdictUser".into());
        let key = "z6MkSharedDeviceKey";
        let bound =
            |id: &str, scid: &str| {
                Grants::global()
                    .insert(
                        LiveGrant::for_test(id, user.clone(), now() + 3600).bound_to(
                            KeyBinding::new(did_of(scid), key.into(), "d2".into(), 1, now()),
                        ),
                    )
                    .unwrap()
            };
        let changed = bound("verdict-changed", "QmVerdictChanged");
        let other = bound("verdict-other", "QmVerdictOther");
        let change = VerdictChange {
            key: key.into(),
            scid: "QmVerdictChanged".into(),
            verdict: KeyVerdict::Revoked,
        };
        assert_eq!(on_verdict_change(&change), 1, "one grant ends");
        assert!(changed.is_ended(), "the changed identity's grant ended");
        assert!(!other.is_ended(), "the other identity's grant holds");
        end_leftover_key_grants();
    }

    // A failed write ending the identity's grants does not spare the agent's: both
    // revocations run, and the first error is what answers.
    #[tokio::test]
    async fn a_failed_revoke_of_the_identitys_grants_still_ends_the_agents() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        crate::test_utils::ensure_test_db();
        let _op = crate::test_utils::OPERATOR_RECORD.lock().await;
        let user = AgentContext::managed("did:key:z6MkKeyLogout2".into());
        let scid = "did:scid:coasys:1:QmKeyLogout2";
        let key_grant = Grants::global()
            .insert(
                LiveGrant::for_test("key-grant-2", user.clone(), now() + 3600).bound_to(
                    KeyBinding::new(scid.into(), "z6MkPhone2".into(), "d2".into(), 1, now()),
                ),
            )
            .unwrap();
        let other = Grants::global()
            .insert(
                LiveGrant::for_test("other-device-2", user.clone(), now() + 3600).bound_to(
                    KeyBinding::new(scid.into(), "z6MkLaptop2".into(), "d2".into(), 1, now()),
                ),
            )
            .unwrap();
        let (_, app_grant) = grants::mint(
            user.clone(),
            AuthInfo {
                app_name: "app".into(),
                capabilities: Some(vec![]),
                ..AuthInfo::default()
            },
            None,
            3600,
            None,
        )
        .unwrap();
        let session = Session::for_test(Principal::Agent(user.clone()))
            .with_caps(vec![AGENT_UPDATE_CAPABILITY.clone()])
            .with_grant(key_grant);
        crate::db::grants::FAIL_NEXT_GRANT_WRITE.store(true, Ordering::SeqCst);
        assert!(
            matches!(
                end_all_sessions(&session, true, None),
                Err(KeyLoginError::Internal(_))
            ),
            "the failed write is reported"
        );
        assert!(other.is_ended(), "the identity's other grant ended");
        assert!(app_grant.is_ended(), "the agent's grants were still ended");
        Grants::global().retry_pending();
        end_leftover_key_grants();
    }

    // A grant acts as an agent only while the agent speaks for the identity: when the
    // agent's own device key is revoked in the log — the phone's stays valid — the
    // change ends the grant.
    #[tokio::test]
    async fn an_agents_key_revocation_ends_the_key_bound_grant() {
        let mut world = world(72).await;
        no_operator();
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        let main_key = device_multikey(&main).unwrap();
        let agent_key_id = world.log.chain().state().next_device_id();
        add_key(
            &mut world.log,
            main_key,
            enc_key_of(&device_multikey(&main).unwrap()).unwrap(),
            KeyLife::Standing,
        );
        let mut world = world.with_store();
        accept_signed(&world.service.cache, &world.log.events).await;
        let _bound = MainBound::to(&world.log.scid());
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        // The agent's device key is revoked; the phone's stays valid.
        let revoke_agent =
            revoke(&world.log.chain(), &world.log.master, &[agent_key_id], None).unwrap();
        world.log.events.push(revoke_agent);
        let mut changes = world.service.cache.subscribe();
        accept_signed(&world.service.cache, &world.log.events).await;
        let mut change = None;
        while let Ok(c) = changes.try_recv() {
            if c.key == multikey_of(&main).unwrap() {
                change = Some(c);
            }
        }
        let change = change.expect("the agent key's verdict change");
        assert_eq!(
            on_verdict_change(&change),
            1,
            "the grant acting as that agent ends"
        );
        assert_eq!(session.check(), Err(AuthError::Revoked));
        no_operator();
    }

    // What a missed change cannot carry: the store learns the agent key's revocation
    // without a change reaching this executor — the re-check ends the grant all the
    // same, and a renewal does too.
    #[tokio::test]
    async fn an_agents_key_revocation_the_change_missed_ends_the_grant_on_the_recheck() {
        let mut world = world(82).await;
        no_operator();
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        let main_key = device_multikey(&main).unwrap();
        let agent_key_id = world.log.chain().state().next_device_id();
        add_key(
            &mut world.log,
            main_key,
            enc_key_of(&device_multikey(&main).unwrap()).unwrap(),
            KeyLife::Standing,
        );
        let mut world = world.with_store();
        accept_signed(&world.service.cache, &world.log.events).await;
        let _bound = MainBound::to(&world.log.scid());
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let revoke_agent =
            revoke(&world.log.chain(), &world.log.master, &[agent_key_id], None).unwrap();
        world.log.events.push(revoke_agent);
        *world.store.events.lock().unwrap() = world.log.events.clone();
        recheck_key_grants(&world.service, now(), &RecheckAttempts::default()).await;
        assert_eq!(
            session.check(),
            Err(AuthError::Revoked),
            "the grant ends as its agent lost the key"
        );
        no_operator();
    }

    // The trusted log no longer lists the agent's device key at all — a fork
    // repair moved the cache onto a branch that keeps the phone's add and never
    // held the agent's: `NotListed` is a verdict, as `role_for` reads it at
    // login — so a renewal is refused, the start-up pass ends such a grant and
    // the re-check does too.
    #[tokio::test]
    async fn an_agent_dropped_from_the_trusted_log_ends_the_key_bound_grant() {
        let mut world = world(113).await;
        no_operator();
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        add_key(
            &mut world.log,
            device_multikey(&main).unwrap(),
            enc_key_of(&device_multikey(&main).unwrap()).unwrap(),
            KeyLife::Standing,
        );
        let world = world.with_store();
        accept_signed(&world.service.cache, &world.log.events).await;
        let _bound = MainBound::to(&world.log.scid());
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let binding =
            || KeyBinding::new(world.did.clone(), world.phone.key(), "d2".into(), 1, now());

        // The repair: the cache and the store now hold the log to the bot's add —
        // the phone's key stands, the agent's was never added.
        let repaired = world.log.events[..world.log.events.len() - 1].to_vec();
        world.service.cache.reset(&world.log.scid()).await.unwrap();
        accept_signed(&world.service.cache, &repaired).await;
        *world.store.events.lock().unwrap() = repaired;

        // A renewal reads the store: the phone's key still admits, but the agent
        // no longer speaks — refused, and the grant ends.
        let at = now() + 30;
        let mut statement = world.statement(&world.phone);
        statement.purpose = KeyPurpose::Renew;
        statement.grant = Some(result.grant_id.clone());
        statement.challenge = world
            .service
            .challenges
            .issue(&ChallengeSource::Grant(result.grant_id.clone()), at)
            .unwrap()
            .0;
        statement.issued_at = at;
        assert_eq!(
            renew(
                &world.service,
                &session,
                signed(statement, &world.phone),
                at
            )
            .await
            .unwrap_err(),
            KeyLoginError::NotKnown,
            "a NotListed agent does not speak"
        );
        assert_eq!(session.check(), Err(AuthError::Revoked));

        // The start-up pass, on the cached verdict alone, ends one the same way.
        let startup = Grants::global()
            .insert(
                LiveGrant::for_test("repaired-startup", AgentContext::main_agent(), now() + 3600)
                    .bound_to(binding()),
            )
            .unwrap();
        end_key_grants_revoked_in_cache(&world.service, Grants::global()).await;
        assert!(startup.is_ended());

        // The re-check, reading the store, ends one too.
        let rechecked = Grants::global()
            .insert(
                LiveGrant::for_test("repaired-recheck", AgentContext::main_agent(), now() + 3600)
                    .bound_to(binding()),
            )
            .unwrap();
        recheck_key_grants(&world.service, now(), &RecheckAttempts::default()).await;
        assert!(rechecked.is_ended(), "the agent not listed is no speaker");
        no_operator();
    }

    // A cache that cannot read its log is an outage, not a verdict: the same
    // agent the trusted log no longer lists keeps the grant while the read
    // itself fails.
    #[tokio::test]
    async fn an_unreadable_cache_keeps_a_grant_whose_agent_cannot_be_judged() {
        let mut world = world(123).await;
        no_operator();
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        add_key(
            &mut world.log,
            device_multikey(&main).unwrap(),
            enc_key_of(&device_multikey(&main).unwrap()).unwrap(),
            KeyLife::Standing,
        );
        let world = world.with_store();
        accept_signed(&world.service.cache, &world.log.events).await;
        let _bound = MainBound::to(&world.log.scid());
        let repaired = world.log.events[..world.log.events.len() - 1].to_vec();
        world.service.cache.reset(&world.log.scid()).await.unwrap();
        accept_signed(&world.service.cache, &repaired).await;

        let grant =
            LiveGrant::for_test("unreadable-agent", AgentContext::main_agent(), now() + 3600)
                .bound_to(KeyBinding::new(
                    world.did.clone(),
                    world.phone.key(),
                    "d2".into(),
                    1,
                    now(),
                ));
        crate::identity::cache::tests::FAIL_TRUSTED.store(true, Ordering::SeqCst);
        assert!(
            agent_speaks(&world.service, &grant, &world.did).await,
            "an unreadable cache is an outage, not a verdict"
        );
        assert!(
            !agent_speaks(&world.service, &grant, &world.did).await,
            "the log's silence is a verdict"
        );
        no_operator();
    }

    // A renewal queued behind a stalled read of the same identity reaches the
    // cached-verdict fallback within the read bound: the whole wait is bounded.
    #[tokio::test(start_paused = true)]
    async fn a_renewal_queued_behind_a_stalled_read_still_reaches_the_fallback() {
        use tokio::sync::Notify;
        let world = world(92).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let binding = session.key_binding().unwrap();
        let checked_before = binding.checked_at();
        // One read of the identity stalls in the store; the renewal queues behind it.
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        world.service.cache.note_read(&world.log.scid(), 0);
        let resolver = world.service.resolver.clone();
        let scid = world.log.scid();
        let key = world.phone.key();
        let stalled = tokio::spawn(async move { resolver.session_key(&scid, &key, 0).await });
        entered_store(&entered).await;
        // The renewal's own read now queues behind the stalled one.
        let at = now() + 30;
        let mut statement = world.statement(&world.phone);
        statement.purpose = KeyPurpose::Renew;
        statement.grant = Some(result.grant_id.clone());
        statement.challenge = world
            .service
            .challenges
            .issue(&ChallengeSource::Grant(result.grant_id.clone()), at)
            .unwrap()
            .0;
        statement.issued_at = at;
        let proof = signed(statement, &world.phone);
        let service = Arc::new(world.service);
        let renewing = tokio::spawn({
            let session = session.clone();
            async move { renew(&service, &session, proof, at).await }
        });
        let started = tokio::time::Instant::now();
        loop {
            tokio::time::advance(Duration::from_secs(10)).await;
            if renewing.is_finished() {
                break;
            }
            assert!(
                started.elapsed() < KEY_READ_TIMEOUT + Duration::from_secs(20),
                "the renewal reached the fallback inside the bound"
            );
        }
        let renewed = renewing.await.unwrap().unwrap();
        assert_eq!(renewed.expires_at, at + KEY_SESSION_TTL);
        assert_eq!(
            binding.checked_at(),
            checked_before,
            "the fallback renewal is no check"
        );
        stalled.abort();
        release.notify_one();
        no_operator();
    }

    // A renewal's own read answers inside [`RENEW_READ_TIMEOUT`], under the SDK's call
    // timeout: a store that stalls it cannot hold the cached-verdict fallback back.
    #[tokio::test(start_paused = true)]
    async fn a_stalled_read_lets_the_renewal_answer_within_its_own_budget() {
        use tokio::sync::Notify;
        let world = world(93).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let binding = session.key_binding().unwrap();
        let checked_before = binding.checked_at();
        // The store stalls the renewal's own read.
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        world.service.cache.note_read(&world.log.scid(), 0);
        let at = now() + 30;
        let mut statement = world.statement(&world.phone);
        statement.purpose = KeyPurpose::Renew;
        statement.grant = Some(result.grant_id.clone());
        statement.challenge = world
            .service
            .challenges
            .issue(&ChallengeSource::Grant(result.grant_id.clone()), at)
            .unwrap()
            .0;
        statement.issued_at = at;
        let proof = signed(statement, &world.phone);
        let service = Arc::new(world.service);
        let renewing = tokio::spawn({
            let session = session.clone();
            async move { renew(&service, &session, proof, at).await }
        });
        entered_store(&entered).await;
        let started = tokio::time::Instant::now();
        loop {
            tokio::time::advance(Duration::from_secs(2)).await;
            tokio::task::yield_now().await;
            if renewing.is_finished() {
                break;
            }
            assert!(
                started.elapsed() <= RENEW_READ_TIMEOUT,
                "the renewal reached the fallback within its own budget"
            );
        }
        let renewed = renewing.await.unwrap().unwrap();
        assert_eq!(renewed.expires_at, at + KEY_SESSION_TTL);
        assert_eq!(
            binding.checked_at(),
            checked_before,
            "the fallback renewal is no check"
        );
        release.notify_one();
        no_operator();
    }

    // A renewal that starts inside the outage grace can wait its whole read out. If the read
    // times out after the grace ended, the cached verdict is no longer allowed to renew.
    #[tokio::test(start_paused = true)]
    async fn a_cached_renewal_is_refused_when_its_read_ran_past_the_grace() {
        use tokio::sync::Notify;
        let world = world(232).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let binding = session.key_binding().unwrap();
        let checked = binding.checked_at();
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        world.service.cache.note_read(&world.log.scid(), 0);
        // Five seconds before the grace ends; the read's timeout is twenty.
        let at = checked + STORE_OUTAGE_GRACE - 5;
        let mut statement = world.statement(&world.phone);
        statement.purpose = KeyPurpose::Renew;
        statement.grant = Some(result.grant_id.clone());
        statement.challenge = world
            .service
            .challenges
            .issue(&ChallengeSource::Grant(result.grant_id.clone()), at)
            .unwrap()
            .0;
        statement.issued_at = at;
        let proof = signed(statement, &world.phone);
        let service = Arc::new(world.service);
        let renewing = tokio::spawn({
            let session = session.clone();
            async move { renew(&service, &session, proof, at).await }
        });
        entered_store(&entered).await;
        tokio::time::advance(RENEW_READ_TIMEOUT + Duration::from_secs(1)).await;
        assert_eq!(
            renewing.await.unwrap().unwrap_err(),
            KeyLoginError::StoreUnavailable,
            "the grace ended while the read ran"
        );
        assert_eq!(binding.checked_at(), checked);
        release.notify_one();
        no_operator();
    }

    // An agent-role renewal looks the agent's key up in the cache after the bound key's
    // verdict. If that lookup waits until the grace has ended, the cached renewal is refused
    // at the commit and the grant keeps its expiry.
    #[tokio::test(start_paused = true)]
    async fn a_cached_renewal_is_refused_when_the_agent_lookup_ran_past_the_grace() {
        use tokio::sync::Notify;
        let mut world = world(234).await;
        no_operator();
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        let agent_key = device_multikey(&main).unwrap();
        add_key(
            &mut world.log,
            agent_key.clone(),
            enc_key_of(&agent_key).unwrap(),
            KeyLife::Standing,
        );
        let world = world.with_store();
        accept_signed(&world.service.cache, &world.log.events).await;
        let _bound = MainBound::to(&world.log.scid());
        let result = world.login_as(&world.phone).await.unwrap();
        assert_eq!(result.role, SessionRole::App);
        let session = open(&result.token).unwrap();
        let binding = session.key_binding().unwrap();
        let checked = binding.checked_at();
        let expires = session.grant().unwrap().expires_at();

        // The store is down: the renewal falls back to the cache at once, five seconds
        // before the grace ends, and the agent's lookup then waits ten seconds.
        world.store.store_down.store(true, Ordering::SeqCst);
        world.service.cache.note_refreshed(&world.log.scid(), 0);
        let at = checked + STORE_OUTAGE_GRACE - 5;
        let mut statement = world.statement(&world.phone);
        statement.purpose = KeyPurpose::Renew;
        statement.grant = Some(result.grant_id.clone());
        statement.challenge = world
            .service
            .challenges
            .issue(&ChallengeSource::Grant(result.grant_id.clone()), at)
            .unwrap()
            .0;
        statement.issued_at = at;
        let proof = signed(statement, &world.phone);
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *crate::identity::resolver::tests::PAUSE_CACHED_KEY
            .lock()
            .unwrap() = Some((agent_key.to_string(), entered.clone(), release.clone()));
        let service = Arc::new(world.service);
        let renewing = tokio::spawn({
            let session = session.clone();
            async move { renew(&service, &session, proof, at).await }
        });
        entered_store(&entered).await;
        tokio::time::advance(Duration::from_secs(10)).await;
        release.notify_one();
        assert_eq!(
            renewing.await.unwrap().unwrap_err(),
            KeyLoginError::StoreUnavailable,
            "the grace ended while the agent's lookup waited"
        );
        assert_eq!(session.grant().unwrap().expires_at(), expires);
        assert_eq!(binding.checked_at(), checked);
        world.store.store_down.store(false, Ordering::SeqCst);
    }

    // A login that the cache admits after its post-mint read failed keeps the store's last
    // successful check as the grant's `checked_at`, not the login's time.
    #[tokio::test]
    async fn a_login_on_the_cached_verdict_keeps_the_last_successful_check() {
        let world = world(233).await;
        world.operate();
        // The admission read is recent but not now: the store answered 250 seconds ago.
        let earlier = now() - 250;
        world.service.cache.note_read(&world.log.scid(), earlier);
        assert!(LOGIN_MAX_AGE > 250);
        // The post-mint read fails: the store is down from here on.
        world.store.store_down.store(true, Ordering::SeqCst);
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        assert_eq!(
            session.key_binding().unwrap().checked_at(),
            earlier,
            "the grace runs from the last successful check"
        );
        world.store.store_down.store(false, Ordering::SeqCst);
        no_operator();
    }

    // A renewal started in the grant's last valid seconds cannot wait a read out: its
    // read's budget is capped by what the grant has left, so the cached-verdict
    // fallback answers before the session's end could cancel the call.
    #[tokio::test(start_paused = true)]
    async fn a_renewal_near_the_grants_end_answers_before_the_session_ends() {
        use tokio::sync::Notify;
        let world = world(94).await;
        world.operate();
        let result = world.login_as(&world.phone).await.unwrap();
        let session = open(&result.token).unwrap();
        let binding = session.key_binding().unwrap();
        // Ten seconds of the grant's validity — its expiry plus the token leeway —
        // remain at the renewal. The check the fallback rests on is freshened so the
        // outage grace still covers it.
        let at = result.expires_at + TOKEN_EXPIRY_LEEWAY_SECONDS - 10;
        binding.checked(binding.head_seq(), at - 30);
        let checked_before = binding.checked_at();
        // The store stalls the renewal's read.
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let mut statement = world.statement(&world.phone);
        statement.purpose = KeyPurpose::Renew;
        statement.grant = Some(result.grant_id.clone());
        statement.challenge = world
            .service
            .challenges
            .issue(&ChallengeSource::Grant(result.grant_id.clone()), at)
            .unwrap()
            .0;
        statement.issued_at = at;
        let proof = signed(statement, &world.phone);
        let service = Arc::new(world.service);
        let renewing = tokio::spawn({
            let session = session.clone();
            async move { renew(&service, &session, proof, at).await }
        });
        entered_store(&entered).await;
        let started = tokio::time::Instant::now();
        loop {
            tokio::time::advance(Duration::from_secs(2)).await;
            tokio::task::yield_now().await;
            if renewing.is_finished() {
                break;
            }
            assert!(
                started.elapsed() < Duration::from_secs(10),
                "the renewal answered before the grant's last valid second"
            );
        }
        assert!(
            started.elapsed() < Duration::from_secs(10),
            "the renewal answered inside the grant's remaining validity, took {:?}",
            started.elapsed()
        );
        let renewed = renewing.await.unwrap().unwrap();
        assert_eq!(renewed.expires_at, at + KEY_SESSION_TTL);
        assert_eq!(
            binding.checked_at(),
            checked_before,
            "the fallback renewal is no check"
        );
        release.notify_one();
        no_operator();
    }

    /// The app's token after `session` approves its request: `agent.requestCapability`,
    /// `agent.permitCapability` through the dispatch (the handler passes the approving
    /// session's key binding on), and `agent.generateJwt` redeeming the code.
    async fn app_approved_by(session: &Session) -> String {
        let auth = AuthInfo::try_from(app()).unwrap();
        let request_id = crate::agent::capabilities::request_capability(
            auth.clone(),
            AgentContext::main_agent(),
        )
        .await
        .unwrap();
        let extended = crate::agent::capabilities::AuthInfoExtended {
            request_id: request_id.clone(),
            auth,
        };
        let code = crate::api::ws_handler::build_handler_map()
            .dispatch(
                "agent.permitCapability",
                serde_json::json!({
                    "auth": serde_json::to_string(&extended).unwrap()
                }),
                Arc::new(crate::types::RequestContext::for_session(session.clone())),
            )
            .await
            .unwrap()
            .as_str()
            .unwrap()
            .to_string();
        crate::agent::capabilities::generate_capability_token(request_id, code)
            .await
            .unwrap()
            .expose()
            .to_string()
    }

    // The hole a stack review found: an app a key session approves got a token no revocation
    // reached. The grant it mints now carries the approving session's binding, delegated:
    // `revoke_key` ends it with the device.
    #[tokio::test]
    async fn an_app_a_key_session_approved_dies_with_the_key() {
        let world = world(200).await;
        world.operate();
        let login = world.login_as(&world.phone).await.unwrap();
        let session = open(&login.token).unwrap();
        let app_token = app_approved_by(&session).await;
        let app = open(&app_token).unwrap();

        // Bound to the approving key, but no key session of its own: `key_binding` (the
        // session's identity-binding accessor) and `user.renewSession` stay for key logins
        // only, and its challenges draw from the peer pool, not a grant slot.
        let binding = app.grant().unwrap().key.clone().unwrap();
        assert!(binding.delegated());
        assert_eq!(binding.key, world.phone.key());
        assert_eq!(binding.scid, world.did);
        assert!(app.key_binding().is_none());
        assert!(matches!(key_grant(&app), Err(KeyLoginError::BadRequest(_))));
        assert_eq!(
            ChallengeSource::of(&app, Some("10.0.0.9".parse().unwrap())),
            ChallengeSource::peer(Some("10.0.0.9".parse().unwrap())),
        );

        Grants::global()
            .revoke_key(&world.did, &world.phone.key())
            .unwrap();
        assert_eq!(open(&app_token).unwrap_err(), AuthError::Revoked);
        assert_eq!(open(&login.token).unwrap_err(), AuthError::Revoked);
        no_operator();
    }

    // The app's grant carries the key check the approving session holds at the redemption,
    // not the one it held at the approval: a check between the two reaches the app's grant, so
    // the outage fallback does not end it an hour after the older check.
    #[tokio::test]
    async fn a_redeemed_app_carries_the_approvers_latest_key_check() {
        let world = world(213).await;
        world.operate();
        let login = world.login_as(&world.phone).await.unwrap();
        let session = open(&login.token).unwrap();
        let approver = session.grant().unwrap().clone();
        let key = approver.key.as_ref().unwrap();
        let request = approved_pending_by(&session).await;
        let at_approval = key.checked_at();
        key.checked(key.head_seq(), at_approval + 50);

        let app = open(&redeem_approval(&request).await.unwrap()).unwrap();
        let binding = app.grant().unwrap().key.clone().unwrap();
        assert!(binding.delegated());
        assert_eq!(binding.checked_at(), at_approval + 50);
        no_operator();
    }

    // The same for "log out everywhere": `user.endAllSessions` revokes the identity's
    // grants, delegated ones with the direct ones.
    #[tokio::test]
    async fn an_app_a_key_session_approved_dies_with_the_identity() {
        let world = world(201).await;
        world.operate();
        let login = world.login_as(&world.phone).await.unwrap();
        let session = open(&login.token).unwrap();
        let app_token = app_approved_by(&session).await;
        assert!(open(&app_token).is_ok());

        let ended = end_all_sessions(&session, false, None).unwrap();
        assert_eq!(ended.ended, 2, "the login's grant and the app's");
        assert_eq!(open(&app_token).unwrap_err(), AuthError::Revoked);
        assert_eq!(open(&login.token).unwrap_err(), AuthError::Revoked);
        no_operator();
    }

    /// Approves an app's request as `session` and returns what redeems it, without redeeming.
    async fn approved_pending_by(session: &Session) -> (String, String) {
        let auth = AuthInfo::try_from(app()).unwrap();
        let request_id = crate::agent::capabilities::request_capability(
            auth.clone(),
            AgentContext::main_agent(),
        )
        .await
        .unwrap();
        let extended = crate::agent::capabilities::AuthInfoExtended {
            request_id: request_id.clone(),
            auth,
        };
        let code = crate::api::ws_handler::build_handler_map()
            .dispatch(
                "agent.permitCapability",
                serde_json::json!({
                    "auth": serde_json::to_string(&extended).unwrap()
                }),
                Arc::new(crate::types::RequestContext::for_session(session.clone())),
            )
            .await
            .unwrap()
            .as_str()
            .unwrap()
            .to_string();
        (request_id, code)
    }

    async fn redeem_approval(request: &(String, String)) -> Result<String, String> {
        crate::agent::capabilities::generate_capability_token(request.0.clone(), request.1.clone())
            .await
            .map(|t| t.expose().to_string())
    }

    // An approval that waits for its code is no grant yet, so revocations that walk the grants
    // missed it: approve, revoke, redeem minted a fresh 180-day app. Each revocation now ends
    // the approvals of the sessions it ends.
    #[tokio::test]
    async fn an_approval_waiting_for_its_code_dies_with_the_key() {
        let world = world(203).await;
        world.operate();
        let login = world.login_as(&world.phone).await.unwrap();
        let session = open(&login.token).unwrap();
        let request = approved_pending_by(&session).await;
        Grants::global()
            .revoke_key(&world.did, &world.phone.key())
            .unwrap();
        assert!(redeem_approval(&request).await.is_err());
        assert!(
            !crate::agent::capabilities::pending::PendingRequests::global().contains(&request.0)
        );
        no_operator();
    }

    // An approval and its redemption that run while a revocation selects its grants must not
    // publish a grant the revocation misses: the approval is refused or the redemption finds
    // the approver ended, or the grant is in the set the revocation ends. The seam starts them
    // after the pending approvals dropped and before the selection, and gives the redemption a
    // bounded wait to pass its approver check first.
    #[tokio::test]
    async fn a_redemption_racing_the_selection_leaves_no_grant_of_the_key() {
        let world = world(212).await;
        world.operate();
        let login = world.login_as(&world.phone).await.unwrap();
        let session = open(&login.token).unwrap();
        let approver = session.grant().unwrap().clone();
        let auth = AuthInfo::try_from(app()).unwrap();
        let request_id = crate::agent::capabilities::request_capability(
            auth.clone(),
            AgentContext::main_agent(),
        )
        .await
        .unwrap();
        let (checked_tx, checked_rx) = std::sync::mpsc::channel::<()>();
        let (go_tx, go_rx) = std::sync::mpsc::channel::<()>();
        let (handle_tx, handle_rx) = std::sync::mpsc::channel();
        *grants::BEFORE_KEY_SELECTION.lock().unwrap() = Some(Box::new(move || {
            let redeemer = std::thread::spawn(move || {
                let pending = crate::agent::capabilities::pending::PendingRequests::global();
                pending
                    .approve(
                        &request_id,
                        auth,
                        crate::secret::Secret::new("123456"),
                        now(),
                        Some(crate::agent::capabilities::pending::Approval {
                            key: approver.key.as_ref().unwrap().delegate(),
                            grant: approver.id.clone(),
                        }),
                    )
                    .unwrap();
                pending.redeem(&request_id, "123456", now(), |target, auth, approval| {
                    let approval = approval.expect("a key session approved");
                    if Grants::global().get(&approval.grant).is_none() {
                        return Err("the approving session has ended".to_string());
                    }
                    checked_tx.send(()).unwrap();
                    // Held between the check and the insert.
                    let _ = go_rx.recv_timeout(std::time::Duration::from_secs(10));
                    crate::agent::grants::mint(
                        target.clone(),
                        auth.clone(),
                        Some(request_id.clone()),
                        3600,
                        Some(approval.key.clone()),
                    )
                })
            });
            // The redemption passes its check at once when the revocation lets it; a
            // revocation that holds the pending lock keeps it out, and the bound runs out.
            let _ = checked_rx.recv_timeout(std::time::Duration::from_millis(300));
            handle_tx.send(redeemer).unwrap();
        }));
        Grants::global()
            .revoke_key(&world.did, &world.phone.key())
            .unwrap();
        let _ = go_tx.send(());
        let redeemed = handle_rx.recv().unwrap().join().unwrap();
        if let Ok((token, child)) = redeemed {
            assert!(child.is_ended(), "a grant the redemption published ends");
            assert_eq!(open(&token).unwrap_err(), AuthError::Revoked);
        }
        assert!(
            Grants::global()
                .key_bound()
                .iter()
                .all(|g| g.key.as_ref().is_none_or(|k| k.key != world.phone.key())),
            "no active grant stays bound to the revoked key"
        );
        no_operator();
    }

    #[tokio::test]
    async fn an_approval_waiting_for_its_code_dies_with_the_identity() {
        let world = world(204).await;
        world.operate();
        let login = world.login_as(&world.phone).await.unwrap();
        let session = open(&login.token).unwrap();
        let request = approved_pending_by(&session).await;
        Grants::global()
            .revoke_identity(&world.did, None, None)
            .unwrap();
        assert!(redeem_approval(&request).await.is_err());
        no_operator();
    }

    #[tokio::test]
    async fn an_approval_waiting_for_its_code_dies_with_end_all_sessions() {
        let world = world(205).await;
        world.operate();
        let login = world.login_as(&world.phone).await.unwrap();
        let session = open(&login.token).unwrap();
        let request = approved_pending_by(&session).await;
        end_all_sessions(&session, false, None).unwrap();
        assert!(redeem_approval(&request).await.is_err());
        no_operator();
    }

    // Over-reach guard: `keep_current` keeps the caller's own session, and what it approved.
    #[tokio::test]
    async fn an_approval_by_the_kept_session_still_redeems() {
        let world = world(206).await;
        world.operate();
        let login = world.login_as(&world.phone).await.unwrap();
        let session = open(&login.token).unwrap();
        let request = approved_pending_by(&session).await;
        end_all_sessions(&session, true, None).unwrap();
        let token = redeem_approval(&request).await.unwrap();
        assert!(open(&token).is_ok());
        no_operator();
    }

    // Another identity's revocation does not reach this identity's approval.
    #[tokio::test]
    async fn an_approval_of_another_identity_still_redeems() {
        let world = world(207).await;
        world.operate();
        let login = world.login_as(&world.phone).await.unwrap();
        let session = open(&login.token).unwrap();
        let request = approved_pending_by(&session).await;
        Grants::global()
            .revoke_key("did:scid:coasys:1:QmOther", &world.phone.key())
            .unwrap();
        Grants::global()
            .revoke_identity("did:scid:coasys:1:QmOther", None, None)
            .unwrap();
        assert!(open(&redeem_approval(&request).await.unwrap()).is_ok());
        no_operator();
    }

    // The operator's approval has no binding: device revocation leaves it redeemable.
    #[tokio::test]
    async fn an_operator_approval_waiting_for_its_code_survives_device_revocation() {
        let world = world(208).await;
        world.operate();
        let request = approved_pending_by(&Session::for_test(Principal::Operator)).await;
        Grants::global()
            .revoke_key(&world.did, &world.phone.key())
            .unwrap();
        Grants::global()
            .revoke_identity(&world.did, None, None)
            .unwrap();
        assert!(open(&redeem_approval(&request).await.unwrap()).is_ok());
        no_operator();
    }

    // An approval by a session that ended without the drop (a revocation racing the approval)
    // is refused at redemption, which checks the approving session still holds.
    #[tokio::test]
    async fn an_approval_by_an_ended_session_is_refused_at_redemption() {
        let world = world(209).await;
        world.operate();
        let login = world.login_as(&world.phone).await.unwrap();
        let session = open(&login.token).unwrap();
        let request = approved_pending_by(&session).await;
        Grants::global()
            .revoke(std::slice::from_ref(session.grant().unwrap()))
            .unwrap();
        assert!(redeem_approval(&request).await.is_err());
        no_operator();
    }

    // An approval by an unbound session mints an unbound grant, as before: the admin
    // credential has no key binding to pass on, and `revoke_key`/`revoke_identity` skip it.
    #[tokio::test]
    async fn an_app_the_operator_approved_keeps_no_binding() {
        let world = world(202).await;
        world.operate();
        let app_token = app_approved_by(&Session::for_test(Principal::Operator)).await;
        let app = open(&app_token).unwrap();
        assert!(app.grant().unwrap().key.is_none());

        Grants::global()
            .revoke_key(&world.did, &world.phone.key())
            .unwrap();
        Grants::global()
            .revoke_identity(&world.did, None, None)
            .unwrap();
        assert!(open(&app_token).is_ok(), "nothing bound it: it survives");
        no_operator();
    }
}
