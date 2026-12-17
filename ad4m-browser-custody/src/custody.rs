//! The browser's custody: its device key and enc key, joining an identity by an offer, the
//! identity's devices, and key-login signatures. Every call returns what a page may see: public
//! keys, the identity, device names, signed statements; a seed never leaves this module.
//!
//! The shapes are those of the phone app's `DeviceKey` plugin (`DeviceKeyPlugin` in WE's
//! `deviceKey.ts`), serialised in camelCase.

use std::cell::{Cell, RefCell};
use std::rc::Rc;

use ad4m_identity_client::record;
use ad4m_identity_client::{ClientError, Random, SoftEncKey};
use ad4m_identity_client::{
    HttpClient, HttpRequest, OsRandom, StoreEndpoint, ViaExecutor, ViaStore,
};
use ad4m_identity_core::link::{make_claim, match_code, may_keep_master, OfferString};
use ad4m_identity_core::record::{DeviceEntry, DeviceKind, HoldsMaster, RecordError};
use ad4m_identity_core::{did_of, X25519Secret};
use base64::engine::general_purpose::STANDARD;
use base64::Engine;
use ed25519_dalek::SigningKey;
use serde::{Deserialize, Serialize};
use zeroize::Zeroizing;

use crate::error::{client_error, invalid, io, Error};
use crate::ports::{Env, EnvClock, Sealer, SharedHttp, Storage};
use crate::session::{self, SessionRequest, SignedKeyStatement};
use crate::vault::NoMasterVault;

/// The storage key of the key file.
pub const FILE_KEY: &str = "device-keys";
/// The labels the seeds are sealed under.
pub const SIGN_LABEL: &str = "device-sign";
pub const ENC_LABEL: &str = "device-enc";

/// The longest a single request to the store holds an answer back (`&wait=`), as the store caps it.
const MAX_HOLD_S: u64 = 8;
/// How long `waitJoined` waits when the page names no time.
const DEFAULT_WAIT_S: u64 = 60;

/// The identity store the page is built with: its base URL and the store keys a signed head must be
/// signed by (the executor's `identity.storeKeys`), pinned by the app, never read from the store.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct StoreConfig {
    pub url: String,
    #[serde(default)]
    pub keys: Vec<String>,
}

// ─── the key file ───────────────────────────────────────────────────────────────────────

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
struct KeyFile {
    v: u8,
    sign: String,
    enc: String,
    sealed_sign: String,
    sealed_enc: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    identity: Option<Joined>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pending: Option<Pending>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
struct Joined {
    scid: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    seq: Option<u64>,
    store: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
struct Pending {
    scid: String,
    offer_id: String,
    store: String,
    match_code: String,
}

// ─── what a page sees ───────────────────────────────────────────────────────────────────

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct DevicePublic {
    pub sign: String,
    pub enc: String,
    pub did_key: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Created {
    #[serde(flatten)]
    pub keys: DevicePublic,
    pub protection: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Membership {
    pub scid: String,
    pub did: String,
    pub seq: Option<u64>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct PendingClaim {
    pub did: String,
    pub offer_id: String,
    pub store: String,
    pub match_code: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Status {
    pub keys: Option<DevicePublic>,
    pub identity: Option<Membership>,
    pub pending: Option<PendingClaim>,
    pub protection: String,
}

/// How a claim stands.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(tag = "state", rename_all = "camelCase")]
pub enum ClaimProgress {
    Waiting {
        detail: String,
    },
    Joined {
        did: String,
        scid: String,
        seq: Option<u64>,
    },
    Ended {
        reason: String,
    },
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Joining {
    pub did: String,
    pub match_code: String,
    pub progress: ClaimProgress,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct IdentityView {
    pub did: String,
    pub key_id: Option<String>,
    pub fingerprint: String,
    pub revoked: Option<u64>,
    /// A browser keeps no master key.
    pub master_index: Option<u32>,
    pub protection: String,
    pub store: String,
    pub head: Option<u64>,
    /// A browser has no biometric to keep a master key behind.
    pub biometrics: bool,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct DeviceView {
    pub key_id: String,
    pub fingerprint: String,
    pub name: String,
    pub kind: Option<String>,
    pub added_seq: u64,
    pub revoked_seq: Option<u64>,
    pub this_device: bool,
    pub holds_master: String,
    pub master_index: Option<u32>,
    pub may_keep_master: bool,
    pub bot: bool,
}

// ─── the custody ────────────────────────────────────────────────────────────────────────

/// The seeds, open for the page's life: the `Signer` of `ViaStore` signs synchronously, so a
/// sealed seed is opened once, when the custody is.
struct Unsealed {
    sign: SigningKey,
    enc: Zeroizing<[u8; 32]>,
}

struct State {
    file: Option<KeyFile>,
    /// The seeds opened, or why they did not open (the sealing key is gone, the file was changed).
    keys: Option<Result<Rc<Unsealed>, Error>>,
}

pub struct Custody {
    storage: Rc<dyn Storage>,
    sealer: Rc<dyn Sealer>,
    http: Rc<dyn HttpClient>,
    env: Rc<dyn Env>,
    store: StoreConfig,
    state: RefCell<State>,
    /// Set while `create` runs: two makes at once would make two keys.
    making: Cell<bool>,
    vault: NoMasterVault,
}

struct MakingGuard<'a>(&'a Cell<bool>);

impl Drop for MakingGuard<'_> {
    fn drop(&mut self) {
        self.0.set(false);
    }
}

fn random_seed() -> Zeroizing<[u8; 32]> {
    let mut seed = Zeroizing::new([0u8; 32]);
    OsRandom.fill(seed.as_mut());
    seed
}

fn fingerprint(sign: &str) -> String {
    let chars: Vec<char> = sign.chars().collect();
    let tail: String = chars[chars.len().saturating_sub(8)..].iter().collect();
    let (a, b) = tail.split_at(tail.len().min(4));
    format!("{a} {b}").trim().to_string()
}

fn public_of(file: &KeyFile) -> DevicePublic {
    DevicePublic {
        sign: file.sign.clone(),
        enc: file.enc.clone(),
        did_key: format!("did:key:{}", file.sign),
    }
}

fn membership_of(file: &KeyFile) -> Option<Membership> {
    file.identity.as_ref().map(|j| Membership {
        scid: j.scid.clone(),
        did: did_of(&j.scid),
        seq: j.seq,
    })
}

fn claim_url(store: &str, scid: &str, offer_id: &str) -> String {
    format!("{store}/v1/offers/{scid}/{offer_id}")
}

/// Where the claiming key `key` asks how its claim stands.
fn state_url(pending: &Pending, key: &str) -> String {
    // A multikey is base58: nothing in it needs escaping in a query.
    format!(
        "{}/state?key={key}",
        claim_url(&pending.store, &pending.scid, &pending.offer_id)
    )
}

#[derive(Deserialize)]
struct Answer {
    #[serde(default)]
    state: Option<String>,
    #[serde(default)]
    seq: Option<u64>,
    #[serde(default)]
    error: Option<String>,
}

/// What `status` and `body` (of the claim's POST or its state GET) say about the claim on an
/// offer of `scid`.
fn read_answer(scid: &str, status: u16, body: &[u8]) -> ClaimProgress {
    let answer: Option<Answer> = serde_json::from_slice(body).ok();
    if !(200..300).contains(&status) {
        // `410 {state}`: the offer ended; `404`: no such offer, or a claim by another key;
        // `403 {error}`/`409 {error}`: refused. A 5xx or an unreadable answer is worth asking again.
        if status >= 500 || answer.is_none() && status != 404 {
            return ClaimProgress::Waiting {
                detail: format!("http {status}"),
            };
        }
        let reason = answer
            .and_then(|a| a.error.or(a.state))
            .unwrap_or_else(|| "not-found".into());
        return ClaimProgress::Ended { reason };
    }
    let Some(Answer {
        state: Some(state),
        seq,
        ..
    }) = answer
    else {
        return ClaimProgress::Waiting {
            detail: "unreadable".into(),
        };
    };
    match state.as_str() {
        "open" | "claimed" => ClaimProgress::Waiting { detail: state },
        "spent" => ClaimProgress::Joined {
            did: did_of(scid),
            scid: scid.to_string(),
            seq,
        },
        _ => ClaimProgress::Ended { reason: state },
    }
}

fn parse_offer(link: &str) -> Result<OfferString, Error> {
    let offer = OfferString::parse_link(link).map_err(|e| invalid(e.to_string()))?;
    let store = offer.store.trim_end_matches('/');
    if !(store.starts_with("https://") || store.starts_with("http://")) {
        return Err(invalid("the offer's store is not an http(s) URL"));
    }
    Ok(offer)
}

fn decode_secret(s: &str) -> Result<Zeroizing<[u8; 32]>, Error> {
    let bytes = Zeroizing::new(
        bs58_decode(s).ok_or_else(|| invalid("the offer's secret is not base58btc"))?,
    );
    let secret: [u8; 32] = bytes
        .as_slice()
        .try_into()
        .map_err(|_| invalid("the offer's secret is not 32 bytes"))?;
    Ok(Zeroizing::new(secret))
}

fn bs58_decode(s: &str) -> Option<Vec<u8>> {
    bs58::decode(s).into_vec().ok()
}

impl Custody {
    /// The custody over `storage`: reads the key file when there is one and opens the seeds with
    /// `sealer`; makes nothing. A seed that does not open is not an error here (`status` still
    /// answers): the calls that need the key refuse with the reason.
    pub async fn open(
        storage: Rc<dyn Storage>,
        sealer: Rc<dyn Sealer>,
        http: Rc<dyn HttpClient>,
        env: Rc<dyn Env>,
        store: StoreConfig,
    ) -> Result<Rc<Custody>, Error> {
        let file = match storage.get(FILE_KEY).await.map_err(io)? {
            Some(bytes) => {
                Some(
                    serde_json::from_slice::<KeyFile>(&bytes).map_err(|e| Error::Damaged {
                        reason: e.to_string(),
                    })?,
                )
            }
            None => None,
        };
        let keys = match &file {
            Some(f) => Some(unseal(&*sealer, f).await.map(Rc::new)),
            None => None,
        };
        Ok(Rc::new(Custody {
            storage,
            sealer,
            http,
            env,
            store,
            state: RefCell::new(State { file, keys }),
            making: Cell::new(false),
            vault: NoMasterVault::default(),
        }))
    }

    pub fn status(&self) -> Status {
        let state = self.state.borrow();
        match &state.file {
            None => Status {
                keys: None,
                identity: None,
                pending: None,
                protection: "none".into(),
            },
            Some(f) => Status {
                keys: Some(public_of(f)),
                identity: membership_of(f),
                pending: f.pending.as_ref().map(|p| PendingClaim {
                    did: did_of(&p.scid),
                    offer_id: p.offer_id.clone(),
                    store: p.store.clone(),
                    match_code: p.match_code.clone(),
                }),
                protection: self.sealer.protection().into(),
            },
        }
    }

    /// Makes the device key and the enc key, seals both seeds and stores the key file. Refuses
    /// when the browser has keys already: a key that has been in a log is never replaced quietly.
    pub async fn create(&self) -> Result<Created, Error> {
        if self.state.borrow().file.is_some() || self.making.replace(true) {
            return Err(Error::KeysExist);
        }
        let _making = MakingGuard(&self.making);
        let sign_seed = random_seed();
        let enc_seed = random_seed();
        let sign = SigningKey::from_bytes(&sign_seed);
        let enc = X25519Secret::from(*enc_seed);
        let file = KeyFile {
            v: 1,
            sign: ad4m_hash_chain::encode_ed25519_multikey(sign.verifying_key().as_bytes()),
            enc: ad4m_identity_core::x25519_multikey_of(&enc),
            sealed_sign: STANDARD.encode(
                self.sealer
                    .seal(SIGN_LABEL, sign_seed.as_slice())
                    .await
                    .map_err(|reason| Error::Sealer { reason })?,
            ),
            sealed_enc: STANDARD.encode(
                self.sealer
                    .seal(ENC_LABEL, enc_seed.as_slice())
                    .await
                    .map_err(|reason| Error::Sealer { reason })?,
            ),
            identity: None,
            pending: None,
        };
        self.persist(&file).await?;
        let created = Created {
            keys: public_of(&file),
            protection: self.sealer.protection().into(),
        };
        let mut state = self.state.borrow_mut();
        state.file = Some(file);
        state.keys = Some(Ok(Rc::new(Unsealed {
            sign,
            enc: enc_seed,
        })));
        Ok(created)
    }

    /// Claims the offer in `link` (an offer link, or the `coasys:offer:1:` string) with this
    /// browser's keys and posts the claim to the offer's store. The claim says the browser cannot
    /// keep a master key. `hint` is the name the browser suggests for itself.
    pub async fn join(&self, link: &str, hint: Option<String>) -> Result<Joining, Error> {
        let keys = self.keys()?;
        let file = self.file()?;
        if let Some(member) = membership_of(&file) {
            return Err(Error::AlreadyJoined { did: member.did });
        }
        let offer = parse_offer(link)?;
        let s = decode_secret(&offer.s)?;
        let hint = hint.map(|h| h.trim().to_string()).filter(|h| !h.is_empty());
        let claim = make_claim(
            &offer.scid,
            &offer.offer_id,
            *s,
            &keys.sign,
            file.enc.clone(),
            false,
            hint,
        )
        .map_err(|e| invalid(e.to_string()))?;
        let store = offer.store.trim_end_matches('/').to_string();
        // No `r`: the browser scanned the holder's offer, so its id was fixed before this key.
        let code = match_code(&offer.scid, &offer.offer_id, &claim.device_key, None);
        let pending = Pending {
            scid: offer.scid.clone(),
            offer_id: offer.offer_id.clone(),
            store: store.clone(),
            match_code: code.clone(),
        };
        // Kept before the post, so a lost answer leaves a claim `waitJoined` can follow.
        let mut next = file.clone();
        next.pending = Some(pending.clone());
        self.replace_file(next).await?;
        let reply = self
            .http
            .send(HttpRequest {
                method: "POST".into(),
                url: format!("{}/claim", claim_url(&store, &offer.scid, &offer.offer_id)),
                headers: vec![("content-type".into(), "application/json".into())],
                body: serde_json::to_vec(&claim).expect("a claim serialises"),
            })
            .await
            .map_err(|e| Error::Unavailable { reason: e.0 })?;
        let progress = self
            .apply_answer(&offer.offer_id, reply.status, &reply.body)
            .await?;
        Ok(Joining {
            did: did_of(&offer.scid),
            match_code: code,
            progress,
        })
    }

    /// Asks the store how the pending claim stands, for up to `seconds` (60 by default): returns at
    /// once when the claim joined or ended.
    pub async fn wait_joined(&self, seconds: Option<u64>) -> Result<ClaimProgress, Error> {
        let sign = self.file()?.sign;
        let deadline = self.env.now_ms() + seconds.unwrap_or(DEFAULT_WAIT_S) * 1000;
        let mut last: ClaimProgress;
        loop {
            let file = self.file()?;
            let Some(pending) = file.pending.clone() else {
                // Nothing pending: joined (by this wait or another), or never claimed.
                return match membership_of(&file) {
                    Some(m) => Ok(ClaimProgress::Joined {
                        did: m.did,
                        scid: m.scid,
                        seq: m.seq,
                    }),
                    None => Err(Error::NoClaim),
                };
            };
            let started = self.env.now_ms();
            let left_s = deadline.saturating_sub(started).div_ceil(1000);
            let hold = left_s.min(MAX_HOLD_S);
            let url = format!("{}&wait={hold}", state_url(&pending, &sign));
            match self
                .http
                .send(HttpRequest {
                    method: "GET".into(),
                    url,
                    headers: Vec::new(),
                    body: Vec::new(),
                })
                .await
            {
                Ok(reply) => {
                    match self
                        .apply_answer(&pending.offer_id, reply.status, &reply.body)
                        .await
                    {
                        Ok(progress @ ClaimProgress::Waiting { .. }) => last = progress,
                        Ok(done) => return Ok(done),
                        // Cancelled, or replaced by another claim, while the request was out.
                        Err(Error::NoClaim) => continue,
                        Err(e) => return Err(e),
                    }
                }
                Err(e) => {
                    last = ClaimProgress::Waiting {
                        detail: format!("offline: {}", e.0),
                    }
                }
            }
            let now = self.env.now_ms();
            if now >= deadline {
                return Ok(last);
            }
            // A store that answers at once (an error, or one that does not hold) is not asked in
            // a loop.
            if now - started < 500 {
                self.env.sleep_ms(500).await;
            }
        }
    }

    /// Drops the pending claim. Nothing pending is no error, and a joined identity is never
    /// touched.
    pub async fn cancel_join(&self) -> Result<(), Error> {
        let file = self.file()?;
        if file.pending.is_none() {
            return Ok(());
        }
        let mut next = file;
        next.pending = None;
        self.replace_file(next).await
    }

    /// A `coasys:session` key statement for one executor, signed by the device key.
    pub fn sign_session(&self, request: &SessionRequest) -> Result<SignedKeyStatement, Error> {
        let keys = self.keys()?;
        let file = self.file()?;
        let member = membership_of(&file).ok_or(Error::NoIdentity)?;
        let now = self.env.now_ms() / 1000;
        let statement = session::statement(request, &member.did, &file.sign, now)?;
        session::sign(statement, &keys.sign)
    }

    /// The identity as the store has it now.
    pub async fn identity_status(&self) -> Result<IdentityView, Error> {
        let (_, did, exec) = self.executor()?;
        let status = exec
            .status()
            .await
            .map_err(|e| client_error(ClientError::Rpc(e)))?;
        Ok(IdentityView {
            did,
            key_id: status.key_id,
            fingerprint: fingerprint(&status.device_key),
            revoked: status.revoked,
            master_index: None,
            protection: self.sealer.protection().into(),
            store: self.store_url(),
            head: status.head.map(|h| h.seq),
            biometrics: false,
        })
    }

    /// Every device key of the identity's log, named and marked from the private record.
    pub async fn devices(&self) -> Result<Vec<DeviceView>, Error> {
        let (_, did, exec) = self.executor()?;
        let status = exec
            .status()
            .await
            .map_err(|e| client_error(ClientError::Rpc(e)))?;
        let events = exec
            .events(&did)
            .await
            .map_err(|e| client_error(ClientError::Rpc(e)))?;
        let chain = ad4m_identity_core::fold(&events).map_err(|e| Error::Refused {
            reason: format!("the identity's log does not verify: {e}"),
        })?;
        // A holder adds the key to the log first and wraps the record to it after: in between
        // the record has no key for this browser, and the devices are the log's, unnamed.
        let devices = match record::read(&exec, &self.vault, &did).await {
            Ok(Some(opened)) => opened.record.devices,
            Ok(None) | Err(ClientError::Record(RecordError::NoEntry(_))) => Default::default(),
            Err(e) => return Err(client_error(e)),
        };
        Ok(chain
            .state()
            .keys
            .values()
            .map(|key| {
                let entry: Option<&DeviceEntry> = devices.get(&key.id);
                DeviceView {
                    key_id: key.id.clone(),
                    fingerprint: fingerprint(&key.sign),
                    name: entry
                        .map(|e| e.name.clone())
                        .unwrap_or_else(|| format!("Device {}", key.id)),
                    kind: entry.map(|e| kind_name(e.kind)),
                    added_seq: key.added,
                    revoked_seq: key.revoked,
                    this_device: Some(&key.id) == status.key_id.as_ref(),
                    holds_master: match entry.map(|e| e.holds_master) {
                        Some(HoldsMaster::Yes) => "yes",
                        Some(HoldsMaster::Offered) => "offered",
                        _ => "no",
                    }
                    .to_string(),
                    master_index: entry.and_then(|e| e.master_index),
                    may_keep_master: may_keep_master(&events, &key.id),
                    bot: key.bot,
                }
            })
            .collect())
    }

    // ─── inside ─────────────────────────────────────────────────────────────────────────

    fn file(&self) -> Result<KeyFile, Error> {
        self.state.borrow().file.clone().ok_or(Error::NoKeys)
    }

    fn keys(&self) -> Result<Rc<Unsealed>, Error> {
        match &self.state.borrow().keys {
            Some(Ok(keys)) => Ok(keys.clone()),
            Some(Err(e)) => Err(e.clone()),
            None => Err(Error::NoKeys),
        }
    }

    fn store_url(&self) -> String {
        let state = self.state.borrow();
        state
            .file
            .as_ref()
            .and_then(|f| f.identity.as_ref().map(|j| j.store.clone()))
            .unwrap_or_else(|| self.store.url.clone())
            .trim_end_matches('/')
            .to_string()
    }

    /// The scid, the did and the `ViaStore` of the identity this browser is in: the one place a
    /// `ViaStore` is made.
    fn executor(&self) -> Result<(String, String, ViaExecutor<ViaStore>), Error> {
        let keys = self.keys()?;
        let file = self.file()?;
        let member = membership_of(&file).ok_or(Error::NoIdentity)?;
        let store = ViaStore::new(
            Box::new(SharedHttp(self.http.clone())),
            Box::new(keys.sign.clone()),
            Box::new(SoftEncKey::new(X25519Secret::from(*keys.enc))),
            Box::new(EnvClock(self.env.clone())),
            Box::new(OsRandom),
            StoreEndpoint {
                url: self.store_url(),
                keys: self.store.keys.clone(),
            },
            Some(member.scid.clone()),
        )
        .with_can_keep_master(false);
        Ok((member.scid, member.did, ViaExecutor::new(store)))
    }

    async fn persist(&self, file: &KeyFile) -> Result<(), Error> {
        let bytes = serde_json::to_vec(file).expect("the key file serialises");
        self.storage.put(FILE_KEY, bytes).await.map_err(io)
    }

    /// Stores `next`, and keeps it as the state when the store took it.
    async fn replace_file(&self, next: KeyFile) -> Result<(), Error> {
        self.persist(&next).await?;
        self.state.borrow_mut().file = Some(next);
        Ok(())
    }

    /// What the store answered about the claim on offer `offer_id`. A `spent` state (the holder
    /// confirmed, and the log lists this browser) records the identity; a refusal or an offer that
    /// ended drops the pending claim. An answer for a claim since cancelled or replaced is
    /// `NoClaim`, and the key file is not touched.
    async fn apply_answer(
        &self,
        offer_id: &str,
        status: u16,
        body: &[u8],
    ) -> Result<ClaimProgress, Error> {
        let file = self.file()?;
        let pending = file
            .pending
            .clone()
            .filter(|p| p.offer_id == offer_id)
            .ok_or(Error::NoClaim)?;
        let progress = read_answer(&pending.scid, status, body);
        let mut next = file;
        match &progress {
            ClaimProgress::Waiting { .. } => return Ok(progress),
            ClaimProgress::Joined { scid, seq, .. } => {
                next.identity = Some(Joined {
                    scid: scid.clone(),
                    seq: *seq,
                    store: pending.store.clone(),
                });
                next.pending = None;
            }
            ClaimProgress::Ended { .. } => next.pending = None,
        }
        self.replace_file(next).await?;
        Ok(progress)
    }
}

fn kind_name(kind: DeviceKind) -> String {
    serde_json::to_value(kind)
        .ok()
        .and_then(|v| v.as_str().map(String::from))
        .unwrap_or_default()
}

/// The seeds of `file`, opened by `sealer` and checked against the public keys on record.
async fn unseal(sealer: &dyn Sealer, file: &KeyFile) -> Result<Unsealed, Error> {
    let open = |label: &'static str, sealed: &str| {
        let sealed = STANDARD.decode(sealed).map_err(|e| Error::Damaged {
            reason: format!("a sealed seed is not base64: {e}"),
        });
        async move {
            let sealed = sealed?;
            let plain = Zeroizing::new(
                sealer
                    .open(label, &sealed)
                    .await
                    .map_err(|reason| Error::Sealer { reason })?,
            );
            let seed: [u8; 32] = plain.as_slice().try_into().map_err(|_| Error::Damaged {
                reason: "a sealed seed is not 32 bytes".into(),
            })?;
            Ok::<_, Error>(Zeroizing::new(seed))
        }
    };
    let sign_seed = open(SIGN_LABEL, &file.sealed_sign).await?;
    let enc_seed = open(ENC_LABEL, &file.sealed_enc).await?;
    let sign = SigningKey::from_bytes(&sign_seed);
    let on_record = ad4m_hash_chain::encode_ed25519_multikey(sign.verifying_key().as_bytes())
        == file.sign
        && ad4m_identity_core::x25519_multikey_of(&X25519Secret::from(*enc_seed)) == file.enc;
    if !on_record {
        return Err(Error::Mismatch);
    }
    Ok(Unsealed {
        sign,
        enc: enc_seed,
    })
}
