//! wasm-bindgen exports of the `KelChain` TypeScript surface:
//!
//! ```ts
//! class KelChain { static fold(events: object[]): KelHandle;                  // throws ChainErrorCode
//!                  static import(handle: KelHandle, events: object[]): ImportOutcome; }
//! class KelHandle { id(): string; head(): Head; hashes(): string[]; hashAt(seq: number): string | undefined;
//!                   state(): KeyState;
//!                   didDocument(version?: number, alsoKnownAs?: string[]):
//!                     { didDocument: DidDocument, didDocumentMetadata: DocumentMetadata }; }
//! ed25519Multikey(raw: Uint8Array): string;
//! ```
//!
//! The master key holder's side (`crate::holder`; the coasys.id site keeps the current derived
//! master key sealed and passes it in for each step, never the words' entropy; the steps do no
//! I/O):
//!
//! ```ts
//! type Master = { index: number, secret: Uint8Array };             // secret: 32 bytes
//! newMaster(): { entropy: Uint8Array, publicKeyMultibase: string }; // entropy: 16 bytes
//! masterWords(entropy: Uint8Array): string[];                      // the 12 words
//! masterEntropyFromWords(words: string[]): Uint8Array;
//! createLog(entropy: Uint8Array):
//!   { scid: string, did: string, events: object[], master: Master };
//! currentMaster(entropy: Uint8Array, events: object[]): Master;    // a restore from the words
//! openNodeOffer(master: Master, events: object[], storeUrl: string, nowSeconds: number):
//!   { signedOffer: object, offerString: string };
//! signStoreRequest(master, events: object[], store: string, method: string, path: string,
//!                  body: Uint8Array, nowSeconds: number): string;  // the X-Coasys-Request value
//! checkClaim(signedOffer: object, claimView: object):
//!   { matchCode: string, deviceKey: string, encKey: string, canKeepMaster: boolean, hint?: string };
//! signAdd(master, events: object[], signedOffer: object, claimView: object): object;  // the `add` event
//! openBotOffer(master, events: object[], storeUrl: string, nowSeconds: number):
//!   { signedOffer: object, offerString: string, offerLink: string };   // the link is for the bot
//! checkBotClaim(signedOffer, claimView): as checkClaim;            // for a bot's offer only
//! signBotAdd(master, events: object[], signedOffer: object, claimView: object): object;
//! signWebLogin(master, statement: object): { statement: object, sig: string };
//! ```
//!
//! "Link this browser" and "link this app", on the page that holds the master key
//! (`crate::device_link`):
//!
//! ```ts
//! deviceStringKind(device: string): "sign-in" | "device";       // a browser's code, or an app's
//! class DeviceLink {
//!   static open(master, events: object[], device: string, storeUrl: string, store: string,
//!               nowSeconds: number, expects: "sign-in" | "device"): DeviceLink;
//!   requests(): { signedOffer: object, inboxPath: string, inboxBody: string, inboxHeader: string };
//!   readonly offerId: string; readonly expires: number;
//!   checkClaim(claimView: object, nowSeconds: number):
//!     { deviceKey: string, encKey: string, canKeepMaster: boolean, hint?: string };
//!   approve(master, events: object[], claimView: object, typedCode: string, nowSeconds: number): object;
//! }
//! signRevoke(master, events: object[], keyIds: string[]): object;   // the `revoke` event
//! ```
//!
//! The linked browser's side (`crate::device`; none of it signs, the signature comes back in):
//!
//! ```ts
//! class EncKey { static generate(): EncKey; static fromSecret(secret: Uint8Array): EncKey;
//!                secret(): Uint8Array; multikey(): string; }   // X25519 only, never the signing key
//! KelHandle.deviceKeyId(signMultikey: string): string | undefined;  // listed and valid at the head
//! x25519Multikey(raw: Uint8Array): string;  proofValue(signature: Uint8Array): string;
//! newR(): string;
//! class CodeChain { constructor(); readonly commit: string; revealFor(offerId): string | undefined; }  // one per device string
//! deviceString(sign, enc, r, commit, exp, hint: string | undefined, store): string;
//! deviceLink(deviceString: string): string;   // what the QR code holds
//! preInboxAddress(sign, r): string;
//! preInboxBytes(auth): Uint8Array;  preInboxHeader(auth, sig): string;
//! openMessage(enc: EncKey, address, r, sealed): InboxPayload;
//! ticketScid(payload): string | undefined;
//! checkMessage(payload, me: string, chain: KelHandle, now: number): Accept;
//! claimBytes(ticket, deviceKey, encKey, canKeepMaster): Uint8Array;
//! claim(ticket, deviceKey, encKey, canKeepMaster, hint: string | undefined, coSig, reveal): Claim;
//! matchCode(scid, offerId, deviceKey, r, reveal): string;
//! bodyHash(body: Uint8Array): string;
//! requestBytes(req): Uint8Array;  requestHeader(req, sig): string;
//! openRecord(sealed, receipt, chain: KelHandle, stores: string[], seen: Seen | undefined, keyId, enc: EncKey): { record: PrivateRecord, seen: Seen };
//! pickerDevices(record, chain: KelHandle): { keyId, name, kind, address }[];
//! statementBytes(statement): Uint8Array;  signedStatement(statement, sig): { statement, sig }; // client.kind "web" only
//! ```
//!
//! The private record on the site, and the page's own device key: [`site`].
//!
//! A signing step throws `NotMaster` unless `master` is the log's current master key at the head.
//!
//! Errors are thrown as a `ChainErrorCode` object. A KEL refusal is
//! `{ code: "policy", reason: <FoldError name>, detail: <message> }`. `didDocument` throws
//! `{ code: "document", reason: "VersionPastHead", detail }` for a version past the head and
//! `{ code: "malformed", reason }` for a version that is not a seq. A holder step throws
//! `{ code, reason, detail }` ([`crate::holder::Failure`]).

use serde_json::{json, Value};
use wasm_bindgen::prelude::*;
use zeroize::Zeroizing;

use crate::device::{self, EncKey as Enc};
use crate::device_link;
use crate::holder::{self, Failure, MasterKey};
use crate::inbox::Accept;
use crate::link::ShownBy;
use crate::record::Seen;
use crate::{error_code, KelChain as Chain};

pub mod site;

fn to_js(value: &Value) -> Result<JsValue, JsValue> {
    js_sys::JSON::parse(&value.to_string())
}

fn thrown(code: Value) -> JsValue {
    to_js(&code).unwrap_or_else(|_| JsValue::from_str(&code.to_string()))
}

fn malformed(reason: &str) -> JsValue {
    thrown(json!({"code": "malformed", "reason": reason}))
}

fn events_of(events: &JsValue) -> Result<Vec<Value>, JsValue> {
    let text = js_sys::JSON::stringify(events)
        .ok()
        .and_then(|s| s.as_string())
        .ok_or_else(|| malformed("events are not JSON"))?;
    match serde_json::from_str(&text).map_err(|e| malformed(&e.to_string()))? {
        Value::Array(items) => Ok(items),
        _ => Err(malformed("events must be an array")),
    }
}

fn json_of(value: &impl serde::Serialize) -> Result<JsValue, JsValue> {
    let value = serde_json::to_value(value).map_err(|e| malformed(&e.to_string()))?;
    to_js(&value)
}

/// A JS number as a seq: a non-negative safe integer.
fn seq_of(n: f64) -> Option<u64> {
    (n >= 0.0 && n.fract() == 0.0 && n <= ad4m_hash_chain::MAX_SAFE_INTEGER as f64)
        .then_some(n as u64)
}

/// What `didDocument` returns.
#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct Resolved<'a> {
    did_document: &'a crate::DidDocument,
    did_document_metadata: &'a crate::DocumentMetadata,
}

/// One folded log, held in WASM memory.
#[wasm_bindgen]
pub struct KelHandle {
    chain: Chain,
}

#[wasm_bindgen]
impl KelHandle {
    /// The SCID.
    pub fn id(&self) -> String {
        self.chain.id().clone()
    }

    /// `{ seq, hash }` of the last event.
    pub fn head(&self) -> Result<JsValue, JsValue> {
        json_of(&self.chain.head())
    }

    /// The hash at every seq from 0 to the head.
    pub fn hashes(&self) -> Vec<String> {
        self.chain.hashes().to_vec()
    }

    /// The hash at `seq`, if the log holds it.
    #[wasm_bindgen(js_name = hashAt)]
    pub fn hash_at(&self, seq: f64) -> Option<String> {
        self.chain.hash_at(seq_of(seq)?).cloned()
    }

    /// The key id of the device key `sign` (a multikey) when the log lists it and has not
    /// revoked it by the head; else `undefined`. A browser trusts its own key only through this.
    #[wasm_bindgen(js_name = deviceKeyId)]
    pub fn device_key_id(&self, sign: &str) -> Option<String> {
        let state = self.chain.state();
        let id = state.device_key_id_of(&sign.to_string())?;
        state
            .key_valid_at(id, self.chain.head().seq)
            .then(|| id.clone())
    }

    /// The replayed `KeyState` as JSON.
    pub fn state(&self) -> Result<JsValue, JsValue> {
        json_of(self.chain.state())
    }

    /// The DID document at `version` (the head when absent) with its metadata:
    /// `{ didDocument, didDocumentMetadata }`.
    #[wasm_bindgen(js_name = didDocument)]
    pub fn did_document(
        &self,
        version: Option<f64>,
        also_known_as: Option<Vec<String>>,
    ) -> Result<JsValue, JsValue> {
        let version = match version {
            None => None,
            Some(v) => Some(seq_of(v).ok_or_else(|| malformed("version must be a seq"))?),
        };
        let (document, metadata) =
            crate::did_document(&self.chain, version, &also_known_as.unwrap_or_default()).map_err(
                |e| {
                    thrown(json!({"code": "document", "reason": e.name(), "detail": e.to_string()}))
                },
            )?;
        // Through text, not `Value`, so the object keeps the document's member order.
        let text = serde_json::to_string(&Resolved {
            did_document: &document,
            did_document_metadata: &metadata,
        })
        .map_err(|e| malformed(&e.to_string()))?;
        js_sys::JSON::parse(&text)
    }
}

/// The `KelChain` namespace of the TypeScript surface.
#[wasm_bindgen(js_name = KelChain)]
pub struct KelChainJs {}

#[wasm_bindgen(js_class = KelChain)]
impl KelChainJs {
    /// Replays `events` (JSON objects) into a log.
    pub fn fold(events: JsValue) -> Result<KelHandle, JsValue> {
        let events = events_of(&events)?;
        crate::fold_json(&events)
            .map(|chain| KelHandle { chain })
            .map_err(|e| thrown(error_code(&e)))
    }

    /// Imports `events` into `handle`: `{ kind: "appended", head, count }`, `already-have`,
    /// `gap` or `fork`. The handle changes only when the outcome is `appended`.
    pub fn import(handle: &mut KelHandle, events: JsValue) -> Result<JsValue, JsValue> {
        let events = events_of(&events)?;
        let outcome =
            crate::import_json(&mut handle.chain, &events).map_err(|e| thrown(error_code(&e)))?;
        json_of(&outcome)
    }
}

/// Format 2 (feature `format-2`): the recovery checks of a log, with the guardians' logs given
/// by the caller as `{ [did]: events[] }`. The caller names the guardian logs it trusts; each is
/// folded here (`fold`, which refuses a log that holds a `recover`).
///
/// ```ts
/// KelChain.foldWith(events: object[], guardianLogs: GuardianLogs): KelHandle;
/// KelChain.importWith(handle: KelHandle, events: object[], guardianLogs: GuardianLogs): ImportOutcome;
/// KelHandle.verifyRecover(guardianLogs: GuardianLogs): void;      // throws ChainErrorCode
/// policyHash(policy: GuardianPolicy): string;
/// approvalBytes(statement: RecoverStatement): Uint8Array;           // what a guardian's key signs
/// ```
///
/// A `RecoverStatement` is `{ scid, prev, newMaster, next, guardian, guardianHead: { seq, hash } }`:
/// each guardian signs the statement with its own DID and the head of its own log. An `Approval`
/// is `{ guardian, keyId, head: { seq, hash }, sig }`. `ChainErrorCode` of a head that the
/// guardian's log does not hold is `GuardianHeadNotInLog`.
#[cfg(feature = "format-2")]
mod recovery_exports {
    use super::*;
    use crate::{ChainLookup, GuardianPolicy, RecoverStatement};
    use std::collections::BTreeMap;

    fn guardian_logs(logs: &JsValue) -> Result<BTreeMap<String, Chain>, JsValue> {
        let Value::Object(map) = value_of(logs)? else {
            return Err(malformed("guardian logs must be an object of event arrays"));
        };
        let mut chains = BTreeMap::new();
        for (did, events) in map {
            let Value::Array(events) = events else {
                return Err(malformed("a guardian log must be an array of events"));
            };
            let chain = crate::fold_json(&events).map_err(|e| thrown(error_code(&e)))?;
            chains.insert(did, chain);
        }
        Ok(chains)
    }

    #[wasm_bindgen(js_class = KelChain)]
    impl KelChainJs {
        /// [`crate::fold_json_with`] over the guardians' logs.
        #[wasm_bindgen(js_name = foldWith)]
        pub fn fold_with(events: JsValue, guardians: JsValue) -> Result<KelHandle, JsValue> {
            let events = events_of(&events)?;
            let logs = guardian_logs(&guardians)?;
            crate::fold_json_with(&events, &ChainLookup::new(&logs))
                .map(|chain| KelHandle { chain })
                .map_err(|e| thrown(error_code(&e)))
        }

        /// [`crate::import_json_with`] over the guardians' logs.
        #[wasm_bindgen(js_name = importWith)]
        pub fn import_with(
            handle: &mut KelHandle,
            events: JsValue,
            guardians: JsValue,
        ) -> Result<JsValue, JsValue> {
            let events = events_of(&events)?;
            let logs = guardian_logs(&guardians)?;
            let outcome =
                crate::import_json_with(&mut handle.chain, &events, &ChainLookup::new(&logs))
                    .map_err(|e| thrown(error_code(&e)))?;
            json_of(&outcome)
        }
    }

    #[wasm_bindgen]
    impl KelHandle {
        /// [`crate::verify_recover`] over the guardians' logs.
        #[wasm_bindgen(js_name = verifyRecover)]
        pub fn verify_recover(&self, guardians: JsValue) -> Result<(), JsValue> {
            let logs = guardian_logs(&guardians)?;
            crate::verify_recover(&self.chain, &ChainLookup::new(&logs))
                .map_err(|e| thrown(error_code(&crate::ChainError::Policy(e))))
        }
    }

    /// The hash a `guard` carries for `policy`.
    #[wasm_bindgen(js_name = policyHash)]
    pub fn policy_hash(policy: JsValue) -> Result<String, JsValue> {
        let policy: GuardianPolicy = typed(&policy)?;
        crate::policy_hash(&policy).map_err(|e| malformed(&e.to_string()))
    }

    /// The bytes a guardian's device key signs to approve a `recover`.
    #[wasm_bindgen(js_name = approvalBytes)]
    pub fn approval_bytes(statement: JsValue) -> Result<Vec<u8>, JsValue> {
        let statement: RecoverStatement = typed(&statement)?;
        crate::approval_bytes(&statement).map_err(|e| malformed(&e.to_string()))
    }
}

#[cfg(feature = "format-2")]
pub use recovery_exports::{approval_bytes, policy_hash};

fn failed(f: Failure) -> JsValue {
    thrown(json!({"code": f.code, "reason": f.reason, "detail": f.detail}))
}

fn value_of(v: &JsValue) -> Result<Value, JsValue> {
    let text = js_sys::JSON::stringify(v)
        .ok()
        .and_then(|s| s.as_string())
        .ok_or_else(|| malformed("not JSON"))?;
    serde_json::from_str(&text).map_err(|e| malformed(&e.to_string()))
}

fn typed<T: serde::de::DeserializeOwned>(v: &JsValue) -> Result<T, JsValue> {
    serde_json::from_value(value_of(v)?).map_err(|e| malformed(&e.to_string()))
}

fn secret_of(bytes: &[u8]) -> Result<[u8; 32], JsValue> {
    bytes.try_into().map_err(|_| malformed("a key is 32 bytes"))
}

/// `z` + base58btc of the Ed25519 public key `raw` (32 bytes) with its multicodec prefix.
#[wasm_bindgen(js_name = ed25519Multikey)]
pub fn ed25519_multikey(raw: &[u8]) -> Result<String, JsValue> {
    Ok(ad4m_hash_chain::encode_ed25519_multikey(&secret_of(raw)?))
}

/// A new master key from the platform's randomness: `{ entropy, publicKeyMultibase }`. `entropy`
/// is the 16 bytes of the 12 words' entropy ([`masterWords`] spells it); the public key is master
/// key 0.
#[wasm_bindgen(js_name = newMaster)]
pub fn new_master() -> Result<JsValue, JsValue> {
    let (entropy, key) = holder::new_master(&mut rand_core::OsRng).map_err(failed)?;
    let out = js_sys::Object::new();
    let bytes = js_sys::Uint8Array::from(&entropy[..]);
    js_sys::Reflect::set(&out, &"entropy".into(), &bytes)?;
    js_sys::Reflect::set(&out, &"publicKeyMultibase".into(), &key.into())?;
    Ok(out.into())
}

/// `{ index, secret }` of a derived master key.
fn master_to_js(master: &MasterKey) -> Result<JsValue, JsValue> {
    let out = js_sys::Object::new();
    js_sys::Reflect::set(
        &out,
        &"index".into(),
        &JsValue::from_f64(master.index as f64),
    )?;
    let secret = js_sys::Uint8Array::from(&master.secret[..]);
    js_sys::Reflect::set(&out, &"secret".into(), &secret)?;
    Ok(out.into())
}

/// The derived master key `{ index, secret }` a JS caller passes in.
fn master_of(master: &JsValue) -> Result<MasterKey, JsValue> {
    let index = js_sys::Reflect::get(master, &"index".into())?
        .as_f64()
        .filter(|n| n.fract() == 0.0 && *n >= 0.0 && *n <= u32::MAX as f64)
        .ok_or_else(|| malformed("a master key has an index"))? as u32;
    let secret = js_sys::Reflect::get(master, &"secret".into())?;
    if !secret.is_instance_of::<js_sys::Uint8Array>() {
        return Err(malformed("a master key's secret is a Uint8Array"));
    }
    let bytes = Zeroizing::new(js_sys::Uint8Array::from(secret).to_vec());
    MasterKey::from_parts(index, &bytes).map_err(failed)
}

/// The 12 words of `entropy`.
#[wasm_bindgen(js_name = masterWords)]
pub fn master_words(entropy: &[u8]) -> Result<Vec<String>, JsValue> {
    holder::words_of(entropy).map_err(failed)
}

/// The entropy of 12 `words`; throws for an unknown word, a wrong count or a failed checksum.
#[wasm_bindgen(js_name = masterEntropyFromWords)]
pub fn master_entropy_from_words(words: Vec<String>) -> Result<Vec<u8>, JsValue> {
    Ok(holder::entropy_from_words(&words).map_err(failed)?.to_vec())
}

/// Event #0 of a new identity for `entropy`, with no devices: `{ scid, did, events, master }`;
/// `master` is master key 0, the one the holder keeps. An event carries no time, so the call
/// reads no clock and takes no `now`.
#[wasm_bindgen(js_name = createLog)]
pub fn create_log(entropy: &[u8]) -> Result<JsValue, JsValue> {
    let created = holder::create_log(entropy).map_err(failed)?;
    let out =
        json_of(&json!({ "scid": created.scid, "did": created.did, "events": created.events }))?;
    js_sys::Reflect::set(&out, &"master".into(), &master_to_js(&created.master)?)?;
    Ok(out)
}

/// The master key of the words' `entropy` that is the current master key of the log `events`
/// (a restore from the words): `{ index, secret }`; throws `NotMaster` when the words hold none.
#[wasm_bindgen(js_name = currentMaster)]
pub fn current_master(entropy: &[u8], events: JsValue) -> Result<JsValue, JsValue> {
    master_to_js(&holder::current_master(entropy, &events_of(&events)?).map_err(failed)?)
}

/// Opens an offer of kind `node` for a host, signed by the master key at the head of `events`:
/// `{ signedOffer, offerString }`. The site `POST`s `signedOffer` to the store and gives
/// `offerString` to the host's `host.join`.
#[wasm_bindgen(js_name = openNodeOffer)]
pub fn open_node_offer(
    master: JsValue,
    events: JsValue,
    store_url: &str,
    now_seconds: f64,
) -> Result<JsValue, JsValue> {
    let now = seq_of(now_seconds).ok_or_else(|| malformed("now must be a safe integer"))?;
    let opened = holder::open_offer(
        &master_of(&master)?,
        &events_of(&events)?,
        store_url,
        now,
        &mut rand_core::OsRng,
    )
    .map_err(failed)?;
    json_of(&json!({ "signedOffer": opened.signed_offer, "offerString": opened.offer_string }))
}

/// Opens an offer of kind `bot`, signed by the master key at the head of `events`:
/// `{ signedOffer, offerString, offerLink }`. The page `POST`s `signedOffer` to the store and the
/// person gives `offerLink` to the bot. String and link carry the secret: never log them.
#[wasm_bindgen(js_name = openBotOffer)]
pub fn open_bot_offer(
    master: JsValue,
    events: JsValue,
    store_url: &str,
    now_seconds: f64,
) -> Result<JsValue, JsValue> {
    let now = seq_of(now_seconds).ok_or_else(|| malformed("now must be a safe integer"))?;
    let opened = holder::open_bot_offer(
        &master_of(&master)?,
        &events_of(&events)?,
        store_url,
        now,
        &mut rand_core::OsRng,
    )
    .map_err(failed)?;
    json_of(&json!({
        "signedOffer": opened.signed_offer,
        "offerString": opened.offer_string,
        "offerLink": opened.offer_link,
    }))
}

/// The `X-Coasys-Request` header value of a store request, signed by the master key at the head
/// of `events`. `store` is the `did:key` of the store; `body` is empty for a read.
#[wasm_bindgen(js_name = signStoreRequest)]
pub fn sign_store_request(
    master: JsValue,
    events: JsValue,
    store: &str,
    method: &str,
    path: &str,
    body: &[u8],
    now_seconds: f64,
) -> Result<String, JsValue> {
    let now = seq_of(now_seconds).ok_or_else(|| malformed("now must be a safe integer"))?;
    holder::sign_store_request(
        &master_of(&master)?,
        &events_of(&events)?,
        store,
        method,
        path,
        body,
        now,
        &mut rand_core::OsRng,
    )
    .map_err(failed)
}

/// Checks the claim the store listed (`claimView`) against `signedOffer`; throws when the
/// device's co-signature does not cover it. `{ matchCode, deviceKey, encKey, canKeepMaster, hint? }`.
#[wasm_bindgen(js_name = checkClaim)]
pub fn check_claim(signed_offer: JsValue, claim_view: JsValue) -> Result<JsValue, JsValue> {
    checked_js(holder::check_claim(&typed(&signed_offer)?, &typed(&claim_view)?).map_err(failed)?)
}

/// `checkClaim` for the claim of a bot offer; throws `NotABotOffer` for any other.
#[wasm_bindgen(js_name = checkBotClaim)]
pub fn check_bot_claim(signed_offer: JsValue, claim_view: JsValue) -> Result<JsValue, JsValue> {
    checked_js(
        holder::check_bot_claim(&typed(&signed_offer)?, &typed(&claim_view)?).map_err(failed)?,
    )
}

fn checked_js(checked: holder::Checked) -> Result<JsValue, JsValue> {
    let mut out = json!({
        "matchCode": checked.match_code,
        "deviceKey": checked.device_key,
        "encKey": checked.enc_key,
        "canKeepMaster": checked.can_keep_master,
    });
    if let Some(hint) = checked.hint {
        out["hint"] = json!(hint);
    }
    to_js(&out)
}

/// The `add` event that spends the claim, signed by the master key at the head of `events`.
#[wasm_bindgen(js_name = signAdd)]
pub fn sign_add(
    master: JsValue,
    events: JsValue,
    signed_offer: JsValue,
    claim_view: JsValue,
) -> Result<JsValue, JsValue> {
    let event = holder::sign_add(
        &master_of(&master)?,
        &events_of(&events)?,
        &typed(&signed_offer)?,
        &typed(&claim_view)?,
    )
    .map_err(failed)?;
    json_of(&event)
}

/// `signAdd` for a bot offer: the key joins the log with the bot mark. Throws `NotABotOffer` for
/// any other offer.
#[wasm_bindgen(js_name = signBotAdd)]
pub fn sign_bot_add(
    master: JsValue,
    events: JsValue,
    signed_offer: JsValue,
    claim_view: JsValue,
) -> Result<JsValue, JsValue> {
    let event = holder::sign_bot_add(
        &master_of(&master)?,
        &events_of(&events)?,
        &typed(&signed_offer)?,
        &typed(&claim_view)?,
    )
    .map_err(failed)?;
    json_of(&event)
}

/// `{ statement, sig }`, the `SignedKeyStatement` of a web login or renewal that the master key
/// signs; throws for a native statement or a key other than `master`'s.
#[wasm_bindgen(js_name = signWebLogin)]
pub fn sign_web_login(master: JsValue, statement: JsValue) -> Result<JsValue, JsValue> {
    to_js(&holder::sign_web_login(&master_of(&master)?, &value_of(&statement)?).map_err(failed)?)
}

/// The `revoke` event of the device keys `key_ids`, signed by the master key at the head of `events`; throws for a
/// key the log does not list or has revoked. The site publishes it.
#[wasm_bindgen(js_name = signRevoke)]
pub fn sign_revoke(
    master: JsValue,
    events: JsValue,
    key_ids: Vec<String>,
) -> Result<JsValue, JsValue> {
    json_of(
        &device_link::sign_revoke(&master_of(&master)?, &events_of(&events)?, &key_ids)
            .map_err(failed)?,
    )
}

/// A page's word for [`ShownBy`], the name serde already gives it (`"sign-in"`, `"device"`). Any
/// other word is malformed.
fn shown_by_of(name: &str) -> Result<ShownBy, JsValue> {
    serde_json::from_value(Value::String(name.to_string()))
        .map_err(|_| malformed("expects is \"sign-in\" or \"device\""))
}

/// The serde name of `kind` (`"sign-in"` or `"device"`).
fn shown_by_name(kind: ShownBy) -> Result<String, JsValue> {
    let value = serde_json::to_value(kind).map_err(|e| malformed(&e.to_string()))?;
    value
        .as_str()
        .map(str::to_string)
        .ok_or_else(|| malformed("the kind has no name"))
}

/// What shows the scanned `device` (a device string or link), by its own word: `"sign-in"` for a
/// browser, `"device"` for an app. It opens and sends nothing.
#[wasm_bindgen(js_name = deviceStringKind)]
pub fn device_string_kind(device: &str) -> Result<String, JsValue> {
    shown_by_name(device_link::shown_by(device).map_err(failed)?)
}

/// One "link this browser" or "link this app" on the page that holds the master key ([`crate::device_link`]). Kept
/// in memory only; `approve` ends it, right or wrong.
#[wasm_bindgen(js_name = DeviceLink)]
pub struct DeviceLinkJs {
    link: device_link::DeviceLink,
    requests: device_link::Requests,
}

#[wasm_bindgen(js_class = DeviceLink)]
impl DeviceLinkJs {
    /// The person scanned `device` (a device string or link): opens an offer bound to it.
    /// `store` is the `did:key` of the store at `store_url`. `expects` is what the person was asked
    /// about (`deviceStringKind`): a code of the other kind throws `NotASignIn` or `NotAnApp`.
    /// Nothing here sends the master key.
    #[allow(clippy::too_many_arguments)]
    pub fn open(
        master: JsValue,
        events: JsValue,
        device: &str,
        store_url: &str,
        store: &str,
        now_seconds: f64,
        expects: &str,
    ) -> Result<DeviceLinkJs, JsValue> {
        let now = seq_of(now_seconds).ok_or_else(|| malformed("now must be a safe integer"))?;
        let expects = shown_by_of(expects)?;
        let (link, requests) = device_link::DeviceLink::open(
            &master_of(&master)?,
            &events_of(&events)?,
            device,
            store_url,
            store,
            expects,
            now,
            &mut rand_core::OsRng,
        )
        .map_err(failed)?;
        Ok(DeviceLinkJs { link, requests })
    }

    /// What to send, in this order: `signedOffer` as `POST /v1/offers/{scid}`, then `inboxBody`
    /// (these exact bytes) as `PUT inboxPath` with the header `X-Coasys-Request: inboxHeader`.
    pub fn requests(&self) -> Result<JsValue, JsValue> {
        to_js(&json!({
            "signedOffer": self.requests.signed_offer,
            "inboxPath": self.requests.inbox_path,
            "inboxBody": self.requests.inbox_body,
            "inboxHeader": self.requests.inbox_header,
        }))
    }

    /// The offer id: this link's entry in the store's offer list, and what to cancel.
    #[wasm_bindgen(getter, js_name = offerId)]
    pub fn offer_id(&self) -> String {
        self.link.offer_id().to_string()
    }

    /// Unix seconds: from then on the link takes no answer.
    #[wasm_bindgen(getter)]
    pub fn expires(&self) -> f64 {
        self.link.expires() as f64
    }

    /// Checks the claim the store lists: `{ deviceKey, encKey, canKeepMaster, hint? }`. It never
    /// answers the match code: the person reads that off the other screen.
    #[wasm_bindgen(js_name = checkClaim)]
    pub fn check_claim(&self, claim_view: JsValue, now_seconds: f64) -> Result<JsValue, JsValue> {
        let now = seq_of(now_seconds).ok_or_else(|| malformed("now must be a safe integer"))?;
        let claimant = self
            .link
            .check_claim(&typed(&claim_view)?, now)
            .map_err(failed)?;
        let mut out = json!({
            "deviceKey": claimant.device_key,
            "encKey": claimant.enc_key,
            "canKeepMaster": claimant.can_keep_master,
        });
        if let Some(hint) = claimant.hint {
            out["hint"] = json!(hint);
        }
        to_js(&out)
    }

    /// The `add` event, when `typed_code` is the code the other screen shows. One call per link:
    /// a wrong code throws `WrongCode` and every later call throws `Ended`.
    pub fn approve(
        &mut self,
        master: JsValue,
        events: JsValue,
        claim_view: JsValue,
        typed_code: &str,
        now_seconds: f64,
    ) -> Result<JsValue, JsValue> {
        let now = seq_of(now_seconds).ok_or_else(|| malformed("now must be a safe integer"))?;
        let event = self
            .link
            .approve(
                &master_of(&master)?,
                &events_of(&events)?,
                &typed(&claim_view)?,
                typed_code,
                now,
            )
            .map_err(failed)?;
        json_of(&event)
    }
}

fn device_failed(f: device::Failure) -> JsValue {
    thrown(json!({"code": f.code, "reason": f.reason, "detail": f.detail}))
}

/// The device's X25519 key, held in WASM memory and zeroed when freed.
#[wasm_bindgen(js_name = EncKey)]
pub struct EncKeyJs {
    key: Enc,
}

#[wasm_bindgen(js_class = EncKey)]
impl EncKeyJs {
    /// A new key from the platform's randomness.
    pub fn generate() -> EncKeyJs {
        EncKeyJs {
            key: Enc::generate(&mut rand_core::OsRng),
        }
    }

    /// The key with this 32-byte secret.
    #[wasm_bindgen(js_name = fromSecret)]
    pub fn from_secret(secret: &js_sys::Uint8Array) -> Result<EncKeyJs, JsValue> {
        // Copied by hand into a wiped buffer: a `&[u8]` argument leaves a copy in WASM memory.
        if secret.length() != 32 {
            return Err(malformed("a key is 32 bytes"));
        }
        let mut bytes = Zeroizing::new([0u8; 32]);
        secret.copy_to(&mut bytes[..]);
        Ok(EncKeyJs {
            key: Enc::from_secret(*bytes),
        })
    }

    /// The 32-byte secret. Only a surface that keeps the key beyond one link asks for it. The
    /// copy in WASM memory is wiped; the page wipes its own (`fill(0)`) once it has sealed it.
    pub fn secret(&self) -> js_sys::Uint8Array {
        let secret = Zeroizing::new(self.key.secret());
        js_sys::Uint8Array::from(&secret[..])
    }

    /// The public key as a multikey.
    pub fn multikey(&self) -> String {
        self.key.multikey()
    }
}

/// [`ed25519_multikey`] for an X25519 public key.
#[wasm_bindgen(js_name = x25519Multikey)]
pub fn x25519_multikey(raw: &[u8]) -> Result<String, JsValue> {
    Ok(crate::encode_x25519_multikey(&secret_of(raw)?))
}

/// A 64-byte Ed25519 signature as the protocol's text (`z` + base58btc).
#[wasm_bindgen(js_name = proofValue)]
pub fn proof_value(signature: &[u8]) -> Result<String, JsValue> {
    device::proof_value(signature).map_err(device_failed)
}

/// A fresh `r` for a device string.
#[wasm_bindgen(js_name = newR)]
pub fn new_r() -> String {
    device::new_r(&mut rand_core::OsRng)
}

/// What the device keeps back for its match codes ([`crate::link::CodeChain`]): a new one for each
/// device string, in memory only. `revealFor` an offer gives the `reveal` its claim and its code
/// carry, `undefined` once the string took its last offer.
#[wasm_bindgen(js_name = CodeChain)]
pub struct CodeChainJs {
    chain: crate::link::CodeChain,
}

#[wasm_bindgen(js_class = CodeChain)]
impl CodeChainJs {
    #[wasm_bindgen(constructor)]
    #[allow(clippy::new_without_default)]
    pub fn new() -> CodeChainJs {
        CodeChainJs {
            chain: device::new_code_chain(&mut rand_core::OsRng),
        }
    }

    /// The device string's `commit`.
    #[wasm_bindgen(getter)]
    pub fn commit(&self) -> String {
        self.chain.commit()
    }

    #[wasm_bindgen(js_name = revealFor)]
    pub fn reveal_for(&mut self, offer_id: &str) -> Option<String> {
        self.chain.reveal_for(offer_id)
    }
}

/// The device string to show as a link or a QR code. `commit` is the string's `CodeChain.commit`.
#[wasm_bindgen(js_name = deviceString)]
#[allow(clippy::too_many_arguments)]
pub fn device_string(
    sign: &str,
    enc: &str,
    r: &str,
    commit: &str,
    exp: f64,
    hint: Option<String>,
    store: &str,
) -> Result<String, JsValue> {
    let exp = seq_of(exp).ok_or_else(|| malformed("exp must be a safe integer"))?;
    device::device_string(sign, enc, r, commit, exp, hint.as_deref(), store).map_err(device_failed)
}

/// The link of a device string, for the QR code (a phone's camera opens it in the browser).
#[wasm_bindgen(js_name = deviceLink)]
pub fn device_link(text: &str) -> Result<String, JsValue> {
    device::device_link(text).map_err(device_failed)
}

/// The address of the device's pre-join inbox.
#[wasm_bindgen(js_name = preInboxAddress)]
pub fn pre_inbox_address(sign: &str, r: &str) -> Result<String, JsValue> {
    device::pre_address(sign, r).map_err(device_failed)
}

/// The bytes to sign for a pre-join read or ack (`auth` is the `PreInboxAuth` without `sig`).
#[wasm_bindgen(js_name = preInboxBytes)]
pub fn pre_inbox_bytes(auth: JsValue) -> Result<Vec<u8>, JsValue> {
    device::pre_auth_bytes(&value_of(&auth)?).map_err(device_failed)
}

/// The `X-Coasys-Inbox` header value; throws for a signature that does not verify.
#[wasm_bindgen(js_name = preInboxHeader)]
pub fn pre_inbox_header(auth: JsValue, sig: &str) -> Result<String, JsValue> {
    device::pre_auth_header(&value_of(&auth)?, sig).map_err(device_failed)
}

/// Opens an inbox message sealed to `enc` at the pre-join `address` with the device string's `r`:
/// the `InboxPayload`. It is not checked: `checkMessage` does that against the log.
#[wasm_bindgen(js_name = openMessage)]
pub fn open_message(
    enc: &EncKeyJs,
    address: &str,
    r: &str,
    sealed: &str,
) -> Result<JsValue, JsValue> {
    json_of(&device::open_message(&enc.key, address, r, sealed).map_err(device_failed)?)
}

/// The identity a message's offer ticket is for (the log to fetch before `checkMessage`).
#[wasm_bindgen(js_name = ticketScid)]
pub fn ticket_scid(payload: JsValue) -> Result<Option<String>, JsValue> {
    let payload: crate::inbox::InboxPayload = typed(&payload)?;
    Ok(device::ticket_scid(&payload).map(str::to_string))
}

/// Checks a message against the log: `{ kind: "claim-offer", ticket }`, `{ kind: "keep-master",
/// index }` or `{ kind: "stale" }`; throws when the sender, the signature or the ticket fails.
#[wasm_bindgen(js_name = checkMessage)]
pub fn check_message(
    payload: JsValue,
    me: &str,
    chain: &KelHandle,
    now: f64,
) -> Result<JsValue, JsValue> {
    let now = seq_of(now).ok_or_else(|| malformed("now must be a safe integer"))?;
    let accept =
        device::check_message(&typed(&payload)?, me, &chain.chain, now).map_err(device_failed)?;
    json_of(&match accept {
        Accept::ClaimOffer(ticket) => json!({"kind": "claim-offer", "ticket": ticket}),
        Accept::KeepMaster { index } => json!({"kind": "keep-master", "index": index}),
        Accept::Stale => json!({"kind": "stale"}),
    })
}

/// The bytes the device key signs to claim `ticket`'s offer.
#[wasm_bindgen(js_name = claimBytes)]
pub fn claim_bytes(
    ticket: JsValue,
    device_key: &str,
    enc_key: &str,
    can_keep_master: bool,
) -> Result<Vec<u8>, JsValue> {
    device::claim_bytes(&typed(&ticket)?, device_key, enc_key, can_keep_master)
        .map_err(device_failed)
}

/// The claim to `POST` to the store, with the device key's signature `co_sig` over
/// `claimBytes`; throws for a signature that does not verify. `reveal` is `CodeChain.revealFor`
/// the ticket's offer.
#[wasm_bindgen]
#[allow(clippy::too_many_arguments)]
pub fn claim(
    ticket: JsValue,
    device_key: &str,
    enc_key: &str,
    can_keep_master: bool,
    hint: Option<String>,
    co_sig: &str,
    reveal: &str,
) -> Result<JsValue, JsValue> {
    json_of(
        &device::claim(
            &typed(&ticket)?,
            device_key,
            enc_key,
            can_keep_master,
            hint.as_deref(),
            co_sig,
            reveal,
        )
        .map_err(device_failed)?,
    )
}

/// The match code both screens show; `r` is the device string's, `reveal` the claim's.
#[wasm_bindgen(js_name = matchCode)]
pub fn match_code(scid: &str, offer_id: &str, device_key: &str, r: &str, reveal: &str) -> String {
    device::match_code(scid, offer_id, device_key, r, reveal)
}

/// The `bodyHash` of a store request for `body`.
#[wasm_bindgen(js_name = bodyHash)]
pub fn body_hash(body: &[u8]) -> String {
    device::body_hash(body)
}

/// The bytes the device key signs for a store request (`req` is the `StoreRequest`).
#[wasm_bindgen(js_name = requestBytes)]
pub fn request_bytes(req: JsValue) -> Result<Vec<u8>, JsValue> {
    device::request_bytes(&value_of(&req)?).map_err(device_failed)
}

/// The `X-Coasys-Request` header value.
#[wasm_bindgen(js_name = requestHeader)]
pub fn request_header(req: JsValue, sig: &str) -> Result<String, JsValue> {
    device::request_header(&value_of(&req)?, sig).map_err(device_failed)
}

/// The private record, opened with `enc` through the entry `key_id` after the receipt, the
/// writer's signature and the log have been checked. `stores` are the store keys trusted. `seen`
/// is what the device accepted of this identity's record before (`undefined` for a first read): an
/// older record is refused. It returns `{ record, seen }`, `seen` raised to this record, for the
/// caller to keep for the next read.
#[wasm_bindgen(js_name = openRecord)]
pub fn open_record(
    sealed: JsValue,
    receipt: JsValue,
    chain: &KelHandle,
    stores: Vec<String>,
    seen: JsValue,
    key_id: &str,
    enc: &EncKeyJs,
) -> Result<JsValue, JsValue> {
    let mut seen_now: Seen = if seen.is_undefined() || seen.is_null() {
        Seen::default()
    } else {
        typed(&seen)?
    };
    let record = device::open_record(
        &typed(&sealed)?,
        &typed(&receipt)?,
        &chain.chain,
        &stores,
        &mut seen_now,
        key_id,
        &enc.key,
    )
    .map_err(device_failed)?;
    json_of(&json!({ "record": record, "seen": seen_now }))
}

/// The devices of an opened record that run an executor: `{ keyId, name, kind, address }[]`.
/// `chain` is the log the record was opened with; a key with the bot mark is left out.
#[wasm_bindgen(js_name = pickerDevices)]
pub fn picker_devices(record: JsValue, chain: &KelHandle) -> Result<JsValue, JsValue> {
    json_of(&device::picker_devices(&typed(&record)?, &chain.chain))
}

/// The bytes the device key signs for a key statement (login or renew).
#[wasm_bindgen(js_name = statementBytes)]
pub fn statement_bytes(statement: JsValue) -> Result<Vec<u8>, JsValue> {
    device::statement_bytes(&value_of(&statement)?).map_err(device_failed)
}

/// `{ statement, sig }`, the `SignedKeyStatement` an executor takes.
#[wasm_bindgen(js_name = signedStatement)]
pub fn signed_statement(statement: JsValue, sig: &str) -> Result<JsValue, JsValue> {
    to_js(&device::signed_statement(&value_of(&statement)?, sig).map_err(device_failed)?)
}
