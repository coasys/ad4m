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
//! signWebLogin(master, statement: object): { statement: object, sig: string };
//! ```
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

use crate::holder::{self, Failure, MasterKey};
use crate::{error_code, KelChain as Chain};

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
    let bytes = zeroize::Zeroizing::new(js_sys::Uint8Array::from(secret).to_vec());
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
    let checked =
        holder::check_claim(&typed(&signed_offer)?, &typed(&claim_view)?).map_err(failed)?;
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

/// `{ statement, sig }`, the `SignedKeyStatement` of a web login or renewal that the master key
/// signs; throws for a native statement or a key other than `master`'s.
#[wasm_bindgen(js_name = signWebLogin)]
pub fn sign_web_login(master: JsValue, statement: JsValue) -> Result<JsValue, JsValue> {
    to_js(&holder::sign_web_login(&master_of(&master)?, &value_of(&statement)?).map_err(failed)?)
}
