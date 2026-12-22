//! wasm-bindgen exports of the private record on the coasys.id site ([`crate::site_record`]) and
//! of the page's own device key ([`crate::site_key`]).
//!
//! ```ts
//! type Stored = { record: object, receipt: object };           // GET /v1/private/{scid}
//! type SiteChange =
//!   | { type: "host", keyId: string, name: string, address: string, operator?: string,
//!       kind: "server" | "community-host" | "coasys-cloud" | "desktop-app" }
//!   | { type: "browser", keyId: string, name: string };
//! type Host = { keyId: string, name: string, kind: string, url: string, loopback: boolean };
//! type Listed = { version: number, record: object, hosts: Host[], unlisted: string[],
//!                 stale: boolean, recoverable: boolean };
//!
//! class OwnKeyLink {                                            // the page with the master key
//!   static open(master, events: object[], deviceKey: string, encKey: string, nowSeconds: number): OwnKeyLink;
//!   readonly offerId: string;
//!   signedOffer(): object;                                      // POST /v1/offers/{scid}
//!   claimBytes(): Uint8Array;                                   // the page's device key signs them
//!   claim(coSig: string): object;                               // POST /v1/offers/{scid}/{offerId}/claim
//!   add(master, events: object[], coSig: string): object;       // the `add` event
//! }
//! recoveryKey(entropy: Uint8Array): string;                     // public; keep it beside the master
//! class SiteRecord {
//!   static withKey(scid: string, store: string, marks: object | undefined, enc: EncKey,
//!                  browserName: string, recoveryKey?: string): SiteRecord;
//!   static withWords(scid: string, store: string, marks: object | undefined, entropy: Uint8Array): SiteRecord;
//!   readonly path: string;                                      // /v1/private/{scid}
//!   marks(): object;                                            // keep after each call
//!   noteLog(events: object[]): void;
//!   read(events: object[], stored: Stored | undefined): Listed | undefined;
//!   write(master, events: object[], stored: Stored | undefined, changes: SiteChange[],
//!         nowSeconds: number): RecordWrite;
//!   written(write: RecordWrite, events: object[], answer: object): void;
//! }
//! class RecordWrite { readonly path: string; readonly body: string; readonly header: string;
//!                     readonly startedOver: boolean; }
//! recordMoved(status: number, body: object): boolean;
//! hostUrl(address: string): string | undefined;
//! ```

use super::*;
use crate::site_key;
use crate::site_record::{self, Marks, PutAnswer, SiteChange, Stored};

fn now_of(now_seconds: f64) -> Result<u64, JsValue> {
    seq_of(now_seconds).ok_or_else(|| malformed("now must be a safe integer"))
}

fn absent(v: &JsValue) -> bool {
    v.is_undefined() || v.is_null()
}

/// The page's own key on its way into the log ([`site_key::OwnKeyLink`]).
#[wasm_bindgen(js_name = OwnKeyLink)]
pub struct OwnKeyLinkJs {
    link: site_key::OwnKeyLink,
}

#[wasm_bindgen(js_class = OwnKeyLink)]
impl OwnKeyLinkJs {
    /// An offer bound to `deviceKey`, the page's own WebCrypto key; `encKey` is
    /// `EncKey.multikey()`.
    pub fn open(
        master: JsValue,
        events: JsValue,
        device_key: &str,
        enc_key: &str,
        now_seconds: f64,
    ) -> Result<OwnKeyLinkJs, JsValue> {
        let link = site_key::OwnKeyLink::open(
            &master_of(&master)?,
            &events_of(&events)?,
            device_key,
            enc_key,
            now_of(now_seconds)?,
            &mut rand_core::OsRng,
        )
        .map_err(failed)?;
        Ok(OwnKeyLinkJs { link })
    }

    #[wasm_bindgen(getter, js_name = offerId)]
    pub fn offer_id(&self) -> String {
        self.link.signed_offer().offer.offer_id.clone()
    }

    #[wasm_bindgen(js_name = signedOffer)]
    pub fn signed_offer(&self) -> Result<JsValue, JsValue> {
        json_of(self.link.signed_offer())
    }

    #[wasm_bindgen(js_name = claimBytes)]
    pub fn claim_bytes(&self) -> Result<Vec<u8>, JsValue> {
        self.link.claim_bytes().map_err(failed)
    }

    /// Throws for a signature that does not verify.
    pub fn claim(&self, co_sig: &str) -> Result<JsValue, JsValue> {
        json_of(&self.link.claim(co_sig).map_err(failed)?)
    }

    pub fn add(&self, master: JsValue, events: JsValue, co_sig: &str) -> Result<JsValue, JsValue> {
        json_of(
            &self
                .link
                .add(&master_of(&master)?, &events_of(&events)?, co_sig)
                .map_err(failed)?,
        )
    }
}

/// The public recovery key of the words' `entropy`.
#[wasm_bindgen(js_name = recoveryKey)]
pub fn recovery_key(entropy: &[u8]) -> Result<String, JsValue> {
    site_record::recovery_key(entropy).map_err(failed)
}

/// Whether the store's answer to a record `PUT` asks for a new read and another write.
#[wasm_bindgen(js_name = recordMoved)]
pub fn record_moved(status: u16, body: JsValue) -> bool {
    site_record::moved(status, &value_of(&body).unwrap_or(Value::Null))
}

/// A host's address as a page may use it; `undefined` for one that is not https, or http on
/// loopback.
#[wasm_bindgen(js_name = hostUrl)]
pub fn host_url(address: &str) -> Option<String> {
    site_record::host_url(address).map(|(url, _)| url)
}

/// A record write to send; give it back to `SiteRecord.written` with the store's answer.
#[wasm_bindgen(js_name = RecordWrite)]
pub struct RecordWriteJs {
    write: site_record::Write,
}

#[wasm_bindgen(js_class = RecordWrite)]
impl RecordWriteJs {
    #[wasm_bindgen(getter)]
    pub fn path(&self) -> String {
        self.write.path.clone()
    }

    /// Send exactly this text: the header signs its hash.
    #[wasm_bindgen(getter)]
    pub fn body(&self) -> String {
        self.write.body.clone()
    }

    /// The `X-Coasys-Request` value.
    #[wasm_bindgen(getter)]
    pub fn header(&self) -> String {
        self.write.header.clone()
    }

    /// The hosts of the version before are gone and have to be named again.
    #[wasm_bindgen(getter, js_name = startedOver)]
    pub fn started_over(&self) -> bool {
        self.write.started_over
    }
}

/// One identity's private record on this page ([`site_record::SiteRecord`]).
#[wasm_bindgen(js_name = SiteRecord)]
pub struct SiteRecordJs {
    record: site_record::SiteRecord,
}

fn marks_of(scid: &str, marks: &JsValue) -> Result<Marks, JsValue> {
    if absent(marks) {
        return Ok(Marks {
            scid: scid.to_string(),
            seen: Seen::default(),
            head: None,
        });
    }
    let marks: Marks = typed(marks)?;
    if marks.scid != scid {
        return Err(malformed("the marks are of another identity"));
    }
    Ok(marks)
}

fn stored_of(stored: &JsValue) -> Result<Option<Stored>, JsValue> {
    if absent(stored) {
        Ok(None)
    } else {
        typed(stored).map(Some)
    }
}

#[wasm_bindgen(js_class = SiteRecord)]
impl SiteRecordJs {
    /// Reads with this browser's device key. `store` is the store's `did:key`, `marks` what
    /// `marks()` answered last, `browserName` this browser's name in a record that lacks it. The
    /// page with the master key passes the `recoveryKey` it kept.
    #[wasm_bindgen(js_name = withKey)]
    pub fn with_key(
        scid: &str,
        store: &str,
        marks: JsValue,
        enc: &EncKeyJs,
        browser_name: &str,
        recovery_key: Option<String>,
    ) -> Result<SiteRecordJs, JsValue> {
        Ok(SiteRecordJs {
            record: site_record::SiteRecord::with_key(
                marks_of(scid, &marks)?,
                store,
                Enc::from_secret(enc.key.secret()),
                browser_name,
                recovery_key,
            ),
        })
    }

    /// Reads with the 12 words (a restore).
    #[wasm_bindgen(js_name = withWords)]
    pub fn with_words(
        scid: &str,
        store: &str,
        marks: JsValue,
        entropy: &[u8],
    ) -> Result<SiteRecordJs, JsValue> {
        let marks = marks_of(scid, &marks)?;
        Ok(SiteRecordJs {
            record: site_record::SiteRecord::with_words(marks, store, entropy).map_err(failed)?,
        })
    }

    #[wasm_bindgen(getter)]
    pub fn path(&self) -> String {
        self.record.path()
    }

    pub fn marks(&self) -> Result<JsValue, JsValue> {
        json_of(self.record.marks())
    }

    /// Call it with the log that holds this page's `add` or `revoke`, once the store took it.
    #[wasm_bindgen(js_name = noteLog)]
    pub fn note_log(&mut self, events: JsValue) -> Result<(), JsValue> {
        self.record.note_log(&events_of(&events)?).map_err(failed)
    }

    /// `stored` is the store's answer, `undefined` for its `404`.
    pub fn read(&mut self, events: JsValue, stored: JsValue) -> Result<JsValue, JsValue> {
        let listed = self
            .record
            .read(&events_of(&events)?, stored_of(&stored)?.as_ref())
            .map_err(failed)?;
        listed.map_or(Ok(JsValue::UNDEFINED), |listed| json_of(&listed))
    }

    pub fn write(
        &mut self,
        master: JsValue,
        events: JsValue,
        stored: JsValue,
        changes: JsValue,
        now_seconds: f64,
    ) -> Result<RecordWriteJs, JsValue> {
        let changes: Vec<SiteChange> = typed(&changes)?;
        let write = self
            .record
            .write(
                &master_of(&master)?,
                &events_of(&events)?,
                stored_of(&stored)?.as_ref(),
                &changes,
                now_of(now_seconds)?,
                &mut rand_core::OsRng,
            )
            .map_err(failed)?;
        Ok(RecordWriteJs { write })
    }

    /// Checks the store's answer to `write` and raises the marks.
    pub fn written(
        &mut self,
        write: &RecordWriteJs,
        events: JsValue,
        answer: JsValue,
    ) -> Result<(), JsValue> {
        let answer: PutAnswer = typed(&answer)?;
        self.record
            .written(&write.write, &events_of(&events)?, &answer)
            .map_err(failed)
    }
}
