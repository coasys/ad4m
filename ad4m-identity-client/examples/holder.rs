//! A test holder over JSON lines, for the `tests/js` identity suite: it runs this crate's flows
//! against a real executor through `ad4m-client`'s WebSocket client, with master keys in a
//! `MemoryVault`. One JSON command per stdin line, one JSON answer per stdout line
//! (`{"error": "…"}` on failure). The social recovery commands (`guardians-set`, `recover-ask`,
//! `guardians-accept`, `guardian-approve`, `recover-record`, `recover`, `cancel`, `pending`) are listed at `recovery_command`;
//! `restore` takes a `did` for a recovery's new words.
//!
//! ```text
//! {"cmd":"connect","url":"http://127.0.0.1:12000","token":""}  -> {"ok":true}
//! {"cmd":"connect","url":"…","token":"","custody":true}         -> {"ok":true,"enc"}
//! {"cmd":"prepareDevice"}                                       -> {"sign","enc","device","expires"}
//! {"cmd":"create","name":"Home","kind":"desktop-app"}           -> {"did","scid","seq","words","record"}
//! {"cmd":"open","did":"did:scid:…","store":"http://…","bot":true?} -> {"link","offerString","offerId"}
//! {"cmd":"scan","did":"…","store":"http://…","device":"coasys:device:1:…"} -> {"offerId"}
//! {"cmd":"waitClaim"}                                -> {"matchCode","deviceKey","hint","canKeepMaster"}
//! {"cmd":"confirm","name":"Desk","kind":"desktop-app","keepMaster":true}
//!                                                    -> {"seq","keyId","master","record"}
//! {"cmd":"revoke","did":"did:scid:…","keyIds":["d2"],"since":ms?} -> {"seq","record"}
//! {"cmd":"sendMaster","did":"did:scid:…","keyId":"d2"}           -> {"id","secret","record"}
//! {"cmd":"takeMaster"}                                          -> {"did","index","record"} | null
//! {"cmd":"record","did":"did:scid:…"}                            -> {"version","record"} | null
//! {"cmd":"recordDevice","did":"…","keyId":"d1","name":"Home","kind":"desktop-app"} -> {"record"}
//! {"cmd":"vrcReceive","did":"did:scid:…","sealed":"…"}          -> {"vrc","reply"}
//! {"cmd":"vrcs","did":"did:scid:…"}                            -> [Vrc]
//! {"cmd":"postRequest","body":{"kind":"send-master"}}           -> {"id"}
//! {"cmd":"requests"}                                            -> [DeviceRequest]
//! {"cmd":"answer","did":"did:scid:…","id":"…"}                   -> {"answered","record","deleted"}
//! {"cmd":"rotate","did":"did:scid:…","keyIds":[]}   -> {"index","seq","tries","unlinked","pushes","record","kept"}
//! {"cmd":"refreshMaster","did":"did:scid:…"}         -> {"refreshed","index"?,"id"?,"record"?}
//! {"cmd":"removeMaster","did":"did:scid:…"}          -> {"record"}
//! {"cmd":"restore","words":"…","name":"Laptop","kind":"desktop-app","lockOut":["d1"],"since":ms?}
//!        -> {"did","devices","index","seq","tries","revoked","keyId","pushes","record"}
//!           (an enrolment that failed after the rotation: {…,"enrolled":{"error"}} instead of
//!           keyId, pushes and record)
//! ```
//!
//! `scan` is the holder scanning a device string: a bound offer whose ticket goes into the
//! device's pre-join inbox; `waitClaim` and `confirm` then follow it as for `open`. `confirm`
//! names the device's record entry (`kind` defaults to `server` for an `open` offer and to
//! `desktop-app` for a scan) and with `keepMaster` puts the master key into its inbox; its
//! `master` answers that message's id, `{"error"}`, or null when no key was to be sent.
//! `sendMaster` answers the secret too: the master the vault keeps, derived from the words
//! this holder made the identity with (null for an identity another holder made), so a test
//! can compare what the device takes. Every `record`
//! field answers a record write's version, or `{"error"}`; the `record` command's `record`
//! is the opened record itself. `answer` of a `confirm-revoke` answers the `revoke`'s `seq`
//! in place of `id`. `deleted` answers `true`, or `{"error"}` when the request is still in the box.
//!
//! With `"custody": true` the holder is the device's custody service: it makes an enc key of its
//! own (answered as `enc`) and reaches the executor through `WithEncKey`, which lists that key
//! on `prepareDevice` and `claimOffer`, and opens the inbox and the record key itself. The
//! executor passes only sealed text. `prepareDevice` and `takeMaster` are this side's commands;
//! a plain executor answers no `takeMaster`. The executor signs a holder fact for the custody
//! service only, so a plain connection's record entry carries none and counts as no copy.
//!
//! `create` lists this device in the record as `name` (default `This computer`) of `kind`
//! (default `desktop-app`), holding master #0. It answers the 12 words too, so a test can restore from them on another executor;
//! `rotate` rotates with the words this holder made the identity with. `restore` is a new
//! device's holder: without `lockOut` it locks out the devices ticked by default.
//!
//! Build: `cargo build -p ad4m-identity-client --example holder --features ws,test-vault`.

use std::collections::HashMap;
use std::io::{BufRead, Write};

use ad4m_client::ws_rpc::WsRpcClient;
use ad4m_identity_client::executor::{ExecutorRpc, KeyCalls, RpcError};
use ad4m_identity_client::flows::create::{CreateFlow, CreateScreen};
use ad4m_identity_client::flows::guardians::{accept_share, GuardiansFlow};
use ad4m_identity_client::flows::link::{Claimed, LinkFlow};
use ad4m_identity_client::flows::master::{
    refresh_master, remove_master, send_master, take_master, Refreshed,
};
use ad4m_identity_client::flows::recover::{recover_record, RecoveryAsk, ShareKey};
use ad4m_identity_client::flows::requests::{answer, Answered};
use ad4m_identity_client::flows::restore::RestoreFlow;
use ad4m_identity_client::flows::revoke::revoke;
use ad4m_identity_client::flows::rotate::rotate;
use ad4m_identity_client::flows::vouch;
use ad4m_identity_client::flows::{approve, cancel, recover, FlowCtx};
use ad4m_identity_client::record::{self, Change};
use ad4m_identity_client::{
    ClientError, MemoryVault, OsRandom, Random, SoftEncKey, SystemClock, Vault, ViaExecutor,
    WithEncKey,
};
use ad4m_identity_core::guardian_shares::SealedShare;
use ad4m_identity_core::link::{DeviceString, OfferKind};
use ad4m_identity_core::record::{DeviceEntry, DeviceKind, HoldsMaster};
use ad4m_identity_core::{words, X25519Secret};
use ad4m_ldk::identity::DeviceRequestBody;
use async_trait::async_trait;
use serde_json::{json, Value};

static CLOCK: SystemClock = SystemClock;
static RANDOM: OsRandom = OsRandom;

/// The executor connection: plain, or through the custody service's enc key.
enum Rpc {
    Plain(WsRpcClient),
    Custody(WithEncKey<WsRpcClient>),
}

#[async_trait(?Send)]
impl ExecutorRpc for Rpc {
    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        match self {
            Rpc::Plain(client) => ExecutorRpc::call(client, method, params).await,
            Rpc::Custody(adapted) => adapted.call(method, params).await,
        }
    }

    fn keys(&self) -> &dyn KeyCalls {
        match self {
            Rpc::Plain(client) => client,
            Rpc::Custody(adapted) => adapted,
        }
    }
}

fn field<'a>(command: &'a Value, name: &str) -> Result<&'a str, String> {
    command[name]
        .as_str()
        .ok_or_else(|| format!("the command needs a string `{name}`"))
}

/// The record entry a command names: `name` (else `name_default`, else "device") and `kind`
/// (else `kind_default`), an executor without the master key.
fn device_entry(
    command: &Value,
    name_default: Option<&str>,
    kind_default: DeviceKind,
) -> Result<DeviceEntry, String> {
    let kind = match command.get("kind") {
        Some(kind) => serde_json::from_value(kind.clone()).map_err(|e| format!("kind: {e}"))?,
        None => kind_default,
    };
    Ok(DeviceEntry {
        name: command["name"]
            .as_str()
            .or(name_default)
            .unwrap_or("device")
            .to_string(),
        kind,
        place: None,
        address: None,
        runs_executor: true,
        holds_master: HoldsMaster::No,
        master_index: None,
        vault: None,
        operator: None,
        holder_fact: None,
    })
}

/// A record write's outcome as JSON: its version, or `{"error"}`.
fn written(record: &Result<u64, ClientError>) -> Value {
    match record {
        Ok(version) => json!(version),
        Err(e) => json!({ "error": e.to_string() }),
    }
}

/// A step's outcome as JSON: `true`, or `{"error"}`.
fn done(step: &Result<(), ClientError>) -> Value {
    match step {
        Ok(()) => json!(true),
        Err(e) => json!({ "error": e.to_string() }),
    }
}

/// The words of each identity this holder made, for `rotate` and `sendMaster`.
type Phrases = HashMap<String, String>;
/// The share key each `recover-ask` made, by the identity it asked for: kept in memory like the
/// new words, until `recover-record` has opened the shares sealed to it.
type ShareKeys = HashMap<String, ShareKey>;

/// The words this holder made `did` with.
fn words_of(phrases: &Phrases, did: &str) -> Result<words::Words, String> {
    let phrase = phrases
        .get(did)
        .ok_or_else(|| format!("this holder did not make {did}"))?;
    words::parse(phrase).map_err(|e| e.to_string())
}

/// The secret of the master `vault` keeps for `did`, base58btc, derived from the words this
/// holder made `did` with; `None` for an identity another holder made.
fn kept_secret(
    phrases: &Phrases,
    vault: &MemoryVault,
    did: &str,
) -> Result<Option<String>, String> {
    if !phrases.contains_key(did) {
        return Ok(None);
    }
    let seed = words::seed(&words_of(phrases, did)?);
    let scid = ad4m_identity_core::scid_of(did).ok_or_else(|| format!("{did} is no did:scid"))?;
    let index = vault
        .master_index(scid)
        .map_err(|e| e.to_string())?
        .ok_or("the vault keeps no master key")?;
    let key = words::master_key(&seed, index).map_err(|e| e.to_string())?;
    Ok(Some(bs58::encode(key.to_bytes()).into_string()))
}

/// The `since` (ms) of a command, `None` when it has none.
fn since(command: &Value) -> Result<Option<u64>, String> {
    match command.get("since") {
        None => Ok(None),
        Some(since) => since
            .as_u64()
            .map(Some)
            .ok_or_else(|| "`since` is a number of milliseconds".into()),
    }
}

/// The master-key pushes of a rotation as JSON: the message id, or `{"error"}`, by key id.
fn pushes(pushes: &[(String, Result<String, ClientError>)]) -> Value {
    pushes
        .iter()
        .map(|(key_id, pushed)| {
            let value = match pushed {
                Ok(id) => json!(id),
                Err(e) => json!({ "error": e.to_string() }),
            };
            (key_id.clone(), value)
        })
        .collect::<serde_json::Map<_, _>>()
        .into()
}

async fn create(
    executor: &ViaExecutor<Rpc>,
    vault: &MemoryVault,
    phrases: &mut Phrases,
    this: DeviceEntry,
) -> Result<Value, String> {
    let (mut flow, screen) = CreateFlow::start(&RANDOM);
    let CreateScreen::ShowWords(words) = screen else {
        return Err("the flow did not show the words".into());
    };
    let CreateScreen::ConfirmWords { positions } =
        flow.words_written(&RANDOM).map_err(|e| e.to_string())?
    else {
        return Err("the flow did not ask for the words".into());
    };
    let words = words.expose();
    flow.confirm([&words[positions[0] - 1], &words[positions[1] - 1]])
        .map_err(|e| e.to_string())?;
    let created = flow
        .finish(executor, vault, this, &SystemClock, &OsRandom)
        .await
        .map_err(|e| e.to_string())?;
    let phrase = words.join(" ");
    phrases.insert(created.did.clone(), phrase.clone());
    Ok(json!({
        "did": created.did,
        "scid": created.scid,
        "seq": created.head.seq,
        "words": phrase,
        "record": created.record.as_ref().map(written),
    }))
}

/// The social recovery commands (key log format 2; build with the `format-2` feature):
///
/// ```text
/// {"cmd":"guardians-set","did":"...","guardians":["did:scid:..."],"threshold":3,"delayS":600}
///        -> {"policy","pending","shares"}  (words: the ones this holder made `did` with;
///           `shares`: guardian DID -> the sealed shares of its devices, for the owner to hand out)
/// {"cmd":"guardians-accept","owner":"did:scid:...","share":{...}}  -> {"accepted":true}
///        (a guardian keeps one sealed share in its own private record)
/// {"cmd":"guardians-get","did":"..."}   -> {"policy"}  (from the private record; null when none)
/// {"cmd":"recover-ask","did":"...","count":3} -> {"words","requests":[RecoveryAsk]}
///        (new words for the new master; one ask per guardian, each with its own nonce and the
///        one share key of this recovery: the app shows one QR code with the ask to a guardian)
/// {"cmd":"guardian-approve","did":"<the guardian>","request":{...},"vrc":{...}?}
///        -> {"approval","share"}   (`vrc`: approve with this credential, not the record's
///        oldest; `share` is null when the guardian holds none for the owner's current policy)
/// {"cmd":"recover","did":"...","issued":[nonce],"approvals":[...],"policy":{...}}
///        -> {"pending"}
/// {"cmd":"recover-record","did":"...","shares":[{...}],"policy":{...}}  -> {"version"}
///        (after the recovery has landed: opens the old record through the guardians' shares)
/// {"cmd":"cancel","did":"...","id":"..."}   -> {"pending"}   (words: as `guardians-set`)
/// {"cmd":"pending"}                     -> {"pending":[PendingChange]}
/// ```
///
/// `recover-ask` makes new 12 words for `did` (kept as this holder's words for it, and answered
/// as `words`, so `restore` can enrol this device once the recovery has landed) and answers
/// what each guardian approves. `recover` needs the policy that `guardians-get` of a surviving
/// device answered.
async fn recovery_command(
    name: &str,
    command: &Value,
    executor: &ViaExecutor<Rpc>,
    vault: &MemoryVault,
    phrases: &mut Phrases,
    share_keys: &mut ShareKeys,
) -> Result<Value, String> {
    let ctx = FlowCtx {
        executor,
        vault,
        clock: &CLOCK,
        random: &RANDOM,
    };
    let fail = |e: ClientError| e.to_string();
    match name {
        "guardians-set" => {
            let did = field(command, "did")?;
            let guardians: Vec<String> = serde_json::from_value(command["guardians"].clone())
                .map_err(|e| format!("guardians: {e}"))?;
            let threshold = command["threshold"]
                .as_u64()
                .and_then(|t| u32::try_from(t).ok())
                .ok_or("the command needs a number `threshold`")?;
            let delay_s = command["delayS"]
                .as_u64()
                .ok_or("the command needs a number `delayS`")?;
            let words = words_of(phrases, did)?;
            let draft = GuardiansFlow::start(&ctx, did, &words, &guardians, threshold, delay_s)
                .await
                .map_err(fail)?;
            let pending = GuardiansFlow::finish(&ctx, did, &words, &draft)
                .await
                .map_err(fail)?;
            Ok(json!({ "policy": draft.policy, "pending": pending, "shares": draft.shares }))
        }
        "guardians-accept" => {
            let share: SealedShare = serde_json::from_value(command["share"].clone())
                .map_err(|e| format!("share: {e}"))?;
            accept_share(&ctx, field(command, "owner")?, &share)
                .await
                .map_err(fail)?;
            Ok(json!({ "accepted": true }))
        }
        "guardians-get" => {
            let policy = GuardiansFlow::policy_of(&ctx, field(command, "did")?)
                .await
                .map_err(fail)?;
            Ok(json!({ "policy": policy }))
        }
        "recover-ask" => {
            let did = field(command, "did")?;
            let fresh = words::generate();
            let count = command["count"].as_u64().unwrap_or(1);
            // One share key for the recovery: each ask carries its public half, with its nonce.
            let share_key = ShareKey::new(&RANDOM);
            let mut requests = Vec::new();
            for _ in 0..count {
                requests.push(
                    recover::ask_of(&ctx, did, &fresh, &share_key)
                        .await
                        .map_err(fail)?,
                );
            }
            let phrase = fresh.phrase().to_string();
            phrases.insert(did.to_string(), phrase.clone());
            share_keys.insert(did.to_string(), share_key);
            Ok(json!({ "words": phrase, "requests": requests }))
        }
        "guardian-approve" => {
            let request: RecoveryAsk = serde_json::from_value(command["request"].clone())
                .map_err(|e| format!("request: {e}"))?;
            let me = field(command, "did")?;
            // A test names the credential to approve with (`vrc`), as a guardian whose record
            // holds no older one would; without it the flow takes the oldest the record holds.
            let approved = match command.get("vrc").filter(|v| !v.is_null()) {
                None => approve::approve(&ctx, me, &request).await.map_err(fail)?,
                Some(vrc) => {
                    let vrc: ad4m_identity_core::vrc::Vrc =
                        serde_json::from_value(vrc.clone()).map_err(|e| format!("vrc: {e}"))?;
                    approve::approve_with(&ctx, me, &request, vrc)
                        .await
                        .map_err(fail)?
                }
            };
            Ok(json!({ "approval": approved.approval, "share": approved.share }))
        }
        "recover-record" => {
            let did = field(command, "did")?;
            let shares: Vec<SealedShare> = serde_json::from_value(command["shares"].clone())
                .map_err(|e| format!("shares: {e}"))?;
            let policy: ad4m_identity_core::GuardianPolicy =
                serde_json::from_value(command["policy"].clone())
                    .map_err(|e| format!("policy: {e}"))?;
            let words = words_of(phrases, did)?;
            let share_key = share_keys
                .get(did)
                .ok_or("no share key: `recover-ask` first, in this holder")?;
            let version = recover_record(&ctx, did, &words, share_key, &shares, &policy)
                .await
                .map_err(fail)?;
            Ok(json!({ "version": version }))
        }
        "recover" => {
            let did = field(command, "did")?;
            let approvals: Vec<ad4m_identity_core::Approval> =
                serde_json::from_value(command["approvals"].clone())
                    .map_err(|e| format!("approvals: {e}"))?;
            let policy: ad4m_identity_core::GuardianPolicy =
                serde_json::from_value(command["policy"].clone())
                    .map_err(|e| format!("policy: {e}"))?;
            let issued: Vec<String> = serde_json::from_value(command["issued"].clone())
                .map_err(|e| format!("issued: {e}"))?;
            let words = words_of(phrases, did)?;
            let pending = recover::recover(&ctx, did, &issued, approvals, &policy, &words)
                .await
                .map_err(fail)?;
            Ok(json!({ "pending": pending }))
        }
        "cancel" => {
            let did = field(command, "did")?;
            let words = words_of(phrases, did)?;
            let pending = cancel::cancel(&ctx, did, &words, field(command, "id")?)
                .await
                .map_err(fail)?;
            Ok(json!({ "pending": pending }))
        }
        "pending" => {
            let pending = executor.pending().await.map_err(|e| e.to_string())?;
            Ok(json!({ "pending": pending }))
        }
        other => Err(format!("unknown command {other:?}")),
    }
}

#[tokio::main(flavor = "current_thread")]
async fn main() {
    let vault = MemoryVault::new();
    let stdin = std::io::stdin();
    let mut out = std::io::stdout();
    let mut executor: Option<ViaExecutor<Rpc>> = None;
    // The open link and its claim; the flow borrows the executor, so both live in this loop's
    // scope and the executor is never replaced while a link is open.
    let mut lines = stdin.lock().lines();

    // `connect` first: everything else needs the executor.
    let reply = |out: &mut std::io::Stdout, value: Value| {
        writeln!(out, "{value}").expect("stdout");
        out.flush().expect("stdout");
    };
    while executor.is_none() {
        let Some(Ok(line)) = lines.next() else { return };
        let command: Value = match serde_json::from_str(&line) {
            Ok(c) => c,
            Err(e) => {
                reply(&mut out, json!({ "error": e.to_string() }));
                continue;
            }
        };
        if command["cmd"] != "connect" {
            reply(&mut out, json!({ "error": "connect first" }));
            continue;
        }
        let url = command["url"].as_str().unwrap_or_default().to_string();
        let token = command["token"].as_str().unwrap_or_default().to_string();
        match WsRpcClient::connect(&url, &token).await {
            Ok(client) if command["custody"] == true => {
                let mut secret = [0u8; 32];
                RANDOM.fill(&mut secret);
                let enc = SoftEncKey::new(X25519Secret::from(secret));
                let adapted = WithEncKey::new(client, Box::new(enc), Box::new(SystemClock));
                let enc = adapted.enc();
                executor = Some(ViaExecutor::new(Rpc::Custody(adapted)));
                reply(&mut out, json!({ "ok": true, "enc": enc }));
            }
            Ok(client) => {
                executor = Some(ViaExecutor::new(Rpc::Plain(client)));
                reply(&mut out, json!({ "ok": true }));
            }
            Err(e) => reply(&mut out, json!({ "error": e.to_string() })),
        }
    }
    let executor = executor.expect("connected above");
    let mut link: Option<(LinkFlow<'_, Rpc>, DeviceKind)> = None;
    let mut claimed: Option<Claimed> = None;
    let mut phrases = Phrases::new();
    let mut share_keys = ShareKeys::new();

    for line in lines {
        let Ok(line) = line else { return };
        let command: Value = match serde_json::from_str(&line) {
            Ok(c) => c,
            Err(e) => {
                reply(&mut out, json!({ "error": e.to_string() }));
                continue;
            }
        };
        let answer: Result<Value, String> = match command["cmd"].as_str() {
            Some("create") => {
                match device_entry(&command, Some("This computer"), DeviceKind::DesktopApp) {
                    Ok(this) => create(&executor, &vault, &mut phrases, this).await,
                    Err(e) => Err(e),
                }
            }
            Some("rotate") => {
                async {
                    let did = field(&command, "did")?;
                    let ids: Vec<String> = match command.get("keyIds") {
                        Some(ids) => serde_json::from_value(ids.clone())
                            .map_err(|e| format!("keyIds: {e}"))?,
                        None => Vec::new(),
                    };
                    let words = words_of(&phrases, did)?;
                    let rotated = rotate(&executor, &vault, did, &words, &ids, &CLOCK, &RANDOM)
                        .await
                        .map_err(|e| e.to_string())?;
                    Ok(json!({
                        "index": rotated.index,
                        "seq": rotated.head.seq,
                        "tries": rotated.tries,
                        "unlinked": rotated.unlinked,
                        "pushes": pushes(&rotated.pushes),
                        "record": written(&rotated.record),
                        "kept": written(&rotated.kept.map(u64::from)),
                    }))
                }
                .await
            }
            Some("refreshMaster") => {
                async {
                    let did = field(&command, "did")?;
                    match refresh_master(&executor, &vault, did, &CLOCK, &RANDOM)
                        .await
                        .map_err(|e| e.to_string())?
                    {
                        Refreshed::Current => Ok(json!({ "refreshed": "current" })),
                        Refreshed::Repaired { index, record } => Ok(json!({
                            "refreshed": "repaired",
                            "index": index,
                            "record": written(&record),
                        })),
                        Refreshed::Promoted { index, record } => Ok(json!({
                            "refreshed": "promoted",
                            "index": index,
                            "record": written(&record),
                        })),
                        Refreshed::Ended => Ok(json!({ "refreshed": "ended" })),
                        Refreshed::Unknown => Ok(json!({ "refreshed": "unknown" })),
                        Refreshed::Taken(taken) => Ok(json!({
                            "refreshed": "taken",
                            "index": taken.index,
                            "record": written(&taken.record),
                        })),
                        Refreshed::Asked(id) => Ok(json!({ "refreshed": "asked", "id": id })),
                    }
                }
                .await
            }
            Some("removeMaster") => {
                async {
                    let did = field(&command, "did")?;
                    let version = remove_master(&executor, &vault, did, &RANDOM)
                        .await
                        .map_err(|e| e.to_string())?;
                    Ok(json!({ "record": version }))
                }
                .await
            }
            Some("restore") => {
                async {
                    let typed = field(&command, "words")?;
                    let this = device_entry(&command, Some("restored"), DeviceKind::DesktopApp)?;
                    // `did`: the words are a recovery's new ones, not master #0 of the identity.
                    let mut flow = match command.get("did").and_then(Value::as_str) {
                        Some(did) => {
                            RestoreFlow::start_of(&executor, &vault, did, typed, &CLOCK, &RANDOM)
                                .await
                        }
                        None => RestoreFlow::start(&executor, &vault, typed, &CLOCK, &RANDOM).await,
                    }
                    .map_err(|e| e.to_string())?;
                    let did = flow.did().to_string();
                    let devices: Vec<Value> = flow
                        .devices()
                        .iter()
                        .map(|d| {
                            json!({
                                "keyId": d.key_id,
                                "name": d.name,
                                "kind": d.kind,
                                "lockOut": d.lock_out,
                            })
                        })
                        .collect();
                    let lock_out: Vec<String> = match command.get("lockOut") {
                        Some(ids) => serde_json::from_value(ids.clone())
                            .map_err(|e| format!("lockOut: {e}"))?,
                        None => flow
                            .devices()
                            .iter()
                            .filter(|d| d.lock_out)
                            .map(|d| d.key_id.clone())
                            .collect(),
                    };
                    let restored = flow
                        .finish(&lock_out, since(&command)?, this)
                        .await
                        .map_err(|e| e.to_string())?;
                    let mut answer = json!({
                        "did": did,
                        "devices": devices,
                        "index": restored.index,
                        "seq": restored.head.seq,
                        "tries": restored.tries,
                        "revoked": restored.revoked,
                        "revokedBefore": restored.revoked_before,
                    });
                    match &restored.enrolled {
                        Ok(enrolled) => {
                            answer["keyId"] = json!(enrolled.key_id);
                            answer["pushes"] = pushes(&enrolled.pushes);
                            answer["record"] = written(&enrolled.record);
                        }
                        Err(e) => answer["enrolled"] = json!({ "error": e.to_string() }),
                    }
                    Ok(answer)
                }
                .await
            }
            Some("open") => {
                async {
                    let did = field(&command, "did")?;
                    let store = field(&command, "store")?;
                    let kind = match command["bot"].as_bool() {
                        Some(true) => OfferKind::Bot,
                        _ => OfferKind::Node,
                    };
                    let flow =
                        LinkFlow::open(&executor, &vault, did, kind, None, store, &CLOCK, &RANDOM)
                            .await
                            .map_err(|e| e.to_string())?;
                    let answer = json!({
                        "link": flow.link(),
                        "offerString": flow.offer_string(),
                        "offerId": flow.offer_id(),
                    });
                    link = Some((flow, DeviceKind::Server));
                    claimed = None;
                    Ok(answer)
                }
                .await
            }
            Some("scan") => {
                async {
                    let did = field(&command, "did")?;
                    let store = field(&command, "store")?;
                    let device = DeviceString::parse(field(&command, "device")?)
                        .map_err(|e| e.to_string())?;
                    let flow = LinkFlow::scan(
                        &executor,
                        &vault,
                        did,
                        OfferKind::Device,
                        &device,
                        store,
                        &CLOCK,
                        &RANDOM,
                    )
                    .await
                    .map_err(|e| e.to_string())?;
                    let answer = json!({ "offerId": flow.offer_id() });
                    link = Some((flow, DeviceKind::DesktopApp));
                    claimed = None;
                    Ok(answer)
                }
                .await
            }
            Some("waitClaim") => {
                async {
                    let (flow, _) = link.as_ref().ok_or("open a link first")?;
                    let claim = flow.wait_for_claim().await.map_err(|e| e.to_string())?;
                    let answer = json!({
                        "matchCode": claim.match_code,
                        "deviceKey": claim.device_key,
                        "hint": claim.hint,
                        "canKeepMaster": claim.can_keep_master,
                    });
                    claimed = Some(claim);
                    Ok(answer)
                }
                .await
            }
            Some("confirm") => {
                async {
                    let (flow, kind) = link.as_ref().ok_or("open a link first")?;
                    let claim = claimed.as_ref().ok_or("wait for the claim first")?;
                    let entry = device_entry(&command, claim.hint.as_deref(), *kind)?;
                    let keep = command["keepMaster"].as_bool().unwrap_or(false);
                    let linked = flow
                        .confirm(claim, entry, keep)
                        .await
                        .map_err(|e| e.to_string())?;
                    // Kept until the add is in: a failed publish can be confirmed again while
                    // the claim is still `claimed`.
                    link = None;
                    claimed = None;
                    Ok(json!({
                        "seq": linked.head.seq,
                        "keyId": linked.key_id,
                        "master": linked.master.map(|m| match m {
                            Ok(id) => json!(id),
                            Err(e) => json!({ "error": e.to_string() }),
                        }),
                        "record": written(&linked.record),
                    }))
                }
                .await
            }
            Some("revoke") => {
                async {
                    let did = field(&command, "did")?;
                    let ids: Vec<String> = serde_json::from_value(command["keyIds"].clone())
                        .map_err(|e| format!("keyIds: {e}"))?;
                    let since = since(&command)?;
                    let revoked = revoke(&executor, &vault, did, &ids, since, &CLOCK, &RANDOM)
                        .await
                        .map_err(|e| e.to_string())?;
                    Ok(json!({ "seq": revoked.head.seq, "record": written(&revoked.record) }))
                }
                .await
            }
            Some("sendMaster") => {
                async {
                    let did = field(&command, "did")?;
                    let key_id = field(&command, "keyId")?;
                    let sent = send_master(&executor, &vault, did, key_id, &CLOCK, &RANDOM)
                        .await
                        .map_err(|e| e.to_string())?;
                    Ok(json!({
                        "id": sent.message_id,
                        "secret": kept_secret(&phrases, &vault, did)?,
                        "record": written(&sent.record),
                    }))
                }
                .await
            }
            Some("prepareDevice") => executor
                .rpc()
                .call("identity.prepareDevice", json!({}))
                .await
                .map_err(|e| e.to_string()),
            Some("takeMaster") if matches!(executor.rpc(), Rpc::Plain(_)) => {
                Err("takeMaster needs a custody connection (`connect` with `custody: true`)".into())
            }
            Some("takeMaster") => match take_master(&executor, &vault, &RANDOM).await {
                Ok(Some(taken)) => Ok(json!({
                    "did": taken.did,
                    "index": taken.index,
                    "record": written(&taken.record),
                    "acked": matches!(taken.ack, Some(Ok(()))),
                })),
                Ok(None) => Ok(Value::Null),
                Err(e) => Err(e.to_string()),
            },
            Some("record") => {
                async {
                    let did = field(&command, "did")?;
                    let opened = record::read(&executor, &vault, did)
                        .await
                        .map_err(|e| e.to_string())?;
                    Ok(opened.map_or(
                        Value::Null,
                        |o| json!({ "version": o.version, "record": o.record }),
                    ))
                }
                .await
            }
            Some("recordDevice") => {
                async {
                    let did = field(&command, "did")?;
                    let key_id = field(&command, "keyId")?;
                    let entry = device_entry(&command, None, DeviceKind::Server)?;
                    let change = Change::Device {
                        key_id: key_id.to_string(),
                        entry,
                    };
                    let version = record::write(&executor, &vault, did, &[change], &RANDOM)
                        .await
                        .map_err(|e| e.to_string())?;
                    Ok(json!({ "record": version }))
                }
                .await
            }
            Some("vrcReceive") => {
                async {
                    let did = field(&command, "did")?;
                    let sealed = field(&command, "sealed")?;
                    let received = vouch::receive(&executor, &vault, &CLOCK, &RANDOM, did, sealed)
                        .await
                        .map_err(|e| e.to_string())?;
                    Ok(json!({ "vrc": received.vrc, "reply": received.reply }))
                }
                .await
            }
            Some("vrcs") => {
                async {
                    let did = field(&command, "did")?;
                    let held = vouch::credentials(&executor, &vault, did)
                        .await
                        .map_err(|e| e.to_string())?;
                    Ok(json!(held))
                }
                .await
            }
            Some("postRequest") => {
                async {
                    let body: DeviceRequestBody = serde_json::from_value(command["body"].clone())
                        .map_err(|e| format!("body: {e}"))?;
                    let id = executor
                        .post_request(&body, None)
                        .await
                        .map_err(|e| e.to_string())?;
                    Ok(json!({ "id": id }))
                }
                .await
            }
            Some("requests") => executor
                .requests(0)
                .await
                .map(|r| json!(r))
                .map_err(|e| e.to_string()),
            Some("answer") => {
                async {
                    let did = field(&command, "did")?;
                    let id = field(&command, "id")?;
                    let listed = executor.requests(0).await.map_err(|e| e.to_string())?;
                    let request = listed
                        .iter()
                        .find(|r| r.id == id)
                        .ok_or("no such request")?;
                    match answer(&executor, &vault, did, request, &CLOCK, &RANDOM)
                        .await
                        .map_err(|e| e.to_string())?
                    {
                        Answered::MasterSent { sent, deleted } => Ok(json!({
                            "answered": "send-master",
                            "id": sent.message_id,
                            "record": written(&sent.record),
                            "deleted": done(&deleted),
                        })),
                        Answered::Revoked { revoked, deleted } => Ok(json!({
                            "answered": "confirm-revoke",
                            "seq": revoked.head.seq,
                            "record": written(&revoked.record),
                            "deleted": done(&deleted),
                        })),
                        Answered::Rotated { rotated, deleted } => Ok(json!({
                            "answered": "confirm-revoke",
                            "seq": rotated.head.seq,
                            "master": rotated.index,
                            "record": written(&rotated.record),
                            "deleted": done(&deleted),
                        })),
                    }
                }
                .await
            }
            Some(
                name @ ("guardians-set" | "guardians-get" | "guardians-accept" | "recover-ask"
                | "guardian-approve" | "recover-record" | "recover" | "cancel" | "pending"),
            ) => {
                recovery_command(
                    name,
                    &command,
                    &executor,
                    &vault,
                    &mut phrases,
                    &mut share_keys,
                )
                .await
            }
            other => Err(format!("unknown command {other:?}")),
        };
        match answer {
            Ok(value) => reply(&mut out, value),
            Err(e) => reply(&mut out, json!({ "error": e })),
        }
    }
}
