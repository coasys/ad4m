//! A test holder over JSON lines, for the `tests/js` identity suite: it runs this crate's flows
//! against a real executor through `ad4m-client`'s WebSocket client, with master keys in a
//! `MemoryVault`. One JSON command per stdin line, one JSON answer per stdout line
//! (`{"error": "…"}` on failure).
//!
//! ```text
//! {"cmd":"connect","url":"http://127.0.0.1:12000","token":""}  -> {"ok":true}
//! {"cmd":"create"}                                              -> {"did","scid","seq"}
//! {"cmd":"open","did":"did:scid:…","store":"http://…"}           -> {"link","offerString","offerId"}
//! {"cmd":"waitClaim"}                                           -> {"matchCode","deviceKey","hint"}
//! {"cmd":"confirm"}                                             -> {"seq"}
//! {"cmd":"revoke","did":"did:scid:…","keyIds":["d2"],"since":ms?} -> {"seq"}
//! {"cmd":"sealMaster","did":"did:scid:…","keyId":"d1"}          -> {"id","secret"}
//! {"cmd":"openBound","did":"…","store":"http://…","device":"coasys:device:1:…"} -> {"offerId","messageId"}
//! {"cmd":"custodyKey"}                                          -> {"enc"}
//! {"cmd":"openSealed","did":"…","message":{…}}                    -> {"did","index","secret"}
//! ```
//!
//! `sealMaster` seals the current master key to the device `keyId`'s `enc` key in the log and
//! writes it to that device's inbox through the executor (`identity.inboxPut`); it answers the
//! secret so a test can compare what the device takes. `openBound` opens an offer bound to the
//! device string's key and pushes its ticket into the device's pre-join inbox; `waitClaim` and
//! `confirm` then follow it as for `open`.
//!
//! `custodyKey` and `openSealed` play a desktop's custody service: a new X25519 key of its own,
//! then a message from `identity.inboxSealed` opened with that key and checked against the log,
//! answering the master key it holds.
//!
//! Build: `cargo build -p ad4m-identity-client --example holder --features ws,test-vault`.

use std::collections::HashMap;
use std::io::{BufRead, Write};

use ad4m_client::ws_rpc::WsRpcClient;
use ad4m_hash_chain::{canonical_json, encode_proof_value, hash_bytes};
use ad4m_identity_client::flows::create::{CreateFlow, CreateScreen};
use ad4m_identity_client::flows::link::{Claimed, LinkFlow};
use ad4m_identity_client::flows::revoke::revoke;
use ad4m_identity_client::{
    Clock, ExecutorRpc, MasterUse, MemoryVault, OsRandom, Secret, SystemClock, Vault, ViaExecutor,
};
use ad4m_identity_core::build::Signer;
use ad4m_identity_core::inbox::{
    check_payload, open, pre_address, seal, sign_payload, Accept, InboxAddress, InboxBody,
};
use ad4m_identity_core::link::{DeviceString, OfferKind, SignedBy};
use ad4m_identity_core::{
    signing_bytes, words, x25519_multikey_of, KelChain, X25519Secret, REQUEST_DOMAIN,
};
use ad4m_ldk::identity::{InboxBind, InboxWrite, RequestBody, SignedRequest};
use serde_json::{json, Value};

static CLOCK: SystemClock = SystemClock;
static RANDOM: OsRandom = OsRandom;

fn field<'a>(command: &'a Value, name: &str) -> Result<&'a str, String> {
    command[name]
        .as_str()
        .ok_or_else(|| format!("the command needs a string `{name}`"))
}

/// The secret of master #0 of each identity this holder made, by DID, kept only as the body of
/// `sealMaster`: sending a master key to a device reads its bytes, which a `Vault` never gives
/// out. Every signature (the payload and the store request) goes through `Vault::unlock`.
type Masters = HashMap<String, Secret<[u8; 32]>>;

async fn create(
    executor: &ViaExecutor<WsRpcClient>,
    vault: &MemoryVault,
    masters: &mut Masters,
) -> Result<Value, String> {
    let (mut flow, screen) = CreateFlow::start(&RANDOM);
    let CreateScreen::ShowWords(words) = screen else {
        return Err("the flow did not show the words".into());
    };
    let parsed = words::parse(&words.expose().join(" ")).map_err(|e| e.to_string())?;
    let master = words::master_key(&words::seed(&parsed), 0).map_err(|e| e.to_string())?;
    let CreateScreen::ConfirmWords { positions } =
        flow.words_written(&RANDOM).map_err(|e| e.to_string())?
    else {
        return Err("the flow did not ask for the words".into());
    };
    let words = words.expose();
    flow.confirm([&words[positions[0] - 1], &words[positions[1] - 1]])
        .map_err(|e| e.to_string())?;
    let created = flow
        .finish(executor, vault)
        .await
        .map_err(|e| e.to_string())?;
    masters.insert(created.did.clone(), Secret::new(master.to_bytes()));
    Ok(json!({ "did": created.did, "scid": created.scid, "seq": created.head.seq }))
}

/// The log of `did` through the executor, and the store the executor accepted its head from.
async fn log_of(
    executor: &ViaExecutor<WsRpcClient>,
    did: &str,
) -> Result<(KelChain, String), String> {
    let events = executor.events(did).await.map_err(|e| e.to_string())?;
    let chain = ad4m_identity_core::fold(&events).map_err(|e| format!("{e:?}"))?;
    let store = executor
        .log(did, 0, false)
        .await
        .map_err(|e| e.to_string())?
        .head
        .ok_or("the executor accepted no head")?
        .store;
    Ok((chain, store))
}

/// The current master's position at `chain`'s head.
fn by_master(chain: &KelChain) -> Result<SignedBy, String> {
    let head = chain.head();
    Ok(SignedBy {
        key_id: chain
            .state()
            .current_master()
            .ok_or("the identity has ended")?
            .id
            .clone(),
        kel_seq: head.seq,
        kel_hash: head.hash.clone(),
    })
}

/// A store request for `method path` with the canonical JSON of `body`, signed by `master`.
fn master_request(
    master: &dyn Signer,
    did: &str,
    store: &str,
    by: &SignedBy,
    method: &str,
    path: &str,
    body: &impl serde::Serialize,
) -> Result<SignedRequest, String> {
    let body = canonical_json(&json!(body)).map_err(|e| e.to_string())?;
    let mut nonce = [0u8; 16];
    rand_core::RngCore::fill_bytes(&mut rand_core::OsRng, &mut nonce);
    let req = RequestBody {
        did: did.to_string(),
        store: store.to_string(),
        key_id: by.key_id.clone(),
        kel_seq: by.kel_seq,
        kel_hash: by.kel_hash.clone(),
        method: method.into(),
        path: path.into(),
        body_hash: hash_bytes(body.as_bytes()),
        nonce: bs58::encode(nonce).into_string(),
        expires: CLOCK.now() + 60,
    };
    let bytes = signing_bytes(REQUEST_DOMAIN, &req).map_err(|e| e.to_string())?;
    let sig = encode_proof_value(&master.sign(&bytes));
    Ok(SignedRequest { req, sig })
}

/// Seals `body` from `master` (at `by`) to the device `to` (its `enc` key `to_enc`) for
/// `address`; `r` is the device string's, for a pre-join address only.
fn sealed_for(
    master: &dyn Signer,
    by: &SignedBy,
    to: &str,
    to_enc: &str,
    address: &InboxAddress,
    r: Option<&str>,
    body: InboxBody,
) -> Result<String, String> {
    let payload = sign_payload(to.into(), body, CLOCK.now(), by.clone(), master)
        .map_err(|e| e.to_string())?;
    seal(to_enc, address, r, &payload, &mut rand_core::OsRng).map_err(|e| e.to_string())
}

/// `sealMaster`: the current master key, sealed to device `key_id`'s `enc` key in the log, into
/// that device's inbox.
async fn seal_master(
    executor: &ViaExecutor<WsRpcClient>,
    vault: &MemoryVault,
    masters: &Masters,
    did: &str,
    key_id: &str,
) -> Result<Value, String> {
    let exported = masters
        .get(did)
        .ok_or("this holder did not make that identity")?;
    let (chain, store) = log_of(executor, did).await?;
    let scid = chain.id().to_string();
    let unlocked = vault
        .unlock(&scid, MasterUse::Link, CLOCK.now())
        .map_err(|e| e.to_string())?;
    let master = unlocked.signer(CLOCK.now()).map_err(|e| e.to_string())?;
    let state = chain.state();
    let device = state.keys.get(key_id).ok_or("the log lists no such key")?;
    let index = state
        .masters
        .iter()
        .position(|m| m.sign == Signer::key(master))
        .ok_or("the log does not list this master key")?;
    let secret = bs58::encode(exported.expose()).into_string();
    let by = by_master(&chain)?;
    let address = InboxAddress::Joined {
        scid: scid.clone(),
        key_id: key_id.to_string(),
    };
    let body = InboxBody::Master {
        did: did.to_string(),
        index: index as u32,
        secret: secret.clone().into(),
    };
    let enc = device
        .enc
        .as_deref()
        .ok_or("the log lists no enc key for it")?;
    let ttl = body.ttl_s();
    let sealed = sealed_for(master, &by, &device.sign, enc, &address, None, body)?;
    let write = InboxWrite {
        sealed: sealed.clone(),
        bind: None,
        ttl: Some(ttl),
    };
    let path = format!("/v1/inbox/{scid}/{key_id}");
    let request = master_request(master, did, &store, &by, "PUT", &path, &write)?;
    let stored = ExecutorRpc::call(
        executor.rpc(),
        "identity.inboxPut",
        json!({ "address": { "scid": scid, "keyId": key_id }, "sealed": sealed, "ttl": ttl, "request": request }),
    )
    .await
    .map_err(|e| e.to_string())?;
    Ok(json!({ "id": stored["id"], "secret": secret }))
}

/// `openSealed`: opens `message` (one entry of `identity.inboxSealed`) with the custody key, as
/// the custody service does, checks it against `did`'s log and answers the master key in it.
async fn open_sealed(
    executor: &ViaExecutor<WsRpcClient>,
    custody: &X25519Secret,
    did: &str,
    message: &Value,
) -> Result<Value, String> {
    let scid = field(message, "scid")?;
    let key_id = field(message, "keyId")?;
    let address = InboxAddress::Joined {
        scid: scid.to_string(),
        key_id: key_id.to_string(),
    };
    let payload =
        open(custody, &address, None, field(message, "sealed")?).map_err(|e| e.to_string())?;
    let (chain, _) = log_of(executor, did).await?;
    let me = chain
        .state()
        .keys
        .get(key_id)
        .ok_or("the log lists no such key")?
        .sign
        .clone();
    match check_payload(&payload, &me, &chain, CLOCK.now()).map_err(|e| e.to_string())? {
        Accept::KeepMaster { .. } => match payload.body {
            InboxBody::Master { did, index, secret } => {
                Ok(json!({ "did": did, "index": index, "secret": secret }))
            }
            _ => Err("the message holds no master key".into()),
        },
        other => Err(format!("the message is no current master key: {other:?}")),
    }
}

/// Pushes `flow`'s ticket into the pre-join inbox of the device string `device`.
async fn push_ticket(
    executor: &ViaExecutor<WsRpcClient>,
    vault: &MemoryVault,
    did: &str,
    device: &DeviceString,
    flow: &LinkFlow<'_, WsRpcClient>,
) -> Result<Value, String> {
    let (chain, store) = log_of(executor, did).await?;
    let unlocked = vault
        .unlock(chain.id(), MasterUse::Link, CLOCK.now())
        .map_err(|e| e.to_string())?;
    let master = unlocked.signer(CLOCK.now()).map_err(|e| e.to_string())?;
    let by = by_master(&chain)?;
    let pre = pre_address(&device.sign, &device.r).map_err(|e| e.to_string())?;
    let ticket = InboxBody::OfferTicket(Box::new(flow.ticket()));
    let sealed = sealed_for(
        master,
        &by,
        &device.sign,
        &device.enc,
        &InboxAddress::Pre(pre.clone()),
        Some(&device.r),
        ticket,
    )?;
    let bind = InboxBind {
        scid: chain.id().to_string(),
        offer_id: flow.offer_id().to_string(),
        sign: device.sign.clone(),
    };
    let write = InboxWrite {
        sealed: sealed.clone(),
        bind: Some(bind.clone()),
        // An offer ticket lives as long as its offer.
        ttl: None,
    };
    let path = format!("/v1/inbox/pre/{pre}");
    let request = master_request(master, did, &store, &by, "PUT", &path, &write)?;
    let stored = ExecutorRpc::call(
        executor.rpc(),
        "identity.inboxPut",
        json!({ "address": { "pre": pre }, "sealed": sealed, "bind": bind, "request": request }),
    )
    .await
    .map_err(|e| e.to_string())?;
    Ok(json!({ "offerId": flow.offer_id(), "messageId": stored["id"] }))
}

#[tokio::main(flavor = "current_thread")]
async fn main() {
    let vault = MemoryVault::new();
    let stdin = std::io::stdin();
    let mut out = std::io::stdout();
    let mut executor: Option<ViaExecutor<WsRpcClient>> = None;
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
            Ok(client) => {
                executor = Some(ViaExecutor::new(client));
                reply(&mut out, json!({ "ok": true }));
            }
            Err(e) => reply(&mut out, json!({ "error": e.to_string() })),
        }
    }
    let executor = executor.expect("connected above");
    let mut link: Option<LinkFlow<'_, WsRpcClient>> = None;
    let mut claimed: Option<Claimed> = None;
    let mut masters = Masters::new();
    let mut custody: Option<X25519Secret> = None;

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
            Some("create") => create(&executor, &vault, &mut masters).await,
            Some("sealMaster") => {
                async {
                    let did = field(&command, "did")?;
                    let key_id = field(&command, "keyId")?;
                    seal_master(&executor, &vault, &masters, did, key_id).await
                }
                .await
            }
            Some("custodyKey") => {
                let mut bytes = [0u8; 32];
                rand_core::RngCore::fill_bytes(&mut rand_core::OsRng, &mut bytes);
                let secret = X25519Secret::from(bytes);
                let enc = x25519_multikey_of(&secret);
                custody = Some(secret);
                Ok(json!({ "enc": enc }))
            }
            Some("openSealed") => {
                async {
                    let key = custody.as_ref().ok_or("make a custody key first")?;
                    let did = field(&command, "did")?;
                    open_sealed(&executor, key, did, &command["message"]).await
                }
                .await
            }
            Some("openBound") => {
                async {
                    let did = field(&command, "did")?;
                    let store = field(&command, "store")?;
                    let device = DeviceString::parse(field(&command, "device")?)
                        .map_err(|e| e.to_string())?;
                    let flow = LinkFlow::open(
                        &executor,
                        &vault,
                        did,
                        OfferKind::Device,
                        Some(&device),
                        store,
                        &CLOCK,
                        &RANDOM,
                    )
                    .await
                    .map_err(|e| e.to_string())?;
                    let answer = push_ticket(&executor, &vault, did, &device, &flow).await?;
                    link = Some(flow);
                    claimed = None;
                    Ok(answer)
                }
                .await
            }
            Some("open") => {
                async {
                    let did = field(&command, "did")?;
                    let store = field(&command, "store")?;
                    let flow = LinkFlow::open(
                        &executor,
                        &vault,
                        did,
                        OfferKind::Node,
                        None,
                        store,
                        &CLOCK,
                        &RANDOM,
                    )
                    .await
                    .map_err(|e| e.to_string())?;
                    let answer = json!({
                        "link": flow.link(),
                        "offerString": flow.offer_string(),
                        "offerId": flow.offer_id(),
                    });
                    link = Some(flow);
                    claimed = None;
                    Ok(answer)
                }
                .await
            }
            Some("waitClaim") => {
                async {
                    let flow = link.as_ref().ok_or("open a link first")?;
                    let claim = flow.wait_for_claim().await.map_err(|e| e.to_string())?;
                    let answer = json!({
                        "matchCode": claim.match_code,
                        "deviceKey": claim.device_key,
                        "hint": claim.hint,
                    });
                    claimed = Some(claim);
                    Ok(answer)
                }
                .await
            }
            Some("confirm") => {
                async {
                    let flow = link.as_ref().ok_or("open a link first")?;
                    let claim = claimed.as_ref().ok_or("wait for the claim first")?;
                    let head = flow.confirm(claim).await.map_err(|e| e.to_string())?;
                    // Kept until the add is in: a failed publish can be confirmed again while
                    // the claim is still `claimed`.
                    link = None;
                    claimed = None;
                    Ok(json!({ "seq": head.seq }))
                }
                .await
            }
            Some("revoke") => {
                async {
                    let did = field(&command, "did")?;
                    let ids: Vec<String> = serde_json::from_value(command["keyIds"].clone())
                        .map_err(|e| format!("keyIds: {e}"))?;
                    let since = command["since"].as_u64();
                    let head = revoke(&executor, &vault, did, &ids, since, &CLOCK)
                        .await
                        .map_err(|e| e.to_string())?;
                    Ok(json!({ "seq": head.seq }))
                }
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
