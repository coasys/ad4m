//! The Rust port's acceptance tests: the same cases as `../tests/language.test.ts`,
//! run natively against a real `identity-store` process on a temporary SQLite file. The host's
//! `httpFetch` is a plain HTTP/1.1 client that records every call; the test person's apps are
//! `identity-store/examples/test_agent.rs`.

use std::cell::RefCell;
use std::io::{BufRead, BufReader, Read, Write};
use std::net::TcpStream;
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};
use std::rc::Rc;
use std::sync::OnceLock;
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

use ad4m_hash_chain::{decode_ed25519_multikey, encode_ed25519_multikey, sha256};
use ad4m_ldk::identity::{
    AgentRecord, AgentRecordProof, AppendRequest, DeviceRequestBody, ForbiddenReason,
    IdentityErrorCode, InboxAddress, InboxAuth, InboxBind, InboxWrite, InboxWriter, PostedRequest,
    PreInboxAuth, SealedRecord, SignedOffer, SignedRequest, StoredRecord, LOG_PAGE_EVENTS,
    MAX_LOG_PAGE_BYTES,
};
use ad4m_ldk::prelude::{Expression, ExpressionProof, LanguageError, LanguageResult};
use centralized_agent_language::agents::{self, AgentKey};
use centralized_agent_language::store::{
    encode_header, Http, HttpFailure, HttpReply, Store, MAX_REPLY_BYTES, PRE_INBOX_HEADER,
    REQUEST_HEADER,
};
use ed25519_dalek::{Signer, SigningKey, Verifier, VerifyingKey};
use futures::executor::block_on;
use serde_json::{json, Value};

fn root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../..")
}

/// Where `build` puts the store: `IDENTITY_STORE_TARGET`, else the `CARGO_TARGET_DIR` that the
/// `cargo build` in `build` inherits (relative to the repo root, where that build runs), else
/// the repo root's `target`.
fn target_dir(store_target: Option<String>, cargo_target: Option<String>) -> PathBuf {
    let set = |v: Option<String>| v.filter(|v| !v.is_empty()).map(PathBuf::from);
    match set(store_target).or_else(|| set(cargo_target)) {
        Some(dir) if dir.is_absolute() => dir,
        Some(dir) => root().join(dir),
        None => root().join("target"),
    }
}

fn bin(name: &str) -> PathBuf {
    target_dir(
        std::env::var("IDENTITY_STORE_TARGET").ok(),
        std::env::var("CARGO_TARGET_DIR").ok(),
    )
    .join("debug")
    .join(name)
}

#[test]
fn the_store_binary_is_looked_for_where_cargo_builds_it() {
    let root = root();
    assert_eq!(target_dir(None, None), root.join("target"));
    assert_eq!(target_dir(None, Some(String::new())), root.join("target"));
    assert_eq!(
        target_dir(None, Some("/elsewhere/target".into())),
        PathBuf::from("/elsewhere/target")
    );
    assert_eq!(
        target_dir(None, Some("build/target".into())),
        root.join("build/target")
    );
    assert_eq!(
        target_dir(Some("/store".into()), Some("/elsewhere".into())),
        PathBuf::from("/store")
    );
}

/// Builds the store and the helper once per test binary (a no-op when up to date).
fn build() {
    static BUILT: OnceLock<()> = OnceLock::new();
    BUILT.get_or_init(|| {
        let cargo = std::env::var("CARGO").unwrap_or_else(|_| "cargo".into());
        let status = Command::new(cargo)
            .args([
                "build",
                "-q",
                "-p",
                "identity-store",
                "--bins",
                "--examples",
            ])
            .current_dir(root())
            .status()
            .expect("cargo runs");
        assert!(status.success(), "cargo build -p identity-store failed");
    });
}

fn now_s() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_secs()
}

/// A running `identity-store serve`.
struct StoreProcess {
    child: Child,
    url: String,
    key: String,
    dir: tempfile::TempDir,
}

impl StoreProcess {
    fn start() -> StoreProcess {
        build();
        let dir = tempfile::tempdir().unwrap();
        let mut child = Command::new(bin("identity-store"))
            .arg("serve")
            .env("IDENTITY_STORE_DB", dir.path().join("store.sqlite"))
            .env("IDENTITY_STORE_KEY", dir.path().join("store-key"))
            .env("IDENTITY_STORE_LISTEN", "127.0.0.1:0")
            .env("POW_BITS", "8")
            // The identity bucket has its own store tests; here it would only stop the cases
            // that make many writes for one person.
            .env("IDENTITY_BURST", "1000")
            // Every person here starts a log with no vouching note, all from 127.0.0.1: the
            // brake's buckets have their own store tests, so they are set high.
            .env("BRAKE_ADDR_BURST", "100000")
            .env("BRAKE_GLOBAL_PER_HOUR", "100000")
            .stdout(Stdio::piped())
            .spawn()
            .expect("identity-store starts");
        let mut line = String::new();
        BufReader::new(child.stdout.take().unwrap())
            .read_line(&mut line)
            .unwrap();
        let mut words = line.split_whitespace();
        let url = words
            .nth(3)
            .expect("the listening line names the URL")
            .to_string();
        let key = words
            .nth(1)
            .expect("the listening line names the key")
            .to_string();
        StoreProcess {
            child,
            url,
            key,
            dir,
        }
    }

    fn db(&self) -> PathBuf {
        self.dir.path().join("store.sqlite")
    }

    /// The store key's `did:key`: the `store` its signed requests name.
    fn did(&self) -> String {
        format!("did:key:{}", self.key)
    }
}

impl Drop for StoreProcess {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// The test person's apps over JSON lines.
struct Apps {
    child: Child,
    stdin: ChildStdin,
    stdout: BufReader<ChildStdout>,
}

impl Apps {
    fn start() -> Apps {
        build();
        let mut child = Command::new(bin("examples/test_agent"))
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .expect("test_agent starts");
        let stdin = child.stdin.take().unwrap();
        let stdout = BufReader::new(child.stdout.take().unwrap());
        Apps {
            child,
            stdin,
            stdout,
        }
    }

    fn run(&mut self, op: &str, fields: Value) -> Value {
        match self.try_run(op, fields) {
            Ok(value) => value,
            Err(error) => panic!("test_agent {op}: {error}"),
        }
    }

    /// One op: its answer, or the error text the agent returned as JSON.
    fn try_run(&mut self, op: &str, fields: Value) -> Result<Value, String> {
        let mut request = fields;
        request["op"] = json!(op);
        writeln!(self.stdin, "{request}").unwrap();
        self.stdin.flush().unwrap();
        let mut line = String::new();
        self.stdout.read_line(&mut line).unwrap();
        let answer: Value = serde_json::from_str(&line).unwrap();
        match answer.get("error") {
            Some(error) => Err(error.as_str().unwrap_or_default().to_string()),
            None => Ok(answer["ok"].clone()),
        }
    }

    /// A signed request of `name` by `signer` for `method path` with `body` sent as its JCS,
    /// for the store `server`.
    #[allow(clippy::too_many_arguments)]
    fn signed(
        &mut self,
        server: &StoreProcess,
        name: &str,
        signer: &str,
        key_id: Option<&str>,
        method: &str,
        path: &str,
        body: Option<&Value>,
    ) -> SignedRequest {
        let body = body
            .map(|b| ad4m_hash_chain::canonical_json(b).unwrap())
            .unwrap_or_default();
        let mut fields = json!({
            "name": name, "signer": signer, "method": method, "path": path,
            "body": body, "expires": now_s() + 120, "store": server.did(),
        });
        if let Some(id) = key_id {
            fields["keyId"] = json!(id);
        }
        serde_json::from_value(self.run("request", fields)).unwrap()
    }

    fn offer(&mut self, name: &str) -> (Value, String) {
        let answer = self.run(
            "offer",
            json!({ "name": name, "kind": "device", "ttl": 300, "now": now_s() }),
        );
        (
            answer["offer"].clone(),
            answer["s"].as_str().unwrap().to_string(),
        )
    }
}

impl Drop for Apps {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// One call the host's `httpFetch` made.
#[derive(Clone, Debug)]
struct Recorded {
    url: String,
    method: String,
    headers: serde_json::Map<String, Value>,
    body: String,
    /// The `maxBytes` the language asked for.
    max_bytes: usize,
}

/// The host's `httpFetch`: HTTP/1.1 over a TCP stream, recording each call. Like the executor's,
/// it refuses a reply body past `maxBytes` ([`HttpFailure::TooLarge`]) unless `ignores_max` is
/// set (a host older than the limit).
#[derive(Clone, Default)]
struct Host {
    ignores_max: Rc<std::cell::Cell<bool>>,
    calls: Rc<RefCell<Vec<Recorded>>>,
    url: Rc<RefCell<String>>,
    /// Fixed replies for URL prefixes (an `https://` base: the suite has no TLS; or one path
    /// of the real store, to stand in for a hostile one).
    remotes: Rc<RefCell<Vec<(String, HttpReply)>>>,
    /// The `storeKeys` setting.
    keys: Rc<RefCell<Vec<String>>>,
    /// Told once each real request has been written to the store, so a test that waits for a
    /// long poll to be on its way needs no sleep.
    sent: Rc<RefCell<Option<std::sync::mpsc::Sender<()>>>>,
}

fn fetch_blocking(
    url: &str,
    method: &str,
    headers_json: &str,
    body: &str,
    sent: Option<&std::sync::mpsc::Sender<()>>,
) -> Result<HttpReply, String> {
    let rest = url.strip_prefix("http://").ok_or("http only")?;
    let split = rest.find('/').unwrap_or(rest.len());
    let (authority, path) = rest.split_at(split);
    let path = if path.is_empty() { "/" } else { path };
    let mut stream = TcpStream::connect(authority).map_err(|e| e.to_string())?;
    stream
        .set_read_timeout(Some(Duration::from_secs(10)))
        .map_err(|e| e.to_string())?;
    let headers: serde_json::Map<String, Value> = if headers_json.is_empty() {
        serde_json::Map::new()
    } else {
        serde_json::from_str(headers_json).map_err(|e| e.to_string())?
    };
    let mut request = format!(
        "{method} {path} HTTP/1.1\r\nHost: {authority}\r\nConnection: close\r\nContent-Length: {}\r\n",
        body.len()
    );
    for (name, value) in &headers {
        request.push_str(&format!(
            "{name}: {}\r\n",
            value.as_str().unwrap_or_default()
        ));
    }
    request.push_str("\r\n");
    request.push_str(body);
    stream
        .write_all(request.as_bytes())
        .map_err(|e| e.to_string())?;
    if let Some(sent) = sent {
        let _ = sent.send(());
    }
    let mut raw = Vec::new();
    stream.read_to_end(&mut raw).map_err(|e| e.to_string())?;
    let text = String::from_utf8(raw).map_err(|e| e.to_string())?;
    let (head, rest) = text.split_once("\r\n\r\n").ok_or("no header end")?;
    let status: u16 = head
        .split_whitespace()
        .nth(1)
        .and_then(|s| s.parse().ok())
        .ok_or("no status")?;
    let chunked = head.lines().any(|l| {
        l.to_ascii_lowercase()
            .starts_with("transfer-encoding: chunked")
    });
    let body = if chunked {
        dechunk(rest)?
    } else {
        rest.to_string()
    };
    Ok(HttpReply { status, body })
}

fn dechunk(mut rest: &str) -> Result<String, String> {
    let mut out = String::new();
    loop {
        let (size, after) = rest.split_once("\r\n").ok_or("bad chunk")?;
        let size = usize::from_str_radix(size.trim(), 16).map_err(|e| e.to_string())?;
        if size == 0 {
            return Ok(out);
        }
        out.push_str(after.get(..size).ok_or("short chunk")?);
        rest = after.get(size + 2..).ok_or("short chunk")?;
    }
}

impl Http for Host {
    async fn fetch(
        &self,
        url: &str,
        method: &str,
        headers_json: &str,
        body: &str,
        max_bytes: usize,
    ) -> Result<HttpReply, HttpFailure> {
        self.calls.borrow_mut().push(Recorded {
            url: url.to_string(),
            method: method.to_string(),
            headers: serde_json::from_str(headers_json).unwrap_or_default(),
            body: body.to_string(),
            max_bytes,
        });
        let reply = self
            .remotes
            .borrow()
            .iter()
            .find(|(base, _)| {
                url.strip_prefix(base.as_str())
                    .is_some_and(|rest| rest.is_empty() || rest.starts_with(['/', '?']))
            })
            .map(|(_, reply)| reply.clone());
        let reply = match reply {
            Some(reply) => reply,
            None => {
                let sent = self.sent.borrow();
                fetch_blocking(url, method, headers_json, body, sent.as_ref())
                    .map_err(HttpFailure::Failed)?
            }
        };
        if reply.body.len() > max_bytes && !self.ignores_max.get() {
            return Err(HttpFailure::TooLarge);
        }
        Ok(reply)
    }
}

impl Host {
    /// A host whose settings name the store at `url` and trust no store key.
    fn on(url: &str) -> (Host, Store<Host>) {
        let host = Host::default();
        *host.url.borrow_mut() = url.to_string();
        let (url, keys) = (host.url.clone(), host.keys.clone());
        // The language's settings JSON, as the executor fills it.
        let store = Store::new(host.clone(), move || {
            centralized_agent_language::store::store_settings_from(
                &json!({ "storeUrl": url.borrow().clone(), "storeKeys": keys.borrow().clone() })
                    .to_string(),
            )
        });
        (host, store)
    }

    /// A host whose settings name `server` and trust its store key.
    fn of(server: &StoreProcess) -> (Host, Store<Host>) {
        let (host, store) = Host::on(&server.url);
        host.keys.borrow_mut().push(server.key.clone());
        (host, store)
    }

    fn last(&self) -> Recorded {
        self.calls.borrow().last().unwrap().clone()
    }

    /// Answers calls under the `https://` `base` with `reply`.
    fn serve(&self, base: &str, reply: HttpReply) {
        self.remotes.borrow_mut().push((base.to_string(), reply));
    }
}

/// The agent the host runs the language for: an Ed25519 key from a label, and the time its
/// signed expressions carry (the system's, or a fixed instant in unix milliseconds, for a
/// pinned fixture). The clock the language reads (`now_ms`, a record's version) is always the
/// system's: the store refuses a version past its own clock.
struct TestAgentKey(SigningKey, Option<u64>);

impl TestAgentKey {
    fn new(label: &str) -> Self {
        TestAgentKey(SigningKey::from_bytes(&sha256(label.as_bytes())), None)
    }

    fn at(label: &str, now_ms: u64) -> Self {
        TestAgentKey(
            SigningKey::from_bytes(&sha256(label.as_bytes())),
            Some(now_ms),
        )
    }
}

impl AgentKey for TestAgentKey {
    fn did(&self) -> LanguageResult<String> {
        Ok(format!(
            "did:key:{}",
            encode_ed25519_multikey(self.0.verifying_key().as_bytes())
        ))
    }
    fn sign(&self, bytes: &[u8]) -> LanguageResult<Vec<u8>> {
        Ok(self.0.sign(bytes).to_bytes().to_vec())
    }
    fn now_ms(&self) -> u64 {
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_millis() as u64
    }
    /// As the executor's `create_signed_expression` (`rust-executor/src/agent/mod.rs`) signs for
    /// the host's `createSignedExpression`: data with sorted keys, a millisecond UTC timestamp,
    /// the hex Ed25519 signature of `hash_data_and_timestamp`.
    fn signed_expression(&self, data: &Value) -> LanguageResult<Expression> {
        let data = sorted(data);
        let timestamp = agents::iso_time_ms(self.1.unwrap_or_else(|| self.now_ms()));
        let signature = self.0.sign(&hash_data_and_timestamp(&data, &timestamp));
        let did = self.did()?;
        Ok(Expression {
            author: did.clone(),
            timestamp,
            data,
            proof: ExpressionProof {
                signature: hex(&signature.to_bytes()),
                key: format!("{did}#{}", &did["did:key:".len()..]),
                valid: None,
                invalid: None,
                record: None,
            },
        })
    }
}

/// `serde_json::Value` with every object's keys sorted, as the executor's `sort_json_value`.
fn sorted(value: &Value) -> Value {
    match value {
        Value::Object(map) => {
            let mut keys: Vec<&String> = map.keys().collect();
            keys.sort();
            Value::Object(
                keys.into_iter()
                    .map(|k| (k.clone(), sorted(&map[k])))
                    .collect(),
            )
        }
        Value::Array(items) => Value::Array(items.iter().map(sorted).collect()),
        other => other.clone(),
    }
}

/// The executor's `hash_data_and_timestamp` (`rust-executor/src/agent/signatures.rs`):
/// sha256 of `serde_json::to_vec(data)` followed by the RFC 3339 millisecond timestamp.
fn hash_data_and_timestamp(data: &Value, timestamp: &str) -> [u8; 32] {
    let mut bytes = serde_json::to_vec(data).unwrap();
    bytes.extend_from_slice(timestamp.as_bytes());
    sha256(&bytes)
}

fn hex(bytes: &[u8]) -> String {
    bytes.iter().map(|b| format!("{b:02x}")).collect()
}

fn unhex(text: &str) -> Option<Vec<u8>> {
    if !text.len().is_multiple_of(2) {
        return None;
    }
    (0..text.len())
        .step_by(2)
        .map(|i| u8::from_str_radix(text.get(i..i + 2)?, 16).ok())
        .collect()
}

/// The check the executor runs on every expression a language answers
/// (`LanguageController::verify_expression_proof`, then `agent::signatures::verify`): sort the
/// data's keys, hex-decode `proof.signature`, and verify `hash_data_and_timestamp(data,
/// timestamp)` under the key of the did:key `author`. The executor re-renders the timestamp it
/// parses as RFC 3339 with milliseconds and `Z`; this check takes only a timestamp already in
/// that form.
fn executor_verifies(expression: &Expression) -> bool {
    let canonical = expression.timestamp.len() == 24
        && expression.timestamp.ends_with('Z')
        && expression.timestamp.as_bytes()[19] == b'.';
    let Some(key) = expression
        .author
        .strip_prefix("did:key:")
        .and_then(decode_ed25519_multikey)
        .and_then(|k| VerifyingKey::from_bytes(&k).ok())
    else {
        return false;
    };
    let Some(sig) = unhex(&expression.proof.signature)
        .and_then(|s| <[u8; 64]>::try_from(s).ok())
        .map(|s| ed25519_dalek::Signature::from_bytes(&s))
    else {
        return false;
    };
    let message = hash_data_and_timestamp(&sorted(&expression.data), &expression.timestamp);
    canonical && key.verify(&message, &sig).is_ok()
}

fn refusal<T: std::fmt::Debug>(result: LanguageResult<T>) -> IdentityErrorCode {
    let error: LanguageError = result.expect_err("the call refuses");
    IdentityErrorCode::from_language_error(&error)
        .unwrap_or_else(|| panic!("no refusal in {error}"))
}

fn append_req(events: Vec<Value>) -> AppendRequest {
    AppendRequest {
        events,
        vouch: None,
        pow: None,
    }
}

/// The append of person `p`'s event #0, with the proof of work the store asks for: the party
/// that builds #0 reads `GET /v1/pow`'s challenge and bits and solves over them.
fn incept_req(store: &Store<Host>, p: &Value) -> AppendRequest {
    let params = block_on(store.pow_params()).unwrap();
    let solved = ad4m_identity_core::pow::solve(
        p["scid"].as_str().unwrap(),
        &params.challenge.nonce,
        params.bits,
    );
    AppendRequest {
        events: vec![p["incept"].clone()],
        vouch: None,
        pow: Some(ad4m_ldk::identity::Pow {
            nonce: solved.nonce,
            bits: solved.bits,
            challenge: solved.challenge,
        }),
    }
}

/// Publishes a fresh person through the language.
fn person(apps: &mut Apps, store: &Store<Host>, name: &str) -> Value {
    let p = apps.run("person", json!({ "name": name }));
    block_on(store.append(p["did"].as_str().unwrap(), &incept_req(store, &p))).unwrap();
    p
}

/// Links device `label` through the language: offer, claim, add.
fn link(apps: &mut Apps, store: &Store<Host>, name: &str, did: &str, label: &str) {
    let (offer, s) = apps.offer(name);
    link_with(apps, store, name, did, label, offer, s);
}

/// Links `label` as a bot, through the language.
fn link_bot(apps: &mut Apps, store: &Store<Host>, name: &str, did: &str, label: &str) {
    let answer = apps.run(
        "offer",
        json!({ "name": name, "kind": "bot", "ttl": 300, "now": now_s() }),
    );
    let s = answer["s"].as_str().unwrap().to_string();
    link_with(apps, store, name, did, label, answer["offer"].clone(), s);
}

/// Claims `offer` (with secret `s`) as `label` and appends the `add` that spends it.
fn link_with(
    apps: &mut Apps,
    store: &Store<Host>,
    name: &str,
    did: &str,
    label: &str,
    offer: Value,
    s: String,
) {
    let offer_id = offer["offer"]["offerId"].as_str().unwrap().to_string();
    block_on(store.open_offer(&serde_json::from_value(offer.clone()).unwrap())).unwrap();
    let claim = apps.run(
        "claim",
        json!({ "name": name, "device": label, "offerId": offer_id, "s": s }),
    );
    block_on(store.claim_offer(
        did,
        &offer_id,
        &serde_json::from_value(claim.clone()).unwrap(),
    ))
    .unwrap();
    let add = apps.run(
        "add",
        json!({ "name": name, "offer": offer, "claim": claim, "claimedAt": now_s() }),
    );
    block_on(store.append(did, &append_req(vec![add.clone()]))).unwrap();
    apps.run("push", json!({ "name": name, "event": add }));
}

#[test]
fn the_log_calls_answer_and_refuse_as_the_store_does() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (_host, store) = Host::of(&server);
    let alice = apps.run("person", json!({ "name": "alice log" }));
    let did = alice["did"].as_str().unwrap();

    assert!(block_on(store.head(did)).unwrap().is_none());
    assert!(block_on(store.log(did, 0)).unwrap().is_none());
    // #0 with no proof is refused (`403 pow`); with the proof the store takes it.
    assert!(matches!(
        refusal(block_on(
            store.append(did, &append_req(vec![alice["incept"].clone()]))
        )),
        IdentityErrorCode::Forbidden { .. }
    ));
    let head = block_on(store.append(did, &incept_req(&store, &alice))).unwrap();
    assert_eq!(head.seq, 0);
    assert_eq!(head.store, format!("did:key:{}", server.key));
    assert_eq!(block_on(store.head(did)).unwrap(), Some(head.clone()));
    let page = block_on(store.log(did, 0)).unwrap().unwrap();
    assert_eq!(page.events, vec![alice["incept"].clone()]);
    assert!(!page.vouched);

    // A repeat of #0 as it was (with its proof) gets the head.
    assert_eq!(
        refusal(block_on(store.append(did, &incept_req(&store, &alice)))),
        IdentityErrorCode::Conflict { head }
    );
    assert_eq!(
        refusal(block_on(
            store.append(did, &append_req(vec![alice["incept"].clone(); 33]))
        )),
        IdentityErrorCode::Invalid {
            // The store's code, then its detail (`refusal_of`).
            reason: "too-many-events: an append carries at most 32 events".into()
        }
    );
    let bob = apps.run("person", json!({ "name": "bob log" }));
    let bob_did = bob["did"].as_str().unwrap();
    let mut vouched = append_req(vec![bob["incept"].clone()]);
    vouched.vouch = Some("tok".into());
    assert_eq!(
        refusal(block_on(store.append(bob_did, &vouched))),
        IdentityErrorCode::Unavailable
    );
    let mut wrong_pow = append_req(vec![bob["incept"].clone()]);
    wrong_pow.pow = Some(ad4m_ldk::identity::Pow {
        nonce: "11111111111111111111111".into(),
        bits: 8,
        challenge: String::new(),
    });
    assert!(matches!(
        refusal(block_on(store.append(bob_did, &wrong_pow))),
        IdentityErrorCode::Forbidden { .. }
    ));
    assert_eq!(
        refusal(block_on(store.head("did:key:z6Mk"))),
        IdentityErrorCode::Invalid {
            reason: "did".into()
        }
    );

    let d1 = alice["incept"]["add"][0]["sign"].as_str().unwrap();
    let entry = block_on(store.key_owner(d1, 0)).unwrap().unwrap();
    assert_eq!(entry.did, did);
    assert_eq!(entry.key_id, "d1");
    assert!(
        block_on(store.key_owner("z6MkpTHR8VNsBxYAAWHut2Geadd9jSwuBV8xRoAnwWsdvktH", 0))
            .unwrap()
            .is_none()
    );
    assert!(matches!(
        refusal(block_on(store.key_owner(d1, 9))),
        IdentityErrorCode::Invalid { .. }
    ));
    assert_eq!(block_on(store.pow_params()).unwrap().bits, 8);
}

#[test]
fn a_key_index_wait_answers_within_a_second_of_the_append() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (_host, store) = Host::of(&server);
    let name = "carol wait";
    let p = person(&mut apps, &store, name);
    let did = p["did"].as_str().unwrap().to_string();
    let (offer, s) = apps.offer(name);
    let offer_id = offer["offer"]["offerId"].as_str().unwrap().to_string();
    block_on(store.open_offer(&serde_json::from_value(offer.clone()).unwrap())).unwrap();
    let device = apps.run("device", json!({ "label": "carol phone" }));
    let claim = apps.run(
        "claim",
        json!({ "name": name, "device": "carol phone", "offerId": offer_id, "s": s }),
    );
    block_on(store.claim_offer(
        &did,
        &offer_id,
        &serde_json::from_value(claim.clone()).unwrap(),
    ))
    .unwrap();

    let url = server.url.clone();
    let key = device["sign"].as_str().unwrap().to_string();
    let waiting = std::thread::spawn(move || {
        let (_host, store) = Host::on(&url);
        let entry = block_on(store.key_owner(&key, 8)).unwrap();
        (entry, Instant::now())
    });
    std::thread::sleep(Duration::from_millis(300));
    let add = apps.run(
        "add",
        json!({ "name": name, "offer": offer, "claim": claim, "claimedAt": now_s() }),
    );
    let appended = Instant::now();
    block_on(store.append(&did, &append_req(vec![add]))).unwrap();
    let (entry, at) = waiting.join().unwrap();
    assert_eq!(entry.unwrap().key_id, "d2");
    assert!(at.duration_since(appended) < Duration::from_secs(1));
}

#[test]
fn the_offer_calls_answer_and_refuse_as_the_store_does() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (_host, store) = Host::of(&server);
    let name = "dave offers";
    let p = person(&mut apps, &store, name);
    let did = p["did"].as_str().unwrap().to_string();
    let scid = p["scid"].as_str().unwrap().to_string();

    let (offer, s) = apps.offer(name);
    let signed_offer = serde_json::from_value(offer.clone()).unwrap();
    let offer_id = offer["offer"]["offerId"].as_str().unwrap().to_string();
    assert_eq!(
        block_on(store.open_offer(&signed_offer)).unwrap().offer_id,
        offer_id
    );
    assert!(matches!(
        refusal(block_on(store.open_offer(&signed_offer))),
        IdentityErrorCode::Invalid { .. }
    ));
    let list_path = format!("/v1/offers/{scid}");
    let req = apps.signed(&server, name, "master", None, "GET", &list_path, None);
    let listed = block_on(store.list_offers(&did, &req, 0)).unwrap();
    assert_eq!(listed.len(), 1);
    assert_eq!(serde_json::to_value(&listed[0].offer).unwrap(), offer);
    let by_device = apps.signed(&server, name, "d1", Some("d1"), "GET", &list_path, None);
    assert_eq!(
        refusal(block_on(store.list_offers(&did, &by_device, 0))),
        IdentityErrorCode::Forbidden {
            reason: ad4m_ldk::identity::ForbiddenReason::Signer
        }
    );

    let wrong = apps.run(
        "claim",
        json!({ "name": name, "device": "dave phone", "offerId": offer_id,
        "s": "11111111111111111111111111111111" }),
    );
    assert_eq!(
        refusal(block_on(store.claim_offer(
            &did,
            &offer_id,
            &serde_json::from_value(wrong).unwrap()
        ))),
        IdentityErrorCode::Forbidden {
            reason: ad4m_ldk::identity::ForbiddenReason::Secret
        }
    );
    let claim = apps.run(
        "claim",
        json!({ "name": name, "device": "dave phone", "offerId": offer_id, "s": s,
        "canKeepMaster": true }),
    );
    let typed_claim = serde_json::from_value(claim.clone()).unwrap();
    let receipt = block_on(store.claim_offer(&did, &offer_id, &typed_claim)).unwrap();
    assert_eq!(receipt.state, "claimed");
    assert_eq!(receipt.expires, offer["offer"]["expires"].as_u64().unwrap());
    let phone = apps.run("device", json!({ "label": "dave phone" }));
    let phone_key = phone["sign"].as_str().unwrap();
    assert_eq!(
        block_on(store.offer_state(&did, &offer_id, phone_key, 0))
            .unwrap()
            .state,
        "claimed"
    );
    let stranger = apps.run("device", json!({ "label": "dave stranger" }));
    assert_eq!(
        refusal(block_on(store.offer_state(
            &did,
            &offer_id,
            stranger["sign"].as_str().unwrap(),
            0
        ))),
        IdentityErrorCode::NotFound
    );

    let (open, _) = apps.offer(name);
    block_on(store.open_offer(&serde_json::from_value(open.clone()).unwrap())).unwrap();
    let unclaimed = apps.run(
        "add",
        json!({ "name": name, "offer": open, "claim": claim, "claimedAt": now_s() }),
    );
    assert_eq!(
        refusal(block_on(store.append(&did, &append_req(vec![unclaimed])))),
        IdentityErrorCode::Forbidden {
            reason: ad4m_ldk::identity::ForbiddenReason::Claim
        }
    );

    let add = apps.run(
        "add",
        json!({ "name": name, "offer": offer, "claim": claim, "claimedAt": now_s() }),
    );
    assert_eq!(
        block_on(store.append(&did, &append_req(vec![add.clone()])))
            .unwrap()
            .seq,
        1
    );
    apps.run("push", json!({ "name": name, "event": add }));
    let progress = block_on(store.offer_state(&did, &offer_id, phone_key, 0)).unwrap();
    assert_eq!((progress.state.as_str(), progress.seq), ("spent", Some(1)));
    assert_eq!(
        refusal(block_on(store.claim_offer(&did, &offer_id, &typed_claim))),
        IdentityErrorCode::Gone {
            state: "spent".into()
        }
    );
    let cancel_path = format!("/v1/offers/{scid}/{offer_id}");
    let req = apps.signed(&server, name, "master", None, "DELETE", &cancel_path, None);
    assert_eq!(
        refusal(block_on(store.cancel_offer(&did, &offer_id, &req))),
        IdentityErrorCode::NotFound
    );
    let open_id = open["offer"]["offerId"].as_str().unwrap();
    let req = apps.signed(
        &server,
        name,
        "master",
        None,
        "DELETE",
        &format!("/v1/offers/{scid}/{open_id}"),
        None,
    );
    block_on(store.cancel_offer(&did, open_id, &req)).unwrap();

    let (third, third_s) = apps.offer(name);
    let third_id = third["offer"]["offerId"].as_str().unwrap().to_string();
    block_on(store.open_offer(&serde_json::from_value(third).unwrap())).unwrap();
    let taken = apps.run(
        "claim",
        json!({ "name": name, "device": "dave phone", "offerId": third_id, "s": third_s }),
    );
    assert_eq!(
        refusal(block_on(store.claim_offer(
            &did,
            &third_id,
            &serde_json::from_value(taken).unwrap()
        ))),
        IdentityErrorCode::KeyTaken {
            key: phone_key.to_string()
        }
    );
    for _ in 0..4 {
        let (more, _) = apps.offer(name);
        block_on(store.open_offer(&serde_json::from_value(more).unwrap())).unwrap();
    }
    let (sixth, _) = apps.offer(name);
    assert!(matches!(
        refusal(block_on(
            store.open_offer(&serde_json::from_value(sixth).unwrap())
        )),
        IdentityErrorCode::RateLimited {
            scope: ad4m_ldk::identity::RateLimitScope::Identity,
            ..
        }
    ));
}

#[test]
fn attach_note_checks_the_signed_request_then_the_store_has_no_vouching_service() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (_host, store) = Host::of(&server);
    let name = "fay notes";
    let p = person(&mut apps, &store, name);
    let did = p["did"].as_str().unwrap();
    let path = format!("/v1/notes/{}", p["scid"].as_str().unwrap());
    let req = apps.signed(
        &server,
        name,
        "d1",
        Some("d1"),
        "POST",
        &path,
        Some(&json!({ "token": "tok" })),
    );
    assert_eq!(
        refusal(block_on(store.attach_note(did, "tok", &req))),
        IdentityErrorCode::Unavailable
    );
    assert_eq!(
        refusal(block_on(store.attach_note(did, "tok", &req))),
        IdentityErrorCode::Forbidden {
            reason: ad4m_ldk::identity::ForbiddenReason::Signer
        }
    );
}

#[test]
fn put_agent_stores_a_did_scid_record_and_records_by_a_revoked_or_foreign_key_are_ignored() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (_host, store) = Host::of(&server);
    let name = "gus records";
    let p = person(&mut apps, &store, name);
    let did = p["did"].as_str().unwrap().to_string();
    link(&mut apps, &store, name, &did, "gus phone");
    let profile = scid_profile(&mut apps, name, "gus phone", &did);
    let record: AgentRecord = serde_json::from_value(apps.run(
        "record",
        json!({ "name": name, "signer": "gus phone", "profile": profile, "version": 1 }),
    ))
    .unwrap();
    let path = format!("/v1/agents/{did}");
    assert_eq!(
        refusal(block_on(store.put_agent(&record, None))),
        IdentityErrorCode::Forbidden {
            reason: ad4m_ldk::identity::ForbiddenReason::Signer
        }
    );
    let body = serde_json::to_value(&record).unwrap();
    let req = apps.signed(&server, name, "d1", Some("d1"), "PUT", &path, Some(&body));
    block_on(store.put_agent(&record, Some(&req))).unwrap();
    let expression = block_on(agents::get(&store, &did)).unwrap().unwrap();
    assert_eq!(expression.data, profile["data"]);
    assert_eq!(expression.author, did);
    assert_carries_its_record(&expression, &record);

    // A record of this did signed by a key of another log: a hostile store's row, ignored.
    let other = person(&mut apps, &store, "ivy records");
    let hostile = apps.run(
        "record",
        json!({ "name": "ivy records", "signer": "d1", "profile": profile, "version": 9,
                "did": did, "anchor": record.anchor }),
    );
    assert_eq!(hostile["anchor"], json!(record.anchor));
    assert_eq!(
        hostile["signedBy"],
        format!(
            "did:key:{}",
            other["incept"]["add"][0]["sign"].as_str().unwrap()
        )
    );
    {
        let db = rusqlite::Connection::open(server.db()).unwrap();
        db.execute(
            "UPDATE agents SET record = ?1, version = 9 WHERE did = ?2",
            rusqlite::params![hostile.to_string(), did],
        )
        .unwrap();
    }
    assert!(block_on(agents::get(&store, &did)).unwrap().is_none());
    // `row` as the store's row for this did.
    let store_row = |row: &Value| {
        let db = rusqlite::Connection::open(server.db()).unwrap();
        db.execute(
            "UPDATE agents SET record = ?1, version = 1 WHERE did = ?2",
            rusqlite::params![row.to_string(), did],
        )
        .unwrap();
    };
    store_row(&body);
    assert!(block_on(agents::get(&store, &did)).unwrap().is_some());

    // Revoke d2: the record the store took before the revocation stays valid, and still carries
    // its binding, so a reader checks it at its anchor rather than at the head.
    let anchor = record.anchor.unwrap();
    let revoke = apps.run("revoke", json!({ "name": name, "ids": ["d2"] }));
    block_on(store.append(&did, &append_req(vec![revoke.clone()]))).unwrap();
    let revoked_at = apps.run("push", json!({ "name": name, "event": revoke }))["seq"]
        .as_u64()
        .unwrap();
    assert!(revoked_at > anchor);
    let after_revocation = block_on(agents::get(&store, &did)).unwrap().unwrap();
    assert_carries_its_record(&after_revocation, &record);

    // A row signed by d2 anchored at its revocation: ignored.
    let at_revoke = apps.run(
        "record",
        json!({ "name": name, "signer": "gus phone", "profile": profile, "version": 2,
                "anchor": revoked_at }),
    );
    store_row(&at_revoke);
    assert!(block_on(agents::get(&store, &did)).unwrap().is_none());

    // A row anchored past the log's head, by a key valid there: ignored.
    let d1_profile = scid_profile(&mut apps, name, "d1", &did);
    let ahead = apps.run(
        "record",
        json!({ "name": name, "signer": "d1", "profile": d1_profile, "version": 3,
                "anchor": revoked_at + 1 }),
    );
    store_row(&ahead);
    assert!(block_on(agents::get(&store, &did)).unwrap().is_none());
    // The same key anchored at the head: kept.
    let at_head = apps.run(
        "record",
        json!({ "name": name, "signer": "d1", "profile": d1_profile, "version": 3 }),
    );
    assert_eq!(at_head["anchor"], json!(revoked_at));
    store_row(&at_head);
    let kept = block_on(agents::get(&store, &did)).unwrap().unwrap();
    assert_carries_its_record(&kept, &serde_json::from_value(at_head).unwrap());

    // The same shape signed by a bot key of the log, valid at the head and with its own
    // profile (`proof.key` its `did:key`): ignored, because a bot key never signs a record.
    link_bot(&mut apps, &store, name, &did, "gus bot");
    let bot_profile = scid_profile(&mut apps, name, "gus bot", &did);
    let by_bot = apps.run(
        "record",
        json!({ "name": name, "signer": "gus bot", "profile": bot_profile, "version": 4 }),
    );
    assert_eq!(by_bot["signedBy"], bot_profile["proof"]["key"]);
    store_row(&by_bot);
    assert!(block_on(agents::get(&store, &did)).unwrap().is_none());

    // The same shape signed by the current master, valid at the head: ignored, because the
    // master never signs for the person.
    let master_profile = scid_profile(&mut apps, name, "master", &did);
    let by_master = apps.run(
        "record",
        json!({ "name": name, "signer": "master", "profile": master_profile, "version": 5 }),
    );
    assert_eq!(
        by_master["signedBy"],
        format!(
            "did:key:{}",
            p["incept"]["master"]
                .as_str()
                .expect("the incept names its master")
        )
    );
    store_row(&by_master);
    assert!(block_on(agents::get(&store, &did)).unwrap().is_none());
}

#[test]
fn a_did_scid_record_is_ignored_when_the_store_serves_another_identitys_log() {
    // A hostile store answers Alice's SCID with Mallory's genuine log, a head it signs with a
    // key the reader trusts for that log under Alice's SCID, and an agent row for Alice signed
    // by Mallory's d1 at Mallory's head. Every check but the DID binding passes: the head is
    // signed by a configured store key, names Alice's SCID and is where the replay ends; the
    // log replays, the key is a non-bot device key valid at the anchor, the anchor is at the
    // head, the profile is authored by Alice and `proof.key` is the signer. The reader must not
    // take Mallory's keys as Alice's.
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (host, store) = Host::of(&server);
    let hostile = SigningKey::from_bytes(&sha256(b"hostile store"));
    let hostile_key = encode_ed25519_multikey(hostile.verifying_key().as_bytes()).to_string();
    host.keys.borrow_mut().push(hostile_key.clone());
    let alice = person(&mut apps, &store, "alice swap");
    let alice_did = alice["did"].as_str().unwrap().to_string();
    let mallory = person(&mut apps, &store, "mallory swap");
    let mallory_did = mallory["did"].as_str().unwrap().to_string();
    let carol = person(&mut apps, &store, "carol swap");
    let carol_did = carol["did"].as_str().unwrap().to_string();
    let mallory_head = block_on(store.head(&mallory_did)).unwrap().unwrap();
    let profile = scid_profile(&mut apps, "mallory swap", "d1", &alice_did);
    let record = apps.run(
        "record",
        json!({ "name": "mallory swap", "signer": "d1", "profile": profile, "version": 1,
                "did": alice_did, "anchor": mallory_head.seq }),
    );
    assert_eq!(
        record["signedBy"],
        format!(
            "did:key:{}",
            mallory["incept"]["add"][0]["sign"].as_str().unwrap()
        )
    );
    let scid = |did: &str| did.rsplit(':').next().unwrap().to_string();
    let alice_scid = scid(&alice_did);
    let hostile_did = format!("did:key:{hostile_key}");
    let statement = ad4m_identity_core::HeadStatement {
        scid: &alice_scid,
        seq: mallory_head.seq,
        hash: &mallory_head.hash,
        time: mallory_head.time,
        store: &hostile_did,
    };
    let sig = hostile.sign(&statement.signing_bytes().unwrap()).to_bytes();
    let head = json!({
        "scid": alice_scid, "seq": mallory_head.seq, "hash": mallory_head.hash,
        "time": mallory_head.time, "store": hostile_did,
        "sig": ad4m_hash_chain::encode_proof_value(&sig),
    });
    {
        let db = rusqlite::Connection::open(server.db()).unwrap();
        db.execute(
            "INSERT INTO agents (did, record, version, stored_at) VALUES (?1, ?2, 1, 0)
             ON CONFLICT(did) DO UPDATE SET record = excluded.record, version = 1",
            rusqlite::params![alice_did, record.to_string()],
        )
        .unwrap();
        // The store now serves Mallory's events under Alice's SCID, with the hostile head.
        db.execute(
            "DELETE FROM chain_entries WHERE chain = ?1",
            rusqlite::params![alice_scid],
        )
        .unwrap();
        db.execute(
            "UPDATE chain_entries SET chain = ?1 WHERE chain = ?2",
            rusqlite::params![alice_scid, scid(&mallory_did)],
        )
        .unwrap();
        db.execute(
            "UPDATE heads SET signed_head = ?1 WHERE scid = ?2",
            rusqlite::params![head.to_string(), alice_scid],
        )
        .unwrap();
    }
    // The served log replays to the head the trusted key signed for Alice's SCID, and it is
    // Mallory's: no log of Alice, no profile.
    let served = block_on(store.log(&alice_did, 0)).unwrap().unwrap();
    assert_eq!(served.events[0]["scid"], json!(scid(&mallory_did)));
    assert_eq!(served.head.store, hostile_did);
    assert!(block_on(agents::read_log(&store, &alice_did))
        .unwrap()
        .is_none());
    assert!(block_on(agents::get(&store, &alice_did)).unwrap().is_none());
    // An untouched identity on the same store and settings still reads.
    let chain = block_on(agents::read_log(&store, &carol_did))
        .unwrap()
        .expect("carol's log reads");
    assert_eq!(chain.state().did, carol_did);
}

/// A `did:scid` person's profile as its agent record stores it: the Agent as an AD4M
/// expression authored by `did`, `proof.key` the `did:key` of `signer` (the record's
/// `signedBy`). The language does not check the expression's own signature (the executor
/// does), so a fixed one stands in.
fn scid_profile(apps: &mut Apps, name: &str, signer: &str, did: &str) -> Value {
    let probe = apps.run(
        "record",
        json!({ "name": name, "signer": signer, "profile": {}, "version": 0 }),
    );
    json!({
        "author": did,
        "timestamp": "2027-01-15T08:00:00.000Z",
        "data": { "did": did, "perspective": { "links": [] }, "directMessageLanguage": "lang://dm" },
        "proof": { "key": probe["signedBy"], "signature": "ab".repeat(64) },
    })
}

/// `expression` is `record`'s profile plus `proof.record` = `{version, anchor, sig}` of the
/// record, and nothing else: without `proof.record` it is the stored profile exactly, and the
/// record signature by `proof.key` holds over `{profile, version, anchor}` rebuilt from it.
fn assert_carries_its_record(expression: &Expression, record: &AgentRecord) {
    let mut answered = serde_json::to_value(expression).unwrap();
    assert_eq!(
        answered["proof"]["record"],
        json!({ "version": record.version, "anchor": record.anchor.unwrap(), "sig": record.sig })
    );
    let binding: AgentRecordProof =
        serde_json::from_value(answered["proof"]["record"].clone()).unwrap();
    answered["proof"].as_object_mut().unwrap().remove("record");
    assert_eq!(answered, record.profile, "the stored profile, unchanged");

    // The reader's check, from the answer alone.
    let key = expression.proof.key.clone();
    let rebuilt = AgentRecord {
        did: expression.author.clone(),
        profile: answered,
        version: binding.version,
        signed_by: key.clone(),
        anchor: Some(binding.anchor),
        sig: binding.sig.clone(),
    };
    assert_eq!(rebuilt.signed_value(), record.signed_value());
    let sig = ad4m_hash_chain::decode_proof_value(&binding.sig).unwrap();
    assert!(ad4m_identity_core::verify_signed(
        ad4m_identity_core::AGENT_RECORD_DOMAIN,
        &rebuilt.signed_value(),
        key.strip_prefix("did:key:").unwrap(),
        &sig
    ));
}

#[test]
fn a_did_scid_profile_is_answered_only_when_its_record_binds_it_exactly() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (_host, store) = Host::of(&server);
    let name = "lee binds";
    let p = person(&mut apps, &store, name);
    let did = p["did"].as_str().unwrap().to_string();
    let good = scid_profile(&mut apps, name, "d1", &did);
    let record: AgentRecord = serde_json::from_value(apps.run(
        "record",
        json!({ "name": name, "signer": "d1", "profile": good, "version": 1 }),
    ))
    .unwrap();
    let body = serde_json::to_value(&record).unwrap();
    let path = format!("/v1/agents/{did}");
    let req = apps.signed(&server, name, "d1", Some("d1"), "PUT", &path, Some(&body));
    block_on(store.put_agent(&record, Some(&req))).unwrap();
    let answered = block_on(agents::get(&store, &did)).unwrap().unwrap();
    assert_carries_its_record(&answered, &record);

    // Each profile below is signed into a valid record by d1, so only its form is at fault.
    let mut bad: Vec<(&str, Value)> =
        vec![("a plain Agent, not an expression", good["data"].clone())];
    let mut extra = good.clone();
    extra["extra"] = json!(1);
    bad.push(("a field the expression would drop", extra));
    let mut proof_extra = good.clone();
    proof_extra["proof"]["extra"] = json!(1);
    bad.push(("a proof field the expression would drop", proof_extra));
    for flag in ["valid", "invalid"] {
        let mut flagged = good.clone();
        flagged["proof"][flag] = json!(true);
        bad.push(("a verdict flag", flagged));
    }
    let mut bound = good.clone();
    bound["proof"]["record"] = json!({ "version": 1, "anchor": 0, "sig": record.sig });
    bad.push(("a binding already in the profile", bound));
    let mut other_key = good.clone();
    other_key["proof"]["key"] = json!(format!("did:key:{}", server.key));
    bad.push(("proof.key not the record's signedBy", other_key));
    let mut other_author = good.clone();
    other_author["author"] = json!("did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK");
    bad.push(("another author", other_author));

    for (case, profile) in bad {
        let row = apps.run(
            "record",
            json!({ "name": name, "signer": "d1", "profile": profile, "version": 1 }),
        );
        let db = rusqlite::Connection::open(server.db()).unwrap();
        db.execute(
            "UPDATE agents SET record = ?1, version = 1 WHERE did = ?2",
            rusqlite::params![row.to_string(), did],
        )
        .unwrap();
        assert!(
            block_on(agents::get(&store, &did)).unwrap().is_none(),
            "{case}"
        );
    }
}

#[test]
fn expression_create_and_get_for_a_did_key_agent_use_the_stores_agent_route() {
    let server = StoreProcess::start();
    let (host, store) = Host::of(&server);
    let agent = TestAgentKey::new("agent jo");
    let did = agent.did().unwrap();
    let content = json!({
        "did": did,
        "perspective": { "links": [{ "author": did, "timestamp": "2026-10-24T00:00:00.000Z",
            "data": { "source": "a", "target": "b" }, "proof": { "signature": "s", "key": "k", "valid": true } }] },
        "directMessageLanguage": "lang://dm",
    });
    assert_eq!(
        block_on(agents::create(&store, &agent, content.clone())).unwrap(),
        did
    );
    let expression = block_on(agents::get(&store, &did)).unwrap().unwrap();
    assert_eq!(expression.author, did);
    assert!(expression.data["perspective"]["links"][0]["proof"]
        .get("valid")
        .is_none());
    assert_eq!(expression.data["directMessageLanguage"], "lang://dm");
    // What the executor's read path checks: the agent's AD4M signature of this very expression.
    assert!(executor_verifies(&expression), "{expression:?}");
    assert!(expression.proof.valid.is_none() && expression.proof.invalid.is_none());
    let mut tampered = expression.clone();
    tampered.data["directMessageLanguage"] = json!("lang://other");
    assert!(!executor_verifies(&tampered));
    assert_eq!(
        block_on(agents::create(&store, &agent, content.clone())).unwrap(),
        did
    );
    let mut foreign = content.clone();
    foreign["did"] = json!("did:key:z6MkOther");
    assert!(block_on(agents::create(&store, &agent, foreign)).is_err());

    // A record of this did signed by another key: ignored.
    {
        let db = rusqlite::Connection::open(server.db()).unwrap();
        let text: String = db
            .query_row("SELECT record FROM agents WHERE did = ?1", [&did], |r| {
                r.get(0)
            })
            .unwrap();
        let mut forged: Value = serde_json::from_str(&text).unwrap();
        forged["profile"] = json!({ "did": did, "perspective": { "links": [] } });
        db.execute(
            "UPDATE agents SET record = ?1 WHERE did = ?2",
            rusqlite::params![forged.to_string(), did],
        )
        .unwrap();
    }
    assert!(block_on(agents::get(&store, &did)).unwrap().is_none());

    let calls = host.calls.borrow();
    assert!(!calls.is_empty());
    for call in calls.iter() {
        assert!(
            call.url.starts_with(&format!("{}/v1/agents/", server.url)),
            "{}",
            call.url
        );
        assert!(!call.url.contains("mock.ad4m.dev"));
    }
    assert!(calls
        .iter()
        .any(|c| c.method == "PUT" && c.url == format!("{}/v1/agents/{did}", server.url)));
}

/// What `expressionGet` answers for the profile of [`fixture_profile_expression_is_pinned`].
/// `rust-executor/src/languages/mod.rs` (`agent_language_profile_tests`) holds the same text and
/// runs it through the executor's own read-path check: change both together.
const PROFILE_FIXTURE: &str = r#"{"author":"did:key:z6MkmCaBGuSHkLjurVa3zQKf8shzTuETxwycjjASL8Pd2DPA","timestamp":"2027-01-15T08:00:00.123Z","data":{"did":"did:key:z6MkmCaBGuSHkLjurVa3zQKf8shzTuETxwycjjASL8Pd2DPA","directMessageLanguage":"lang://dm","perspective":{"links":[{"author":"did:key:z6MkmCaBGuSHkLjurVa3zQKf8shzTuETxwycjjASL8Pd2DPA","data":{"predicate":"sioc://likes","source":"did:key:z6MkmCaBGuSHkLjurVa3zQKf8shzTuETxwycjjASL8Pd2DPA","target":"literal://string:hi"},"proof":{"key":"k","signature":"ab"},"timestamp":"2027-01-15T08:00:00.000Z"}]}},"proof":{"signature":"01458e67b883f12668acf6a8bd17f12f1229f7526c48ff60ce3cda50719ec4fa559cca32a959eca1d0e9e15808ad92df1ab2115dded42138c4339f7f2645340d","key":"did:key:z6MkmCaBGuSHkLjurVa3zQKf8shzTuETxwycjjASL8Pd2DPA#z6MkmCaBGuSHkLjurVa3zQKf8shzTuETxwycjjASL8Pd2DPA"}}"#;

#[test]
fn fixture_profile_expression_is_pinned() {
    let server = StoreProcess::start();
    let (_host, store) = Host::of(&server);
    let agent = TestAgentKey::at("agent fixture", 1_800_000_000_123);
    let did = agent.did().unwrap();
    let content = json!({
        "perspective": { "links": [{ "author": did, "timestamp": "2027-01-15T08:00:00.000Z",
            "proof": { "valid": true, "signature": "ab", "key": "k" },
            "data": { "target": "literal://string:hi", "source": did, "predicate": "sioc://likes" } }] },
        "did": did,
        "directMessageLanguage": "lang://dm",
    });
    block_on(agents::create(&store, &agent, content)).unwrap();
    let expression = block_on(agents::get(&store, &did)).unwrap().unwrap();
    assert!(executor_verifies(&expression));
    assert_eq!(serde_json::to_string(&expression).unwrap(), PROFILE_FIXTURE);
}

#[test]
fn a_did_key_record_carrying_another_agents_expression_is_ignored() {
    let server = StoreProcess::start();
    let (_host, store) = Host::of(&server);
    let jo = TestAgentKey::new("agent jo");
    let kim = TestAgentKey::new("agent kim");
    let jo_did = jo.did().unwrap();
    let kim_did = kim.did().unwrap();
    let agent = |did: &str| json!({ "did": did, "perspective": { "links": [] }, "directMessageLanguage": null });

    // Kim's own signed profile, put under jo's record (jo's record signature holds).
    let kims = kim.signed_expression(&agent(&kim_did)).unwrap();
    assert!(executor_verifies(&kims));
    let record = agents::did_key_record(&jo, &kims, 1).unwrap();
    block_on(store.put_agent(&record, None)).unwrap();
    assert!(block_on(agents::get(&store, &jo_did)).unwrap().is_none());

    // Jo's signature of an Agent naming kim: authored by jo, but not jo's profile.
    let naming_kim = jo.signed_expression(&agent(&kim_did)).unwrap();
    let record = agents::did_key_record(&jo, &naming_kim, 2).unwrap();
    block_on(store.put_agent(&record, None)).unwrap();
    assert!(block_on(agents::get(&store, &jo_did)).unwrap().is_none());

    // A plain profile with no signed expression: nothing the executor could verify.
    let mut plain = agents::did_key_record(&jo, &naming_kim, 3).unwrap();
    plain.profile = agent(&jo_did);
    let bytes = ad4m_identity_core::signing_bytes(
        ad4m_identity_core::AGENT_RECORD_DOMAIN,
        &plain.signed_value(),
    )
    .unwrap();
    plain.sig = ad4m_hash_chain::encode_proof_value(&jo.0.sign(&bytes).to_bytes());
    block_on(store.put_agent(&plain, None)).unwrap();
    assert!(block_on(agents::get(&store, &jo_did)).unwrap().is_none());

    // Jo's own signed profile: answered.
    let jos = jo.signed_expression(&agent(&jo_did)).unwrap();
    let record = agents::did_key_record(&jo, &jos, 4).unwrap();
    block_on(store.put_agent(&record, None)).unwrap();
    let expression = block_on(agents::get(&store, &jo_did)).unwrap().unwrap();
    assert_eq!(expression.author, jo_did);
    assert_eq!(expression.data, agent(&jo_did));
    assert!(executor_verifies(&expression));
}

#[test]
fn bodies_are_the_inputs_canonical_json_and_the_signed_request_travels_unchanged() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (host, store) = Host::of(&server);
    let name = "kim bytes";
    let p = apps.run("person", json!({ "name": name }));
    let did = p["did"].as_str().unwrap();
    let request = incept_req(&store, &p);
    block_on(store.append(did, &request)).unwrap();
    let sent = host.last();
    assert_eq!(
        sent.body,
        ad4m_hash_chain::canonical_json(&serde_json::to_value(&request).unwrap()).unwrap()
    );
    assert_eq!(
        block_on(store.log(did, 0)).unwrap().unwrap().events[0],
        p["incept"]
    );

    let req = apps.signed(
        &server,
        name,
        "master",
        None,
        "GET",
        &format!("/v1/offers/{}", p["scid"].as_str().unwrap()),
        None,
    );
    block_on(store.list_offers(did, &req, 0)).unwrap();
    let listed = host.last();
    assert_eq!(listed.headers[REQUEST_HEADER], encode_header(&req).unwrap());
    assert_eq!(listed.body, "");
}

#[test]
fn a_signed_request_for_another_store_is_refused_with_reason_store() {
    let first = StoreProcess::start();
    let second = StoreProcess::start();
    let mut apps = Apps::start();
    let (_host, store) = Host::on(&second.url);
    let name = "pia replays";
    let p = person(&mut apps, &store, name);
    let did = p["did"].as_str().unwrap();
    let path = format!("/v1/offers/{}", p["scid"].as_str().unwrap());
    // Signed for the first store, sent to the second, which holds the same log.
    let req = apps.signed(&first, name, "master", None, "GET", &path, None);
    assert_eq!(req.req.store, first.did());
    assert_eq!(
        refusal(block_on(store.list_offers(did, &req, 0))),
        IdentityErrorCode::Forbidden {
            reason: ad4m_ldk::identity::ForbiddenReason::Store
        }
    );
    let req = apps.signed(&second, name, "master", None, "GET", &path, None);
    assert!(block_on(store.list_offers(did, &req, 0))
        .unwrap()
        .is_empty());
}

#[test]
fn changing_the_store_setting_moves_every_call_and_a_silent_store_is_unavailable() {
    let first = StoreProcess::start();
    let second = StoreProcess::start();
    let mut apps = Apps::start();
    let (host, store) = Host::on(&first.url);
    let p = person(&mut apps, &store, "lea moves");
    let did = p["did"].as_str().unwrap();
    assert!(block_on(store.head(did)).unwrap().is_some());
    *host.url.borrow_mut() = format!("{}/", second.url);
    assert!(block_on(store.head(did)).unwrap().is_none());
    block_on(store.append(did, &incept_req(&store, &p))).unwrap();
    assert!(block_on(store.head(did)).unwrap().is_some());
    for call in host.calls.borrow().iter().rev().take(3) {
        assert!(
            call.url.starts_with(&format!("{}/v1/", second.url)),
            "{}",
            call.url
        );
    }
    *host.url.borrow_mut() = "http://127.0.0.1:9".into();
    assert_eq!(
        refusal(block_on(store.head(did))),
        IdentityErrorCode::Unavailable
    );
    assert_eq!(
        refusal(block_on(store.pow_params())),
        IdentityErrorCode::Unavailable
    );
}

#[test]
fn a_log_page_over_the_stores_limits_is_refused() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (host, store) = Host::of(&server);
    let p = person(&mut apps, &store, "omar large");
    let did = p["did"].as_str().unwrap();
    let page = block_on(store.log(did, 0)).unwrap().unwrap();
    // The configured store at `base`, answering `body` to every call.
    let store_answering = |base: &str, body: Value| {
        host.serve(
            base,
            HttpReply {
                status: 200,
                body: body.to_string(),
            },
        );
        *host.url.borrow_mut() = base.to_string();
    };
    let too_large = IdentityErrorCode::Invalid {
        reason: "too-large".into(),
    };

    let mut many = serde_json::to_value(&page).unwrap();
    many["events"] = Value::Array(vec![json!({}); LOG_PAGE_EVENTS as usize + 1]);
    many["appendedAt"] = Value::Array(vec![json!(1); LOG_PAGE_EVENTS as usize + 1]);
    store_answering("https://many.example", many);
    assert_eq!(refusal(block_on(store.log(did, 0))), too_large);

    let mut big = serde_json::to_value(&page).unwrap();
    big["pad"] = json!("x".repeat(MAX_LOG_PAGE_BYTES));
    store_answering("https://big.example", big);
    assert_eq!(refusal(block_on(store.log(did, 0))), too_large);

    // A full page within the limits passes.
    let mut full = serde_json::to_value(&page).unwrap();
    full["events"] = Value::Array(vec![json!({}); LOG_PAGE_EVENTS as usize]);
    full["appendedAt"] = Value::Array(vec![json!(1); LOG_PAGE_EVENTS as usize]);
    store_answering("https://full.example", full);
    let read = block_on(store.log(did, 0)).unwrap().unwrap();
    assert_eq!(read.events.len(), LOG_PAGE_EVENTS as usize);
    assert_eq!(
        host.last().url,
        format!(
            "https://full.example/v1/logs/{}?from=0",
            did.rsplit(':').next().unwrap()
        )
    );
}

// ----- The device inbox, the private record and the request box -----

fn joined(scid: &str, key_id: &str) -> InboxAddress {
    InboxAddress::Joined {
        scid: scid.to_string(),
        key_id: key_id.to_string(),
    }
}

/// `value` sent as the request's body, unchanged: the JCS of the call's input.
fn assert_body_is(host: &Host, value: &impl serde::Serialize) {
    assert_eq!(
        host.last().body,
        ad4m_hash_chain::canonical_json(&serde_json::to_value(value).unwrap()).unwrap()
    );
}

#[test]
fn the_joined_inbox_calls_answer_and_refuse_as_the_store_does() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (host, store) = Host::on(&server.url);
    let name = "nia inbox";
    let p = person(&mut apps, &store, name);
    let (did, scid) = (p["did"].as_str().unwrap(), p["scid"].as_str().unwrap());
    link(&mut apps, &store, name, did, "nia phone");
    let path = format!("/v1/inbox/{scid}/d2");

    let sealed = apps.run("sealMaster", json!({ "name": name, "keyId": "d2" }));
    let write = InboxWrite {
        sealed: sealed.as_str().unwrap().to_string(),
        bind: None,
        ttl: None,
    };
    let body = serde_json::to_value(&write).unwrap();
    let req = apps.signed(&server, name, "master", None, "PUT", &path, Some(&body));
    let stored = block_on(store.inbox_put(&joined(scid, "d2"), &write, &req)).unwrap();
    assert_body_is(&host, &write);

    // A device key does not write; an unknown key has no inbox.
    let req = apps.signed(&server, name, "d1", Some("d1"), "PUT", &path, Some(&body));
    assert_eq!(
        refusal(block_on(store.inbox_put(&joined(scid, "d2"), &write, &req))),
        IdentityErrorCode::Forbidden {
            reason: ForbiddenReason::Writer
        }
    );
    let missing = format!("/v1/inbox/{scid}/d9");
    let req = apps.signed(&server, name, "master", None, "PUT", &missing, Some(&body));
    assert_eq!(
        refusal(block_on(store.inbox_put(&joined(scid, "d9"), &write, &req))),
        IdentityErrorCode::NotFound
    );

    // Only d2 lists and acknowledges its inbox.
    let req = apps.signed(&server, name, "nia phone", Some("d2"), "GET", &path, None);
    let list =
        block_on(store.inbox_list(&joined(scid, "d2"), &InboxAuth::Request(req.clone()), 0, 0))
            .unwrap();
    assert_eq!(list.len(), 1);
    assert_eq!(list[0].id, stored.id);
    assert!(!host.last().url.contains("after="));
    assert_eq!(list[0].sealed, write.sealed);
    assert_eq!(
        host.last().headers[REQUEST_HEADER],
        encode_header(&req).unwrap()
    );
    let req = apps.signed(&server, name, "d1", Some("d1"), "GET", &path, None);
    assert_eq!(
        refusal(block_on(store.inbox_list(
            &joined(scid, "d2"),
            &InboxAuth::Request(req),
            0,
            0
        ))),
        IdentityErrorCode::Forbidden {
            reason: ForbiddenReason::Signer
        }
    );
    let ack = format!("{path}/{}", stored.id);
    let req = apps.signed(&server, name, "nia phone", Some("d2"), "DELETE", &ack, None);
    block_on(store.inbox_ack(&joined(scid, "d2"), &stored.id, &InboxAuth::Request(req))).unwrap();
    let req = apps.signed(&server, name, "nia phone", Some("d2"), "DELETE", &ack, None);
    assert_eq!(
        refusal(block_on(store.inbox_ack(
            &joined(scid, "d2"),
            &stored.id,
            &InboxAuth::Request(req)
        ))),
        IdentityErrorCode::NotFound
    );
}

#[test]
fn the_pre_join_inbox_calls_carry_the_ticket_and_the_devices_own_read() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (host, store) = Host::on(&server.url);
    let name = "ola pre";
    let p = person(&mut apps, &store, name);
    let scid = p["scid"].as_str().unwrap();
    let device = "ola desk";
    let pre = apps.run("preAddress", json!({ "device": device }));
    let answer = apps.run(
        "offer",
        json!({ "name": name, "kind": "device", "ttl": 300, "now": now_s(), "bound": device }),
    );
    let offer: SignedOffer = serde_json::from_value(answer["offer"].clone()).unwrap();
    block_on(store.open_offer(&offer)).unwrap();
    let sealed = apps.run(
        "ticket",
        json!({ "name": name, "device": device, "offer": offer, "s": answer["s"] }),
    );
    let a = pre["address"].as_str().unwrap().to_string();
    let address = InboxAddress::Pre { pre: a.clone() };
    let write = InboxWrite {
        sealed: sealed.as_str().unwrap().to_string(),
        bind: Some(InboxBind {
            scid: scid.to_string(),
            offer_id: offer.offer.offer_id.clone(),
            sign: pre["sign"].as_str().unwrap().to_string(),
        }),
        ttl: None,
    };
    let path = format!("/v1/inbox/pre/{a}");
    let body = serde_json::to_value(&write).unwrap();
    let req = apps.signed(&server, name, "master", None, "PUT", &path, Some(&body));
    let stored = block_on(store.inbox_put(&address, &write, &req)).unwrap();
    assert_eq!(stored.expires, offer.offer.expires);
    assert_body_is(&host, &write);

    let read_at = |apps: &mut Apps, store: &str, method: &str, path: &str| -> PreInboxAuth {
        serde_json::from_value(apps.run(
            "preAuth",
            json!({
                "device": device, "store": store, "method": method, "path": path,
                "expires": now_s() + 60,
            }),
        ))
        .unwrap()
    };
    let read =
        |apps: &mut Apps, method: &str, path: &str| read_at(apps, &server.did(), method, path);
    // A read signed for another store is refused as a signed request for one is.
    let elsewhere = read_at(&mut apps, "did:key:z6MkAnotherStore", "GET", &path);
    assert_eq!(elsewhere.store, "did:key:z6MkAnotherStore");
    assert_eq!(
        refusal(block_on(store.inbox_list(
            &address,
            &InboxAuth::Pre(elsewhere),
            0,
            0
        ))),
        IdentityErrorCode::Forbidden {
            reason: ForbiddenReason::Store
        }
    );
    let auth = read(&mut apps, "GET", &path);
    assert_eq!(auth.store, server.did());
    let list = block_on(store.inbox_list(&address, &InboxAuth::Pre(auth.clone()), 0, 0)).unwrap();
    assert_eq!(list.len(), 1);
    assert_eq!(
        list[0].writer,
        InboxWriter::Offer {
            scid: scid.to_string(),
            offer_id: offer.offer.offer_id.clone()
        }
    );
    assert_eq!(
        host.last().headers[PRE_INBOX_HEADER],
        encode_header(&auth).unwrap()
    );
    // The same read again is a replay.
    assert_eq!(
        refusal(block_on(store.inbox_list(
            &address,
            &InboxAuth::Pre(auth),
            0,
            0
        ))),
        IdentityErrorCode::Forbidden {
            reason: ForbiddenReason::Signer
        }
    );
    // The cursor travels as `after`: past the last message the page is empty.
    let again = read(&mut apps, "GET", &path);
    let past =
        block_on(store.inbox_list(&address, &InboxAuth::Pre(again), 0, list[0].seq)).unwrap();
    assert!(past.is_empty());
    assert!(host
        .last()
        .url
        .ends_with(&format!("?after={}", list[0].seq)));
    let ack = format!("{path}/{}", stored.id);
    let auth = read(&mut apps, "DELETE", &ack);
    block_on(store.inbox_ack(&address, &stored.id, &InboxAuth::Pre(auth))).unwrap();

    // A write the store refuses: an unbound offer.
    let (unbound, _) = apps.offer(name);
    let unbound: SignedOffer = serde_json::from_value(unbound).unwrap();
    block_on(store.open_offer(&unbound)).unwrap();
    let mut wrong = write.clone();
    wrong.bind.as_mut().unwrap().offer_id = unbound.offer.offer_id.clone();
    let body = serde_json::to_value(&wrong).unwrap();
    let req = apps.signed(&server, name, "master", None, "PUT", &path, Some(&body));
    assert_eq!(
        refusal(block_on(store.inbox_put(&address, &wrong, &req))),
        IdentityErrorCode::Forbidden {
            reason: ForbiddenReason::Writer
        }
    );
}

#[test]
fn the_test_agent_answers_an_unknown_inbox_key_with_a_json_error() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (_host, store) = Host::on(&server.url);
    let name = "una unknown";
    person(&mut apps, &store, name);
    let error = apps
        .try_run("sealMaster", json!({ "name": name, "keyId": "d9" }))
        .unwrap_err();
    assert!(error.contains("no key d9"), "{error}");
    // The agent is still answering after the error.
    assert!(apps
        .try_run("sealMaster", json!({ "name": name, "keyId": "d1" }))
        .is_ok());
}

#[test]
fn the_test_agent_answers_a_value_it_cannot_sign_or_seal_with_a_json_error() {
    let mut apps = Apps::start();
    let name = "vic unsignable";
    apps.run("person", json!({ "name": name }));

    // Past the largest integer canonical JSON signs.
    let pre_auth = json!({ "device": "vic phone", "store": "did:key:zStore", "method": "GET",
        "path": "/v1/inbox/pre/zA", "expires": 9_007_199_254_740_992_u64 });
    apps.try_run("preAuth", pre_auth).unwrap_err();

    // An offer signature past what a sealed message holds.
    let offered = apps.run(
        "offer",
        json!({ "name": name, "kind": "device", "ttl": 300, "now": 1_800_000_000_u64,
            "bound": "vic phone" }),
    );
    let mut offer = offered["offer"].clone();
    offer["sig"] = json!("z".repeat(9000));
    let ticket = json!({ "name": name, "device": "vic phone", "offer": offer, "s": offered["s"] });
    apps.try_run("ticket", ticket).unwrap_err();

    // The agent is still answering after both errors.
    apps.run(
        "ticket",
        json!({ "name": name, "device": "vic phone", "offer": offered["offer"], "s": offered["s"] }),
    );
}

#[test]
fn an_inbox_long_poll_answers_within_the_hosts_ten_seconds() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (_host, store) = Host::on(&server.url);
    let name = "pia wait";
    let p = person(&mut apps, &store, name);
    let scid = p["scid"].as_str().unwrap().to_string();
    let path = format!("/v1/inbox/{scid}/d1");

    // An empty inbox answers at the end of its 8 seconds, inside the host's 10.
    let req = apps.signed(&server, name, "d1", Some("d1"), "GET", &path, None);
    let started = Instant::now();
    let list =
        block_on(store.inbox_list(&joined(&scid, "d1"), &InboxAuth::Request(req), 8, 0)).unwrap();
    assert!(list.is_empty());
    let took = started.elapsed();
    assert!(
        took >= Duration::from_secs(7) && took < Duration::from_secs(10),
        "{took:?}"
    );

    // A message that arrives during the wait answers at once.
    let req = apps.signed(&server, name, "d1", Some("d1"), "GET", &path, None);
    let url = server.url.clone();
    let address = joined(&scid, "d1");
    let (sent, request_sent) = std::sync::mpsc::channel();
    let waiting = std::thread::spawn(move || {
        let (host, store) = Host::on(&url);
        host.sent.borrow_mut().replace(sent);
        let list = block_on(store.inbox_list(&address, &InboxAuth::Request(req), 8, 0)).unwrap();
        (list, Instant::now())
    });
    // The write goes once the poll's request is on its way; whichever side the store sees
    // first, the read answers with the message, and a wake is what is timed.
    request_sent
        .recv_timeout(Duration::from_secs(5))
        .expect("the long poll sent its request");
    let sealed = apps.run("sealMaster", json!({ "name": name, "keyId": "d1" }));
    let write = InboxWrite {
        sealed: sealed.as_str().unwrap().to_string(),
        bind: None,
        ttl: None,
    };
    let body = serde_json::to_value(&write).unwrap();
    let req = apps.signed(&server, name, "master", None, "PUT", &path, Some(&body));
    let written = Instant::now();
    block_on(store.inbox_put(&joined(&scid, "d1"), &write, &req)).unwrap();
    let (list, at) = waiting.join().unwrap();
    assert_eq!(list.len(), 1);
    assert!(at.duration_since(written) < Duration::from_secs(1));
}

#[test]
fn the_record_calls_keep_the_record_byte_for_byte_and_refuse_a_stale_version() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (host, store) = Host::on(&server.url);
    let name = "quin record";
    let p = person(&mut apps, &store, name);
    let (did, scid) = (p["did"].as_str().unwrap(), p["scid"].as_str().unwrap());
    let path = format!("/v1/private/{scid}");

    let req = apps.signed(&server, name, "d1", Some("d1"), "GET", &path, None);
    assert_eq!(block_on(store.get_record(did, &req)).unwrap(), None);

    let record: SealedRecord =
        serde_json::from_value(apps.run("sealedRecord", json!({ "name": name, "version": 1 })))
            .unwrap();
    let body = serde_json::to_value(&record).unwrap();
    let req = apps.signed(&server, name, "d1", Some("d1"), "PUT", &path, Some(&body));
    let stored = block_on(store.put_record(did, &record, &req)).unwrap();
    assert_eq!(stored.version, 1);
    // The store's receipt for the write, by its head key.
    assert_eq!(
        (stored.receipt.scid.as_str(), stored.receipt.version),
        (scid, 1)
    );
    assert_eq!(
        stored.receipt.envelope,
        ad4m_identity_core::record::envelope_hash(
            scid,
            &serde_json::from_value(body.clone()).unwrap()
        )
        .unwrap()
    );
    assert_body_is(&host, &record);
    let req = apps.signed(&server, name, "master", None, "GET", &path, None);
    assert_eq!(
        block_on(store.get_record(did, &req)).unwrap(),
        Some(StoredRecord {
            record: record.clone(),
            receipt: stored.receipt.clone(),
        })
    );

    // The same envelope again (a retry): the stored receipt.
    let req = apps.signed(&server, name, "d1", Some("d1"), "PUT", &path, Some(&body));
    assert_eq!(
        block_on(store.put_record(did, &record, &req)).unwrap(),
        stored
    );
    // Another envelope at the stored version: refused.
    let other: SealedRecord =
        serde_json::from_value(apps.run("sealedRecord", json!({ "name": name, "version": 1 })))
            .unwrap();
    assert_ne!(other, record);
    let other_body = serde_json::to_value(&other).unwrap();
    let req = apps.signed(
        &server,
        name,
        "d1",
        Some("d1"),
        "PUT",
        &path,
        Some(&other_body),
    );
    assert_eq!(
        refusal(block_on(store.put_record(did, &other, &req))),
        IdentityErrorCode::Invalid {
            reason: "version".into()
        }
    );
    // A record changed after its writer signed it (another key set): the signature fails.
    let mut wrong = record.clone();
    wrong.version = 2;
    // A wrap of the right length for a key the log does not list.
    wrong.wrapped.insert("d9".into(), "A".repeat(107));
    let body = serde_json::to_value(&wrong).unwrap();
    let req = apps.signed(&server, name, "d1", Some("d1"), "PUT", &path, Some(&body));
    assert_eq!(
        refusal(block_on(store.put_record(did, &wrong, &req))),
        IdentityErrorCode::Invalid {
            reason: "signature: the record's signature does not verify".into()
        }
    );
}

#[test]
fn the_request_box_calls_post_list_and_delete() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (host, store) = Host::on(&server.url);
    let name = "ria requests";
    let p = person(&mut apps, &store, name);
    let (did, scid) = (p["did"].as_str().unwrap(), p["scid"].as_str().unwrap());
    let path = format!("/v1/requests/{scid}");

    let post = PostedRequest {
        body: DeviceRequestBody::ConfirmRevoke {
            key_ids: vec!["d1".into()],
            rotate: false,
        },
        expires: now_s() + 3600,
    };
    let body = serde_json::to_value(&post).unwrap();
    let req = apps.signed(&server, name, "d1", Some("d1"), "POST", &path, Some(&body));
    let posted = block_on(store.post_request(did, &post, &req)).unwrap();
    assert_body_is(&host, &post);
    // The master key posts none.
    let req = apps.signed(&server, name, "master", None, "POST", &path, Some(&body));
    assert_eq!(
        refusal(block_on(store.post_request(did, &post, &req))),
        IdentityErrorCode::Forbidden {
            reason: ForbiddenReason::Signer
        }
    );

    let req = apps.signed(&server, name, "master", None, "GET", &path, None);
    let list = block_on(store.list_requests(did, 0, &req)).unwrap();
    assert_eq!(list.len(), 1);
    assert_eq!(list[0].id, posted.id);
    assert_eq!(list[0].body, post.body);
    assert_eq!(list[0].by, "d1");
    assert_eq!(
        list[0].signed.req.body_hash,
        ad4m_hash_chain::hash_bytes(ad4m_hash_chain::canonical_json(&body).unwrap().as_bytes())
    );
    assert!(host.last().url.ends_with("?since=0"));

    let one = format!("{path}/{}", posted.id);
    let req = apps.signed(&server, name, "master", None, "DELETE", &one, None);
    block_on(store.delete_request(did, &posted.id, &req)).unwrap();
    let req = apps.signed(&server, name, "master", None, "DELETE", &one, None);
    assert_eq!(
        refusal(block_on(store.delete_request(did, &posted.id, &req))),
        IdentityErrorCode::NotFound
    );
}

/// An event whose text names a member twice is refused, though the values the page leaves as
/// keep only the last of the two (here the event's own `seq`, so the values fold).
#[test]
fn a_log_page_whose_event_names_a_member_twice_is_refused() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (host, store) = Host::of(&server);
    let p = person(&mut apps, &store, "pia twice");
    let did = p["did"].as_str().unwrap();
    let page = block_on(store.log(did, 0)).unwrap().unwrap();
    let event = page.events[0].to_string();
    let twice = format!("{{\"seq\":7,{}", &event[1..]);
    let mut body = serde_json::to_value(&page).unwrap();
    body["events"] = json!(["EVENT"]);
    let body = body.to_string().replace("\"EVENT\"", &twice);
    let read: Value = serde_json::from_str(&body).unwrap();
    assert_eq!(read["events"][0], page.events[0]);

    host.serve("https://twice.example", HttpReply { status: 200, body });
    *host.url.borrow_mut() = "https://twice.example".into();
    assert_eq!(
        refusal(block_on(store.log(did, 0))),
        IdentityErrorCode::Invalid {
            reason: "DuplicateMember".into()
        }
    );
}

#[test]
fn expression_create_retries_once_above_the_stores_version_and_never_past_u64_max() {
    let agent = TestAgentKey::new("agent ivy");
    let did = agent.did().unwrap();
    let content =
        json!({ "did": did, "perspective": { "links": [] }, "directMessageLanguage": null });
    let puts = |host: &Host| -> Vec<Value> {
        host.calls
            .borrow()
            .iter()
            .filter(|c| c.method == "PUT")
            .map(|c| serde_json::from_str::<Value>(&c.body).unwrap()["version"].clone())
            .collect()
    };
    let conflict = |version: Value| HttpReply {
        status: 409,
        body: json!({ "error": "version", "version": version }).to_string(),
    };

    // A newer stored version: one retry just above it.
    let (host, store) = Host::on("https://newer.example");
    host.serve("https://newer.example", conflict(json!(41)));
    assert!(block_on(agents::create(&store, &agent, content.clone())).is_err());
    let sent = puts(&host);
    assert_eq!(sent.len(), 2);
    assert_eq!(sent[1], json!(42));

    // A stored version at u64::MAX has nothing above it: no retry.
    let (host, store) = Host::on("https://max.example");
    host.serve("https://max.example", conflict(json!(u64::MAX)));
    assert!(block_on(agents::create(&store, &agent, content)).is_err());
    assert_eq!(puts(&host).len(), 1);
}

#[test]
fn a_reply_over_the_byte_cap_is_refused_on_every_route() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (host, store) = Host::of(&server);
    let p = person(&mut apps, &store, "nell large");
    let did = p["did"].as_str().unwrap().to_string();
    let head = block_on(store.head(&did)).unwrap().unwrap();
    let pad = "x".repeat(MAX_REPLY_BYTES);
    let too_large = IdentityErrorCode::Invalid {
        reason: "too-large".into(),
    };
    // A store answering `status` with a body one byte over the cap, padded from `body`.
    let mut n = 0;
    let mut answering = |status: u16, body: Value| {
        n += 1;
        let base = format!("https://big{n}.example");
        let mut text = body.to_string();
        text.insert_str(1, &format!("\"pad\":\"{pad}\","));
        text.truncate(MAX_REPLY_BYTES + 1);
        host.serve(&base, HttpReply { status, body: text });
        *host.url.borrow_mut() = base;
    };

    answering(200, serde_json::to_value(&head).unwrap());
    assert_eq!(refusal(block_on(store.head(&did))), too_large);
    answering(200, json!({ "bits": 8 }));
    assert_eq!(refusal(block_on(store.pow_params())), too_large);
    answering(200, json!({ "scid": "x" }));
    assert_eq!(refusal(block_on(store.key_owner("z6Mk", 0))), too_large);
    answering(404, json!({ "error": "not-found" }));
    assert_eq!(refusal(block_on(store.head(&did))), too_large);
    answering(409, json!({ "head": head }));
    let request = append_req(vec![p["incept"].clone()]);
    assert_eq!(refusal(block_on(store.append(&did, &request))), too_large);
    answering(200, json!({ "error": "x" }));
    assert_eq!(refusal(block_on(store.log(&did, 0))), too_large);

    // A reply at the cap is read.
    let mut text = serde_json::to_string(&head).unwrap();
    let room = MAX_REPLY_BYTES - text.len() - "\"pad\":\"\",".len();
    text.insert_str(1, &format!("\"pad\":\"{}\",", "x".repeat(room)));
    assert_eq!(text.len(), MAX_REPLY_BYTES);
    host.serve(
        "https://atcap.example",
        HttpReply {
            status: 200,
            body: text,
        },
    );
    *host.url.borrow_mut() = "https://atcap.example".into();
    assert_eq!(block_on(store.head(&did)).unwrap().unwrap(), head);
    // Every call asked the host to stop reading past the cap.
    assert!(host
        .calls
        .borrow()
        .iter()
        .all(|c| c.max_bytes == MAX_REPLY_BYTES));

    // A host that ignores `maxBytes` (older than the limit) hands over the whole body: the
    // language refuses it all the same.
    host.ignores_max.set(true);
    let mut over = serde_json::to_string(&head).unwrap();
    over.insert_str(1, &format!("\"pad\":\"{pad}\","));
    host.serve(
        "https://oldhost.example",
        HttpReply {
            status: 200,
            body: over,
        },
    );
    *host.url.borrow_mut() = "https://oldhost.example".into();
    assert_eq!(refusal(block_on(store.head(&did))), too_large);
}

/// A `did:scid` person with a linked phone and a record by d1 the store took: answers the did,
/// the scid and the record.
fn scid_person_with_record(
    apps: &mut Apps,
    server: &StoreProcess,
    store: &Store<Host>,
    name: &str,
) -> (String, String, AgentRecord) {
    let p = person(apps, store, name);
    let did = p["did"].as_str().unwrap().to_string();
    let scid = p["scid"].as_str().unwrap().to_string();
    link(apps, store, name, &did, &format!("{name} phone"));
    let profile = scid_profile(apps, name, "d1", &did);
    let record: AgentRecord = serde_json::from_value(apps.run(
        "record",
        json!({ "name": name, "signer": "d1", "profile": profile, "version": 1 }),
    ))
    .unwrap();
    let path = format!("/v1/agents/{did}");
    let body = serde_json::to_value(&record).unwrap();
    let req = apps.signed(server, name, "d1", Some("d1"), "PUT", &path, Some(&body));
    block_on(store.put_agent(&record, Some(&req))).unwrap();
    (did, scid, record)
}

#[test]
fn a_record_verifies_only_on_a_log_that_ends_at_a_head_a_configured_store_key_signed() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (host, store) = Host::of(&server);
    let (did, scid, record) = scid_person_with_record(&mut apps, &server, &store, "una heads");
    let kept = block_on(agents::get(&store, &did)).unwrap().unwrap();
    assert_carries_its_record(&kept, &record);
    // A third event, so a log cut after #1 still holds the record's anchor.
    let revoke = apps.run("revoke", json!({ "name": "una heads", "ids": ["d2"] }));
    block_on(store.append(&did, &append_req(vec![revoke.clone()]))).unwrap();
    apps.run("push", json!({ "name": "una heads", "event": revoke }));
    assert_eq!(record.anchor, Some(1));
    let page = block_on(store.log(&did, 0)).unwrap().unwrap();
    assert_eq!(page.events.len(), 3);
    assert!(block_on(agents::get(&store, &did)).unwrap().is_some());

    // No configured store key: no head is trusted, so no did:scid record verifies.
    let trusted = host.keys.replace(Vec::new());
    assert!(block_on(agents::get(&store, &did)).unwrap().is_none());
    // Another key only: the store's head does not count.
    *host.keys.borrow_mut() = vec!["z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK".into()];
    assert!(block_on(agents::get(&store, &did)).unwrap().is_none());
    *host.keys.borrow_mut() = trusted;

    // A host on the path serves the log; the record comes from the real store.
    let log_path = format!("{}/v1/logs/{scid}", server.url);
    let serve_log = |page: Value| {
        host.remotes.borrow_mut().clear();
        host.serve(
            &log_path,
            HttpReply {
                status: 200,
                body: page.to_string(),
            },
        );
    };
    // The genuine page, served by the stand-in: kept.
    serve_log(serde_json::to_value(&page).unwrap());
    assert!(block_on(agents::get(&store, &did)).unwrap().is_some());
    // The log cut short under the genuine head (#0 and #1, then an empty page): the events
    // replay and hold the record's anchor, but the replayed head is not the signed one.
    let mut short = serde_json::to_value(&page).unwrap();
    short["events"] = json!(page.events[..2]);
    short["appendedAt"] = json!(page.appended_at[..2]);
    let mut short_head = short.clone();
    let mut past = short.clone();
    past["events"] = json!([]);
    past["appendedAt"] = json!([]);
    host.remotes.borrow_mut().clear();
    for (from, body) in [(0, &short), (2, &past)] {
        host.serve(
            &format!("{log_path}?from={from}"),
            HttpReply {
                status: 200,
                body: body.to_string(),
            },
        );
    }
    assert!(block_on(agents::get(&store, &did)).unwrap().is_none());
    let short_reads = host
        .calls
        .borrow()
        .iter()
        .filter(|c| c.url.starts_with(&log_path))
        .map(|c| c.url.clone())
        .collect::<Vec<_>>();
    assert!(short_reads.ends_with(&[format!("{log_path}?from=0"), format!("{log_path}?from=2")]));
    // Cut short with a head moved to match it: the signature no longer holds.
    short_head["head"]["seq"] = json!(1);
    short_head["head"]["hash"] = json!(ad4m_hash_chain::entry_hash_json(&page.events[1]).unwrap());
    serve_log(short_head);
    assert!(block_on(agents::get(&store, &did)).unwrap().is_none());
    // The genuine head of another log: refused, though the signature holds.
    let other = person(&mut apps, &store, "vic heads");
    let other_page = block_on(store.log(other["did"].as_str().unwrap(), 0))
        .unwrap()
        .unwrap();
    let mut foreign = serde_json::to_value(&page).unwrap();
    foreign["head"] = serde_json::to_value(&other_page.head).unwrap();
    serve_log(foreign);
    assert!(block_on(agents::get(&store, &did)).unwrap().is_none());
}

#[test]
fn a_log_page_whose_event_names_a_member_twice_gives_no_log() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (host, store) = Host::of(&server);
    let (did, scid, _) = scid_person_with_record(&mut apps, &server, &store, "wes twice");
    let page = block_on(store.log(&did, 0)).unwrap().unwrap();
    let text = serde_json::to_string(&page).unwrap();
    // Event #0 with a second `next` before the signed one: a parser that keeps the last member
    // reads the genuine event, one that keeps the first reads another.
    let other = json!(ad4m_hash_chain::entry_hash_json(&page.events[1]).unwrap()).to_string();
    let doubled = text.replacen("\"next\":", &format!("\"next\":{other},\"next\":"), 1);
    assert_ne!(doubled, text);
    let log_path = format!("{}/v1/logs/{scid}", server.url);
    let serve_log = |body: &str| {
        host.remotes.borrow_mut().clear();
        host.serve(
            &log_path,
            HttpReply {
                status: 200,
                body: body.to_string(),
            },
        );
    };
    // The genuine page, served by the stand-in: a log, and the record verifies.
    serve_log(&text);
    assert!(block_on(agents::read_log(&store, &did)).unwrap().is_some());
    assert!(block_on(agents::get(&store, &did)).unwrap().is_some());
    // The same page with the doubled member: no log, so no record.
    serve_log(&doubled);
    assert!(block_on(agents::read_log(&store, &did)).unwrap().is_none());
    assert!(block_on(agents::get(&store, &did)).unwrap().is_none());
}

#[test]
fn a_log_read_is_bounded_whatever_head_the_store_names() {
    let server = StoreProcess::start();
    let mut apps = Apps::start();
    let (host, store) = Host::of(&server);
    let (did, scid, _) = scid_person_with_record(&mut apps, &server, &store, "wes bounds");
    let page = block_on(store.log(&did, 0)).unwrap().unwrap();
    let log_path = format!("{}/v1/logs/{scid}", server.url);
    let too_large = IdentityErrorCode::Invalid {
        reason: "too-large".into(),
    };
    // A head far past the events, and pages that never run out.
    let reads_before = host
        .calls
        .borrow()
        .iter()
        .filter(|c| c.url.starts_with(&log_path))
        .count();
    let mut endless = serde_json::to_value(&page).unwrap();
    endless["head"]["seq"] = json!(1_000_000_000u64);
    host.serve(
        &log_path,
        HttpReply {
            status: 200,
            body: endless.to_string(),
        },
    );
    assert_eq!(refusal(block_on(agents::get(&store, &did))), too_large);
    let pages = host
        .calls
        .borrow()
        .iter()
        .filter(|c| c.url.starts_with(&log_path))
        .count();
    assert_eq!(pages - reads_before, agents::MAX_LOG_READ_PAGES);
    // Pages each within the page limit, together past the byte limit: the read stops on the
    // page that crosses the byte limit, long before the page limit.
    let mut padded = endless;
    padded["pad"] = json!("x".repeat(MAX_LOG_PAGE_BYTES - 4096));
    let padded = padded.to_string();
    assert!(padded.len() <= MAX_LOG_PAGE_BYTES);
    let crossing = agents::MAX_LOG_READ_BYTES / padded.len() + 1;
    assert!(crossing < agents::MAX_LOG_READ_PAGES);
    host.remotes.borrow_mut().clear();
    host.serve(
        &log_path,
        HttpReply {
            status: 200,
            body: padded,
        },
    );
    let reads_before = host
        .calls
        .borrow()
        .iter()
        .filter(|c| c.url.starts_with(&log_path))
        .count();
    assert_eq!(refusal(block_on(agents::read_log(&store, &did))), too_large);
    let pages = host
        .calls
        .borrow()
        .iter()
        .filter(|c| c.url.starts_with(&log_path))
        .count();
    assert_eq!(pages - reads_before, crossing);
}

#[test]
fn a_store_over_plain_http_is_called_only_on_a_loopback_address() {
    let server = StoreProcess::start();
    let (host, store) = Host::of(&server);
    assert!(server.url.starts_with("http://127.0.0.1:"));
    assert!(block_on(store.pow_params()).is_ok());
    *host.url.borrow_mut() = "http://store.example".into();
    let calls = host.calls.borrow().len();
    assert_eq!(
        refusal(block_on(store.pow_params())),
        IdentityErrorCode::Invalid {
            reason: "store-url".into()
        }
    );
    assert_eq!(host.calls.borrow().len(), calls, "nothing was sent");
}

/// The language has no default store: without a `storeUrl` setting it calls nothing.
#[test]
fn without_a_store_url_nothing_is_sent() {
    let server = StoreProcess::start();
    let (host, store) = Host::of(&server);
    *host.url.borrow_mut() = String::new();
    assert_eq!(
        refusal(block_on(store.pow_params())),
        IdentityErrorCode::Invalid {
            reason: "store-url".into()
        }
    );
    assert!(host.calls.borrow().is_empty(), "nothing was sent");
}
