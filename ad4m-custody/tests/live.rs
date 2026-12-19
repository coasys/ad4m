//! The custody service end to end (make an identity, add a second device, revoke it): a real
//! identity-store, executor A as this computer's (`--custody-channel`, the custody service on the
//! custody credential, as the desktop apps run it), executor B as a second one named as operated
//! by the identity, and the custody service driving them the way the identity window does — screen
//! by screen. The incept lists this computer's custody enc key, not the executor's.
//!
//! Skipped unless `CUSTODY_LIVE=1`. The executor is `AD4M_EXECUTOR`, else this workspace's
//! `target/debug/ad4m-executor` (the `ad4m` package). The rest comes from this repository (`AD4M_REPO`, default the
//! workspace root): the identity-store binary and the shared language directories of its
//! `tests/js`.
//!
//! ```sh
//! cargo build -p ad4m -p identity-store
//! cd tests/js && pnpm run prepare-test-local   # publishes the centralized agent language
//! ```
//!
//! Then, from the workspace root:
//!
//! ```sh
//! CUSTODY_LIVE=1 cargo test -p ad4m-custody --features cheap-kdf --test live -- --nocapture
//! ```
//!
//! `AD4M_EXECUTOR` and `IDENTITY_STORE_BIN` name the two binaries when they were built elsewhere.
//!
//! The executors run in `<ad4m>/tests/js` with its shared language directories, as ad4m's own
//! identity suite runs them (`tests/js/tests/identity.test.ts`), and without Holochain.
//!
//! A second case starts a desktop executor the way the desktop apps do: `--custody-channel`, the
//! custody credential as the first line of its stdin, and no `--operator`. Its first link, made
//! through its own custody service ("Show code" entered on the holder), records the operator
//! when it joins: while bound, an offer of another identity is refused `already-linked`, and once
//! its key is revoked, `first-link`. Linked to keep the master key, it is listed with its custody
//! enc key, and its custody service opens the master key the holder sealed to it, which the
//! executor only passes on (`identity.inboxSealed`).
//!
//! Another makes an identity, asserts that no master key is then waiting on this computer, adds a
//! bot and renames both devices.
//!
//! One adds a cloud device: `AddCloudDevice` against a real multi-user host (invite-only), a bad
//! invite refused on the same screen, the invite's secret accepted, the claim matched, and the
//! confirm making the person an active tenant of the host, with the host in the key log and in the
//! private record under the name the holder gave it.
//!
//! The cases run one at a time: each starts its own store and executors.

use std::io::{BufRead, BufReader, Write};
use std::net::TcpListener;
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::mpsc;
use std::sync::Arc;
use std::time::Duration;

use ad4m_client::ws_rpc::WsRpcClient;
use ad4m_custody::seal::{self, Kdf};
use ad4m_custody::store::{enc_item_name, item_name, FileStore, SecretStore};
use ad4m_custody::{
    spawn, CustodyHandle, DesktopVault, ExecutorAddress, IdentityStep, PendingIncepts, Screen,
    StepInput,
};
use serde_json::{json, Value};
use sha2::{Digest, Sha256};

const PASSPHRASE: &str = "a long passphrase for the test";
const CHEAP: Kdf = Kdf {
    m_kib: 64,
    t: 1,
    p: 1,
};

fn ad4m_repo() -> PathBuf {
    std::env::var("AD4M_REPO")
        .map(PathBuf::from)
        .unwrap_or_else(|_| PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(".."))
}

/// The executor binary: `AD4M_EXECUTOR`, else the workspace's debug build.
fn ad4m_executor() -> PathBuf {
    let path = std::env::var("AD4M_EXECUTOR")
        .map(PathBuf::from)
        .unwrap_or_else(|_| ad4m_repo().join("target/debug/ad4m-executor"));
    assert!(
        path.exists(),
        "no executor at {}: run `cargo build -p ad4m`, or set AD4M_EXECUTOR",
        path.display()
    );
    path
}

fn free_port() -> u16 {
    TcpListener::bind("127.0.0.1:0")
        .unwrap()
        .local_addr()
        .unwrap()
        .port()
}

/// A child process that is killed when the test lets go of it, with its output as lines.
struct Proc {
    child: Child,
    lines: mpsc::Receiver<String>,
    seen: Vec<String>,
    /// Held open while the process runs, when it was given a first line.
    _stdin: Option<ChildStdin>,
}

impl Proc {
    fn spawn(command: Command, label: &'static str) -> Proc {
        Proc::spawn_with_line(command, label, None)
    }

    /// Spawns, and when `first_line` is given writes it and a newline to the process's stdin,
    /// which then stays open — as the desktop apps hand an executor its custody credential.
    fn spawn_with_line(
        mut command: Command,
        label: &'static str,
        first_line: Option<&str>,
    ) -> Proc {
        command.stdout(Stdio::piped()).stderr(Stdio::piped());
        if first_line.is_some() {
            command.stdin(Stdio::piped());
        }
        let mut child = command.spawn().expect(label);
        let stdin = first_line.map(|line| {
            let mut stdin = child.stdin.take().unwrap();
            stdin.write_all(format!("{line}\n").as_bytes()).unwrap();
            stdin.flush().unwrap();
            stdin
        });
        let (tx, lines) = mpsc::channel();
        for stream in [
            Box::new(child.stdout.take().unwrap()) as Box<dyn std::io::Read + Send>,
            Box::new(child.stderr.take().unwrap()),
        ] {
            let tx = tx.clone();
            std::thread::spawn(move || {
                for line in BufReader::new(stream).lines().map_while(Result::ok) {
                    if std::env::var("CUSTODY_LIVE_VERBOSE").is_ok() {
                        eprintln!("[{label}] {line}");
                    }
                    let _ = tx.send(line);
                }
            });
        }
        Proc {
            child,
            lines,
            seen: Vec::new(),
            _stdin: stdin,
        }
    }

    /// The first line `matches` accepts, within `secs`.
    fn wait_for(&mut self, secs: u64, matches: impl Fn(&str) -> bool) -> String {
        if let Some(line) = self.seen.iter().find(|l| matches(l)) {
            return line.clone();
        }
        let deadline = std::time::Instant::now() + Duration::from_secs(secs);
        while let Some(left) = deadline.checked_duration_since(std::time::Instant::now()) {
            match self.lines.recv_timeout(left) {
                Ok(line) => {
                    self.seen.push(line.clone());
                    if matches(&line) {
                        return line;
                    }
                }
                Err(_) => break,
            }
        }
        panic!(
            "no expected line in {secs} s; last lines:\n{}",
            self.seen
                .iter()
                .rev()
                .take(30)
                .rev()
                .cloned()
                .collect::<Vec<_>>()
                .join("\n")
        );
    }
}

impl Drop for Proc {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// The executor's language address for a bundle (`calculate_language_hash`), as ad4m's test
/// helper `languageAddress` computes it.
fn language_address(bundle: &str) -> String {
    let digest = Sha256::digest(bundle.as_bytes());
    let mut cid = vec![0x01, 0x00, 0x12, 0x20];
    cid.extend_from_slice(&digest);
    format!("Qmz{}", bs58::encode(cid).into_string())
}

fn write_settings(data: &Path, address: &str, storage: &Path) {
    let dir = data.join("ad4m/languages").join(address);
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::create_dir_all(storage).unwrap();
    std::fs::write(
        dir.join("settings.json"),
        json!({ "storagePath": storage }).to_string(),
    )
    .unwrap();
}

struct Node {
    port: u16,
    token: String,
    _proc: Proc,
}

impl Node {
    fn url(&self) -> String {
        format!("http://127.0.0.1:{}", self.port)
    }

    async fn call(&self, method: &str, params: Value) -> Value {
        self.try_call(method, params)
            .await
            .unwrap_or_else(|e| panic!("{method}: {e}"))
    }

    /// The call's answer, or its error as the executor said it.
    async fn try_call(&self, method: &str, params: Value) -> Result<Value, String> {
        self.try_call_as(&self.token, method, params).await
    }

    /// [`Node::try_call`] on `credential`: the custody credential, say.
    async fn try_call_as(
        &self,
        credential: &str,
        method: &str,
        params: Value,
    ) -> Result<Value, String> {
        let client = WsRpcClient::connect(&self.url(), credential).await.unwrap();
        client
            .call::<Value>(method, params)
            .await
            .map_err(|e| e.to_string())
    }
}

struct World {
    repo: PathBuf,
    executor: PathBuf,
    dir: PathBuf,
    seed: PathBuf,
    store_url: String,
    store_key: String,
    /// Stopped before the folder it writes to is removed (fields drop in order).
    _store: Proc,
    _tmp: tempfile::TempDir,
}

impl World {
    fn executor(&self) -> PathBuf {
        self.executor.clone()
    }

    /// `init` (with `--operator` for B), shared stores as ad4m's suite sets them, `run`, then an agent.
    /// With `custody`, the executor runs as a desktop app runs it: `--custody-channel` and
    /// `--watch-stdin`, the custody credential the first line of its stdin, which stays open.
    async fn start_node(
        &self,
        name: &str,
        operator: Option<&str>,
        credential: Option<&str>,
        custody: Option<&str>,
    ) -> Node {
        let js = self.repo.join("tests/js");
        let data = self.dir.join(name);
        let mut init = Command::new(self.executor());
        init.current_dir(&js)
            .args(["init", "--data-path"])
            .arg(&data)
            .arg("--network-bootstrap-seed")
            .arg(&self.seed);
        if let Some(did) = operator {
            init.args(["--operator", did]);
        }
        assert!(init.status().unwrap().success(), "init {name}");

        let seed: Value =
            serde_json::from_str(&std::fs::read_to_string(&self.seed).unwrap()).unwrap();
        let shared = js.join("tst-tmp");
        if let Some(bundle) = seed["languageLanguageBundle"].as_str() {
            write_settings(&data, &language_address(bundle), &shared.join("languages"));
        }
        if let Some(address) = seed["neighbourhoodLanguage"].as_str() {
            write_settings(&data, address, &shared.join("neighbourhoods"));
        }
        if let Some(address) = seed["agentLanguage"].as_str() {
            write_settings(&data, address, &shared.join("agent-profiles"));
        }

        let port = free_port();
        let mut run = Command::new(self.executor());
        run.current_dir(&js)
            .args(["run", "--app-data-path"])
            .arg(&data)
            .args([
                "--port",
                &port.to_string(),
                "--language-language-only",
                "false",
                "--run-dapp-server",
                "false",
                "--run-holochain",
                "false",
            ])
            .env("AD4M_IDENTITY_STORE_URL", &self.store_url)
            .env("AD4M_IDENTITY_STORE_KEYS", &self.store_key);
        match credential {
            // The admin credential in the environment, as the desktop shell passes it.
            Some(c) => {
                run.env("AD4M_ADMIN_CREDENTIAL", c);
            }
            None => {
                run.arg("--insecure-no-admin-credential");
            }
        }
        if custody.is_some() {
            run.args(["--custody-channel", "true", "--watch-stdin", "true"]);
        }
        let mut proc = Proc::spawn_with_line(run, "executor", custody);
        let ready = [
            format!("API server starting on http://127.0.0.1:{port}/api/v1"),
            format!("listening on http://127.0.0.1:{port}"),
        ];
        proc.wait_for(180, |l| ready.iter().any(|m| l.contains(m.as_str())));
        let node = Node {
            port,
            token: credential.unwrap_or_default().to_string(),
            _proc: proc,
        };
        node.call("agent.generate", json!({ "passphrase": "passphrase" }))
            .await;
        node
    }
}

/// What every screen sent to the identity window said, as JSON, to look for secrets in afterwards.
#[derive(Default)]
struct Shown(Vec<String>);

impl Shown {
    fn record(&mut self, screen: &Screen) -> Screen {
        self.0.push(serde_json::to_string(screen).unwrap());
        screen.clone()
    }
}

/// Held by each case while it runs: each starts a store and executors of its own.
static ONE_AT_A_TIME: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());

/// The temp folder, the seed and a running identity store, or `None` when the live cases are not
/// asked for. The guard keeps the other case waiting until this one ends.
async fn set_up() -> Option<(tokio::sync::MutexGuard<'static, ()>, World)> {
    if std::env::var("CUSTODY_LIVE").as_deref() != Ok("1") {
        eprintln!("skipped: set CUSTODY_LIVE=1 (see the header of tests/live.rs)");
        return None;
    }
    if !cfg!(feature = "cheap-kdf") {
        panic!("run with --features cheap-kdf");
    }
    let one = ONE_AT_A_TIME.lock().await;
    let repo = ad4m_repo();
    let executor = ad4m_executor();
    let js = repo.join("tests/js");
    let agent_language =
        std::fs::read_to_string(js.join("scripts/centralized-agent-language-hash"))
            .expect("run `pnpm run prepare-test-local` in <ad4m>/tests/js first")
            .trim()
            .to_string();

    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path().to_path_buf();
    // The seed ad4m's identity suite last wrote, when there is one: `prepare-test-local` publishes
    // the languages it names. Otherwise the checked-in seed with the agent language swapped in, as
    // that suite's `writeIdentitySeed` does.
    let prepared = js.join("tst-tmp/identityBootstrapSeed.json");
    let source = if prepared.exists() {
        prepared
    } else {
        js.join("bootstrapSeed.json")
    };
    let mut seed: Value = serde_json::from_str(&std::fs::read_to_string(source).unwrap()).unwrap();
    seed["agentLanguage"] = json!(agent_language);
    let seed_path = dir.join("seed.json");
    std::fs::write(&seed_path, seed.to_string()).unwrap();

    // The identity store, on a temp database, with a cheap proof of work, and a write bucket
    // that holds a test's writes: a test makes in seconds the writes of an identity's many
    // minutes, and past the store's burst of ten the record mark of a taken master key is owed.
    let store_port = free_port();
    let store_bin = std::env::var("IDENTITY_STORE_BIN")
        .map(PathBuf::from)
        .unwrap_or_else(|_| repo.join("target/debug/identity-store"));
    let mut store = Command::new(store_bin);
    store
        .arg("serve")
        .env("IDENTITY_STORE_DB", dir.join("store.sqlite"))
        .env("IDENTITY_STORE_KEY", dir.join("store-key"))
        .env("IDENTITY_STORE_LISTEN", format!("127.0.0.1:{store_port}"))
        .env("POW_BITS", "8")
        .env("IDENTITY_BURST", "100");
    let mut store = Proc::spawn(store, "identity-store");
    let ready = store.wait_for(30, |l| l.starts_with("identity-store listening on "));
    let parts: Vec<&str> = ready.split_whitespace().collect();
    let (store_url, store_key) = (parts[3].to_string(), parts[5].to_string());
    Some((
        one,
        World {
            repo,
            executor,
            dir,
            seed: seed_path,
            store_url,
            store_key,
            _store: store,
            _tmp: tmp,
        },
    ))
}

/// A custody service over the executor at `url`, its vault (sealed files, a cheap KDF) in `dir`.
fn custody_on(url: String, credential: &str, dir: &Path) -> CustodyHandle {
    let vault = DesktopVault::with_kdf(
        Box::new(FileStore::new(dir)),
        PendingIncepts::file(dir),
        CHEAP,
    );
    spawn(
        vault,
        ExecutorAddress {
            url,
            credential: Arc::from(credential),
        },
    )
}

/// The custody enc key the custody service over `dir` keeps for `node`'s device key, and the one
/// `did`'s log lists for `key_id`, as multikeys.
async fn kept_and_listed_enc(node: &Node, dir: &Path, did: &str, key_id: &str) -> (String, String) {
    let status = node.call("identity.status", json!({})).await;
    let device_key = status["deviceKey"].as_str().unwrap();
    let bytes: [u8; 32] = FileStore::new(dir)
        .get(&enc_item_name(device_key).unwrap())
        .unwrap()
        .expect("the custody enc key item")
        .try_into()
        .unwrap();
    let kept =
        ad4m_identity_core::x25519_multikey_of(&ad4m_identity_core::X25519Secret::from(bytes));
    let log = node
        .call(
            "identity.log",
            json!({ "did": did, "from": 0, "fresh": true }),
        )
        .await;
    let events: Vec<ad4m_identity_core::Event> = log["events"]
        .as_array()
        .unwrap()
        .iter()
        .map(|e| ad4m_identity_core::Event::from_json(e).unwrap())
        .collect();
    let listed = ad4m_custody::keylog::device(&events, key_id)
        .expect("the log lists the device")
        .enc;
    (kept.as_str().to_string(), listed)
}

/// "Make my identity here", answered right the first time: the identity's DID, and its 12 words.
async fn make_identity(custody: &CustodyHandle) -> (String, String) {
    let Screen::ShowWords { words } = custody.start(IdentityStep::Create).await.unwrap() else {
        panic!("create did not start on the words")
    };
    let Screen::ConfirmWords { positions, .. } =
        custody.step(StepInput::WordsWritten).await.unwrap()
    else {
        panic!("no confirm-words")
    };
    let answers = [
        words[positions[0] - 1].clone().into(),
        words[positions[1] - 1].clone().into(),
    ];
    let set = custody.step(StepInput::Words { answers }).await.unwrap();
    assert!(
        matches!(set, Screen::SetPassphrase { error: None }),
        "{set:?}"
    );
    let ready = custody
        .step(StepInput::Passphrase {
            passphrase: PASSPHRASE.into(),
            confirm: Some(PASSPHRASE.into()),
        })
        .await
        .unwrap();
    let Screen::IdentityReady { did, .. } = ready else {
        panic!("not ready: {ready:?}")
    };
    (did, words.join(" "))
}

fn now_ms() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_millis() as u64
}

/// A new identity owes its record nothing and has no master key waiting; its computer then adds
/// a bot and renames both devices.
#[tokio::test(flavor = "multi_thread")]
async fn make_add_a_bot_and_rename_through_the_custody_service() {
    let Some((_one, world)) = set_up().await else {
        return;
    };
    let (admin, custody_credential) = (
        "custody-live-admin-credential",
        "custody-live-custody-channel-credential",
    );
    let a = world
        .start_node("a", None, Some(admin), Some(custody_credential))
        .await;
    let custody = custody_on(a.url(), custody_credential, &world.dir.join("custody"));

    let (did, _words) = make_identity(&custody).await;
    let public = custody.public_state().await.unwrap();
    assert!(public.holds_master.is_some());
    // This computer made the master key: none is waiting for it, and its record owes no mark.
    assert!(!public.master_waiting);

    let c = world.start_node("c", Some(&did), None, None).await;
    let enter = custody.start(IdentityStep::AddBot).await.unwrap();
    assert!(matches!(enter, Screen::EnterPassphrase { error: None }));
    let offer = custody
        .step(StepInput::Passphrase {
            passphrase: PASSPHRASE.into(),
            confirm: None,
        })
        .await
        .unwrap();
    let Screen::Offer {
        link, bot: true, ..
    } = offer
    else {
        panic!("no bot offer: {offer:?}")
    };
    let mut claim_cmd = Command::new(world.executor());
    claim_cmd.current_dir(world.repo.join("tests/js")).args([
        "--executor-url",
        &c.url(),
        "claim",
        &link,
        "--hint",
        "bot c",
    ]);
    let mut claim = Proc::spawn(claim_cmd, "claim");
    let matched = custody.step(StepInput::WaitClaim).await.unwrap();
    assert!(
        matches!(matched, Screen::Match { bot: true, .. }),
        "{matched:?}"
    );
    let linked = custody
        .step(StepInput::Confirm {
            name: Some("Helper".into()),
            keep_master: false,
            this_name: None,
        })
        .await
        .unwrap();
    assert!(
        matches!(
            linked,
            Screen::Linked {
                seq: 1,
                bot: true,
                note: None,
                ..
            }
        ),
        "{linked:?}"
    );
    claim.wait_for(60, |l| l.starts_with(&format!("Joined {did} as d2")));

    // This computer, then the other device.
    for (device, new_name) in [("d1", "Desk"), ("d2", "Bot box")] {
        let rename = IdentityStep::Rename {
            key_id: device.into(),
        };
        let asked = custody.start(rename.clone()).await.unwrap();
        assert!(
            matches!(&asked, Screen::Rename { key_id, error: None, .. } if key_id == device),
            "{asked:?}"
        );
        let renamed = custody
            .step(StepInput::Name {
                name: new_name.into(),
            })
            .await
            .unwrap();
        assert!(
            matches!(&renamed, Screen::Renamed { key_id, name } if key_id == device && name == new_name),
            "{renamed:?}"
        );
        let again = custody.start(rename).await.unwrap();
        assert!(
            matches!(&again, Screen::Rename { name, .. } if name == new_name),
            "{again:?}"
        );
        assert!(custody.cancel().await.is_none());
    }
    assert!(!custody.public_state().await.unwrap().master_waiting);
}

#[tokio::test(flavor = "multi_thread")]
async fn make_link_and_revoke_through_the_custody_service() {
    let Some((_one, world)) = set_up().await else {
        return;
    };
    let js = world.repo.join("tests/js");

    let (admin, custody_credential) = (
        "custody-live-admin-credential",
        "custody-live-custody-channel-credential",
    );
    let a = world
        .start_node("a", None, Some(admin), Some(custody_credential))
        .await;

    let vault_dir = world.dir.join("custody");
    let custody = custody_on(a.url(), custody_credential, &vault_dir);
    let mut shown = Shown::default();
    // The executors are started with the store and its key (`AD4M_IDENTITY_STORE_URL`/`KEYS`),
    // which win over the seed's: custody learns the store from `identity.status`, and is not
    // blocked.
    assert_eq!(custody.public_state().await.unwrap().blocked, None);

    // ─── 1. Make my identity here ───
    let Screen::ShowWords { words } =
        shown.record(&custody.start(IdentityStep::Create).await.unwrap())
    else {
        panic!("create did not start on the words")
    };
    assert_eq!(words.len(), 12);
    let Screen::ConfirmWords { positions, .. } =
        shown.record(&custody.step(StepInput::WordsWritten).await.unwrap())
    else {
        panic!("no confirm-words")
    };
    assert_ne!(positions[0], positions[1]);
    // A wrong pair asks again, for the same places.
    let again = shown.record(
        &custody
            .step(StepInput::Words {
                answers: ["nope".into(), "nope".into()],
            })
            .await
            .unwrap(),
    );
    assert!(
        matches!(&again, Screen::ConfirmWords { positions: p, error: Some(_) } if *p == positions)
    );
    let answers = [
        words[positions[0] - 1].clone().into(),
        words[positions[1] - 1].clone().into(),
    ];
    let set = shown.record(&custody.step(StepInput::Words { answers }).await.unwrap());
    assert!(
        matches!(set, Screen::SetPassphrase { error: None }),
        "{set:?}"
    );
    let short = shown.record(
        &custody
            .step(StepInput::Passphrase {
                passphrase: "short".into(),
                confirm: Some("short".into()),
            })
            .await
            .unwrap(),
    );
    assert!(matches!(short, Screen::SetPassphrase { error: Some(_) }));
    let ready = shown.record(
        &custody
            .step(StepInput::Passphrase {
                passphrase: PASSPHRASE.into(),
                confirm: Some(PASSPHRASE.into()),
            })
            .await
            .unwrap(),
    );
    let Screen::IdentityReady { did, key_id, .. } = ready else {
        panic!("not ready: {ready:?}")
    };
    assert!(did.starts_with("did:scid:coasys:1:"));
    assert_eq!(key_id, "d1");

    // The executor speaks for it, and the key log lists `incept` with d1.
    let status = a.call("identity.status", json!({})).await;
    assert_eq!(status["did"], did);
    assert_eq!(status["keyId"], "d1");
    let log = a
        .call(
            "identity.log",
            json!({ "did": did, "from": 0, "fresh": true }),
        )
        .await;
    let ops: Vec<&str> = log["events"]
        .as_array()
        .unwrap()
        .iter()
        .map(|e| e["op"].as_str().unwrap())
        .collect();
    assert_eq!(ops, ["incept"]);
    // d1 is listed with this computer's custody enc key, so the record key is wrapped to it.
    let (kept, listed) = kept_and_listed_enc(&a, &vault_dir, &did, "d1").await;
    assert_eq!(listed, kept);
    let public = custody.public_state().await.unwrap();
    assert_eq!(public.did.as_deref(), Some(did.as_str()));
    assert!(public.holds_master.is_some());
    assert!(!public.enc_mismatch);

    // ─── 2. A second executor, named as operated by the identity, joins it ───
    let b = world.start_node("b", Some(&did), None, None).await;
    let enter = shown.record(&custody.start(IdentityStep::AddDevice).await.unwrap());
    assert!(matches!(enter, Screen::EnterPassphrase { error: None }));
    let wrong = shown.record(
        &custody
            .step(StepInput::Passphrase {
                passphrase: "not the passphrase at all".into(),
                confirm: None,
            })
            .await
            .unwrap(),
    );
    assert!(
        matches!(wrong, Screen::EnterPassphrase { error: Some(_) }),
        "{wrong:?}"
    );
    let offer = shown.record(
        &custody
            .step(StepInput::Passphrase {
                passphrase: PASSPHRASE.into(),
                confirm: None,
            })
            .await
            .unwrap(),
    );
    let Screen::Offer { link, qr_svg, .. } = offer else {
        panic!("no offer: {offer:?}")
    };
    assert!(link.starts_with("https://coasys.id/o#coasys:offer:1:"));
    assert!(qr_svg.contains("<svg"));

    let mut claim_cmd = Command::new(world.executor());
    claim_cmd.current_dir(&js).args([
        "--executor-url",
        &b.url(),
        "claim",
        &link,
        "--hint",
        "server b",
    ]);
    let mut claim = Proc::spawn(claim_cmd, "claim");
    let waiting = tokio::spawn({
        let custody = custody.clone();
        async move { custody.step(StepInput::WaitClaim).await }
    });
    let b_code = claim
        .wait_for(60, |l| l.starts_with("Match code: "))
        .trim_start_matches("Match code: ")
        .trim()
        .to_string();
    let matched = shown.record(&waiting.await.unwrap().unwrap());
    let Screen::Match {
        code,
        hint,
        can_keep,
        own_name,
        bot: false,
        browser: false,
    } = matched
    else {
        panic!("no match: {matched:?}")
    };
    assert_eq!(code, b_code, "both sides show the same code");
    assert_eq!(hint.as_deref(), Some("server b"));
    // A node offer: the server may not keep the master key. Making the identity listed this
    // computer in the record already, so the link does not ask its name.
    assert!(!can_keep);
    assert!(!own_name);
    let confirm = StepInput::Confirm {
        name: None,
        keep_master: false,
        this_name: None,
    };
    let linked = shown.record(&custody.step(confirm).await.unwrap());
    assert!(
        matches!(
            linked,
            Screen::Linked {
                seq: 1,
                master_sent: false,
                note: None,
                bot: false
            }
        ),
        "{linked:?}"
    );
    claim.wait_for(60, |l| l.starts_with(&format!("Joined {did} as d2")));
    let b_status = b.call("identity.status", json!({})).await;
    assert_eq!(
        (b_status["did"].as_str(), b_status["keyId"].as_str()),
        (Some(did.as_str()), Some("d2"))
    );

    // ─── 4. Unlink d2, then revoke it as lost since a time the store takes ───
    let confirm = shown.record(
        &custody
            .start(IdentityStep::Unlink {
                key_id: "d2".into(),
            })
            .await
            .unwrap(),
    );
    assert!(
        matches!(&confirm, Screen::UnlinkConfirm { key_id, passphrase: true, .. } if key_id == "d2")
    );
    let unlinked = shown.record(
        &custody
            .step(StepInput::Unlink {
                passphrase: Some(PASSPHRASE.into()),
            })
            .await
            .unwrap(),
    );
    assert!(
        matches!(&unlinked, Screen::Unlinked { key_id, seq: 2 } if key_id == "d2"),
        "{unlinked:?}"
    );
    let confirm = shown.record(
        &custody
            .start(IdentityStep::Revoke {
                key_id: "d2".into(),
            })
            .await
            .unwrap(),
    );
    assert!(
        matches!(&confirm, Screen::RevokeConfirm { key_id, passphrase: true, .. } if key_id == "d2")
    );
    let wrong = shown.record(
        &custody
            .step(StepInput::Revoke {
                rotate: false,
                passphrase: Some("still not the passphrase".into()),
                since: None,
            })
            .await
            .unwrap(),
    );
    assert!(matches!(
        wrong,
        Screen::RevokeConfirm { error: Some(_), .. }
    ));
    let in_the_future = shown.record(
        &custody
            .step(StepInput::Revoke {
                rotate: false,
                passphrase: Some(PASSPHRASE.into()),
                // One day ahead: below the executor's 2^53 limit, so the store's own refusal of a
                // time in the future is what answers.
                since: Some(now_ms() + 86_400_000),
            })
            .await
            .unwrap(),
    );
    assert!(
        matches!(&in_the_future, Screen::RevokeConfirm { error: Some(e), .. } if e.contains("future")),
        "{in_the_future:?}"
    );
    let revoked = shown.record(
        &custody
            .step(StepInput::Revoke {
                rotate: false,
                passphrase: Some(PASSPHRASE.into()),
                since: Some(now_ms()),
            })
            .await
            .unwrap(),
    );
    assert!(
        matches!(&revoked, Screen::Revoked { key_id, seq: 3 } if key_id == "d2"),
        "{revoked:?}"
    );
    let log = a
        .call(
            "identity.log",
            json!({ "did": did, "from": 0, "fresh": true }),
        )
        .await;
    let ops: Vec<&str> = log["events"]
        .as_array()
        .unwrap()
        .iter()
        .map(|e| e["op"].as_str().unwrap())
        .collect();
    assert_eq!(ops, ["incept", "add", "unlink", "revoke"]);
    let devices = a.call("identity.devices", json!({})).await;
    let d2 = devices
        .as_array()
        .unwrap()
        .iter()
        .find(|d| d["keyId"] == "d2")
        .unwrap();
    assert_eq!(
        (&d2["unlinkedSeq"], &d2["revokedSeq"]),
        (&json!(2), &json!(3))
    );
    let b_status = b.call("identity.status", json!({})).await;
    assert_eq!(
        b_status["revoked"], 3,
        "the second executor reports its key revoked"
    );
    // This computer cannot revoke itself.
    assert!(matches!(
        custody
            .start(IdentityStep::Revoke {
                key_id: "d1".into()
            })
            .await
            .unwrap(),
        Screen::Failed { .. }
    ));

    // ─── No master key leaves custody ───
    let scid = did.rsplit(':').next().unwrap();
    let sealed = FileStore::new(&vault_dir)
        .get(&item_name(scid))
        .unwrap()
        .expect("the custody item");
    let item = seal::open(&sealed, scid, PASSPHRASE).unwrap();
    let master = *item.master;
    assert!(
        !sealed.windows(32).any(|w| w == master),
        "the master key rests sealed"
    );
    let forms = [
        bs58::encode(master).into_string(),
        master
            .iter()
            .map(|b| format!("{b:02x}"))
            .collect::<String>(),
        serde_json::to_string(&master.to_vec()).unwrap(),
    ];
    for screen in &shown.0 {
        for form in &forms {
            assert!(
                !screen.contains(form.as_str()),
                "a screen carried the master key: {screen}"
            );
        }
        assert!(
            !screen.contains(PASSPHRASE),
            "a screen carried the passphrase"
        );
    }
    // Nor does the public state, which the main window reads.
    let public = serde_json::to_string(&custody.public_state().await.unwrap()).unwrap();
    for form in &forms {
        assert!(!public.contains(form.as_str()));
    }
}

/// A desktop executor — `--custody-channel` with the custody credential on stdin, no `--operator`,
/// so no operator record — joins the identity of the first holder that links it, through its own
/// custody service as the desktop apps run it ("Show code" here, "Enter code" on the
/// holder). B takes the master key, and after the holder rotates it, takes the new one the
/// holder sends it. Its join records the operator (`FirstRun`; the claim alone records nothing): while
/// bound an offer of another identity is refused `already-linked`, and after the holder revokes
/// its key, `first-link` — before anything reaches the store.
#[tokio::test(flavor = "multi_thread")]
async fn a_desktop_executor_takes_its_first_link_as_its_operator() {
    let Some((_one, world)) = set_up().await else {
        return;
    };

    // A: a computer keeping the master key of the identity B joins.
    let (a_admin, a_custody) = (
        "custody-live-a-admin",
        "custody-live-a-custody-channel-credential",
    );
    let a = world
        .start_node("a", None, Some(a_admin), Some(a_custody))
        .await;
    let holder = custody_on(a.url(), a_custody, &world.dir.join("custody-a"));
    let (did, phrase) = make_identity(&holder).await;

    // C: another person's computer, with an identity of its own and an offer of it.
    let (c_admin, c_custody) = (
        "custody-live-c-admin",
        "custody-live-c-custody-channel-credential",
    );
    let c = world
        .start_node("c", None, Some(c_admin), Some(c_custody))
        .await;
    let stranger = custody_on(c.url(), c_custody, &world.dir.join("custody-c"));
    let (other_did, _) = make_identity(&stranger).await;
    assert_ne!(other_did, did);
    let enter = stranger.start(IdentityStep::AddDevice).await.unwrap();
    assert!(
        matches!(enter, Screen::EnterPassphrase { error: None }),
        "{enter:?}"
    );
    let offer = stranger
        .step(StepInput::Passphrase {
            passphrase: PASSPHRASE.into(),
            confirm: None,
        })
        .await
        .unwrap();
    let Screen::Offer {
        link: other_offer, ..
    } = offer
    else {
        panic!("no offer: {offer:?}")
    };

    // B: the desktop executor, and its custody service on the custody credential alone.
    let (b_admin, b_custody) = (
        "custody-live-b-admin",
        "custody-live-b-custody-channel-credential",
    );
    let b = world
        .start_node("b", None, Some(b_admin), Some(b_custody))
        .await;
    let b_dir = world.dir.join("custody-b");
    let device = custody_on(b.url(), b_custody, &b_dir);
    let shown = device.start(IdentityStep::ShowCode).await.unwrap();
    let Screen::DeviceCode {
        code: device_code, ..
    } = shown
    else {
        panic!("no device code: {shown:?}")
    };
    assert!(device_code.contains("coasys:device:1:"), "{device_code}");

    // The holder scans B's code and sends it the offer; B's executor claims it from its inbox.
    let enter = holder.start(IdentityStep::ScanDevice).await.unwrap();
    assert!(
        matches!(enter, Screen::EnterCode { error: None }),
        "{enter:?}"
    );
    let unlock = holder
        .step(StepInput::Code { code: device_code })
        .await
        .unwrap();
    assert!(
        matches!(unlock, Screen::EnterPassphrase { error: None }),
        "{unlock:?}"
    );
    let sent = holder
        .step(StepInput::Passphrase {
            passphrase: PASSPHRASE.into(),
            confirm: None,
        })
        .await
        .unwrap();
    assert!(matches!(sent, Screen::CodeSent { .. }), "{sent:?}");
    let (matched, device_matched) = tokio::join!(
        holder.step(StepInput::WaitClaim),
        device.step(StepInput::WaitLink)
    );
    let matched = matched.unwrap();
    let Screen::Match { code, can_keep, .. } = matched else {
        panic!("no match: {matched:?}")
    };
    let device_matched = device_matched.unwrap();
    let Screen::DeviceMatch {
        code: device_shows,
        did: joining,
        needs_accept,
        ..
    } = device_matched
    else {
        panic!("no device match: {device_matched:?}")
    };
    assert_eq!(code, device_shows, "both sides show the same code");
    assert_eq!(joining, did);
    // Claimed over the custody channel: a desktop app may keep the master key.
    assert!(can_keep);

    // The claim records nothing yet: until B joins, a claim that never completes (the wrong code
    // scanned, the holder said No) leaves B free to claim again. Nothing here claims C's offer
    // before the join, so B's own join is the only one in flight.

    // The holder confirms and sends B the master key, and B joins the identity — which records it
    // as B's operator. Where B's executor binds only once the person accepts the identity there (a
    // first run), B accepts first, and the accept waits for the join.
    let (linked, joined) = tokio::join!(
        holder.step(StepInput::Confirm {
            name: Some("Desktop B".into()),
            keep_master: true,
            this_name: Some("Desktop A".into()),
        }),
        device.step(if needs_accept {
            StepInput::Accept
        } else {
            StepInput::WaitJoin
        })
    );
    let linked = linked.unwrap();
    assert!(
        matches!(
            linked,
            Screen::Linked {
                seq: 1,
                master_sent: true,
                ..
            }
        ),
        "{linked:?}"
    );
    let joined = joined.unwrap();
    assert!(
        matches!(&joined, Screen::Joined { did: d, key_id } if *d == did && key_id == "d2"),
        "{joined:?}"
    );
    let status = b.call("identity.status", json!({})).await;
    assert_eq!(
        (status["did"].as_str(), status["keyId"].as_str()),
        (Some(did.as_str()), Some("d2"))
    );

    // d2 is listed with B's custody enc key, not its executor's: the master key was sealed to it.
    let (kept, listed) = kept_and_listed_enc(&b, &b_dir, &did, "d2").await;
    assert_eq!(listed, kept);
    assert_ne!(status["deviceEnc"].as_str(), Some(kept.as_str()));
    // B's store is sealed, so the master key waits for the person to take it.
    let mut waiting = false;
    for _ in 0..60 {
        let public = device.public_state().await.unwrap();
        assert!(!public.enc_mismatch, "{public:?}");
        if public.master_waiting {
            waiting = true;
            break;
        }
        tokio::time::sleep(Duration::from_millis(500)).await;
    }
    assert!(waiting, "the master key sealed to B never arrived");

    // The pending seal is the custody service's alone to open. No call answers it opened: there is
    // no `identity.takeMaster` for the operator or for the custody channel.
    for (who, credential) in [
        ("the admin credential", b_admin),
        ("the custody channel", b_custody),
    ] {
        let refused = b
            .try_call_as(credential, "identity.takeMaster", json!({}))
            .await
            .expect_err("the executor answered a master key in plaintext");
        println!("identity.takeMaster on {who}: {refused}");
        // An unknown method (404), or refused outright (403): never an error on the way there.
        assert!(
            refused.contains("404") || refused.contains("403"),
            "{who}: {refused}"
        );
    }
    // The operator cannot read it even sealed: only the custody channel can.
    b.try_call("identity.inboxSealed", json!({}))
        .await
        .expect_err("the admin credential read the sealed inbox");
    let pending: Vec<Value> = serde_json::from_value(
        b.try_call_as(b_custody, "identity.inboxSealed", json!({}))
            .await
            .unwrap(),
    )
    .unwrap();
    let scid = did.rsplit(':').next().unwrap();
    let message = pending
        .iter()
        .find(|m| m["scid"] == scid && m["keyId"] == "d2")
        .unwrap_or_else(|| panic!("no pending seal for d2: {pending:?}"));
    let address = ad4m_identity_core::inbox::InboxAddress::Joined {
        scid: scid.to_string(),
        key_id: "d2".into(),
    };
    // It opens with the custody enc key kept here, to a master key. An HPKE seal opens with the
    // one key it was sealed to, and the log lists `kept` for d2, not `deviceEnc` (checked above).
    // That it does not open with the executor's own enc key is not tried here: that key is
    // derived inside the executor's keystore from its device key, and no call answers it, so
    // this test has nothing to try it with.
    let status = b.call("identity.status", json!({})).await;
    let custody_secret: [u8; 32] = FileStore::new(&b_dir)
        .get(&enc_item_name(status["deviceKey"].as_str().unwrap()).unwrap())
        .unwrap()
        .unwrap()
        .try_into()
        .unwrap();
    let opened = ad4m_identity_core::inbox::open(
        &ad4m_identity_core::X25519Secret::from(custody_secret),
        &address,
        None,
        message["sealed"].as_str().unwrap(),
    )
    .expect("the custody enc key opens the pending seal");
    assert!(
        matches!(
            opened.body,
            ad4m_identity_core::inbox::InboxBody::Master { .. }
        ),
        "{opened:?}"
    );
    let set = device.start(IdentityStep::TakeMaster).await.unwrap();
    assert!(
        matches!(set, Screen::SetPassphrase { error: None }),
        "{set:?}"
    );
    let taken = device
        .step(StepInput::Passphrase {
            passphrase: PASSPHRASE.into(),
            confirm: Some(PASSPHRASE.into()),
        })
        .await
        .unwrap();
    assert!(
        matches!(&taken, Screen::MasterTaken { did: d, .. } if *d == did),
        "{taken:?}"
    );
    let public = device.public_state().await.unwrap();
    assert!(public.holds_master.is_some() && !public.master_waiting);
    let scid = did.rsplit(':').next().unwrap();
    let sealed = FileStore::new(&b_dir)
        .get(&item_name(scid))
        .unwrap()
        .expect("B's master key item");
    let b_master = *seal::open(&sealed, scid, PASSPHRASE).unwrap().master;
    let a_sealed = FileStore::new(world.dir.join("custody-a"))
        .get(&item_name(scid))
        .unwrap()
        .unwrap();
    assert_eq!(
        b_master,
        *seal::open(&a_sealed, scid, PASSPHRASE).unwrap().master,
        "B keeps the holder's master key"
    );

    // The holder rotates the master key with its words. B kept the old one, so A sends B the new
    // one sealed to B's custody enc key, and B takes it behind the passphrase it keeps the old one
    // under.
    let enter = holder.start(IdentityStep::RotateMaster).await.unwrap();
    assert!(
        matches!(&enter, Screen::EnterWords { purpose, .. } if *purpose == "rotate"),
        "{enter:?}"
    );
    let unlock = holder
        .step(StepInput::TwelveWords {
            words: phrase.into(),
        })
        .await
        .unwrap();
    assert!(
        matches!(unlock, Screen::EnterPassphrase { error: None }),
        "{unlock:?}"
    );
    let rotated = holder
        .step(StepInput::Passphrase {
            passphrase: PASSPHRASE.into(),
            confirm: None,
        })
        .await
        .unwrap();
    assert!(
        matches!(rotated, Screen::MasterRotated { index: 1, .. }),
        "{rotated:?}"
    );
    let a_sealed = FileStore::new(world.dir.join("custody-a"))
        .get(&item_name(scid))
        .unwrap()
        .unwrap();
    let a_new_master = *seal::open(&a_sealed, scid, PASSPHRASE).unwrap().master;
    assert_ne!(
        a_new_master, b_master,
        "the holder keeps the new master key"
    );
    let mut waiting = false;
    for _ in 0..60 {
        let public = device.public_state().await.unwrap();
        assert!(!public.enc_mismatch, "{public:?}");
        if public.master_waiting {
            waiting = true;
            break;
        }
        tokio::time::sleep(Duration::from_millis(500)).await;
    }
    assert!(waiting, "the new master key sealed to B never arrived");
    let enter = device.start(IdentityStep::TakeMaster).await.unwrap();
    assert!(
        matches!(enter, Screen::EnterPassphrase { error: None }),
        "{enter:?}"
    );
    let taken = device
        .step(StepInput::Passphrase {
            passphrase: PASSPHRASE.into(),
            confirm: None,
        })
        .await
        .unwrap();
    assert!(
        matches!(&taken, Screen::MasterTaken { did: d, .. } if *d == did),
        "{taken:?}"
    );
    let public = device.public_state().await.unwrap();
    assert!(public.holds_master.is_some() && !public.master_waiting);
    let sealed = FileStore::new(&b_dir)
        .get(&item_name(scid))
        .unwrap()
        .expect("B's master key item");
    assert_eq!(
        *seal::open(&sealed, scid, PASSPHRASE).unwrap().master,
        a_new_master,
        "B keeps the holder's new master key"
    );

    // Bound to A's identity, B refuses an offer of another one: its key speaks for an identity.
    let refused = b
        .try_call(
            "identity.claimOffer",
            json!({ "offer": other_offer, "canKeepMaster": false }),
        )
        .await
        .expect_err("a linked desktop executor claimed an offer of a second identity");
    assert!(refused.contains("already-linked"), "{refused}");
    assert_eq!(log_ops(&c, &other_did).await, ["incept"]);

    // Once the holder revokes d2, B's key speaks for no identity, but the operator it recorded
    // at the join stays: an offer of another identity is now refused `first-link`.
    let confirm = holder
        .start(IdentityStep::Revoke {
            key_id: "d2".into(),
        })
        .await
        .unwrap();
    assert!(
        matches!(&confirm, Screen::RevokeConfirm { key_id, .. } if key_id == "d2"),
        "{confirm:?}"
    );
    let revoked = holder
        .step(StepInput::Revoke {
            rotate: false,
            passphrase: Some(PASSPHRASE.into()),
            since: None,
        })
        .await
        .unwrap();
    assert!(
        matches!(&revoked, Screen::Revoked { key_id, seq: 3 } if key_id == "d2"),
        "{revoked:?}"
    );
    let status = b.call("identity.status", json!({})).await;
    assert_eq!(status["revoked"], 3, "B reports its key revoked: {status}");
    let refused = b
        .try_call(
            "identity.claimOffer",
            json!({ "offer": other_offer, "canKeepMaster": false }),
        )
        .await
        .expect_err("a desktop executor claimed an offer of an identity not its operator");
    assert!(refused.contains("first-link"), "{refused}");
    assert!(
        refused.contains(&did) && refused.contains(&other_did),
        "the refusal names the operator and the offer's identity: {refused}"
    );
    // C's identity never got B's key.
    assert_eq!(log_ops(&c, &other_did).await, ["incept"]);
}

/// The ops of `did`'s log, fresh from the store, as `node` reads it.
async fn log_ops(node: &Node, did: &str) -> Vec<String> {
    let log = node
        .call(
            "identity.log",
            json!({ "did": did, "from": 0, "fresh": true }),
        )
        .await;
    log["events"]
        .as_array()
        .unwrap()
        .iter()
        .map(|e| e["op"].as_str().unwrap().to_string())
        .collect()
}

/// "Add a cloud device" end to end: the custody service of the person's executor A adds a host
/// executor H (multi-user, sign-up `by_invite`) as a device. The host asks for an invite, claims
/// the offer with its managed agent, both show the match code, the holder confirms, and the
/// custody service follows `host.joinStatus` until the host serves the person. The host lists the
/// tenant active and the invite spent, the identity's key log lists the host's device key, and the
/// private record names the host.
#[tokio::test(flavor = "multi_thread")]
async fn add_a_cloud_device_through_the_custody_service() {
    let Some((_one, world)) = set_up().await else {
        return;
    };
    let (a_admin, a_custody) = (
        "custody-cloud-admin-credential",
        "custody-cloud-custody-credential",
    );
    let host_admin = "custody-cloud-host-admin-credential";
    let a = world
        .start_node("a", None, Some(a_admin), Some(a_custody))
        .await;
    let h = world.start_node("h", None, Some(host_admin), None).await;
    h.call("user.setMultiUserEnabled", json!({ "enabled": true }))
        .await;
    h.call("host.setPolicy", json!({ "signup": "by_invite" }))
        .await;
    let invite = h
        .call(
            "host.createInvite",
            json!({ "expiresInDays": 1, "note": "custody live" }),
        )
        .await;
    let secret = invite["secret"].as_str().unwrap().to_string();

    let custody = custody_on(a.url(), a_custody, &world.dir.join("custody"));
    let (did, _) = make_identity(&custody).await;
    assert_eq!(log_ops(&a, &did).await, ["incept"]);

    // The person types the host's address; the executor behind it is on this computer.
    let host = ad4m_custody::cloud::CloudHost::Address { url: h.url() };
    let mut screen = custody
        .start(IdentityStep::AddCloudDevice { host })
        .await
        .unwrap();
    if matches!(screen, Screen::EnterPassphrase { error: None }) {
        screen = custody
            .step(StepInput::Passphrase {
                passphrase: PASSPHRASE.into(),
                confirm: None,
            })
            .await
            .unwrap();
    }
    // The host's policy is by invite: the first thing asked is the invite.
    assert!(
        matches!(&screen, Screen::CloudInvite { error: None, .. }),
        "{screen:?}"
    );
    // Something that is not an invite is refused on the same screen.
    let refused = custody
        .step(StepInput::Invite {
            code: "not an invite!".into(),
        })
        .await
        .unwrap();
    assert!(
        matches!(&refused, Screen::CloudInvite { error: Some(_), .. }),
        "{refused:?}"
    );
    let joining = custody
        .step(StepInput::Invite {
            code: format!("https://coasys.id/i#{secret}"),
        })
        .await
        .unwrap();
    assert!(
        matches!(joining, Screen::CloudJoining { .. }),
        "{joining:?}"
    );

    let matched = custody.step(StepInput::WaitClaim).await.unwrap();
    let Screen::CloudMatch { code, .. } = matched else {
        panic!("no match code: {matched:?}")
    };
    assert!(!code.is_empty());
    // Nothing is in the key log until the holder confirms the match.
    assert_eq!(log_ops(&a, &did).await, ["incept"]);

    let added = custody
        .step(StepInput::Confirm {
            name: Some("My host".into()),
            keep_master: false,
            this_name: Some("Holder".into()),
        })
        .await
        .unwrap();
    let Screen::CloudAdded { active, note, .. } = added else {
        panic!("not added: {added:?}")
    };
    assert!(active, "the host serves the person once the add returns");
    assert_eq!(note, None, "the device list was written");

    // The host lists the person as an active tenant, and the invite is spent by it.
    let tenants = h.call("host.tenants", json!({})).await;
    let tenants = tenants.as_array().unwrap();
    assert_eq!(tenants.len(), 1, "{tenants:?}");
    assert_eq!(tenants[0]["didScid"], json!(did));
    assert_eq!(
        tenants[0]["state"].as_str().unwrap().to_lowercase(),
        "active"
    );
    let invites = h.call("host.listInvites", json!({})).await;
    let invites = invites.as_array().unwrap();
    assert_eq!(invites.len(), 1);
    assert!(
        invites[0]["usedBy"].is_string(),
        "the invite is spent: {invites:?}"
    );

    // The key log lists the host's own device key, as a live device that is not this computer.
    assert_eq!(log_ops(&a, &did).await, ["incept", "add"]);
    let devices = a.call("identity.devices", json!({})).await;
    let devices = devices.as_array().unwrap();
    assert_eq!(devices.len(), 2, "{devices:?}");
    let listed = devices.iter().find(|d| d["keyId"] == "d2").unwrap();
    assert_eq!(listed["thisDevice"], json!(false));
    assert!(listed["revokedSeq"].is_null() && listed["unlinkedSeq"].is_null());
    assert_eq!(listed["bot"], json!(false));
    assert!(
        listed["sign"].as_str().is_some_and(|k| !k.is_empty()),
        "the log lists the host's device key: {listed:?}"
    );

    // The private record names the host, by the name the holder gave it.
    let state = custody.public_state().await.unwrap();
    let named = serde_json::to_value(&state.devices).unwrap();
    let record_host = named
        .as_array()
        .unwrap()
        .iter()
        .find(|d| d["keyId"] == "d2")
        .unwrap_or_else(|| panic!("the record lists no d2: {named}"));
    assert_eq!(record_host["name"], json!("My host"));
}

/// The holder's side of the phone app's emulator run for the device key: an identity made
/// on executor A, an offer for the phone, and the `add` that lists the phone's device key once its
/// claim matches. The phone is driven by hand or by script meanwhile; this case only waits.
///
/// Skipped unless `CUSTODY_PHONE_DIR` names a folder as well. Into it go `offer.json` (the link,
/// executor A's URL, the store's URL and the identity) once the offer is open, and `joined.json`
/// (the match code and the identity's log) once the phone's key is added. Then executor A keeps
/// running, for the phone's key login, until a file `done` appears there (or 30 minutes pass).
#[tokio::test(flavor = "multi_thread")]
async fn a_phone_joins_through_an_offer() {
    let Ok(out) = std::env::var("CUSTODY_PHONE_DIR").map(PathBuf::from) else {
        eprintln!("skipped: set CUSTODY_PHONE_DIR (see a_phone_joins_through_an_offer)");
        return;
    };
    let Some((_one, world)) = set_up().await else {
        return;
    };
    std::fs::create_dir_all(&out).unwrap();
    // The custody service runs on the custody channel: only that channel co-signs an incept listing
    // the custody service's own enc key. The admin credential stays for operator calls.
    let (a_admin, a_custody) = (
        "custody-phone-admin-credential",
        "custody-phone-custody-credential",
    );
    let a = world
        .start_node("a", None, Some(a_admin), Some(a_custody))
        .await;
    let custody = custody_on(a.url(), a_custody, &world.dir.join("custody"));
    let (did, _) = make_identity(&custody).await;
    assert_eq!(log_ops(&a, &did).await, ["incept"]);

    let enter = custody.start(IdentityStep::AddDevice).await.unwrap();
    assert!(matches!(enter, Screen::EnterPassphrase { error: None }));
    let offer = custody
        .step(StepInput::Passphrase {
            passphrase: PASSPHRASE.into(),
            confirm: None,
        })
        .await
        .unwrap();
    let Screen::Offer { link, .. } = offer else {
        panic!("no offer: {offer:?}")
    };
    let offer_file = json!({
        "link": link,
        "executor": a.url(),
        "store": world.store_url,
        "did": did,
    });
    std::fs::write(out.join("offer.json"), offer_file.to_string()).unwrap();
    eprintln!("offer open: {offer_file}");

    let matched = custody.step(StepInput::WaitClaim).await.unwrap();
    let Screen::Match {
        code,
        hint,
        can_keep,
        ..
    } = matched
    else {
        panic!("no match: {matched:?}")
    };
    eprintln!("match code {code}, hint {hint:?}");
    // A phone offered no master key in 2a: it says it cannot keep one.
    assert!(!can_keep);
    let linked = custody
        .step(StepInput::Confirm {
            name: hint.clone(),
            keep_master: false,
            this_name: Some("Holder".into()),
        })
        .await
        .unwrap();
    assert!(
        matches!(
            linked,
            Screen::Linked {
                master_sent: false,
                ..
            }
        ),
        "{linked:?}"
    );
    assert_eq!(log_ops(&a, &did).await, ["incept", "add"]);
    let log = a
        .call(
            "identity.log",
            json!({ "did": did, "from": 0, "fresh": true }),
        )
        .await;
    let joined = json!({ "code": code, "hint": hint, "log": log });
    std::fs::write(out.join("joined.json"), joined.to_string()).unwrap();
    eprintln!("joined: {joined}");

    let deadline = std::time::Instant::now() + Duration::from_secs(30 * 60);
    while !out.join("done").exists() && std::time::Instant::now() < deadline {
        tokio::time::sleep(Duration::from_secs(1)).await;
    }
}

/// Waits up to 30 minutes for the file `name` in `out`, which the person driving the phone (or a
/// script) writes when the phone has done its part.
async fn wait_for_file(out: &Path, name: &str) -> bool {
    let deadline = std::time::Instant::now() + Duration::from_secs(30 * 60);
    eprintln!("waiting for {name}");
    while !out.join(name).exists() {
        if std::time::Instant::now() > deadline {
            return false;
        }
        tokio::time::sleep(Duration::from_secs(1)).await;
    }
    true
}

fn write_step(out: &Path, name: &str, value: Value) {
    std::fs::write(out.join(name), value.to_string()).unwrap();
    eprintln!("{name}: {value}");
}

/// Answers the passphrase screens a step shows on a Linux custody service, until another one.
async fn through_passphrase(custody: &CustodyHandle, mut screen: Screen) -> Screen {
    loop {
        let confirm = match screen {
            Screen::EnterPassphrase { .. } => None,
            Screen::SetPassphrase { .. } => Some(PASSPHRASE.into()),
            other => return other,
        };
        screen = custody
            .step(StepInput::Passphrase {
                passphrase: PASSPHRASE.into(),
                confirm,
            })
            .await
            .unwrap();
    }
}

/// Polls `custody`'s public state until `found` picks something out of it (30 minutes at most).
async fn poll_state<T>(
    custody: &CustodyHandle,
    what: &str,
    found: impl Fn(&ad4m_custody::CustodyPublic) -> Option<T>,
) -> T {
    let deadline = std::time::Instant::now() + Duration::from_secs(30 * 60);
    eprintln!("waiting for {what}");
    loop {
        if let Ok(state) = custody.public_state().await {
            if let Some(t) = found(&state) {
                return t;
            }
        }
        assert!(std::time::Instant::now() < deadline, "no {what}");
        tokio::time::sleep(Duration::from_secs(2)).await;
    }
}

/// The computers' side of the phone app's emulator run for the master key on the phone.
/// Executor A, with this computer's custody service as "Desktop A", makes an identity; the phone
/// joins it by its offer link and asks for the master key, which A sends; the phone takes it
/// behind its biometric. Then the phone is the holder: it adds desktop B by the code B shows, B
/// asks it for the master key, and the phone answers behind its biometric again.
///
/// Skipped unless `CUSTODY_PHONE_MASTER_DIR` names a folder. The case writes a file there at each
/// point the phone takes over and waits for the phone's file after it:
///
/// | writes | the phone then | and writes |
/// |---|---|---|
/// | `store.json` (the store's URL and key, A's URL) | is built for that store, installed | `ready` |
/// | `offer.json` (the link) | joins by it, signs in to A, asks for the master key | — |
/// | `answered.json` (the request's code) | takes the master key | `taken` |
/// | `device.json` (B's code) | adds B by it, without the master key | — |
/// | `b-asked.json` (B's request's code) | answers it | — |
/// | `b-taken.json` | is done | `done` |
#[tokio::test(flavor = "multi_thread")]
async fn a_phone_keeps_the_master_key_and_answers_for_it() {
    let Ok(out) = std::env::var("CUSTODY_PHONE_MASTER_DIR").map(PathBuf::from) else {
        eprintln!("skipped: set CUSTODY_PHONE_MASTER_DIR (see a_phone_keeps_the_master_key_and_answers_for_it)");
        return;
    };
    let Some((_one, world)) = set_up().await else {
        return;
    };
    std::fs::create_dir_all(&out).unwrap();
    // The custody service runs on the custody channel: only that channel co-signs an incept listing
    // the custody service's own enc key. The admin credential stays for operator calls.
    let (a_admin, a_custody) = (
        "custody-phone-2b-admin-credential",
        "custody-phone-2b-custody-credential",
    );
    let a = world
        .start_node("a", None, Some(a_admin), Some(a_custody))
        .await;
    let custody = custody_on(a.url(), a_custody, &world.dir.join("custody"));
    let (did, _) = make_identity(&custody).await;
    write_step(
        &out,
        "store.json",
        json!({ "store": world.store_url, "keys": world.store_key, "executor": a.url(), "did": did }),
    );
    assert!(
        wait_for_file(&out, "ready").await,
        "the phone was not ready"
    );

    // The phone joins by the offer link, without the master key.
    let enter = custody.start(IdentityStep::AddDevice).await.unwrap();
    let Screen::Offer { link, .. } = through_passphrase(&custody, enter).await else {
        panic!("no offer")
    };
    write_step(&out, "offer.json", json!({ "link": link }));
    let mut matched = custody.step(StepInput::WaitClaim).await.unwrap();
    while matches!(matched, Screen::Offer { .. }) {
        matched = custody.step(StepInput::WaitClaim).await.unwrap();
    }
    let Screen::Match {
        code,
        hint,
        can_keep,
        ..
    } = matched
    else {
        panic!("no match: {matched:?}")
    };
    eprintln!("phone claimed: code {code}, hint {hint:?}, can keep the master key: {can_keep}");
    let linked = custody
        .step(StepInput::Confirm {
            name: hint.clone(),
            keep_master: false,
            this_name: Some("Desktop A".into()),
        })
        .await
        .unwrap();
    assert!(
        matches!(
            linked,
            Screen::Linked {
                master_sent: false,
                ..
            }
        ),
        "{linked:?}"
    );
    assert_eq!(log_ops(&a, &did).await, ["incept", "add"]);

    // The phone asks for the master key; this computer answers.
    let request = poll_state(&custody, "the phone's send-master request", |state| {
        state
            .requests
            .iter()
            .find(|r| r.kind == "send-master" && r.by == "d2")
            .map(|r| r.id.clone())
    })
    .await;
    let shown = custody
        .start(IdentityStep::AnswerRequest { id: request })
        .await
        .unwrap();
    let Screen::Request { code, device, .. } = shown else {
        panic!("no request: {shown:?}")
    };
    let answered = custody
        .step(StepInput::Answer {
            passphrase: Some(PASSPHRASE.into()),
        })
        .await
        .unwrap();
    assert!(
        matches!(answered, Screen::RequestAnswered { .. }),
        "{answered:?}"
    );
    write_step(
        &out,
        "answered.json",
        json!({ "code": code, "device": device }),
    );
    assert!(
        wait_for_file(&out, "taken").await,
        "the phone did not take the master key"
    );
    poll_state(
        &custody,
        "the record saying the phone keeps the master key",
        |state| {
            state
                .devices
                .iter()
                .any(|d| {
                    d.key_id == "d2"
                        && serde_json::to_value(d.holds_master).ok() == Some(json!(true))
                })
                .then_some(())
        },
    )
    .await;

    // The phone is the holder: it adds B by B's code, without the master key.
    let (b_admin, b_custody) = ("custody-phone-2b-b-admin", "custody-phone-2b-b-custody");
    let b = world
        .start_node("b", None, Some(b_admin), Some(b_custody))
        .await;
    let device = custody_on(b.url(), b_custody, &world.dir.join("custody-b"));
    let Screen::DeviceCode {
        code: device_code, ..
    } = device.start(IdentityStep::ShowCode).await.unwrap()
    else {
        panic!("no device code")
    };
    write_step(&out, "device.json", json!({ "code": device_code }));
    let mut b_matched = device.step(StepInput::WaitLink).await.unwrap();
    while matches!(b_matched, Screen::DeviceCode { .. }) {
        b_matched = device.step(StepInput::WaitLink).await.unwrap();
    }
    let Screen::DeviceMatch {
        code: b_code,
        did: joining,
        ..
    } = b_matched
    else {
        panic!("no device match: {b_matched:?}")
    };
    assert_eq!(joining, did);
    eprintln!("B shows {b_code}");
    let mut joined = device.step(StepInput::WaitJoin).await.unwrap();
    while matches!(joined, Screen::DeviceMatch { .. }) {
        joined = device.step(StepInput::WaitJoin).await.unwrap();
    }
    let Screen::Joined { key_id: b_key, .. } = joined else {
        panic!("B did not join: {joined:?}")
    };
    assert_eq!(log_ops(&a, &did).await, ["incept", "add", "add"]);

    // B asks for the master key; the phone answers.
    let asked = device.start(IdentityStep::AskMaster).await.unwrap();
    let Screen::Asked {
        code: asked_code, ..
    } = asked
    else {
        panic!("B did not ask: {asked:?}")
    };
    write_step(
        &out,
        "b-asked.json",
        json!({ "code": asked_code, "keyId": b_key }),
    );
    poll_state(&device, "the master key the phone sends B", |state| {
        state.master_waiting.then_some(())
    })
    .await;
    let started = device.start(IdentityStep::TakeMaster).await.unwrap();
    let taken = through_passphrase(&device, started).await;
    assert!(
        matches!(&taken, Screen::MasterTaken { did: d, .. } if *d == did),
        "{taken:?}"
    );
    write_step(&out, "b-taken.json", json!({ "did": did }));

    // A keeps running for the phone's key login until the person is done.
    wait_for_file(&out, "done").await;
}
