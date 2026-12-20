//! `ad4m login` and the commands that follow it, against a started executor.
//!
//! Each test starts `ad4m-executor` on a fresh data folder (no Holochain, the
//! language-language only, no dapp server) and drives the `ad4m` binary.
//! Tokens go to a temp `AD4M_TOKEN_DIR`, one entry per executor URL.
//!
//! The tests run one at a time ([`SERIAL`]): an executor starts a Deno
//! runtime, and two of these at once only slow each other down.

use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, ExitStatus, Stdio};
use std::sync::mpsc::{self, Receiver};
use std::time::{Duration, Instant};

use ad4m_client::ws_rpc::WsRpcClient;
use serde_json::{json, Value};

const EXECUTOR: &str = env!("CARGO_BIN_EXE_ad4m-executor");
const CLI: &str = env!("CARGO_BIN_EXE_ad4m");
const APP_NAME: &str = "AD4M cli";
/// The seed hash the fixtures' token keys are written under.
const SEED: &str = "sha256:test-seed";
const APP_DESC: &str = "Command line administration tool for AD4M";
/// How long an executor may take to answer `/health`.
const READY: Duration = Duration::from_secs(120);
/// How long one CLI command may take.
const CLI_BOUND: Duration = Duration::from_secs(60);

static SERIAL: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());

struct Executor {
    child: Child,
    port: u16,
    url: String,
    log: PathBuf,
    /// Kept so the data folder lives as long as the process.
    _root: tempfile::TempDir,
}

impl Drop for Executor {
    fn drop(&mut self) {
        if self.child.try_wait().ok().flatten().is_none() {
            let _ = self.child.kill();
            let _ = self.child.wait();
        }
    }
}

impl Executor {
    fn start(admin_credential: &str) -> Self {
        let root = tempfile::Builder::new()
            .prefix("cli-login-")
            .tempdir()
            .expect("a temp folder");
        let data = root.path().join("data");
        let seed = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../tests/js/bootstrapSeed.json");
        assert!(seed.is_file(), "missing bootstrap seed {}", seed.display());

        // The test seed is a development seed. Name its universe, so a build
        // whose default universe is another one (the `staging` branch) accepts it.
        let init = Command::new(EXECUTOR)
            .args(["init", "--universe", "development", "--data-path"])
            .arg(&data)
            .arg("--bootstrap-seed")
            .arg(&seed)
            .output()
            .expect("ad4m-executor init runs");
        assert!(
            init.status.success(),
            "init failed\nstdout:\n{}\nstderr:\n{}",
            String::from_utf8_lossy(&init.stdout),
            String::from_utf8_lossy(&init.stderr)
        );

        // Port 0: the executor binds an ephemeral port and logs it
        // (`API server starting on http://<addr>/api/v1`). The test reads
        // that line, so nothing can take the port between selection and bind.
        let log = root.path().join("executor.log");
        let out = std::fs::File::create(&log).unwrap();
        let mut command = Command::new(EXECUTOR);
        command
            .args([
                "run",
                "--universe",
                "development",
                "--app-data-path",
                data.to_str().unwrap(),
                "--port",
                "0",
                "--run-holochain",
                "false",
                "--language-language-only",
                "true",
                "--run-dapp-server",
                "false",
                "--admin-credential",
                admin_credential,
            ])
            .stdin(Stdio::null())
            .stdout(out.try_clone().unwrap())
            .stderr(out)
            .env("RUST_LOG", "info");
        // An inherited `AD4M_*` variable would change the start. Set the
        // parent-exit flag after that strip so the strip cannot remove it.
        for (name, _) in std::env::vars().filter(|(name, _)| name.starts_with("AD4M_")) {
            command.env_remove(name);
        }
        command.env("AD4M_EXIT_WITH_PARENT", "true");
        let child = command.spawn().expect("ad4m-executor starts");
        let mut executor = Executor {
            child,
            port: 0,
            url: String::new(),
            log,
            _root: root,
        };
        executor.wait_until_bound();
        executor
    }

    fn output(&self) -> String {
        std::fs::read_to_string(&self.log).unwrap_or_default()
    }

    /// Read the bound port from the executor log, then wait until `/health` answers it.
    fn wait_until_bound(&mut self) {
        let started = Instant::now();
        while started.elapsed() < READY {
            if let Some(status) = self.child.try_wait().unwrap() {
                panic!(
                    "the executor exited ({status}) before it was ready:\n{}",
                    tail(&self.output())
                );
            }
            if self.port == 0 {
                if let Some(port) = bound_port(&self.output()) {
                    self.port = port;
                    self.url = format!("http://127.0.0.1:{port}");
                }
            }
            if self.port != 0 && health(self.port) {
                return;
            }
            std::thread::sleep(Duration::from_millis(200));
        }
        panic!(
            "the executor was not ready in {READY:?}:\n{}",
            tail(&self.output())
        );
    }
}

/// The port in `API server starting on http://127.0.0.1:12345/api/v1`.
fn bound_port(log: &str) -> Option<u16> {
    for line in log.lines() {
        let Some(rest) = line.split("API server starting on http://").nth(1) else {
            continue;
        };
        let host_port = rest.split('/').next().unwrap_or(rest);
        let port = host_port.rsplit(':').next().unwrap_or("");
        if let Ok(port) = port.parse::<u16>() {
            if port != 0 {
                return Some(port);
            }
        }
    }
    None
}

#[test]
fn bound_port_reads_the_logged_address() {
    assert_eq!(
        bound_port("API server starting on http://127.0.0.1:34567/api/v1\n"),
        Some(34567)
    );
    assert_eq!(bound_port("not yet\n"), None);
    assert_eq!(
        bound_port("API server starting on http://127.0.0.1:0/api/v1\n"),
        None
    );
}

fn health(port: u16) -> bool {
    use std::io::{Read, Write};
    use std::net::{SocketAddr, TcpStream};
    let Ok(mut stream) = TcpStream::connect_timeout(
        &SocketAddr::from(([127, 0, 0, 1], port)),
        Duration::from_secs(1),
    ) else {
        return false;
    };
    let _ = stream.set_read_timeout(Some(Duration::from_secs(2)));
    let request =
        format!("GET /health HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\nConnection: close\r\n\r\n");
    if stream.write_all(request.as_bytes()).is_err() {
        return false;
    }
    let mut response = String::new();
    let _ = stream.read_to_string(&mut response);
    response.starts_with("HTTP/1.1 200") && response.contains(r#""status":"ok""#)
}

fn tail(text: &str) -> String {
    let lines: Vec<&str> = text.lines().collect();
    let start = lines.len().saturating_sub(80);
    lines[start..].join("\n")
}

/// A running `ad4m`. Stdout lines arrive on `lines` as the process prints them.
struct Cli {
    child: Child,
    stdin: Option<std::process::ChildStdin>,
    lines: Receiver<String>,
    stdout_thread: Option<std::thread::JoinHandle<()>>,
    stderr_thread: Option<std::thread::JoinHandle<String>>,
}

fn read_stderr(stderr: impl std::io::Read) -> String {
    let mut err = String::new();
    let mut reader = BufReader::new(stderr);
    let _ = std::io::Read::read_to_string(&mut reader, &mut err);
    err
}

fn spawn_cli(token_dir: &Path, args: &[&str]) -> Cli {
    let mut command = Command::new(CLI);
    command
        .args(args)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    for (name, _) in std::env::vars().filter(|(name, _)| name.starts_with("AD4M_")) {
        command.env_remove(name);
    }
    command.env("AD4M_TOKEN_DIR", token_dir);
    let mut child = command.spawn().expect("ad4m starts");
    let stdout = child.stdout.take().unwrap();
    let stderr = child.stderr.take().unwrap();
    let (tx, lines) = mpsc::channel();
    let stdout_thread = std::thread::spawn(move || {
        let reader = BufReader::new(stdout);
        for line in reader.lines() {
            let Ok(line) = line else { break };
            if tx.send(line).is_err() {
                break;
            }
        }
    });
    let stderr_thread = std::thread::spawn(move || read_stderr(stderr));
    let stdin = child.stdin.take();
    Cli {
        child,
        stdin,
        lines,
        stdout_thread: Some(stdout_thread),
        stderr_thread: Some(stderr_thread),
    }
}

struct CliOutput {
    status: ExitStatus,
    stdout: String,
    stderr: String,
}

impl Cli {
    /// Block until the process exits, or kill it at `bound`.
    fn finish(mut self, bound: Duration) -> CliOutput {
        let started = Instant::now();
        let status = loop {
            if let Some(status) = self.child.try_wait().expect("try_wait") {
                break status;
            }
            if started.elapsed() > bound {
                let _ = self.child.kill();
                let _ = self.child.wait();
                let (stdout, stderr) = self.collect();
                panic!("ad4m did not exit within {bound:?}\nstdout:\n{stdout}\nstderr:\n{stderr}");
            }
            std::thread::sleep(Duration::from_millis(50));
        };
        drop(self.stdin.take());
        let (stdout, stderr) = self.collect();
        CliOutput {
            status,
            stdout,
            stderr,
        }
    }

    fn collect(&mut self) -> (String, String) {
        // Closing the child's pipes lets the reader threads finish. The
        // stdout thread exits when the pipe closes, which happens when the
        // process exits. Drain what it already sent, then join.
        let mut stdout = String::new();
        while let Ok(line) = self.lines.try_recv() {
            stdout.push_str(&line);
            stdout.push('\n');
        }
        if let Some(handle) = self.stdout_thread.take() {
            let _ = handle.join();
        }
        while let Ok(line) = self.lines.try_recv() {
            stdout.push_str(&line);
            stdout.push('\n');
        }
        let stderr = self
            .stderr_thread
            .take()
            .map(|handle| handle.join().unwrap_or_default())
            .unwrap_or_default();
        (stdout, stderr)
    }

    /// The next stdout line that starts with `prefix`, within `bound`.
    fn wait_line(&mut self, prefix: &str, bound: Duration) -> String {
        let started = Instant::now();
        let mut seen = String::new();
        loop {
            let left = bound.saturating_sub(started.elapsed());
            if left.is_zero() {
                panic!("timed out waiting for {prefix:?}\nstdout so far:\n{seen}");
            }
            match self
                .lines
                .recv_timeout(left.min(Duration::from_millis(200)))
            {
                Ok(line) if line.starts_with(prefix) => return line,
                Ok(line) => {
                    seen.push_str(&line);
                    seen.push('\n');
                }
                Err(mpsc::RecvTimeoutError::Timeout) => {
                    if let Some(status) = self.child.try_wait().ok().flatten() {
                        panic!("ad4m exited ({status}) before printing {prefix:?}\nstdout so far:\n{seen}");
                    }
                }
                Err(mpsc::RecvTimeoutError::Disconnected) => {
                    panic!("stdout closed before {prefix:?}\nstdout so far:\n{seen}");
                }
            }
        }
    }

    fn write_line(&mut self, line: &str) {
        let stdin = self.stdin.as_mut().expect("stdin is piped");
        writeln!(stdin, "{line}").expect("write stdin");
        stdin.flush().expect("flush stdin");
    }
}

impl Drop for Cli {
    fn drop(&mut self) {
        if self.child.try_wait().ok().flatten().is_none() {
            let _ = self.child.kill();
            let _ = self.child.wait();
        }
    }
}

fn run_cli(token_dir: &Path, args: &[&str]) -> CliOutput {
    spawn_cli(token_dir, args).finish(CLI_BOUND)
}

fn assert_ok(out: &CliOutput, what: &str) {
    assert!(
        out.status.success(),
        "{what} failed ({})\nstdout:\n{}\nstderr:\n{}",
        out.status,
        out.stdout,
        out.stderr
    );
}

fn token_for(token_dir: &Path, url: &str) -> String {
    let path = token_dir.join(ad4m_client::connect::SESSIONS_FILE);
    let text =
        std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("read {}: {e}", path.display()));
    let store: Value =
        serde_json::from_str(&text).unwrap_or_else(|e| panic!("parse tokens: {e}\n{text}"));
    let versions = store["versions"]
        .as_object()
        .unwrap_or_else(|| panic!("no versions in {text}"));
    for session in versions.values() {
        let Some(tokens) = session["tokens"].as_object() else {
            continue;
        };
        for (key, token) in tokens {
            if key.starts_with(&format!("{url}|"))
                && key.ends_with(&format!("|{APP_NAME}"))
                && token.is_string()
            {
                return token.as_str().unwrap().to_string();
            }
        }
    }
    panic!("no token for {url}|{APP_NAME} in {text}");
}

/// Executor setup: an agent exists. It does not write a CLI token.
async fn generate_agent(url: &str, credential: &str) {
    let admin = admin_ws(url, credential).await;
    admin
        .call::<Value>("agent.generate", json!({ "passphrase": "passphrase" }))
        .await
        .unwrap_or_else(|e| panic!("agent.generate on {url}: {e}"));
    admin.close().await;
}

/// The main commands, against `url`, with whatever token the dir holds.
fn main_commands(token_dir: &Path, url: &str) {
    let status = run_cli(token_dir, &["--executor-url", url, "agent", "status"]);
    assert_ok(&status, "agent status");
    assert!(
        status.stdout.contains("is_unlocked"),
        "agent status output:\n{}",
        status.stdout
    );

    let info = run_cli(token_dir, &["--executor-url", url, "runtime", "info"]);
    assert_ok(&info, "runtime info");
    assert!(
        info.stdout.contains("ad4m_executor_version"),
        "runtime info output:\n{}",
        info.stdout
    );

    let languages = run_cli(token_dir, &["--executor-url", url, "languages"]);
    assert_ok(&languages, "languages");
}

async fn admin_ws(url: &str, credential: &str) -> WsRpcClient {
    let deadline = Instant::now() + READY;
    loop {
        match WsRpcClient::connect(url, credential).await {
            Ok(ws) => return ws,
            Err(e) => {
                assert!(Instant::now() < deadline, "admin socket did not open: {e}");
                tokio::time::sleep(Duration::from_millis(300)).await;
            }
        }
    }
}

/// Approve the capability request the CLI printed and return the 6-digit code.
async fn permit(admin: &WsRpcClient, request_id: &str) -> String {
    let auth = serde_json::to_string(&json!({
        "requestId": request_id,
        "auth": {
            "appName": APP_NAME,
            "appDesc": APP_DESC,
            "capabilities": [{
                "can": ["*"],
                "with": { "domain": "*", "pointers": ["*"] }
            }],
        }
    }))
    .unwrap();
    admin
        .call("agent.permitCapability", json!({ "auth": auth }))
        .await
        .unwrap_or_else(|e| panic!("permitCapability: {e}"))
}

/// Admin credential: the CLI stores it for that URL. A second executor keeps
/// its own token, and the first executor still accepts the first token.
/// `ws://` and `http://` for one executor share the token.
#[tokio::test(flavor = "multi_thread")]
async fn admin_login_stores_one_token_per_executor_and_commands_use_it() {
    let _serial = SERIAL.lock().await;
    let token_dir = tempfile::tempdir().unwrap();
    let first = Executor::start("cli-1779-admin-a");
    let second = Executor::start("cli-1779-admin-b");

    let before = run_cli(
        token_dir.path(),
        &["--executor-url", &first.url, "agent", "status"],
    );
    assert!(
        !before.status.success(),
        "agent status without a token must fail on an executor that has an admin credential\n{}",
        before.stdout
    );
    generate_agent(&first.url, "cli-1779-admin-a").await;
    generate_agent(&second.url, "cli-1779-admin-b").await;

    let login = run_cli(
        token_dir.path(),
        &[
            "--admin-credential",
            "cli-1779-admin-a",
            "login",
            &first.url,
        ],
    );
    assert_ok(&login, "login first");
    assert!(
        login.stdout.contains("Logged in"),
        "login output:\n{}",
        login.stdout
    );
    assert_eq!(token_for(token_dir.path(), &first.url), "cli-1779-admin-a");

    assert_ok(
        &run_cli(token_dir.path(), &["agent", "me"]),
        "remembered admin login target",
    );
    assert_ok(
        &run_cli(token_dir.path(), &["runtime", "info"]),
        "remembered runtime target",
    );
    main_commands(token_dir.path(), &first.url);
    // The same executor under the ws URL: one stored token.
    let ws = first.url.replacen("http://", "ws://", 1);
    let via_ws = run_cli(
        token_dir.path(),
        &["--executor-url", &ws, "agent", "status"],
    );
    assert_ok(&via_ws, "agent status via ws URL");

    let login_b = run_cli(
        token_dir.path(),
        &[
            "--admin-credential",
            "cli-1779-admin-b",
            "login",
            &second.url,
        ],
    );
    assert_ok(&login_b, "login second");
    assert_eq!(
        token_for(token_dir.path(), &first.url),
        "cli-1779-admin-a",
        "logging in to the second executor must keep the first token"
    );
    assert_eq!(token_for(token_dir.path(), &second.url), "cli-1779-admin-b");

    main_commands(token_dir.path(), &first.url);
    main_commands(token_dir.path(), &second.url);
}

/// `runtime.info` answers before any agent exists — a client keys its tokens
/// and caches on the seed hash before `agent.generate`, so a login on a fresh
/// executor stores its token under the seed the executor reports.
#[tokio::test(flavor = "multi_thread")]
async fn login_on_a_fresh_executor_stores_the_token_by_the_live_seed() {
    let _serial = SERIAL.lock().await;
    let token_dir = tempfile::tempdir().unwrap();
    let executor = Executor::start("cli-1779-fresh");

    // No `agent.generate` ran: the call answers `isInitialized: false` and the
    // universe anyway.
    let admin = admin_ws(&executor.url, "cli-1779-fresh").await;
    let info = admin
        .call::<Value>("runtime.info", json!({}))
        .await
        .unwrap_or_else(|e| panic!("runtime.info before an agent: {e}"));
    admin.close().await;
    assert_eq!(info["isInitialized"], false, "runtime.info: {info}");
    let seed = info["universe"]["seedHash"]
        .as_str()
        .unwrap_or_else(|| panic!("runtime.info reports no universe: {info}"))
        .to_string();
    assert!(seed.starts_with("sha256:"), "runtime.info universe: {info}");

    let login = run_cli(
        token_dir.path(),
        &[
            "--admin-credential",
            "cli-1779-fresh",
            "login",
            &executor.url,
        ],
    );
    assert_ok(&login, "login on a fresh executor");
    let store = ad4m_client::connect::TokenStore::new(token_dir.path());
    assert_eq!(
        store.token(&executor.url, &seed, APP_NAME).unwrap(),
        Some("cli-1779-fresh".to_string()),
        "the login was not stored under the seed the executor reports"
    );
}

/// Fresh init must clear the old local per-URL login, without logging out
/// a remote executor. Capture the old non-default port before the wipe.
#[tokio::test(flavor = "multi_thread")]
async fn reset_removes_the_local_login_but_keeps_remote_sessions() {
    let _serial = SERIAL.lock().await;
    let token_dir = tempfile::tempdir().unwrap();
    let mut executor = Executor::start("cli-1779-admin-reset");
    generate_agent(&executor.url, "cli-1779-admin-reset").await;
    // The real seed this executor reports — the token the login stores is
    // keyed under it.
    let admin = admin_ws(&executor.url, "cli-1779-admin-reset").await;
    let seed = admin
        .call::<Value>("runtime.info", json!({}))
        .await
        .unwrap_or_else(|e| panic!("runtime.info: {e}"))["universe"]["seedHash"]
        .as_str()
        .unwrap()
        .to_string();
    admin.close().await;
    let login = run_cli(
        token_dir.path(),
        &[
            "--admin-credential",
            "cli-1779-admin-reset",
            "login",
            &executor.url,
        ],
    );
    assert_ok(&login, "login before reset");
    let store = ad4m_client::connect::TokenStore::new(token_dir.path());
    assert!(
        store
            .token(&executor.url, &seed, APP_NAME)
            .unwrap()
            .is_some(),
        "the login was not stored under the executor's seed"
    );
    store
        .set_token("https://remote.example", SEED, APP_NAME, "remote-session")
        .unwrap();
    let data = executor._root.path().join("data");
    let recorded = std::fs::read_to_string(data.join("executor-port")).unwrap_or_else(|e| {
        panic!(
            "the executor did not record its bound port: {e}\n{}",
            tail(&executor.output())
        )
    });
    assert_eq!(
        recorded.trim(),
        executor.port.to_string(),
        "executor-port {recorded:?} is not the bound port"
    );
    executor.child.kill().unwrap();
    executor.child.wait().unwrap();
    let session = executor._root.path().join("hosting-session.json");
    // The reset child must not inherit this process's home: cleanup deletes
    // `~/.ad4m-cli/cap_token` (this build's universe's folder) there.
    let home = tempfile::tempdir().unwrap();
    let cli_dir = home.path().join(format!(
        ".ad4m-cli{}",
        rust_executor::runtime_service::built_for().folder_suffix()
    ));
    std::fs::create_dir_all(&cli_dir).unwrap();
    std::fs::write(cli_dir.join("cap_token"), "legacy").unwrap();
    let reset = Command::new(EXECUTOR)
        .args(["init", "--reset", "--data-path"])
        .arg(&data)
        .env("HOME", home.path())
        .env("AD4M_TOKEN_DIR", token_dir.path())
        .env("AD4M_HOSTING_SESSION", session)
        .output()
        .unwrap();
    assert!(
        reset.status.success(),
        "reset failed: {}",
        String::from_utf8_lossy(&reset.stderr)
    );
    assert_eq!(store.token(&executor.url, &seed, APP_NAME).unwrap(), None);
    assert_eq!(
        store
            .token("https://remote.example", SEED, APP_NAME)
            .unwrap()
            .as_deref(),
        Some("remote-session")
    );
    assert!(
        !cli_dir.join("cap_token").exists(),
        "reset left the legacy capability token"
    );
}

/// Capability handshake: the CLI prints `request_id`, the test approves it
/// the way the launcher would, and the CLI stores the minted token.
#[tokio::test(flavor = "multi_thread")]
async fn capability_login_stores_a_token_and_commands_use_it() {
    let _serial = SERIAL.lock().await;
    let executor = Executor::start("cli-1779-admin-cap");
    let admin = admin_ws(&executor.url, "cli-1779-admin-cap").await;
    admin
        .call::<Value>("agent.generate", json!({ "passphrase": "passphrase" }))
        .await
        .unwrap_or_else(|e| panic!("agent.generate: {e}"));

    let token_dir = tempfile::tempdir().unwrap();
    let mut cli = spawn_cli(token_dir.path(), &["login", &executor.url]);
    let line = cli.wait_line("request_id: ", CLI_BOUND);
    let request_id = line.trim_start_matches("request_id: ").trim().to_string();
    assert!(!request_id.is_empty(), "empty request id in {line}");
    let code = permit(&admin, &request_id).await;
    cli.write_line(&code);
    let out = cli.finish(CLI_BOUND);
    assert_ok(&out, "capability login");
    assert!(
        out.stdout.contains("Logged in"),
        "login output:\n{}\nstderr:\n{}",
        out.stdout,
        out.stderr
    );
    let stored = token_for(token_dir.path(), &executor.url);
    assert!(!stored.is_empty(), "the minted token is empty");
    assert_ne!(stored, "cli-1779-admin-cap");

    assert_ok(
        &run_cli(token_dir.path(), &["agent", "me"]),
        "remembered login target",
    );
    assert_ok(
        &run_cli(token_dir.path(), &["runtime", "info"]),
        "remembered runtime target",
    );
    main_commands(token_dir.path(), &executor.url);
    admin.close().await;
}

/// Multi-user: email and a password create the account (email test mode, so
/// no SMTP). The stored token is that user's, and the commands run with it.
#[tokio::test(flavor = "multi_thread")]
async fn email_login_stores_a_token_and_commands_use_it() {
    let _serial = SERIAL.lock().await;
    let executor = Executor::start("cli-1779-admin-mail");
    let admin = admin_ws(&executor.url, "cli-1779-admin-mail").await;
    admin
        .call::<Value>("agent.generate", json!({ "passphrase": "passphrase" }))
        .await
        .unwrap_or_else(|e| panic!("agent.generate: {e}"));
    admin
        .call::<bool>("user.setMultiUserEnabled", json!({ "enabled": true }))
        .await
        .unwrap_or_else(|e| panic!("setMultiUserEnabled: {e}"));
    admin
        .call::<bool>("user.emailTest", json!({ "action": "enable" }))
        .await
        .unwrap_or_else(|e| panic!("emailTest enable: {e}"));

    let token_dir = tempfile::tempdir().unwrap();
    let mut cli = spawn_cli(
        token_dir.path(),
        &["login", &executor.url, "--email", "ada@example.com"],
    );
    // New account: one password prompt. The line is already in the pipe
    // when the prompt reads stdin.
    cli.write_line("correct horse");
    let out = cli.finish(Duration::from_secs(90));
    assert_ok(&out, "email login");
    assert!(
        out.stdout.contains("Logged in"),
        "login output:\n{}\nstderr:\n{}",
        out.stdout,
        out.stderr
    );
    let stored = token_for(token_dir.path(), &executor.url);
    assert!(!stored.is_empty());
    assert_ne!(stored, "cli-1779-admin-mail");

    assert_ok(
        &run_cli(token_dir.path(), &["agent", "me"]),
        "remembered login target",
    );
    assert_ok(
        &run_cli(token_dir.path(), &["runtime", "info"]),
        "remembered runtime target",
    );
    main_commands(token_dir.path(), &executor.url);
    admin.close().await;
}

#[test]
fn login_target_environment_override_and_logout_work_offline() {
    use ad4m_client::connect::TokenStore;
    let dir = tempfile::tempdir().unwrap();
    let store = TokenStore::new(dir.path());
    store
        .set_token("wss://STAGING.example:443/", SEED, APP_NAME, "jwt")
        .unwrap();
    store
        .set_last_url(APP_NAME, "https://staging.example", true, None)
        .unwrap();
    let run = |args: &[&str], env: Option<&str>| {
        let mut cmd = Command::new(CLI);
        cmd.env("AD4M_TOKEN_DIR", dir.path())
            .env_remove("AD4M_EXECUTOR_URL")
            .args(args);
        if let Some(url) = env {
            cmd.env("AD4M_EXECUTOR_URL", url);
        }
        cmd.output().unwrap()
    };
    let out = run(&["login"], None);
    assert!(out.status.success());
    assert!(
        String::from_utf8_lossy(&out.stdout).contains("Current target: https://staging.example")
    );
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(stderr.matches("from `ad4m login`").count(), 1);
    let out = run(&["login"], Some("https://other.example"));
    assert!(out.status.success());
    assert!(String::from_utf8_lossy(&out.stdout).contains("Current target: https://other.example"));
    let out = run(&["logout"], Some("https://other.example"));
    assert!(out.status.success());
    assert!(String::from_utf8_lossy(&out.stdout).contains("Logged out of https://other.example"));
    assert!(store
        .token("https://staging.example", SEED, APP_NAME)
        .unwrap()
        .is_some());
    let out = run(
        &["-e", "wss://STAGING.example:443/", "logout"],
        Some("https://other.example"),
    );
    assert!(out.status.success());
    assert!(String::from_utf8_lossy(&out.stdout).contains("Logged out of https://staging.example"));
    assert_eq!(
        store
            .token("https://staging.example", SEED, APP_NAME)
            .unwrap(),
        None
    );
    assert_eq!(store.last_url(APP_NAME).unwrap(), None);
}
