//! `ad4m unyt …`: join the HoloFuel network through the AD4M hosting index.
//!
//! The hosting index (coasys/adam-executor-index, <https://hosting.ad4m.dev>) holds the Unyt
//! partner API key. A host signs up there with email, verifies the email, and asks the index
//! for a membrane proof for the executor's Unyt agent key. The executor checks the proof and
//! joins (`runtime.unytJoin`). The executor never talks to the joining service itself.
//!
//! Ported from the launcher's `ui/src/components/Hosting.tsx` and `Wallet.tsx`.

use ad4m_client::Ad4mClient;
use anyhow::{anyhow, bail, Context, Result};
use clap::Subcommand;
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};
use std::future::Future;
use std::path::{Path, PathBuf};

pub const DEFAULT_INDEX: &str = "https://hosting.ad4m.dev";
const PASSWORD_ENV: &str = "AD4M_HOSTING_PASSWORD";
const SESSION_ENV: &str = "AD4M_HOSTING_SESSION";

#[derive(Debug, Subcommand)]
pub enum UnytFunctions {
    /// Register as a host on the hosting index. The password is read from
    /// AD4M_HOSTING_PASSWORD or stdin, never from the command line.
    HostSignup {
        #[arg(long)]
        email: String,
        #[arg(long, default_value = DEFAULT_INDEX)]
        index: String,
    },
    /// Enter the 6-digit code from the verification email, or send a new one.
    VerifyEmail {
        #[arg(long, required_unless_present = "resend")]
        code: Option<String>,
        #[arg(long)]
        resend: bool,
    },
    /// Log in to an existing host account.
    Login {
        #[arg(long)]
        email: String,
        #[arg(long, default_value = DEFAULT_INDEX)]
        index: String,
    },
    /// Ask the index for a membrane proof for this executor's Unyt agent key; print it.
    RequestProof {
        /// Also write the provision to this file.
        #[arg(long)]
        out: Option<PathBuf>,
    },
    /// Request a proof (or read one with --provision-file) and join HoloFuel with it.
    Join {
        #[arg(long)]
        provision_file: Option<PathBuf>,
        /// Remove an installed wallet cell for another (or an unknown) DNA and install the
        /// new one. Its local source chain is lost. Without this the executor refuses (409).
        #[arg(long)]
        replace: bool,
    },
    /// Network seed, DNA hash, peers and own ledger; and the host account.
    Status,
    /// Delete the host account on the index and the local session.
    DeleteHost,
    /// The executor's Unyt agent key (created on first call).
    AgentKey,
}

impl UnytFunctions {
    /// Commands that only talk to the index: no executor connection needed.
    pub fn index_only(&self) -> bool {
        matches!(
            self,
            UnytFunctions::HostSignup { .. }
                | UnytFunctions::VerifyEmail { .. }
                | UnytFunctions::Login { .. }
                | UnytFunctions::DeleteHost
        )
    }
}

/// The logged-in host, kept in the CLI config dir (0600).
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct HostSession {
    pub index: String,
    pub host_id: String,
    pub auth_token: String,
    pub email: String,
}

pub fn session_path() -> PathBuf {
    if let Ok(p) = std::env::var(SESSION_ENV) {
        return PathBuf::from(p);
    }
    dirs::config_dir()
        .unwrap_or_else(|| PathBuf::from("."))
        .join("ad4m")
        .join("hosting-session.json")
}

pub fn save_session(path: &Path, session: &HostSession) -> Result<()> {
    use std::io::Write;
    if let Some(dir) = path.parent() {
        std::fs::create_dir_all(dir)?;
    }
    let tmp = path.with_extension("json.tmp");
    // A leftover from an interrupted write: remove it (a symlink is removed, not followed).
    match std::fs::remove_file(&tmp) {
        Ok(()) => {}
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
        Err(e) => return Err(e.into()),
    }
    let mut options = std::fs::OpenOptions::new();
    options.write(true).create_new(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        // 0600 from the open on, and never through a symlink.
        options.mode(0o600).custom_flags(libc_o_nofollow());
    }
    let mut file = options.open(&tmp)?;
    file.write_all(&serde_json::to_vec_pretty(session)?)?;
    file.sync_all()?;
    drop(file);
    std::fs::rename(&tmp, path)?;
    Ok(())
}

#[cfg(target_os = "linux")]
fn libc_o_nofollow() -> i32 {
    0o400000
}

#[cfg(all(unix, not(target_os = "linux")))]
fn libc_o_nofollow() -> i32 {
    0x0100
}

pub fn load_session(path: &Path) -> Result<HostSession> {
    let bytes = std::fs::read(path).with_context(|| {
        format!(
            "no host session at {} — run `ad4m unyt host-signup` or `ad4m unyt login` first",
            path.display()
        )
    })?;
    Ok(serde_json::from_slice(&bytes)?)
}

/// HTTP client for the hosting index.
pub struct IndexClient {
    base: String,
    http: reqwest::Client,
}

async fn json_or_error(res: reqwest::Response, what: &str) -> Result<Value> {
    let status = res.status();
    let text = res.text().await.unwrap_or_default();
    let body: Value = serde_json::from_str(&text).unwrap_or(Value::Null);
    if status.is_success() {
        return Ok(body);
    }
    let msg = body
        .get("error")
        .and_then(Value::as_str)
        .map(str::to_string)
        .unwrap_or_else(|| text.chars().take(300).collect());
    let code = body.get("code").and_then(Value::as_str).unwrap_or("");
    Err(anyhow!(
        "{what}: index answered {}{}: {msg}",
        status.as_u16(),
        if code.is_empty() {
            String::new()
        } else {
            format!(" ({code})")
        }
    ))
}

impl IndexClient {
    pub fn new(base: &str) -> Self {
        IndexClient {
            base: base.trim_end_matches('/').to_string(),
            http: reqwest::Client::new(),
        }
    }

    fn url(&self, path: &str) -> String {
        format!("{}{}", self.base, path)
    }

    pub async fn register(&self, email: &str, password: &str) -> Result<HostSession> {
        let res = self
            .http
            .post(self.url("/hosts/register"))
            .json(&json!({ "email": email, "password": password }))
            .send()
            .await?;
        let body = json_or_error(res, "register").await?;
        self.session_from(&body, email)
    }

    pub async fn login(&self, email: &str, password: &str) -> Result<HostSession> {
        let res = self
            .http
            .post(self.url("/hosts/login"))
            .json(&json!({ "email": email, "password": password }))
            .send()
            .await?;
        let body = json_or_error(res, "login").await?;
        self.session_from(&body, email)
    }

    fn session_from(&self, body: &Value, email: &str) -> Result<HostSession> {
        let field = |k: &str| {
            body.get(k)
                .and_then(Value::as_str)
                .map(str::to_string)
                .ok_or_else(|| anyhow!("index answer has no {k}"))
        };
        Ok(HostSession {
            index: self.base.clone(),
            host_id: field("hostId")?,
            auth_token: field("authToken")?,
            email: email.to_string(),
        })
    }

    pub async fn verify_email(&self, s: &HostSession, code: &str) -> Result<()> {
        let res = self
            .http
            .post(self.url("/hosts/verify-email"))
            .bearer_auth(&s.auth_token)
            .json(&json!({ "token": code.trim() }))
            .send()
            .await?;
        json_or_error(res, "verify-email").await.map(|_| ())
    }

    pub async fn resend_verification(&self, s: &HostSession) -> Result<()> {
        let res = self
            .http
            .post(self.url("/hosts/resend-verification"))
            .bearer_auth(&s.auth_token)
            .send()
            .await?;
        json_or_error(res, "resend-verification").await.map(|_| ())
    }

    pub async fn me(&self, s: &HostSession) -> Result<Value> {
        let res = self
            .http
            .get(self.url("/hosts/me"))
            .bearer_auth(&s.auth_token)
            .send()
            .await?;
        json_or_error(res, "me").await
    }

    /// `POST /hosts/:id/request-membrane-proof {agent_key}`. Refuses an answer without the
    /// alliance role's proof (an index before the roles-shape fix answers `{membrane_proofs:{}}`).
    pub async fn request_proof(&self, s: &HostSession, agent_key: &str) -> Result<Value> {
        let res = self
            .http
            .post(self.url(&format!("/hosts/{}/request-membrane-proof", s.host_id)))
            .bearer_auth(&s.auth_token)
            .json(&json!({ "agent_key": agent_key }))
            .send()
            .await?;
        let body = json_or_error(res, "request-membrane-proof").await?;
        let has_proof = body
            .pointer("/roles/alliance/membrane_proof")
            .and_then(Value::as_str)
            .is_some_and(|p| !p.is_empty());
        if !has_proof {
            bail!(
                "the index returned no roles.alliance.membrane_proof (got {}); the index may \
                 predate the roles-shape fix (coasys/adam-executor-index#4)",
                body.to_string().chars().take(300).collect::<String>()
            );
        }
        Ok(body)
    }

    pub async fn delete_host(&self, s: &HostSession) -> Result<()> {
        let res = self
            .http
            .delete(self.url(&format!("/hosts/{}", s.host_id)))
            .bearer_auth(&s.auth_token)
            .send()
            .await?;
        if res.status().as_u16() == 204 {
            return Ok(());
        }
        json_or_error(res, "delete host").await.map(|_| ())
    }
}

fn read_password() -> Result<String> {
    if let Ok(p) = std::env::var(PASSWORD_ENV) {
        return Ok(p);
    }
    eprint!("Password (min. 8 characters): ");
    let p = read_line_no_echo()?;
    eprintln!();
    if p.len() < 8 {
        bail!("password must be at least 8 characters");
    }
    Ok(p)
}

/// Reads a line from stdin; on a terminal with echo off (`stty -echo`), restored afterwards.
fn read_line_no_echo() -> Result<String> {
    use std::io::IsTerminal;
    let tty = std::io::stdin().is_terminal();
    let stty = |arg: &str| {
        std::process::Command::new("stty")
            .arg(arg)
            .stdin(std::process::Stdio::inherit())
            .status()
            .map(|s| s.success())
            .unwrap_or(false)
    };
    let echo_off = tty && stty("-echo");
    if tty && !echo_off {
        bail!("cannot turn off terminal echo; set {PASSWORD_ENV} instead");
    }
    let mut line = String::new();
    let read = std::io::stdin().read_line(&mut line);
    if echo_off {
        stty("echo");
    }
    read?;
    Ok(line.trim_end_matches(['\r', '\n']).to_string())
}

/// Request a proof for the executor's agent key and hand it to the executor.
pub async fn join_with<A, AF, J, JF>(
    index: &IndexClient,
    session: &HostSession,
    agent_key: A,
    join: J,
) -> Result<Value>
where
    A: FnOnce() -> AF,
    AF: Future<Output = Result<String>>,
    J: FnOnce(Value) -> JF,
    JF: Future<Output = Result<Value>>,
{
    let key = agent_key().await?;
    let provision = index.request_proof(session, &key).await?;
    join(provision).await
}

pub async fn run(client: Option<Ad4mClient>, command: UnytFunctions) -> Result<()> {
    let path = session_path();
    let need_client = || {
        client
            .as_ref()
            .ok_or_else(|| anyhow!("no executor connection"))
    };
    match command {
        UnytFunctions::HostSignup { email, index } => {
            let password = read_password()?;
            let s = IndexClient::new(&index).register(&email, &password).await?;
            save_session(&path, &s)?;
            println!(
                "Registered host {} on {}. A 6-digit code was sent to {}: run `ad4m unyt verify-email --code <code>`.",
                s.host_id, s.index, email
            );
        }
        UnytFunctions::Login { email, index } => {
            let password = read_password()?;
            let s = IndexClient::new(&index).login(&email, &password).await?;
            save_session(&path, &s)?;
            println!("Logged in as host {} on {}.", s.host_id, s.index);
        }
        UnytFunctions::VerifyEmail { code, resend } => {
            let s = load_session(&path)?;
            let index = IndexClient::new(&s.index);
            if resend {
                index.resend_verification(&s).await?;
                println!("A new code was sent to {}.", s.email);
            } else if let Some(code) = code {
                index.verify_email(&s, &code).await?;
                println!("Email verified.");
            }
        }
        UnytFunctions::DeleteHost => {
            let s = load_session(&path)?;
            IndexClient::new(&s.index).delete_host(&s).await?;
            let _ = std::fs::remove_file(&path);
            println!("Deleted host {} on {}.", s.host_id, s.index);
        }
        UnytFunctions::AgentKey => {
            let key: String = need_client()?
                .ws()
                .call("runtime.unytAgentKey", json!({}))
                .await?;
            println!("{key}");
        }
        UnytFunctions::RequestProof { out } => {
            let s = load_session(&path)?;
            let key: String = need_client()?
                .ws()
                .call("runtime.unytAgentKey", json!({}))
                .await?;
            let provision = IndexClient::new(&s.index).request_proof(&s, &key).await?;
            let text = serde_json::to_string_pretty(&provision)?;
            if let Some(out) = out {
                std::fs::write(&out, &text)?;
            }
            println!("{text}");
        }
        UnytFunctions::Join {
            provision_file,
            replace,
        } => {
            let c = need_client()?;
            let result = if let Some(file) = provision_file {
                let provision: Value = serde_json::from_slice(&std::fs::read(&file)?)?;
                c.ws()
                    .call_value(
                        "runtime.unytJoin",
                        json!({ "provision": provision, "replace": replace }),
                    )
                    .await?
            } else {
                let s = load_session(&path)?;
                join_with(
                    &IndexClient::new(&s.index),
                    &s,
                    || async {
                        c.ws()
                            .call::<String>("runtime.unytAgentKey", json!({}))
                            .await
                    },
                    |provision| async move {
                        c.ws()
                            .call_value(
                                "runtime.unytJoin",
                                json!({ "provision": provision, "replace": replace }),
                            )
                            .await
                    },
                )
                .await?
            };
            println!("{}", serde_json::to_string_pretty(&result)?);
            println!("Installing in the background: run `ad4m unyt status`.");
        }
        UnytFunctions::Status => {
            if let Ok(s) = load_session(&path) {
                match IndexClient::new(&s.index).me(&s).await {
                    Ok(me) => println!(
                        "host: {} on {} (email verified: {})",
                        s.host_id,
                        s.index,
                        me.get("emailVerified").unwrap_or(&Value::Null)
                    ),
                    Err(e) => println!("host: {} on {} ({e})", s.host_id, s.index),
                }
            } else {
                println!("host: not logged in");
            }
            let status = need_client()?
                .ws()
                .call_value("runtime.unytStatus", json!({}))
                .await?;
            println!("{}", serde_json::to_string_pretty(&status)?);
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn session(server: &mockito::Server) -> HostSession {
        HostSession {
            index: server.url(),
            host_id: "h1".into(),
            auth_token: "tok".into(),
            email: "a@b.c".into(),
        }
    }

    fn provision() -> Value {
        json!({
            "membrane_proofs": { "alliance": "cHJvb2Y=" },
            "roles": { "alliance": { "membrane_proof": "cHJvb2Y=", "dna_modifiers": { "network_seed": "prod-1-0-0" } } },
            "network_config": { "bootstrap_url": "https://bs.test" }
        })
    }

    #[tokio::test]
    async fn signup_returns_a_session_and_it_round_trips_0600() {
        let mut server = mockito::Server::new_async().await;
        let m = server
            .mock("POST", "/hosts/register")
            .match_body(mockito::Matcher::Json(
                json!({ "email": "a@b.c", "password": "longpassword" }),
            ))
            .with_status(201)
            .with_body(r#"{"hostId":"h1","authToken":"tok","membraneProof":null}"#)
            .create_async()
            .await;
        let s = IndexClient::new(&server.url())
            .register("a@b.c", "longpassword")
            .await
            .unwrap();
        m.assert_async().await;
        assert_eq!(s, session(&server));

        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("ad4m/hosting-session.json");
        save_session(&path, &s).unwrap();
        assert_eq!(load_session(&path).unwrap(), s);
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mode = std::fs::metadata(&path).unwrap().permissions().mode() & 0o777;
            assert_eq!(mode, 0o600);
        }
    }

    /// The temp file is created 0600 and a symlink in its place is replaced, not written through.
    #[cfg(unix)]
    #[test]
    fn save_session_does_not_follow_a_symlink_at_the_temp_path() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hosting-session.json");
        let target = dir.path().join("elsewhere");
        std::fs::write(&target, "untouched").unwrap();
        std::os::unix::fs::symlink(&target, path.with_extension("json.tmp")).unwrap();
        let s = HostSession {
            index: "https://i".into(),
            host_id: "h".into(),
            auth_token: "t".into(),
            email: "e".into(),
        };
        save_session(&path, &s).unwrap();
        assert_eq!(std::fs::read_to_string(&target).unwrap(), "untouched");
        assert_eq!(load_session(&path).unwrap(), s);
    }

    #[tokio::test]
    async fn verify_email_posts_the_code_as_token_with_the_bearer_token() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        let m = server
            .mock("POST", "/hosts/verify-email")
            .match_header("authorization", format!("Bearer {}", s.auth_token).as_str())
            .match_body(mockito::Matcher::Json(json!({ "token": "123456" })))
            .with_body(r#"{"message":"Email verified successfully"}"#)
            .create_async()
            .await;
        IndexClient::new(&server.url())
            .verify_email(&s, " 123456\n")
            .await
            .unwrap();
        m.assert_async().await;
    }

    #[tokio::test]
    async fn an_index_error_carries_status_and_message() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("POST", "/hosts/login")
            .with_status(401)
            .with_body(r#"{"error":"Invalid credentials"}"#)
            .create_async()
            .await;
        let err = IndexClient::new(&server.url())
            .login("a@b.c", "x")
            .await
            .unwrap_err()
            .to_string();
        assert!(
            err.contains("401") && err.contains("Invalid credentials"),
            "{err}"
        );
    }

    #[tokio::test]
    async fn request_proof_posts_the_agent_key_with_the_token() {
        let mut server = mockito::Server::new_async().await;
        let m = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_header("authorization", "Bearer tok")
            .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkMe" })))
            .with_body(provision().to_string())
            .create_async()
            .await;
        let s = session(&server);
        let got = IndexClient::new(&server.url())
            .request_proof(&s, "uhCAkMe")
            .await
            .unwrap();
        m.assert_async().await;
        assert_eq!(got, provision());
    }

    #[tokio::test]
    async fn the_old_empty_answer_is_refused() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .with_body(r#"{"membrane_proofs":{}}"#)
            .create_async()
            .await;
        let s = session(&server);
        let err = IndexClient::new(&server.url())
            .request_proof(&s, "uhCAkMe")
            .await
            .unwrap_err()
            .to_string();
        assert!(err.contains("no roles.alliance.membrane_proof"), "{err}");
    }

    #[tokio::test]
    async fn an_unconfigured_index_gives_503() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .with_status(503)
            .with_body(r#"{"error":"Joining service not configured"}"#)
            .create_async()
            .await;
        let s = session(&server);
        let err = IndexClient::new(&server.url())
            .request_proof(&s, "uhCAkMe")
            .await
            .unwrap_err()
            .to_string();
        assert!(err.contains("503"), "{err}");
    }

    #[tokio::test]
    async fn join_hands_the_whole_provision_to_the_executor() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkMe" })))
            .with_body(provision().to_string())
            .create_async()
            .await;
        let s = session(&server);
        let seen = std::sync::Arc::new(std::sync::Mutex::new(None));
        let seen2 = seen.clone();
        let out = join_with(
            &IndexClient::new(&server.url()),
            &s,
            || async { Ok("uhCAkMe".to_string()) },
            |p| async move {
                *seen2.lock().unwrap() = Some(p);
                Ok(json!({ "dnaHash": "uhC0k" }))
            },
        )
        .await
        .unwrap();
        assert_eq!(out, json!({ "dnaHash": "uhC0k" }));
        assert_eq!(seen.lock().unwrap().clone(), Some(provision()));
    }
}
