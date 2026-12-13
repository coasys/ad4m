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
    #[command(
        long_about = "Register on the hosting index. Read the beta terms and accept with --accept-terms or the interactive y/N prompt. Then run verify-email --code <code>, followed by join. Password: AD4M_HOSTING_PASSWORD or stdin."
    )]
    HostSignup {
        #[arg(long)]
        email: String,
        /// Accept the displayed beta terms without an interactive prompt.
        #[arg(long)]
        accept_terms: bool,
        #[arg(long, default_value = DEFAULT_INDEX)]
        index: String,
    },
    /// Enter the 6-digit code from the verification email, or send a new one.
    VerifyEmail {
        /// The 6-digit code from the verification email.
        #[arg(long)]
        code: Option<String>,
        /// Send a new code to the account's email instead of verifying a code.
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
    /// Advanced/debug: fetch and save a provision, then print it. Normally use join.
    #[command(
        long_about = "Advanced/debug step: fetch a provision for this executor and save it locally before printing it. Reuses the saved provision for the same host, index and agent key. Normally use join, which also installs it."
    )]
    RequestProof {
        /// Also write the provision to this file.
        #[arg(long)]
        out: Option<PathBuf>,
    },
    /// Request a proof (or read one with --provision-file) and join HoloFuel with it.
    #[command(
        long_about = "Join in one step after host-signup (or login) and verify-email. Checks email verification, obtains and saves a provision for this executor, then starts installation. Retries reuse the saved proof rather than registering the key again. --provision-file bypasses the index flow; --replace destroys the previous cell source chain."
    )]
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
    /// Check local prerequisites before trying to connect to the executor.
    pub fn preflight(&self) -> Result<()> {
        // The commands that need a hosting session say so before auth and the
        // executor connection, so a person without one gets login/signup guidance.
        if matches!(
            self,
            Self::Join {
                provision_file: None,
                ..
            } | Self::RequestProof { .. }
        ) {
            load_session(&session_path())?;
        }
        Ok(())
    }

    pub fn check_auth(&self, admin: Option<&str>, tokenless: bool) -> Result<()> {
        if self.index_only() || admin.is_some_and(|s| !s.is_empty()) {
            return Ok(());
        }
        if matches!(self, Self::Join { .. }) {
            bail!("unyt join needs the local admin credential: use --admin-credential <credential>; an app capability cannot join the wallet");
        }
        if !tokenless {
            bail!("Unyt wallet commands are operator-only: use --admin-credential <credential>, or explicitly --no-capability for reads on a tokenless loopback executor; app capabilities do not grant wallet access");
        }
        Ok(())
    }

    /// Index-flow joins call the local-only `runtime.unytJoin` after requesting a proof.
    pub fn needs_local_executor(&self) -> bool {
        matches!(
            self,
            Self::Join {
                provision_file: None,
                ..
            }
        )
    }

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
    save_private_json(path, session)
}

/// Atomic private write shared by sessions and bearer-like membrane provisions.
fn save_private_json(path: &Path, value: &impl Serialize) -> Result<()> {
    use std::io::Write;
    let dir = path
        .parent()
        .filter(|p| !p.as_os_str().is_empty())
        .unwrap_or(Path::new("."));
    std::fs::create_dir_all(dir)?;
    // NamedTempFile exclusively creates a unique 0600 file in the destination directory.
    // Only this invocation owns the inode it later renames; no shared .tmp path is unlinked.
    let mut file = tempfile::NamedTempFile::new_in(dir)?;
    file.write_all(&serde_json::to_vec_pretty(value)?)?;
    file.as_file().sync_all()?;
    file.persist(path).map_err(|e| e.error)?;
    Ok(())
}

/// Remove the session only if it is still the one whose host was deleted: a `login`
/// that saved another account meanwhile keeps its session.
fn remove_session_if_unchanged(path: &Path, deleted: &HostSession) {
    if load_session(path).ok().as_ref() == Some(deleted) {
        let _ = std::fs::remove_file(path);
    }
}

/// Export a raw provision for `join --provision-file` without replacing any existing
/// file, such as the session or the bound retry cache.
fn export_no_clobber(path: &Path, value: &impl Serialize) -> Result<()> {
    use std::io::Write;
    let dir = path
        .parent()
        .filter(|p| !p.as_os_str().is_empty())
        .unwrap_or(Path::new("."));
    let mut file = tempfile::NamedTempFile::new_in(dir)?;
    file.write_all(&serde_json::to_vec_pretty(value)?)?;
    file.as_file().sync_all()?;
    file.persist_noclobber(path).map_err(|e| {
        anyhow!(
            "{}: {} (refusing to overwrite an existing file)",
            path.display(),
            e.error
        )
    })?;
    Ok(())
}

pub fn load_session(path: &Path) -> Result<HostSession> {
    let bytes = match std::fs::read(path) {
        Ok(bytes) => bytes,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => bail!(
            "not logged in (no host session at {}): run `ad4m unyt login --email \
             <email>` (existing account) or `ad4m unyt host-signup --email \
             <email>` (new)",
            path.display()
        ),
        Err(e) => {
            return Err(e)
                .with_context(|| format!("cannot read the host session at {}", path.display()))
        }
    };
    let session: HostSession = serde_json::from_slice(&bytes)
        .with_context(|| format!("invalid host session at {}", path.display()))?;
    validate_index_url(&session.index)?;
    Ok(session)
}

/// A provision is bound to the exact index, account and executor key that obtained it.
#[derive(Serialize, Deserialize)]
struct SavedProof {
    index: String,
    host_id: String,
    agent_key: String,
    provision: Value,
}

/// `runtime.unytJoin` is local-only, so a join through a non-loopback executor URL would
/// spend a proof request and then fail with 403. Refuse it before contacting the index.
pub fn require_loopback_executor(executor_url: &str) -> Result<()> {
    let url = reqwest::Url::parse(executor_url).context("invalid executor URL")?;
    let loopback = match url.host() {
        Some(url::Host::Ipv4(ip)) => ip.is_loopback(),
        Some(url::Host::Ipv6(ip)) => ip.is_loopback(),
        Some(url::Host::Domain(host)) => host.eq_ignore_ascii_case("localhost"),
        None => false,
    };
    if !loopback {
        bail!("unyt join must run on the executor machine (runtime.unytJoin is local-only); {executor_url} is not a loopback address. Run it there, or use request-proof --out and join --provision-file locally");
    }
    Ok(())
}

fn proof_path(session_file: &Path, session: &HostSession, key: &str) -> PathBuf {
    // One cache entry per index, host account and executor key; encode rather than
    // interpolate untrusted values as a path component. Reads still check all three.
    let id = format!(
        "{}\n{}\n{}",
        session.index.trim_end_matches('/'),
        session.host_id,
        key
    );
    // A fixed-length digest keeps the name under the 255-byte filename limit.
    use sha2::Digest;
    let key_hex: String = sha2::Sha256::digest(id.as_bytes())
        .iter()
        .map(|b| format!("{b:02x}"))
        .collect();
    let name = session_file
        .file_name()
        .unwrap_or_default()
        .to_string_lossy();
    session_file.with_file_name(format!("{name}.proof-{key_hex}.json"))
}

#[derive(Debug, Deserialize)]
pub struct BetaTerms {
    pub version: String,
    pub text: String,
}

/// HTTP client for the hosting index.
pub struct IndexClient {
    base: String,
    http: reqwest::Client,
}

/// A non-success index answer. `status` and the body's optional `code` stay
/// machine-readable so a caller can add guidance for a known failure (e.g.
/// signup on a registered email); `message` is the composed user-facing text.
#[derive(Debug)]
struct IndexError {
    status: u16,
    code: Option<String>,
    message: String,
}

impl std::fmt::Display for IndexError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.message)
    }
}

impl std::error::Error for IndexError {}

async fn json_or_error(res: reqwest::Response, what: &str) -> Result<Value> {
    let status = res.status();
    let path = res.url().path().to_string();
    let text = res.text().await.unwrap_or_default();
    let body: Value = serde_json::from_str(&text).unwrap_or(Value::Null);
    if status.is_success() {
        return Ok(body);
    }
    let code = body.get("code").and_then(Value::as_str).map(str::to_string);
    let status_text = match &code {
        Some(code) => format!("{} ({code})", status.as_u16()),
        None => status.as_u16().to_string(),
    };
    // A 404 whose body is a router's generic "Not Found" means the index has no
    // such route. A resource 404 (`{"error":"Host not found"}`) is not that.
    let route_not_found = body
        .get("error")
        .and_then(Value::as_str)
        .is_none_or(|e| e.trim().eq_ignore_ascii_case("not found"));
    let missing_route = if status.as_u16() == 404 && route_not_found {
        format!(" — the hosting index has no {path}: is it an older version?")
    } else {
        String::new()
    };
    let message = if let Some(msg) = body.get("error").and_then(Value::as_str) {
        format!("{what}: index answered {status_text}: {msg}{missing_route}")
    } else if !body.is_null() {
        format!(
            "{what}: index answered {status_text}: {}{missing_route}",
            body.to_string().chars().take(300).collect::<String>()
        )
    } else {
        // A non-JSON error body is usually a proxy's or an older index's HTML
        // error page: report status and a hint, never the raw body.
        let snippet: String = text
            .trim()
            .lines()
            .next()
            .unwrap_or("")
            .chars()
            .take(120)
            .collect();
        if status.as_u16() == 404 {
            format!("{what}: the hosting index has no {path} (404) — is it an older version?")
        } else if snippet.is_empty() {
            format!("{what}: index answered {status_text} with an empty body — is it an older version or behind a proxy?")
        } else if snippet.contains('<') {
            format!("{what}: index answered {status_text} with an HTML error page — is it an older version or behind a proxy?")
        } else {
            format!("{what}: index answered {status_text}: {snippet}")
        }
    };
    Err(IndexError {
        status: status.as_u16(),
        code,
        message,
    }
    .into())
}

fn validate_index_url(base: &str) -> Result<reqwest::Url> {
    let url = reqwest::Url::parse(base).context("invalid hosting index URL")?;
    let loopback = match url.host() {
        Some(url::Host::Ipv4(ip)) => ip.is_loopback(),
        Some(url::Host::Ipv6(ip)) => ip.is_loopback(),
        Some(url::Host::Domain(host)) => host.eq_ignore_ascii_case("localhost"),
        None => false,
    };
    if !(url.scheme() == "https" || url.scheme() == "http" && loopback)
        || url.host().is_none()
        || !url.username().is_empty()
        || url.password().is_some()
        || url.query().is_some()
        || url.fragment().is_some()
    {
        bail!("hosting index must be HTTPS (HTTP is allowed only on loopback), without credentials, query or fragment");
    }
    Ok(url)
}

impl IndexClient {
    pub fn new(base: &str) -> Result<Self> {
        let base = validate_index_url(base)?;
        Ok(IndexClient {
            base: base.as_str().trim_end_matches('/').to_string(),
            // Never forward a password/body or bearer token across a redirect.
            http: {
                let builder =
                    reqwest::Client::builder().redirect(reqwest::redirect::Policy::none());
                // Plain HTTP is allowed only on loopback: never route it (and its password or
                // token) through a system proxy from HTTP_PROXY.
                if base.scheme() == "http" {
                    builder.no_proxy()
                } else {
                    builder
                }
                .build()?
            },
        })
    }

    fn url(&self, path: &str) -> String {
        format!("{}{}", self.base, path)
    }

    /// The index's beta terms. Any failure (404, network, 503, malformed terms) fails
    /// closed: there is no signup without terms.
    pub async fn terms(&self) -> Result<BetaTerms> {
        let res = self.http.get(self.url("/terms")).send().await?;
        let body = json_or_error(res, "beta terms").await?;
        let terms: BetaTerms = serde_json::from_value(body).context("invalid beta terms")?;
        if terms.version.trim().is_empty() || terms.text.trim().is_empty() {
            bail!("index returned empty beta terms");
        }
        Ok(terms)
    }

    pub async fn register(
        &self,
        email: &str,
        password: &str,
        accepted: &BetaTerms,
    ) -> Result<HostSession> {
        let payload = json!({
            "email": email,
            "password": password,
            "acceptTerms": true,
            "termsVersion": accepted.version,
        });
        let res = self
            .http
            .post(self.url("/hosts/register"))
            .json(&payload)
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

fn accept_beta_terms(terms: &BetaTerms, accept_flag: bool) -> Result<()> {
    use std::io::{IsTerminal, Write};
    println!("Beta terms ({}):\n{}", terms.version, terms.text);
    if accept_flag {
        return Ok(());
    }
    if !std::io::stdin().is_terminal() {
        bail!("beta terms not accepted; read the terms, then pass --accept-terms");
    }
    print!("Accept these beta terms? [y/N] ");
    std::io::stdout().flush()?;
    let mut answer = String::new();
    std::io::stdin().read_line(&mut answer)?;
    if !matches!(answer.trim().to_ascii_lowercase().as_str(), "y" | "yes") {
        bail!("beta terms not accepted; no account was registered");
    }
    Ok(())
}

async fn proof_for_key(
    index: &IndexClient,
    session: &HostSession,
    session_file: &Path,
    key: &str,
) -> Result<Value> {
    let path = proof_path(session_file, session, key);
    match std::fs::read(&path) {
        Ok(bytes) => {
            // Corrupt/mismatched caches are not silently replaced by another proof request.
            let saved: SavedProof = serde_json::from_slice(&bytes)
                .with_context(|| format!("invalid saved proof at {}", path.display()))?;
            if saved.agent_key != key
                || saved.index != session.index
                || saved.host_id != session.host_id
            {
                bail!("saved proof at {} belongs to another account or index; preserve it and select the original session before retrying", path.display());
            }
            eprintln!("Reusing saved provision at {}.", path.display());
            return Ok(saved.provision);
        }
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
        Err(e) => return Err(e.into()),
    }
    // Catch predictable storage failures before the index issues a proof.
    let dir = path
        .parent()
        .filter(|p| !p.as_os_str().is_empty())
        .unwrap_or(Path::new("."));
    std::fs::create_dir_all(dir)?;
    tempfile::NamedTempFile::new_in(dir).with_context(|| {
        format!(
            "cannot write the provision cache in {}; fix local storage before requesting a proof",
            dir.display()
        )
    })?;
    eprintln!("Requesting a provision from the hosting index for this agent key...");
    let provision = index.request_proof(session, key).await?;
    let saved = SavedProof {
        index: session.index.clone(),
        host_id: session.host_id.clone(),
        agent_key: key.to_string(),
        provision: provision.clone(),
    };
    if let Err(e) = save_private_json(&path, &saved) {
        // Keep the only copy: print it so it can be used with `join --provision-file`.
        println!("{}", serde_json::to_string_pretty(&provision)?);
        bail!("could not save the fetched provision at {} ({e}); it was printed above. Save it to a private file and run `join --provision-file <file>` instead of requesting another proof", path.display());
    }
    eprintln!("Saved provision at {} before installation.", path.display());
    Ok(provision)
}

async fn require_verified(index: &IndexClient, session: &HostSession) -> Result<()> {
    eprintln!("Checking host email verification...");
    let me = index.me(session).await?;
    if me.get("emailVerified").and_then(Value::as_bool) != Some(true) {
        bail!("host email is not verified; run `ad4m unyt verify-email --code <code>` (or `ad4m unyt verify-email --resend`), then `ad4m --admin-credential <credential> unyt join`");
    }
    Ok(())
}

/// Save the proof before handing it to the executor; installation failure keeps it for retry.
pub async fn join_with<A, AF, J, JF>(session_file: &Path, agent_key: A, join: J) -> Result<Value>
where
    A: FnOnce() -> AF,
    AF: Future<Output = Result<String>>,
    J: FnOnce(Value) -> JF,
    JF: Future<Output = Result<Value>>,
{
    let session = load_session(session_file)?;
    let index = IndexClient::new(&session.index)?;
    require_verified(&index, &session).await?;
    eprintln!("Reading the executor Unyt agent key...");
    let key = agent_key().await?;
    let provision = proof_for_key(&index, &session, session_file, &key).await?;
    eprintln!("Submitting the provision to the executor for verification and installation...");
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
        UnytFunctions::HostSignup {
            email,
            index,
            accept_terms,
        } => {
            let index_url = index.clone();
            let index = IndexClient::new(&index)?;
            let terms = index.terms().await?;
            accept_beta_terms(&terms, accept_terms)?;
            let password = read_password()?;
            let s = index.register(&email, &password, &terms).await.map_err(|e| {
                // The index answers 409 {"error": "Email already registered"}.
                if e.downcast_ref::<IndexError>().is_some_and(|i| {
                    i.status == 409 || i.message.contains("already registered")
                }) {
                    anyhow!("this email already has a host account: use `ad4m unyt login --email {email} --index {index_url}`")
                } else {
                    e
                }
            })?;
            save_session(&path, &s)?;
            println!(
                "Registered host {} on {}. A 6-digit code was sent to {}: run `ad4m unyt verify-email --code <code>`.",
                s.host_id, s.index, email
            );
        }
        UnytFunctions::Login { email, index } => {
            let password = read_password()?;
            let s = IndexClient::new(&index)?.login(&email, &password).await?;
            save_session(&path, &s)?;
            println!("Logged in as host {} on {}. Next, on the executor machine: `ad4m --admin-credential <credential> unyt join` (verify the email first if requested).", s.host_id, s.index);
        }
        UnytFunctions::VerifyEmail { code, resend } => {
            let s = load_session(&path)?;
            let index = IndexClient::new(&s.index)?;
            if resend {
                index.resend_verification(&s).await?;
                println!("A new code was sent to {}.", s.email);
            } else if let Some(code) = code {
                index.verify_email(&s, &code).await?;
                println!("Email verified. Next, on the executor machine: `ad4m --admin-credential <credential> unyt join`.");
            } else {
                bail!("no --code and no --resend: run `ad4m unyt verify-email --resend` to get a code, then `ad4m unyt verify-email --code 123456`");
            }
        }
        UnytFunctions::DeleteHost => {
            let s = load_session(&path)?;
            IndexClient::new(&s.index)?.delete_host(&s).await?;
            remove_session_if_unchanged(&path, &s);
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
            let index = IndexClient::new(&s.index)?;
            require_verified(&index, &s).await?;
            let provision = proof_for_key(&index, &s, &path, &key).await?;
            let text = serde_json::to_string_pretty(&provision)?;
            if let Some(out) = out {
                export_no_clobber(&out, &provision)?;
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
                join_with(
                    &path,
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
            println!("Installing in the background: run `ad4m --admin-credential <credential> unyt status`.");
        }
        UnytFunctions::Status => {
            match load_session(&path) {
                Ok(s) => match IndexClient::new(&s.index)?.me(&s).await {
                    Ok(me) => println!(
                        "host: {} on {} (email verified: {})",
                        s.host_id,
                        s.index,
                        me.get("emailVerified").unwrap_or(&Value::Null)
                    ),
                    Err(e) => println!("host: {} on {} ({e})", s.host_id, s.index),
                },
                Err(e) => println!("host: {e:#}"),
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

    /// `SESSION_ENV` and `PASSWORD_ENV` are process-global: a test that sets
    /// them holds this lock and clears them on drop so a parallel test never
    /// sees a stray override.
    static ENV_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

    struct EnvGuard(std::sync::MutexGuard<'static, ()>);

    impl EnvGuard {
        fn new() -> Self {
            Self(ENV_LOCK.lock().unwrap_or_else(|e| e.into_inner()))
        }
    }

    impl Drop for EnvGuard {
        fn drop(&mut self) {
            std::env::remove_var(SESSION_ENV);
            std::env::remove_var(PASSWORD_ENV);
        }
    }

    #[tokio::test]
    async fn signup_returns_a_session_and_it_round_trips_0600() {
        let mut server = mockito::Server::new_async().await;
        let m = server
            .mock("POST", "/hosts/register")
            .match_body(mockito::Matcher::Json(
                json!({ "email": "a@b.c", "password": "longpassword",
                        "acceptTerms": true, "termsVersion": "beta-v1" }),
            ))
            .with_status(201)
            .with_body(r#"{"hostId":"h1","authToken":"tok","membraneProof":null}"#)
            .create_async()
            .await;
        let s = IndexClient::new(&server.url())
            .unwrap()
            .register(
                "a@b.c",
                "longpassword",
                &BetaTerms {
                    version: "beta-v1".into(),
                    text: "terms".into(),
                },
            )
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
            .unwrap()
            .verify_email(&s, " 123456\n")
            .await
            .unwrap();
        m.assert_async().await;
    }

    /// `verify-email` with neither flag does nothing but must say what to do.
    #[tokio::test]
    async fn verify_email_without_flags_explains_the_next_step() {
        let _env = EnvGuard::new();
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(
            &path,
            &HostSession {
                index: DEFAULT_INDEX.into(),
                host_id: "h1".into(),
                auth_token: "tok".into(),
                email: "a@b.c".into(),
            },
        )
        .unwrap();
        std::env::set_var(SESSION_ENV, &path);
        let err = run(
            None,
            UnytFunctions::VerifyEmail {
                code: None,
                resend: false,
            },
        )
        .await
        .unwrap_err()
        .to_string();
        assert!(
            err.contains("verify-email --resend") && err.contains("verify-email --code"),
            "{err}"
        );
    }

    #[tokio::test]
    async fn verify_email_resend_alone_requests_a_new_code() {
        let _env = EnvGuard::new();
        let mut server = mockito::Server::new_async().await;
        let resend = server
            .mock("POST", "/hosts/resend-verification")
            .match_header("authorization", "Bearer tok")
            .with_body("{}")
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &session(&server)).unwrap();
        std::env::set_var(SESSION_ENV, &path);
        run(
            None,
            UnytFunctions::VerifyEmail {
                code: None,
                resend: true,
            },
        )
        .await
        .unwrap();
        resend.assert_async().await;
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
            .unwrap()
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
    async fn a_json_error_prints_its_code() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("POST", "/hosts/login")
            .with_status(400)
            .with_body(r#"{"error":"terms out of date","code":"terms_not_accepted"}"#)
            .create_async()
            .await;
        let err = IndexClient::new(&server.url())
            .unwrap()
            .login("a@b.c", "x")
            .await
            .unwrap_err()
            .to_string();
        assert!(
            err.contains("400")
                && err.contains("terms out of date")
                && err.contains("terms_not_accepted"),
            "{err}"
        );
    }

    /// A proxy's or an old index's HTML error page is summarized, never printed.
    #[tokio::test]
    async fn a_missing_endpoint_404_says_the_index_may_be_too_old() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("GET", "/terms")
            .with_status(404)
            .with_header("content-type", "text/html")
            .with_body("<html><body><h1>404 Not Found</h1></body></html>")
            .create_async()
            .await;
        let err = IndexClient::new(&server.url())
            .unwrap()
            .terms()
            .await
            .unwrap_err()
            .to_string();
        assert!(
            err.contains("404") && err.contains("/terms") && err.contains("older version"),
            "{err}"
        );
        assert!(!err.contains('<'), "raw HTML must not be printed: {err}");
    }

    /// An index whose router answers 404 with a JSON body gets the same guidance.
    #[tokio::test]
    async fn a_json_404_also_says_the_index_may_be_too_old() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("GET", "/terms")
            .with_status(404)
            .with_header("content-type", "application/json")
            .with_body(r#"{"error":"Not Found"}"#)
            .create_async()
            .await;
        let err = IndexClient::new(&server.url())
            .unwrap()
            .terms()
            .await
            .unwrap_err()
            .to_string();
        assert!(
            err.contains("Not Found") && err.contains("/terms") && err.contains("older version"),
            "{err}"
        );
    }

    /// A resource 404 (the account is gone) is not a missing route.
    #[tokio::test]
    async fn a_resource_404_is_not_called_a_missing_route() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("GET", "/terms")
            .with_status(404)
            .with_header("content-type", "application/json")
            .with_body(r#"{"error":"Host not found"}"#)
            .create_async()
            .await;
        let err = IndexClient::new(&server.url())
            .unwrap()
            .terms()
            .await
            .unwrap_err()
            .to_string();
        assert!(err.contains("Host not found"), "{err}");
        assert!(!err.contains("older version"), "{err}");
    }

    #[test]
    fn request_proof_without_a_session_gives_guidance_in_preflight() {
        let _env = EnvGuard::new();
        let dir = tempfile::tempdir().unwrap();
        std::env::set_var(SESSION_ENV, dir.path().join("missing.json"));
        let err = UnytFunctions::RequestProof { out: None }
            .preflight()
            .unwrap_err()
            .to_string();
        assert!(
            err.contains("host-signup") && err.contains("login"),
            "{err}"
        );
        assert!(
            UnytFunctions::Status.preflight().is_ok(),
            "status stays best-effort"
        );
    }

    #[tokio::test]
    async fn a_non_json_error_body_is_never_printed_raw() {
        for status in [502, 503] {
            let mut server = mockito::Server::new_async().await;
            server
                .mock("POST", "/hosts/login")
                .with_status(status)
                .with_header("content-type", "text/html")
                .with_body("<html><body><h1>Bad Gateway</h1></body></html>")
                .create_async()
                .await;
            let err = IndexClient::new(&server.url())
                .unwrap()
                .login("a@b.c", "x")
                .await
                .unwrap_err()
                .to_string();
            assert!(err.contains(&status.to_string()), "{err}");
            assert!(!err.contains('<'), "raw HTML must not be printed: {err}");
        }
        // A short plain-text body still surfaces — it is the useful part.
        let mut server = mockito::Server::new_async().await;
        server
            .mock("POST", "/hosts/login")
            .with_status(503)
            .with_body("upstream unavailable")
            .create_async()
            .await;
        let err = IndexClient::new(&server.url())
            .unwrap()
            .login("a@b.c", "x")
            .await
            .unwrap_err()
            .to_string();
        assert!(
            err.contains("503") && err.contains("upstream unavailable"),
            "{err}"
        );
    }

    /// The index answers 409 {"error": "Email already registered"}.
    #[tokio::test]
    async fn signup_on_a_registered_email_points_to_login() {
        let _env = EnvGuard::new();
        let mut server = mockito::Server::new_async().await;
        server
            .mock("GET", "/terms")
            .with_body(r#"{"version":"beta-v1","text":"Test beta terms"}"#)
            .create_async()
            .await;
        let register = server
            .mock("POST", "/hosts/register")
            .with_status(409)
            .with_body(r#"{"error":"Email already registered"}"#)
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let session_file = dir.path().join("session.json");
        std::env::set_var(SESSION_ENV, &session_file);
        std::env::set_var(PASSWORD_ENV, "longpassword");
        let err = run(
            None,
            UnytFunctions::HostSignup {
                email: "a@b.c".into(),
                index: server.url(),
                accept_terms: true,
            },
        )
        .await
        .unwrap_err()
        .to_string();
        register.assert_async().await;
        assert!(
            err.contains("already has a host account")
                && err.contains(&format!(
                    "unyt login --email a@b.c --index {}",
                    server.url()
                )),
            "{err}"
        );
        assert!(
            !session_file.exists(),
            "no session is saved on a failed signup"
        );
    }

    #[test]
    fn unyt_help_shows_the_new_and_existing_account_flows() {
        use clap::Parser;
        let help = crate::ClapApp::try_parse_from(["ad4m", "unyt", "--help"])
            .unwrap_err()
            .to_string();
        for needle in [
            "New account",
            "host-signup --email",
            "verify-email --code",
            "Existing account",
            "login --email",
            "unyt join",
            "unyt status",
        ] {
            assert!(help.contains(needle), "{needle}\n{help}");
        }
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
            .unwrap()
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
            .unwrap()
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
            .unwrap()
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
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true}"#)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        let seen = std::sync::Arc::new(std::sync::Mutex::new(None));
        let seen2 = seen.clone();
        let out = join_with(
            &path,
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
    #[tokio::test]
    async fn join_without_a_session_gives_guidance_before_any_executor_call() {
        let dir = tempfile::tempdir().unwrap();
        let err = join_with(
            &dir.path().join("missing.json"),
            || async { panic!("must not contact the executor") },
            |_| async { panic!("must not install") },
        )
        .await
        .unwrap_err()
        .to_string();
        assert!(
            err.contains("host-signup") && err.contains("login"),
            "{err}"
        );
    }

    #[test]
    fn a_missing_session_says_to_log_in_or_sign_up() {
        let dir = tempfile::tempdir().unwrap();
        let err = load_session(&dir.path().join("missing.json"))
            .unwrap_err()
            .to_string();
        for needle in [
            "not logged in",
            "unyt login --email",
            "existing account",
            "unyt host-signup --email",
        ] {
            assert!(err.contains(needle), "{needle}\n{err}");
        }
    }

    #[test]
    fn a_session_that_cannot_be_read_or_parsed_is_not_a_login_problem() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        std::fs::write(&path, b"not json").unwrap();
        let err = load_session(&path).unwrap_err().to_string();
        assert!(err.contains("invalid host session"), "{err}");
        assert!(!err.contains("not logged in"), "{err}");
    }

    #[tokio::test]
    async fn join_requires_verified_email_before_requesting_a_key_or_proof() {
        let mut server = mockito::Server::new_async().await;
        let me = server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":false}"#)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &session(&server)).unwrap();
        let err = join_with(
            &path,
            || async { panic!("must not request a key") },
            |_| async { panic!("must not install") },
        )
        .await
        .unwrap_err()
        .to_string();
        assert!(
            err.contains("verify-email --code") && err.contains("--resend"),
            "{err}"
        );
        me.assert_async().await;
    }

    #[tokio::test]
    async fn join_retry_reuses_a_proof_saved_before_a_failed_install() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true}"#)
            .expect(2)
            .create_async()
            .await;
        let request = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .with_body(provision().to_string())
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &session(&server)).unwrap();
        let cache = proof_path(&path, &session(&server), "uhCAkMe");
        let cache_ref = &cache;
        let err = join_with(
            &path,
            || async { Ok("uhCAkMe".into()) },
            |p| async move {
                assert_eq!(p, provision());
                let saved: SavedProof =
                    serde_json::from_slice(&std::fs::read(cache_ref).unwrap()).unwrap();
                assert_eq!(saved.provision, provision());
                bail!("executor unavailable")
            },
        )
        .await
        .unwrap_err();
        assert!(err.to_string().contains("executor unavailable"));
        let out = join_with(
            &path,
            || async { Ok("uhCAkMe".into()) },
            |p| async move {
                assert_eq!(p, provision());
                Ok(json!({"installed":true}))
            },
        )
        .await
        .unwrap();
        assert_eq!(out, json!({"installed":true}));
        request.assert_async().await;
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            assert_eq!(
                std::fs::metadata(cache).unwrap().permissions().mode() & 0o777,
                0o600
            );
        }
    }

    #[tokio::test]
    async fn saved_proofs_are_not_reused_for_another_key_or_account() {
        let mut server = mockito::Server::new_async().await;
        let request = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::Json(json!({"agent_key":"key-b"})))
            .with_body(provision().to_string())
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        let s = session(&server);
        save_private_json(
            &proof_path(&path, &s, "key-a"),
            &SavedProof {
                index: s.index.clone(),
                host_id: s.host_id.clone(),
                agent_key: "key-a".into(),
                provision: json!({"old":true}),
            },
        )
        .unwrap();
        let index = IndexClient::new(&s.index).unwrap();
        assert_eq!(
            proof_for_key(&index, &s, &path, "key-b").await.unwrap(),
            provision()
        );
        let mut other = s.clone();
        other.host_id = "other".into();
        // Each account has its own cache entry...
        assert_ne!(
            proof_path(&path, &s, "key-b"),
            proof_path(&path, &other, "key-b")
        );
        // ...and a record misplaced into another account's entry still fails closed.
        std::fs::copy(
            proof_path(&path, &s, "key-b"),
            proof_path(&path, &other, "key-b"),
        )
        .unwrap();
        let err = proof_for_key(&index, &other, &path, "key-b")
            .await
            .unwrap_err()
            .to_string();
        assert!(err.contains("another account"), "{err}");
        request.assert_async().await;
    }

    #[test]
    fn proof_cache_name_stays_short_for_real_identities() {
        let s = HostSession {
            index: DEFAULT_INDEX.into(),
            host_id: "0f8fad5b-d9cb-469f-a165-70867728950e".into(),
            auth_token: "t".into(),
            email: "a@x".into(),
        };
        let key = format!("uhCAk{}", "x".repeat(48));
        let p = proof_path(Path::new("/tmp/hosting-session.json"), &s, &key);
        assert!(p.file_name().unwrap().len() < 255, "{}", p.display());
        let mut other = s.clone();
        other.host_id = "other".into();
        assert_ne!(
            p,
            proof_path(Path::new("/tmp/hosting-session.json"), &other, &key)
        );
    }

    #[test]
    fn delete_host_keeps_a_session_saved_by_a_concurrent_login() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        let a = HostSession {
            index: "https://hosting.ad4m.dev".into(),
            host_id: "a".into(),
            auth_token: "ta".into(),
            email: "a@x".into(),
        };
        let mut b = a.clone();
        b.host_id = "b".into();
        save_session(&path, &b).unwrap();
        remove_session_if_unchanged(&path, &a);
        assert_eq!(load_session(&path).unwrap(), b);
        remove_session_if_unchanged(&path, &b);
        assert!(!path.exists());
    }

    #[test]
    fn proof_export_never_overwrites_an_existing_file() {
        let dir = tempfile::tempdir().unwrap();
        let existing = dir.path().join("session.json");
        std::fs::write(&existing, b"session").unwrap();
        assert!(export_no_clobber(&existing, &provision()).is_err());
        assert_eq!(std::fs::read(&existing).unwrap(), b"session");
        let out = dir.path().join("provision.json");
        export_no_clobber(&out, &provision()).unwrap();
        let read: Value = serde_json::from_slice(&std::fs::read(&out).unwrap()).unwrap();
        assert_eq!(read, provision());
    }

    #[test]
    fn index_join_requires_a_loopback_executor() {
        assert!(require_loopback_executor("ws://127.0.0.1:12000/graphql").is_ok());
        assert!(require_loopback_executor("ws://localhost:12000/graphql").is_ok());
        assert!(require_loopback_executor("ws://[::1]:12000/graphql").is_ok());
        let err = require_loopback_executor("wss://exec.example.org/graphql")
            .unwrap_err()
            .to_string();
        assert!(err.contains("local-only"), "{err}");
        assert!(UnytFunctions::Join {
            provision_file: None,
            replace: false
        }
        .needs_local_executor());
        assert!(!UnytFunctions::Join {
            provision_file: Some("p.json".into()),
            replace: false
        }
        .needs_local_executor());
    }

    #[tokio::test]
    async fn signup_sends_explicit_acceptance_and_the_displayed_terms_version() {
        let mut server = mockito::Server::new_async().await;
        let terms_request = server
            .mock("GET", "/terms")
            .with_body(r#"{"version":"beta-v1","text":"Test beta terms"}"#)
            .create_async()
            .await;
        let register = server.mock("POST", "/hosts/register")
            .match_body(mockito::Matcher::Json(json!({
                "email":"a@b.c", "password":"longpassword", "acceptTerms":true, "termsVersion":"beta-v1"
            }))).with_body(r#"{"hostId":"h1","authToken":"tok"}"#).create_async().await;
        let index = IndexClient::new(&server.url()).unwrap();
        let terms = index.terms().await.unwrap();
        accept_beta_terms(&terms, true).unwrap();
        let got = index
            .register("a@b.c", "longpassword", &terms)
            .await
            .unwrap();
        assert_eq!(got, session(&server));
        terms_request.assert_async().await;
        register.assert_async().await;
    }

    #[tokio::test]
    async fn missing_unavailable_or_invalid_terms_fail_closed() {
        for (status, body) in [
            (404, ""),
            (503, r#"{"error":"unavailable"}"#),
            (200, r#"{"version":"","text":""}"#),
            (200, r#"{"version":"beta-v1"}"#),
        ] {
            let mut server = mockito::Server::new_async().await;
            let request = server
                .mock("GET", "/terms")
                .with_status(status)
                .with_body(body)
                .create_async()
                .await;
            let got = IndexClient::new(&server.url()).unwrap().terms().await;
            assert!(got.is_err(), "status {status} must fail closed");
            request.assert_async().await;
        }
    }
    #[test]
    fn help_and_accept_terms_flag_are_exposed() {
        use clap::{CommandFactory, Parser};
        #[derive(Debug, Parser)]
        struct Args {
            #[command(subcommand)]
            command: UnytFunctions,
        }
        Args::command().debug_assert();
        let args = Args::try_parse_from([
            "ad4m-unyt",
            "host-signup",
            "--email",
            "a@b.c",
            "--accept-terms",
        ])
        .unwrap();
        assert!(matches!(
            args.command,
            UnytFunctions::HostSignup {
                accept_terms: true,
                ..
            }
        ));
        let help = Args::try_parse_from(["ad4m-unyt", "join", "--help"])
            .unwrap_err()
            .to_string();
        assert!(
            help.contains("verify-email") && help.contains("saved proof"),
            "{help}"
        );
        // Bare `verify-email` and `--resend` without --code both parse; the
        // command itself then prints what to do.
        assert!(matches!(
            Args::try_parse_from(["ad4m-unyt", "verify-email"])
                .unwrap()
                .command,
            UnytFunctions::VerifyEmail {
                code: None,
                resend: false
            }
        ));
        assert!(matches!(
            Args::try_parse_from(["ad4m-unyt", "verify-email", "--resend"])
                .unwrap()
                .command,
            UnytFunctions::VerifyEmail {
                code: None,
                resend: true
            }
        ));
    }
    #[test]
    fn unyt_auth_rejects_app_capabilities_before_the_connect_flow() {
        let join = UnytFunctions::Join {
            provision_file: Some("proof.json".into()),
            replace: false,
        };
        assert!(join
            .check_auth(None, false)
            .unwrap_err()
            .to_string()
            .contains("local admin credential"));
        assert!(join.check_auth(None, true).is_err());
        assert!(join.check_auth(Some("admin"), false).is_ok());
        for read in [
            UnytFunctions::Status,
            UnytFunctions::AgentKey,
            UnytFunctions::RequestProof { out: None },
        ] {
            assert!(read.check_auth(None, false).is_err());
            assert!(read.check_auth(None, true).is_ok());
            assert!(read.check_auth(Some("admin"), false).is_ok());
        }
    }

    #[test]
    fn index_credentials_require_https_or_exact_loopback() {
        for url in [
            "https://hosting.ad4m.dev",
            "http://127.0.0.1:1234",
            "http://[::1]:1234",
            "http://localhost:1234",
        ] {
            assert!(IndexClient::new(url).is_ok(), "{url}");
        }
        for url in [
            "http://hosting.ad4m.dev",
            "http://localhost.evil.test",
            "http://192.168.1.1",
            "ftp://localhost",
            "https://user:password@example.com",
            "https://example.com/#fragment",
        ] {
            assert!(IndexClient::new(url).is_err(), "{url}");
        }
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(
            &path,
            &HostSession {
                index: "http://example.com".into(),
                host_id: "h".into(),
                auth_token: "secret".into(),
                email: "a@b.c".into(),
            },
        )
        .unwrap();
        assert!(
            load_session(&path).is_err(),
            "existing sessions must be validated too"
        );
    }

    #[tokio::test]
    async fn index_redirects_do_not_forward_credentials() {
        let mut server = mockito::Server::new_async().await;
        let mut destination = mockito::Server::new_async().await;
        let rejected = destination
            .mock("POST", "/leak")
            .expect(0)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/login")
            .with_status(307)
            .with_header("location", &format!("{}/leak", destination.url()))
            .create_async()
            .await;
        assert!(IndexClient::new(&server.url())
            .unwrap()
            .login("a@b.c", "secret")
            .await
            .is_err());
        rejected.assert_async().await;
    }

    #[test]
    fn concurrent_session_saves_never_rename_another_invocations_file() {
        let dir = tempfile::tempdir().unwrap();
        let barrier = std::sync::Arc::new(std::sync::Barrier::new(8));
        let workers: Vec<_> = (0..8)
            .map(|i| {
                let path = dir.path().join(format!("a.{i}"));
                let barrier = barrier.clone();
                std::thread::spawn(move || {
                    let session = HostSession {
                        index: "https://example.com".into(),
                        host_id: format!("host-{i}"),
                        auth_token: format!("token-{i}"),
                        email: "a@b.c".into(),
                    };
                    barrier.wait();
                    save_session(&path, &session).unwrap();
                    assert_eq!(load_session(&path).unwrap(), session);
                })
            })
            .collect();
        for worker in workers {
            worker.join().unwrap();
        }
        assert_eq!(std::fs::read_dir(dir.path()).unwrap().count(), 8);
    }
}
