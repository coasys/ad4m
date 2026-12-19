//! `ad4m login <url>`: the rust-client connect flow (`ad4m_client::connect`).
//!
//! A local executor takes the admin credential, or a capability request when
//! none is given. A multi-user executor takes an email login. The token is
//! stored per executor URL under the package version (`#1610`), not in the
//! single `~/.ad4m-cli/cap_token` file.

use std::io::{IsTerminal, Write};
use std::path::PathBuf;

use ad4m_client::connect::{
    normalize_base_url, refuse_insecure_remote, Ad4mConnect, AppInfo, AuthState, ConnectOptions,
    ConnectPrompts, ConnectStatus, TokenStore,
};
use ad4m_client::Ad4mClient;
use anyhow::{anyhow, bail, Context, Result};

/// The app name the capability request shows and the token store keys on.
pub const APP_NAME: &str = crate::startup::CLI_APP_NAME;
const APP_DESC: &str = "Command line administration tool for AD4M";
const APP_URL: &str = "org.perspect3vism.ad4m.cli";

/// `AD4M_TOKEN_DIR` when set, otherwise the rust client's connect directory.
pub fn token_dir() -> PathBuf {
    crate::startup::token_dir()
}

/// What the token store holds for an executor URL before any socket opens.
#[derive(Debug, PartialEq, Eq)]
pub enum StoredLookup {
    /// No token for this URL, under this version or an adoptable older one.
    Nothing,
    /// One seed names the token: the one the remembered URL recorded, or the only one stored.
    One(String),
    /// Several seeds are stored for the URL (it served several universes) and the remembered
    /// URL does not name one: only the executor's live seed can pick.
    Ambiguous,
}

/// The candidates for `url` in `store`. Counts the tokens an older version of the same minor
/// line stored too: [`TokenStore::token`] adopts them.
pub fn stored_lookup(store: &TokenStore, url: &str) -> Result<StoredLookup> {
    let url = normalize_base_url(url);
    let candidates = store.candidate_seeds(&url, APP_NAME)?;
    if candidates.is_empty() {
        return Ok(StoredLookup::Nothing);
    }
    let remembered = store
        .last_url(APP_NAME)?
        .filter(|r| normalize_base_url(&r.url) == url)
        .and_then(|r| r.seed_hash)
        .filter(|seed| candidates.contains(seed));
    Ok(match (remembered, candidates.as_slice()) {
        (Some(seed), _) => StoredLookup::One(seed),
        (None, [seed]) => StoredLookup::One(seed.clone()),
        (None, _) => StoredLookup::Ambiguous,
    })
}

/// The token stored for `executor_url`, after the version rule runs, without a socket.
/// `None` when nothing is stored, and when the lookup is [`StoredLookup::Ambiguous`]: a
/// guess would present another universe's. A command that presents the token uses
/// [`verified_token`], which reads the live seed first.
pub fn stored_token(executor_url: &str) -> Result<Option<String>> {
    let url = normalize_base_url(executor_url);
    let store = TokenStore::new(token_dir());
    match stored_lookup(&store, &url)? {
        StoredLookup::One(seed) => store.token(&url, &seed, APP_NAME),
        StoredLookup::Nothing | StoredLookup::Ambiguous => Ok(None),
    }
}

/// The token for `url` under `live_seed`, the seed the executor reported. Selects (and,
/// from an older version of the same minor line, adopts) only that seed's token; never
/// another universe's stored for the same URL.
pub fn token_for_live_seed(
    store: &TokenStore,
    url: &str,
    live_seed: Option<&str>,
) -> Result<Option<String>> {
    match live_seed {
        Some(seed) => store.token(&normalize_base_url(url), seed, APP_NAME),
        None => Ok(None),
    }
}

/// The stored credential for a command that will present it. The lookup's seed is the
/// executor's live one, read with `runtime.info` over an anonymous socket first: the URL
/// may serve another universe than the one a token was stored for, and a credential
/// presented to it would travel there. Whether one seed or several are stored, the live
/// seed picks. An executor that does not report its seed gets no stored credential. With
/// nothing stored no socket is opened at all.
pub async fn verified_token(executor_url: &str) -> Result<Option<String>> {
    let url = normalize_base_url(executor_url);
    let store = TokenStore::new(token_dir());
    if stored_lookup(&store, &url)? == StoredLookup::Nothing {
        return Ok(None);
    }
    let client = Ad4mClient::connect(url.clone(), String::new())
        .await
        .with_context(|| format!("cannot connect to {url}"))?;
    let seed = client
        .runtime
        .info()
        .await
        .ok()
        .map(|info| info.universe.seed_hash);
    client.ws().close().await;
    token_for_live_seed(&store, &url, seed.as_deref())
}

/// Refuse a plaintext executor that is not on loopback, unless
/// `allow_insecure_remote` is set.
///
/// `login` and `get_ad4m_client` both call this, before a token is placed
/// in a socket URL. One function, so the policy is not copied.
pub(crate) fn credential_transport(url: &str, allow_insecure_remote: bool) -> Result<()> {
    let url = normalize_base_url(url);
    #[cfg(test)]
    transport_probe::record(allow_insecure_remote);
    refuse_insecure_remote(&url, allow_insecure_remote)
}

/// Whether `url` is a loopback executor (`localhost`, 127.0.0.0/8, `::1`).
pub fn is_loopback(url: &str) -> bool {
    let url = normalize_base_url(url);
    let Ok(parsed) = url::Url::parse(&url) else {
        return false;
    };
    match parsed.host() {
        Some(url::Host::Domain(host)) => host.eq_ignore_ascii_case("localhost"),
        Some(url::Host::Ipv4(ip)) => ip.is_loopback(),
        Some(url::Host::Ipv6(ip)) => ip.is_loopback(),
        None => false,
    }
}

/// Log in to `url` and store the token for that executor.
///
/// `admin_credential` is checked and stored. It does not start the capability
/// handshake. Without it, [`Ad4mConnect`] runs the capability handshake on a
/// single-user executor and the email login on a multi-user one.
pub async fn login(
    url: &str,
    email: Option<String>,
    admin_credential: Option<&str>,
    allow_insecure_remote: bool,
) -> Result<()> {
    let url = normalize_base_url(url);
    if url.is_empty() {
        bail!("login needs an executor URL");
    }
    // Both name an account. The admin path returns before `email` is read,
    // so accepting both would store the admin credential and print success
    // for an account that was never used.
    if email.is_some() && admin_credential.is_some() {
        bail!("--email and --admin-credential cannot be used together");
    }
    // Same function `get_ad4m_client` calls. Before either path opens a socket.
    credential_transport(&url, allow_insecure_remote)?;
    if let Some(credential) = admin_credential {
        if credential.trim().is_empty() {
            bail!("the admin credential is empty");
        }
        return login_with_admin(&url, credential).await;
    }

    let mut opts = ConnectOptions::new(AppInfo::new(APP_NAME, APP_DESC, APP_URL))
        .allow_insecure_remote(allow_insecure_remote);
    opts.url = Some(url.clone());
    opts.email = email;
    opts.token_dir = Some(token_dir());
    // The URL was given on the command line. Do not replace it with a
    // remembered one.
    opts.use_stored_url = false;

    let mut session = Ad4mConnect::new(opts)?;
    let state = session.connect(&mut TermPrompts).await?;
    let logged_in = session.url().unwrap_or(&url).to_string();
    match state {
        AuthState::Authenticated => {
            ensure_credential_saved(session.credential_unsaved(), &logged_in, &url)?;
            println!("Logged in to {logged_in}");
            println!("Token file: {}", session.store().path().display());
            Ok(())
        }
        AuthState::Locked => {
            bail!("the executor wallet is locked. Unlock it and run `ad4m login {url}` again")
        }
        AuthState::Unauthenticated => {
            bail!("could not log in to {url}")
        }
    }
}

/// A login whose token could not be saved did not log in: an executor that reports no universe
/// leaves nothing to key the token by.
fn ensure_credential_saved(credential_unsaved: bool, logged_in: &str, url: &str) -> Result<()> {
    if credential_unsaved {
        bail!(
            "{logged_in} did not report its universe, so no credential was saved. Run `ad4m login {url}` again once it does"
        );
    }
    Ok(())
}

/// How long the admin login waits for the socket to open. A listener that
/// accepts TCP and never finishes the WebSocket upgrade would otherwise
/// sit in `Ad4mClient::connect` with no deadline, and `agent.status` would
/// never run.
const ADMIN_CONNECT_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(10);

async fn login_with_admin(url: &str, credential: &str) -> Result<()> {
    let client = match tokio::time::timeout(
        ADMIN_CONNECT_TIMEOUT,
        Ad4mClient::connect(url.to_string(), credential.to_string()),
    )
    .await
    {
        Ok(result) => result.with_context(|| format!("cannot reach {url}"))?,
        Err(_) => bail!("timed out reaching {url}"),
    };
    client
        .agent
        .status()
        .await
        .with_context(|| format!("the admin credential was refused by {url}"))?;
    // The token store keys on the seed hash of the universe the executor runs
    // on: one that cannot report it records no login — a "Logged in" whose
    // token nothing can find is a lie.
    let seed = client
        .runtime
        .info()
        .await
        .with_context(|| format!("{url} did not report its universe"))?
        .universe
        .seed_hash;
    let store = TokenStore::new(token_dir());
    store.set_token(url, &seed, APP_NAME, credential)?;
    store.set_last_url(APP_NAME, url, true, Some(&seed))?;
    println!("Logged in to {url}");
    println!(
        "Token file: {}",
        TokenStore::new(token_dir()).path().display()
    );
    Ok(())
}

fn say(line: &str) {
    println!("{line}");
    let _ = std::io::stdout().flush();
}

/// A line from the terminal, or from stdin when stdin is not a terminal
/// (a test pipes the answer). An empty line cancels.
fn ask(prompt: &str, secret: bool) -> Result<String> {
    let answer = if std::io::stdin().is_terminal() {
        if secret {
            crate::util::readline_masked(prompt)?
        } else {
            let mut editor = rustyline::Editor::<()>::new()?;
            editor.readline(prompt)?
        }
    } else {
        print!("{prompt}");
        std::io::stdout().flush()?;
        let mut line = String::new();
        std::io::stdin().read_line(&mut line)?;
        line
    };
    accept_answer(prompt, &answer)
}

/// What `ask` returns. A password keeps its characters and only drops the
/// trailing newline. Every other prompt is trimmed. An empty answer cancels.
fn accept_answer(prompt: &str, raw: &str) -> Result<String> {
    let answer = if prompt == "password> " {
        raw.trim_end_matches(['\r', '\n'])
    } else {
        raw.trim()
    };
    if answer.is_empty() {
        Err(anyhow!("cancelled"))
    } else {
        Ok(answer.to_string())
    }
}

struct TermPrompts;

impl ConnectPrompts for TermPrompts {
    fn capability_code<'a>(
        &'a mut self,
        request_id: &'a str,
        app: &'a AppInfo,
    ) -> impl std::future::Future<Output = Result<String>> + Send + 'a {
        let request_id = request_id.to_string();
        let app_name = app.name.clone();
        async move {
            say(&format!("\"{app_name}\" is asking for access."));
            // The test reads this line. Flush so a pipe sees it before the read.
            say(&format!("request_id: {request_id}"));
            say("Approve the request in the AD4M UI, then type the 6-digit code.");
            ask("code> ", true)
        }
    }

    async fn email(&mut self) -> Result<String> {
        ask("email> ", false)
    }

    fn email_code<'a>(
        &'a mut self,
        email: &'a str,
    ) -> impl std::future::Future<Output = Result<String>> + Send + 'a {
        let email = email.to_string();
        async move {
            say(&format!("A sign-in code was emailed to {email}."));
            say("Type the code. Type resend to email a new code.");
            ask("code> ", true)
        }
    }

    fn password<'a>(
        &'a mut self,
        email: &'a str,
        new_account: bool,
    ) -> impl std::future::Future<Output = Result<String>> + Send + 'a {
        let email = email.to_string();
        async move {
            if new_account {
                say(&format!(
                    "No account for {email} yet. Type a password to create one."
                ));
            } else {
                say(&format!(
                    "This executor has no email configured. Log in to {email} with a password."
                ));
            }
            ask("password> ", true)
        }
    }

    fn status(&mut self, status: ConnectStatus) {
        match status {
            ConnectStatus::Connecting => say("Looking for an executor..."),
            ConnectStatus::WaitingForApproval { request_id } => {
                say(&format!("Request {request_id} waits for approval..."));
            }
            ConnectStatus::WaitingForEmailCode { email } => {
                say(&format!("Waiting for the code emailed to {email}..."));
            }
            ConnectStatus::CodeRejected => say("That code did not take. Type another code."),
            ConnectStatus::RequestExpired => say("The request expired. Asking again..."),
            ConnectStatus::EmailCodeExpired => {
                say("That code is no longer valid. Sending a new one...");
            }
            ConnectStatus::ResendCoolingDown { message } => say(&message),
        }
    }
}

/// Counts calls to [`credential_transport`] so a test can tell a deliberate
/// allow from a path that never asked. Present only in the test build.
#[cfg(test)]
pub(crate) mod transport_probe {
    use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
    use std::sync::OnceLock;

    static CALLS: AtomicUsize = AtomicUsize::new(0);
    static LAST_ALLOW: AtomicBool = AtomicBool::new(false);
    static TOKEN_DIR: OnceLock<tokio::sync::Mutex<()>> = OnceLock::new();

    pub(crate) fn reset() {
        CALLS.store(0, Ordering::SeqCst);
        LAST_ALLOW.store(false, Ordering::SeqCst);
    }

    pub(crate) fn record(allow: bool) {
        CALLS.fetch_add(1, Ordering::SeqCst);
        LAST_ALLOW.store(allow, Ordering::SeqCst);
    }

    pub(crate) fn calls() -> usize {
        CALLS.load(Ordering::SeqCst)
    }

    pub(crate) fn last_allow() -> bool {
        LAST_ALLOW.load(Ordering::SeqCst)
    }

    /// Serializes tests that set `AD4M_TOKEN_DIR`.
    /// An async mutex so the guard can be held while a dial is awaited.
    pub(crate) async fn token_dir_lock() -> tokio::sync::MutexGuard<'static, ()> {
        TOKEN_DIR
            .get_or_init(|| tokio::sync::Mutex::new(()))
            .lock()
            .await
    }
}

#[cfg(test)]
mod tests {
    /// U serves universe A, then B, then the CLI talks to V, then U serves A again, and the
    /// CLI was upgraded within the minor line on the way. Each step selects only the live
    /// seed's token, adopting an older version's for a URL that is not the last one.
    #[test]
    fn the_live_seed_picks_the_token_across_universe_changes_and_an_upgrade() {
        let dir = tempfile::tempdir().unwrap();
        let (u, v) = ("ws://u.example:12000", "ws://v.example:12000");
        let old = TokenStore::with_version(dir.path(), "0.12.0");
        old.set_token(u, "sha256:A", APP_NAME, "token-UA").unwrap();
        old.set_last_url(APP_NAME, u, false, Some("sha256:A"))
            .unwrap();
        assert_eq!(
            stored_lookup(&old, u).unwrap(),
            StoredLookup::One("sha256:A".into())
        );
        // U now serves B: a second token for U.
        old.set_token(u, "sha256:B", APP_NAME, "token-UB").unwrap();
        old.set_last_url(APP_NAME, u, false, Some("sha256:B"))
            .unwrap();
        // Then V.
        old.set_token(v, "sha256:C", APP_NAME, "token-VC").unwrap();
        old.set_last_url(APP_NAME, v, false, Some("sha256:C"))
            .unwrap();

        // Same-minor upgrade: the new version has stored nothing yet.
        let new = TokenStore::with_version(dir.path(), "0.12.1");
        assert_eq!(
            stored_lookup(&new, "ws://w.example:12000").unwrap(),
            StoredLookup::Nothing
        );
        // U is not the last URL and has two seeds: ambiguous, no guess without a socket.
        assert_eq!(stored_lookup(&new, u).unwrap(), StoredLookup::Ambiguous);
        // U serves A again: only A's token, adopted from the older version.
        assert_eq!(
            token_for_live_seed(&new, u, Some("sha256:A"))
                .unwrap()
                .as_deref(),
            Some("token-UA")
        );
        // An executor that does not report its seed, or reports another, gets nothing.
        assert_eq!(token_for_live_seed(&new, u, None).unwrap(), None);
        assert_eq!(
            token_for_live_seed(&new, u, Some("sha256:Z")).unwrap(),
            None
        );
        // U serving B still finds B's (not A's).
        assert_eq!(
            token_for_live_seed(&new, u, Some("sha256:B"))
                .unwrap()
                .as_deref(),
            Some("token-UB")
        );
        // The last URL keeps its single candidate.
        assert_eq!(
            stored_lookup(&new, v).unwrap(),
            StoredLookup::One("sha256:C".into())
        );
    }

    use super::*;
    use std::time::Duration;

    /// The login path calls this before it prints "Logged in": an unsaved credential is an
    /// error naming the URL to retry, so the CLI exits non-zero and prints no success line.
    #[test]
    fn an_unsaved_credential_fails_the_login() {
        let err = ensure_credential_saved(true, "http://host:1", "http://host:1").unwrap_err();
        let text = err.to_string();
        assert!(text.contains("no credential was saved"), "{text}");
        assert!(text.contains("ad4m login http://host:1"), "{text}");
        assert!(ensure_credential_saved(false, "http://host:1", "http://host:1").is_ok());
    }

    /// `ad4m login http://remote --admin-credential` must refuse before the
    /// credential is placed in a plaintext socket URL.
    #[tokio::test]
    async fn a_plaintext_remote_admin_login_does_not_open_a_socket() {
        let _lock = transport_probe::token_dir_lock().await;
        let dir = tempfile::tempdir().unwrap();
        let previous = std::env::var_os("AD4M_TOKEN_DIR");
        std::env::set_var("AD4M_TOKEN_DIR", dir.path());
        let result = tokio::time::timeout(
            Duration::from_secs(3),
            login(
                "http://203.0.113.55:9",
                None,
                Some("admin-secret-should-not-travel"),
                false,
            ),
        )
        .await;
        match previous {
            Some(value) => std::env::set_var("AD4M_TOKEN_DIR", value),
            None => std::env::remove_var("AD4M_TOKEN_DIR"),
        }
        let err = match result {
            Ok(Err(err)) => err,
            Ok(Ok(())) => panic!("logged in to a plaintext remote"),
            Err(_) => panic!("login blocked on a socket instead of refusing plaintext"),
        };
        let msg = err.to_string();
        assert!(
            msg.contains("plaintext"),
            "expected a plaintext refusal, got {msg}"
        );
        assert!(
            !msg.contains("admin-secret-should-not-travel"),
            "the admin credential leaked into the error: {msg}"
        );
    }

    #[test]
    fn a_password_keeps_its_spaces_and_other_prompts_trim() {
        assert_eq!(accept_answer("password> ", " pass \n").unwrap(), " pass ");
        assert_eq!(accept_answer("password> ", " pass \r\n").unwrap(), " pass ");
        assert_eq!(accept_answer("password> ", "  \n").unwrap(), "  ");
        assert!(accept_answer("password> ", "\n").is_err());
        assert_eq!(accept_answer("code> ", " 123456 \n").unwrap(), "123456");
        assert_eq!(
            accept_answer("email> ", " ada@example.com \n").unwrap(),
            "ada@example.com"
        );
        assert!(accept_answer("code> ", "   \n").is_err());
    }

    /// `--email` and `--admin-credential` name different accounts. The admin
    /// path used to return before the email was read and still print success.
    #[tokio::test]
    async fn email_and_admin_credential_are_mutually_exclusive() {
        let err = login(
            "http://127.0.0.1:9",
            Some("ada@example.com".to_string()),
            Some("admin-secret"),
            false,
        )
        .await
        .unwrap_err();
        let msg = err.to_string();
        assert!(
            msg.contains("--email") && msg.contains("--admin-credential"),
            "{msg}"
        );
        assert!(!msg.contains("admin-secret"), "{msg}");
    }

    /// A listener that accepts TCP and never completes the WebSocket upgrade
    /// must not hang the admin login. The credential is not stored.
    #[tokio::test]
    async fn a_stalled_admin_handshake_times_out() {
        let _lock = transport_probe::token_dir_lock().await;
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = listener.local_addr().unwrap().port();
        tokio::spawn(async move {
            loop {
                let Ok((sock, _)) = listener.accept().await else {
                    break;
                };
                // Hold the socket open and send nothing.
                std::mem::forget(sock);
            }
        });
        let dir = tempfile::tempdir().unwrap();
        let previous = std::env::var_os("AD4M_TOKEN_DIR");
        std::env::set_var("AD4M_TOKEN_DIR", dir.path());
        let url = format!("http://127.0.0.1:{port}");
        let started = std::time::Instant::now();
        let result = login(&url, None, Some("admin-secret"), false).await;
        let elapsed = started.elapsed();
        match previous {
            Some(value) => std::env::set_var("AD4M_TOKEN_DIR", value),
            None => std::env::remove_var("AD4M_TOKEN_DIR"),
        }
        let err = result.expect_err("a stalled handshake logged in");
        let msg = err.to_string();
        assert!(msg.contains("timed out"), "{msg}");
        assert!(msg.contains(&url), "{msg}");
        assert!(
            elapsed < std::time::Duration::from_secs(20),
            "the deadline did not apply: {elapsed:?}"
        );
        assert!(
            !dir.path().join("sessions.json").exists() && !dir.path().join("tokens.json").exists(),
            "a timed-out login wrote the store"
        );
    }
}
