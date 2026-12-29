//! `ad4m unyt …`: join the HoloFuel network through the AD4M hosting index.
//!
//! The hosting index (coasys/adam-executor-index, <https://hosting.ad4m.dev>) holds the Unyt
//! partner API key. A host signs up there with email, verifies the email, and asks the index
//! for a membrane proof for the executor's Unyt agent key. The executor checks the proof and
//! joins (`runtime.unytJoin`). Each proof request needs a fresh email check — the index
//! refuses a stale one `email_check_required` and reports it as `emailCheckRequired` on
//! `/hosts/me` — so a join that must request a provision mails a code (`resend-verification`)
//! and confirms the operator's entry (`verify-email`) inside itself; one reusing the saved
//! provision asks for none. An index that requires a proof of work refuses the
//! bare request `pow_required`: the join fetches its challenge, waits on the executor's solve
//! and resends with `{challenge, nonces}` (`unyt_pow.rs`). The executor never talks to the
//! joining service itself.
//!
//! Ported from the launcher's `ui/src/components/Hosting.tsx` and `Wallet.tsx`.

use ad4m_client::ws_rpc::WsRpcClient;
use ad4m_client::Ad4mClient;
use anyhow::{anyhow, bail, Context, Result};
use clap::Subcommand;
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};
use std::future::Future;
use std::path::{Path, PathBuf};

/// The hosting index of the universe this CLI runs in: the `hostingIndex` of the compiled-in seed
/// of the selected universe (the build's own unless one was selected). `--index` overrides it.
pub fn default_index() -> String {
    index_of_seed(rust_executor::runtime_service::embedded_seed(
        rust_executor::runtime_service::selected_universe(),
    ))
    .expect("the compiled-in seed names its hosting index")
}

/// The hosting index of the universe the connected executor runs in (`runtime.info`'s
/// `universe.hostingIndex`), else [`default_index`] (an executor that will not say).
pub async fn executor_index(client: &ad4m_client::Ad4mClient) -> String {
    let info = client.runtime.info().await.ok();
    index_of_universe_info(info.as_ref().map(|i| &i.universe)).unwrap_or_else(default_index)
}

/// `hostingIndex` of a `runtime.info` universe descriptor, without a trailing slash.
fn index_of_universe_info(
    universe: Option<&ad4m_client::types::UniverseDescriptor>,
) -> Option<String> {
    let index = universe?.hosting_index.trim_end_matches('/');
    (!index.is_empty()).then(|| index.to_string())
}

/// A seed's `hostingIndex`, without a trailing slash; `None` when the seed does not parse or
/// names none.
fn index_of_seed(seed: &str) -> Option<String> {
    let seed = serde_json::from_str::<rust_executor::runtime_service::BootstrapSeed>(seed).ok()?;
    let index = seed.hosting_index.trim_end_matches('/').to_string();
    (!index.is_empty()).then_some(index)
}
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
        #[arg(long, default_value_t = default_index())]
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
        #[arg(long, default_value_t = default_index())]
        index: String,
    },
    /// Advanced/debug: fetch and save a provision, then print it. Normally use join.
    #[command(
        long_about = "Advanced/debug step: fetch a provision for this executor and save it locally before printing it. Reuses the saved provision for the same host, index and agent key — a reuse runs no fresh email check. Normally use join, which also installs it. An index that requires a proof of work for this key gets the executor's solve of its challenge (that needs the local admin credential) and the proof goes with the request."
    )]
    RequestProof {
        /// Also write the provision to this file.
        #[arg(long)]
        out: Option<PathBuf>,
    },
    /// Request a proof (or read one with --provision-file) and join HoloFuel with it.
    #[command(
        long_about = "Join in one step after host-signup (or login) and verify-email. Checks email verification — when the index requires a fresh email check and the join must request a provision it mails a code and asks for it (off a terminal it says to run verify-email --code, then join again), obtains and saves a provision for this executor, then starts installation. An index that requires a proof of work gets the executor's solve of its challenge (progress is shown; interrupting leaves the run going — `unyt pow-status` shows it, `unyt pow-cancel` stops it, and a fresh join uses the solved proof) and the proof goes with the proof request. Retries reuse the saved proof rather than registering the key again — and ask for no fresh check. --provision-file bypasses the index flow; --replace destroys the previous cell source chain."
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
    /// Delete the host account and wallet source chain, clear proofs and renew only the Unyt key.
    Reset {
        /// Confirm the destructive wallet reset without an interactive prompt.
        #[arg(long)]
        yes: bool,
    },
    /// The executor's Unyt agent key (created on first call).
    AgentKey,
    /// Proposals other agents made to this executor's Unyt cell that wait for a commitment.
    Proposals,
    /// Commit to an incoming proposal (the payer's step of a payment). Moves funds: it needs
    /// the admin credential and a local executor.
    Commit {
        /// The proposal's action hash, as `proposals` lists it.
        proposal: String,
    },
    /// Private test networks: create the joining signer key file if it is missing and print
    /// the signer's agent key (`AD4M_UNYT_TRUSTED_SIGNERS` takes it). Needs no executor.
    TestnetSigner {
        /// File holding the signer's ed25519 secret (64 hex characters, mode 0600).
        #[arg(long)]
        key_file: PathBuf,
    },
    /// Private test networks: sign a provision for one executor's Unyt agent key, write it to
    /// --out and print `{signer, dnaHash}`. Join with `unyt join --provision-file`. Needs no
    /// executor.
    TestnetProvision {
        #[arg(long)]
        key_file: PathBuf,
        /// The network seed: a new seed is a new network.
        #[arg(long)]
        seed: String,
        /// The progenitor's Unyt agent key (`uhCAk...`).
        #[arg(long)]
        progenitor: String,
        /// The Unyt agent key of the executor that joins (`ad4m unyt agent-key`).
        #[arg(long)]
        agent_key: String,
        #[arg(long)]
        out: PathBuf,
    },
    /// Solve the index's proof of work for this executor's Unyt agent key. Fetches the
    /// challenge the index asks for (needs a hosting session), or takes one with
    /// --challenge/--challenge-file, and starts it on the executor. Needs the admin
    /// credential and a local executor.
    #[command(
        long_about = "Solve the index's proof of work for this executor's Unyt agent key. Without --challenge/--challenge-file it asks the index's pow-challenge endpoint for the challenge of the stored key (a host that needs none stops there); the solve runs on the executor's own worker threads. --wait keeps polling until the run leaves `running` and prints the final status; a solved one carries `proof`, the `pow` body of request-membrane-proof."
    )]
    PowStart {
        /// A challenge JSON as the index's pow-challenge endpoint answers it.
        #[arg(long, conflicts_with = "challenge_file")]
        challenge: Option<String>,
        /// Read the challenge JSON from this file.
        #[arg(long)]
        challenge_file: Option<PathBuf>,
        /// Poll until the run leaves `running`, then print the final status.
        #[arg(long)]
        wait: bool,
    },
    /// The executor's proof-of-work run for the stored Unyt key (or --agent-key's):
    /// solutions found, tries, elapsed, and the proof once solved.
    PowStatus {
        /// The run of this agent key instead of the executor's stored Unyt key.
        #[arg(long)]
        agent_key: Option<String>,
        /// Keep polling until the run leaves `running`.
        #[arg(long)]
        watch: bool,
    },
    /// Stop the executor's running proof of work for the stored Unyt key (or
    /// --agent-key's). Needs the admin credential and a local executor.
    PowCancel {
        /// The run of this agent key instead of the executor's stored Unyt key.
        #[arg(long)]
        agent_key: Option<String>,
    },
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
                | Self::PowStart {
                    challenge: None,
                    challenge_file: None,
                    ..
                }
        ) {
            load_session(&session_path())?;
        }
        Ok(())
    }

    pub fn check_auth(&self, admin: Option<&str>, tokenless: bool) -> Result<()> {
        if self.index_only() || admin.is_some_and(|s| !s.is_empty()) {
            return Ok(());
        }
        if matches!(self, Self::Join { .. } | Self::Reset { .. }) {
            bail!("unyt join/reset needs the local admin credential: use --admin-credential <credential>; an app capability cannot join the wallet");
        }
        if matches!(self, Self::Commit { .. }) {
            bail!("unyt commit moves funds: it needs the local admin credential (--admin-credential <credential>)");
        }
        if matches!(self, Self::PowStart { .. } | Self::PowCancel { .. }) {
            bail!("unyt pow-start/pow-cancel spends or stops the executor machine's work: it needs the local admin credential (--admin-credential <credential>)");
        }
        if !tokenless {
            bail!("Unyt wallet commands are operator-only: use --admin-credential <credential>, or explicitly --no-capability for reads on a tokenless loopback executor; app capabilities do not grant wallet access");
        }
        Ok(())
    }

    /// Index-flow joins call the local-only `runtime.unytJoin` after requesting a proof,
    /// `commit` calls the local-only `runtime.unytCommit`, and the pow commands call the
    /// local-only `runtime.unytPowStart`/`unytPowCancel`.
    pub fn needs_local_executor(&self) -> bool {
        matches!(
            self,
            Self::Join {
                provision_file: None,
                ..
            } | Self::Commit { .. }
                | Self::Reset { .. }
                | Self::PowStart { .. }
                | Self::PowCancel { .. }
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
                | UnytFunctions::TestnetSigner { .. }
                | UnytFunctions::TestnetProvision { .. }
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

/// The session file the Unyt commands use. `SESSION_ENV` is read only here;
/// everything that decides or acts on the session takes the resolved path as
/// an argument.
pub fn session_path() -> PathBuf {
    session_path_for(std::env::var(SESSION_ENV).ok().map(PathBuf::from))
}

/// The resolution with `AD4M_HOSTING_SESSION` already read: an override wins,
/// else `<config dir>/ad4m/hosting-session.json`.
fn session_path_for(override_path: Option<PathBuf>) -> PathBuf {
    if let Some(p) = override_path {
        return p;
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
pub(crate) fn remove_session_if_unchanged(path: &Path, deleted: &HostSession) -> SessionRemoval {
    match load_session(path) {
        Ok(current) if &current == deleted => match std::fs::remove_file(path) {
            Ok(()) => SessionRemoval::Removed,
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => SessionRemoval::Removed,
            Err(e) => SessionRemoval::Failed(format!("{}: {e}", path.display())),
        },
        Ok(_) => SessionRemoval::Replaced,
        Err(e) => {
            if matches!(std::fs::symlink_metadata(path), Err(m) if m.kind() == std::io::ErrorKind::NotFound)
            {
                SessionRemoval::Removed
            } else {
                SessionRemoval::Failed(format!("{e:#}"))
            }
        }
    }
}

/// What [`remove_session_if_unchanged`] did with the local session file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum SessionRemoval {
    /// The deleted host's session is gone (or was already gone).
    Removed,
    /// Another account's session was saved meanwhile; it was kept.
    Replaced,
    /// The session could not be read or removed; it may still be on disk.
    Failed(String),
}

impl SessionRemoval {
    /// A user-facing sentence for the delete-host notice.
    pub(crate) fn notice(&self, host_id: &str) -> String {
        match self {
            SessionRemoval::Removed => format!("Deleted host {host_id} and the local session."),
            SessionRemoval::Replaced => format!(
                "Deleted host {host_id}; the local session now belongs to another login and was kept."
            ),
            SessionRemoval::Failed(e) => format!(
                "Deleted host {host_id}, but the local session could not be removed ({e}); remove it by hand."
            ),
        }
    }
}

/// A proof the index issued but that could not be cached. The provision is the
/// only copy; the caller must hand it to the user (print or private export)
/// so they can run `join --provision-file` instead of requesting another proof.
#[derive(Debug)]
pub struct ProvisionNotSaved {
    pub path: PathBuf,
    pub provision: Value,
    pub cause: String,
}

impl std::fmt::Display for ProvisionNotSaved {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "could not save the fetched provision at {} ({})",
            self.path.display(),
            self.cause
        )
    }
}

impl std::error::Error for ProvisionNotSaved {}

/// Writes a recovered provision to a new private (0600) file inside a private
/// (0700) directory `dir`, never replacing an existing file. Returns its path.
pub(crate) fn export_recovered_provision(dir: &Path, provision: &Value) -> Result<PathBuf> {
    std::fs::create_dir_all(dir)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(dir, std::fs::Permissions::from_mode(0o700))?;
    }
    let stamp = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0);
    for n in 0..100u32 {
        let path = dir.join(format!("recovered-provision-{stamp}-{n}.json"));
        if path.exists() {
            continue;
        }
        // NamedTempFile is 0600; persist_noclobber keeps the mode.
        export_no_clobber(&path, provision)?;
        return Ok(path);
    }
    bail!(
        "no free file name for the recovered provision in {}",
        dir.display()
    )
}

/// The file names of the provision caches beside `session_file`:
/// `<name>.proof-<key hash>.json`, as [`proof_path`] writes them — the hash is
/// 64 lowercase hex chars (SHA-256). The match is exact: a sibling like
/// `<name>.proof-backup.json` is no cache of this session and stays.
fn proof_file_name(name: &str) -> impl Fn(&std::ffi::OsStr) -> bool {
    let prefix = format!("{name}.proof-");
    move |file_name: &std::ffi::OsStr| {
        let file_name = file_name.to_string_lossy();
        let Some(hex) = file_name
            .strip_prefix(&prefix)
            .and_then(|rest| rest.strip_suffix(".json"))
        else {
            return false;
        };
        hex.len() == 64 && hex.bytes().all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f'))
    }
}

/// Whether the session file `session_file` — and so the provision caches
/// beside it — resolves inside `canonical_target`, the reset's canonical
/// target. The session resolves against the existing filesystem
/// (`init::canonical_through_existing`, the resolution the wipe applies to
/// its own target): a case-insensitive volume folds an equal spelling onto
/// the same path, and a missing tail lands inside its canonical existing
/// ancestor. `init --reset` refuses then: the cleanup after the wipe removes
/// what the session names, and the folder's `executor.lock` is the file the
/// reset holds.
pub(crate) fn session_in_reset_target(
    session_file: &Path,
    canonical_target: &Path,
) -> Result<bool> {
    let resolved = rust_executor::init::canonical_through_existing(session_file)
        .map_err(|e| anyhow!("AD4M_HOSTING_SESSION names {}: {e}", session_file.display()))?;
    Ok(resolved.starts_with(canonical_target))
}

/// The session path the cleanup after the wipe uses: `session_file` with its
/// parent resolved to canonical form before the wipe. The wipe may delete a
/// directory the spelling goes through — a symlinked `session-dir` inside the
/// data folder pointing outside — and the original spelling then resolves to
/// nothing, so the session and the provision caches it really names would
/// survive. The selected filename is kept, never resolved through, and a
/// parent that cannot be resolved keeps the given spelling.
///
/// A `session_file` that names no file is refused, never normalized: a
/// trailing separator (`file_name` folds it onto the directory's own name —
/// a file the operator never meant) or a final component that is `.` or
/// `..`, which `file_name` folds away entirely, or no final component at
/// all (the filesystem root).
pub(crate) fn session_path_before_wipe(session_file: &Path) -> Result<PathBuf> {
    // `file_name` and the components see past a trailing separator and fold
    // `.`/`..` into what came before, so the spelled final segment is
    // checked on the raw bytes before either of them.
    let bytes = session_file.as_os_str().as_encoded_bytes();
    let is_sep = |b: u8| b == b'/' || (cfg!(windows) && b == b'\\');
    if bytes.last().is_some_and(|&b| is_sep(b)) {
        bail!(
            "AD4M_HOSTING_SESSION names {}: it ends in a separator — point it \
             at the session file, not a directory",
            session_file.display()
        );
    }
    let tail = bytes
        .iter()
        .rposition(|&b| is_sep(b))
        .map_or(bytes, |i| &bytes[i + 1..]);
    if matches!(tail, b"." | b"..") || session_file.file_name().is_none() {
        bail!(
            "AD4M_HOSTING_SESSION names {}: its final component is not a file \
             name — point it at the session file",
            session_file.display()
        );
    }
    let name = session_file.file_name().expect("the check above passed");
    let parent = session_file
        .parent()
        .filter(|parent| !parent.as_os_str().is_empty())
        .unwrap_or_else(|| Path::new("."));
    Ok(rust_executor::init::canonical_through_existing(parent)
        .map(|parent| parent.join(name))
        .unwrap_or_else(|_| session_file.to_path_buf()))
}

/// Removes the saved session at `session_file` and every provision cache beside
/// it — never the folder or anything else it holds: `AD4M_HOSTING_SESSION` may
/// point into a directory of unrelated files, and a `--data-path` may make that
/// directory the executor's data folder. `init --reset` calls this once the
/// executor's agent is deleted: session and provisions name a key that is gone.
/// Missing files are fine.
///
/// `held` is the lock the reset holds on the wiped folder: whatever resolves
/// to its file — the session path under a spelling the volume folds onto it,
/// another hard link to it, a proof cache that is it — is skipped, never
/// unlinked. And a session file is never a data folder's `executor.lock`:
/// spelled or resolved to that name — another folder's lock, say — it is
/// refused outright.
pub fn remove_saved_session(
    session_file: &Path,
    held: &rust_executor::exit::DataFolderLock,
) -> Result<()> {
    if !held.holds_file(session_file) {
        let lock_name = std::ffi::OsStr::new(rust_executor::exit::DataFolderLock::FILE_NAME);
        let names_lock = session_file.file_name() == Some(lock_name)
            || session_file
                .canonicalize()
                .ok()
                .as_deref()
                .and_then(Path::file_name)
                == Some(lock_name);
        if names_lock {
            bail!(
                "refusing to remove the session file {}: it names a data \
                 folder's executor.lock, not a host session",
                session_file.display()
            );
        }
        if session_file.exists() {
            std::fs::remove_file(session_file).with_context(|| {
                format!(
                    "could not remove the session file {}",
                    session_file.display()
                )
            })?;
        }
    }
    let name = session_file
        .file_name()
        .unwrap_or_default()
        .to_string_lossy()
        .into_owned();
    if name.is_empty() {
        return Ok(());
    }
    let dir = session_file
        .parent()
        .filter(|p| !p.as_os_str().is_empty())
        .unwrap_or(Path::new("."));
    let is_proof = proof_file_name(&name);
    if dir.is_dir() {
        for entry in std::fs::read_dir(dir)? {
            let entry = entry?;
            if is_proof(&entry.file_name())
                && entry.file_type()?.is_file()
                && !held.holds_file(&entry.path())
            {
                std::fs::remove_file(entry.path()).with_context(|| {
                    format!(
                        "could not remove the provision cache {}",
                        entry.path().display()
                    )
                })?;
            }
        }
    }
    Ok(())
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

#[derive(Debug, Clone, Deserialize)]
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
    /// `Retry-After` seconds a refusal asked for (`pow_busy`).
    retry_after: Option<u64>,
    /// A 404 that is the router's missing-route answer, not a missing resource
    /// — the index simply has no such endpoint.
    missing_route: bool,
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
    let retry_after = res
        .headers()
        .get(reqwest::header::RETRY_AFTER)
        .and_then(|v| v.to_str().ok())
        .and_then(|s| s.trim().parse::<u64>().ok());
    let text = res
        .text()
        .await
        .with_context(|| format!("{what}: reading index response body"))?;
    index_error(status, &path, &text, what, retry_after)
}

fn index_error(
    status: reqwest::StatusCode,
    path: &str,
    text: &str,
    what: &str,
    retry_after: Option<u64>,
) -> Result<Value> {
    let body: Value = serde_json::from_str(text).unwrap_or(Value::Null);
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
    let missing_route = status.as_u16() == 404 && route_not_found;
    let missing_route_text = if missing_route {
        format!(" — the hosting index has no {path}: is it an older version?")
    } else {
        String::new()
    };
    let message = if let Some(msg) = body.get("error").and_then(Value::as_str) {
        format!("{what}: index answered {status_text}: {msg}{missing_route_text}")
    } else if !body.is_null() {
        format!(
            "{what}: index answered {status_text}: {}{missing_route_text}",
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
        retry_after,
        missing_route,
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

/// A dead or slow index must not hang a join or a TUI action.
pub(crate) const INDEX_CONNECT_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(15);
pub(crate) const INDEX_TOTAL_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(30);

impl IndexClient {
    pub fn new(base: &str) -> Result<Self> {
        Self::with_timeouts(base, INDEX_CONNECT_TIMEOUT, INDEX_TOTAL_TIMEOUT)
    }

    fn with_timeouts(
        base: &str,
        connect: std::time::Duration,
        total: std::time::Duration,
    ) -> Result<Self> {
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
                .connect_timeout(connect)
                .timeout(total)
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

    /// `POST /hosts/:id/request-membrane-proof {agent_key}` — `pow` adds the
    /// index's proof-of-work body `{challenge, nonces}`. Refuses an answer without the
    /// alliance role's proof (an index before the roles-shape fix answers `{membrane_proofs:{}}`).
    pub async fn request_proof(
        &self,
        s: &HostSession,
        agent_key: &str,
        pow: Option<&Value>,
    ) -> Result<Value> {
        let mut payload = json!({ "agent_key": agent_key });
        if let Some(pow) = pow {
            payload["pow"] = pow.clone();
        }
        let res = self
            .http
            .post(self.url(&format!("/hosts/{}/request-membrane-proof", s.host_id)))
            .bearer_auth(&s.auth_token)
            .json(&payload)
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

    /// `POST /hosts/:id/pow-challenge {agent_key}`: `Some` challenge when the index
    /// asks this key for a proof of work, `None` on `{required:false}` (the index
    /// requires none, the key already has a provision, or an earlier proof stands)
    /// and on a missing route (an index without the feature asks for none). A
    /// resource 404 like `Host not found` stays an error.
    /// The `required` flag itself is not part of the challenge `unytPowStart` takes.
    pub async fn pow_challenge(&self, s: &HostSession, agent_key: &str) -> Result<Option<Value>> {
        let res = self
            .http
            .post(self.url(&format!("/hosts/{}/pow-challenge", s.host_id)))
            .bearer_auth(&s.auth_token)
            .json(&json!({ "agent_key": agent_key }))
            .send()
            .await?;
        let mut body = match json_or_error(res, "pow-challenge").await {
            Ok(body) => body,
            // An index without the feature has no such route: that means
            // `required: false`, not a failure.
            Err(e)
                if e.downcast_ref::<IndexError>()
                    .is_some_and(|i| i.missing_route) =>
            {
                return Ok(None)
            }
            Err(e) => return Err(e),
        };
        if body.get("required").and_then(Value::as_bool) != Some(true) {
            return Ok(None);
        }
        if let Some(fields) = body.as_object_mut() {
            fields.remove("required");
        }
        Ok(Some(body))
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
        // A repeated delete of an already-removed host is idempotent. A generic 404
        // (no DELETE route on an older index) is not: the account is still there.
        if res.status().as_u16() == 404 {
            let status = res.status();
            let path = res.url().path().to_string();
            let text = res.text().await.unwrap_or_default();
            let body: Value = serde_json::from_str(&text).unwrap_or(Value::Null);
            let missing_host = body
                .get("error")
                .and_then(Value::as_str)
                .is_some_and(|e| e.trim().eq_ignore_ascii_case("host not found"));
            if missing_host {
                return Ok(());
            }
            return index_error(status, &path, &text, "delete host", None).map(|_| ());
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

/// The join's fresh email check: the `read_code` the CLI joins with. On a
/// terminal it asks for the code the index just mailed; off one it names the
/// commands that take it (the code is already sent, so they work next).
fn read_email_code() -> Result<String> {
    use std::io::IsTerminal;
    read_email_code_from(std::io::stdin().is_terminal())
}

fn read_email_code_from(tty: bool) -> Result<String> {
    if !tty {
        bail!("the index requires a fresh email check for this join: a code was sent to the host's email — confirm it with `ad4m unyt verify-email --code <code>` (another code: `ad4m unyt verify-email --resend`), then run `ad4m unyt join` again");
    }
    eprint!("Email check code: ");
    let mut line = String::new();
    std::io::stdin().read_line(&mut line)?;
    Ok(line.trim().to_string())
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

/// The target a proof is requested for: the host's index session and the
/// executor's Unyt agent key, the index's `/hosts/me` answer
/// (`emailCheckRequired` starts the fresh check) and the session file the
/// provision is cached beside.
struct ProofTarget<'a> {
    index: &'a IndexClient,
    session: &'a HostSession,
    session_file: &'a Path,
    key: &'a str,
    me: &'a Value,
}

async fn proof_for_key<P, PF, R, RF>(
    target: ProofTarget<'_>,
    pow: P,
    read_code: R,
    progress: &(dyn Fn(&str) + Send + Sync),
) -> Result<Value>
where
    P: FnMut(Value) -> PF,
    PF: Future<Output = Result<PowOutcome>>,
    R: FnMut() -> RF,
    RF: Future<Output = Result<String>>,
{
    let ProofTarget {
        index,
        session,
        session_file,
        key,
        me,
    } = target;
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
            progress(&format!("Reusing saved provision at {}.", path.display()));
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
    let mut read_code = read_code;
    // A provision that must be requested does the check the index calls due;
    // a cached one (returned above) asks for none.
    if me.get("emailCheckRequired").and_then(Value::as_bool) == Some(true) {
        fresh_email_check(index, session, &mut read_code, progress).await?;
    }
    progress("Requesting a provision from the hosting index for this agent key...");
    let mut pow = pow;
    let provision =
        request_provision(index, session, key, &mut pow, &mut read_code, progress).await?;
    let saved = SavedProof {
        index: session.index.clone(),
        host_id: session.host_id.clone(),
        agent_key: key.to_string(),
        provision: provision.clone(),
    };
    if let Err(e) = save_private_json(&path, &saved) {
        // Keep the only copy: the caller decides how to hand it to the user.
        return Err(ProvisionNotSaved {
            path,
            provision,
            cause: e.to_string(),
        }
        .into());
    }
    progress(&format!(
        "Saved provision at {} before installation.",
        path.display()
    ));
    Ok(provision)
}

/// Resends of the same proof on a `pow_busy` refusal, after the first.
const POW_BUSY_RESENDS: u32 = 4;
/// `Retry-After` seconds assumed when a `pow_busy` refusal lacks a readable
/// header; a header beyond `POW_BUSY_WAIT_MAX` is capped.
const POW_BUSY_WAIT: std::time::Duration = std::time::Duration::from_secs(5);
const POW_BUSY_WAIT_MAX: std::time::Duration = std::time::Duration::from_secs(60);

/// A pow refusal the flow cannot fix. The context names the code itself (the
/// top line of the error), so a refusal is identified wherever it is printed.
fn pow_refusal(e: anyhow::Error) -> anyhow::Error {
    match e.downcast_ref::<IndexError>().and_then(|i| i.code.as_deref()) {
        Some("pow_used") => e.context(
            "pow_used: the proof of work was already used — it stands for this key, so `ad4m unyt join` again asks for no new work",
        ),
        Some("pow_required") => e.context(
            "pow_required: the index demands a proof of work but issued no usable challenge for it",
        ),
        Some("pow_too_many_tries") => e.context(
            "pow_too_many_tries: this proof-of-work challenge is dead; `ad4m unyt join` again gets a fresh one",
        ),
        _ => e,
    }
}

/// `request-membrane-proof` with the proof of work the index may demand. A
/// `pow_required`, `pow_expired` or `pow_unknown_challenge` refusal fetches a
/// challenge and lets `pow` solve it — at most two challenges in all, so a
/// puzzle that keeps dying cannot loop. A solve that reports its challenge
/// expired sends the next request bare, so its refusal takes the next of the
/// two challenges. A `pow_busy` refusal sends the same
/// proof again after `Retry-After`, bounded. An `email_check_required` refusal
/// runs the fresh check (a code mailed and confirmed) and resends, bounded.
/// Every other refusal names its code.
async fn request_provision<P, PF, R, RF>(
    index: &IndexClient,
    session: &HostSession,
    key: &str,
    pow: &mut P,
    read_code: &mut R,
    progress: &(dyn Fn(&str) + Send + Sync),
) -> Result<Value>
where
    P: FnMut(Value) -> PF,
    PF: Future<Output = Result<PowOutcome>>,
    R: FnMut() -> RF,
    RF: Future<Output = Result<String>>,
{
    let mut proof: Option<Value> = None;
    // Challenges 1 and 2: the one `pow_required` buys plus the one refresh a
    // `pow_expired`/`pow_unknown_challenge` may take — never a silent loop.
    let mut challenges = 0;
    let mut busy_resends = 0;
    // A check confirmed before the join can go stale during a long solve: at
    // most two checks inside this one request.
    let mut email_checks = 0;
    loop {
        match index.request_proof(session, key, proof.as_ref()).await {
            Ok(provision) => return Ok(provision),
            Err(e) => {
                let refusal = e.downcast_ref::<IndexError>();
                match refusal.and_then(|i| i.code.as_deref()) {
                    Some("pow_busy") if busy_resends < POW_BUSY_RESENDS => {
                        busy_resends += 1;
                        let wait = refusal
                            .and_then(|i| i.retry_after)
                            .map(|s| std::time::Duration::from_secs(s).min(POW_BUSY_WAIT_MAX))
                            .unwrap_or(POW_BUSY_WAIT);
                        progress(&format!(
                            "The index is busy checking proofs of work; sending the same one again in {}s.",
                            wait.as_secs()
                        ));
                        tokio::time::sleep(wait).await;
                    }
                    Some("pow_required" | "pow_expired" | "pow_unknown_challenge")
                        if challenges < 2 =>
                    {
                        challenges += 1;
                        proof = match index.pow_challenge(session, key).await? {
                            Some(challenge) => {
                                let bound = challenge.get("agent_key").and_then(Value::as_str);
                                if bound != Some(key) {
                                    bail!(
                                        "the index's pow challenge is bound to agent key {}, not this executor's {key}",
                                        bound.unwrap_or("<none>")
                                    );
                                }
                                progress(
                                    "The index requires a proof of work for this agent key; the executor solves it now.",
                                );
                                match pow(challenge).await? {
                                    PowOutcome::Solved(proof) => Some(proof),
                                    // The deadline landed while the executor
                                    // hashed: nothing to send — the bare
                                    // request's refusal takes the next
                                    // challenge.
                                    PowOutcome::Expired => {
                                        progress(
                                            "The pow challenge expired before the executor finished solving it; the join asks the index for a fresh one.",
                                        );
                                        None
                                    }
                                }
                            }
                            // The index no longer asks for a proof: an earlier
                            // one already stands for this key — resend bare.
                            None => None,
                        };
                    }
                    Some("email_check_required") if email_checks < 2 => {
                        email_checks += 1;
                        fresh_email_check(index, session, read_code, progress).await?;
                    }
                    _ => return Err(pow_refusal(e)),
                }
            }
        }
    }
}

/// CLI recovery for [`ProvisionNotSaved`]: print the only copy to stdout.
fn print_unsaved_provision(e: anyhow::Error) -> anyhow::Error {
    match e.downcast::<ProvisionNotSaved>() {
        Ok(lost) => {
            if let Ok(text) = serde_json::to_string_pretty(&lost.provision) {
                println!("{text}");
            }
            anyhow!("{lost}; it was printed above. Save it to a private file and run `join --provision-file <file>` instead of requesting another proof")
        }
        Err(e) => e,
    }
}

fn eprint_progress(message: &str) {
    eprintln!("{message}");
}

/// Entries of one emailed code; the index forgives five before a resend.
const EMAIL_CHECK_TRIES: u32 = 3;

/// The fresh email check the index asks of a provision request: it mails a code,
/// `read_code` gets the operator's entry and verify-email confirms it — the
/// confirmation time is what the index then reports to the joining service.
/// A refused code is asked for again (bounded); a rate limit or outage is not.
async fn fresh_email_check<R, RF>(
    index: &IndexClient,
    session: &HostSession,
    read_code: &mut R,
    progress: &(dyn Fn(&str) + Send + Sync),
) -> Result<()>
where
    R: FnMut() -> RF,
    RF: Future<Output = Result<String>>,
{
    index.resend_verification(session).await?;
    progress(&format!(
        "The index requires a fresh email check: a code was sent to {}.",
        session.email
    ));
    for _ in 0..EMAIL_CHECK_TRIES {
        let code = read_code().await?;
        match index.verify_email(session, &code).await {
            Ok(()) => {
                progress("Email check confirmed.");
                return Ok(());
            }
            Err(e)
                if e.downcast_ref::<IndexError>()
                    .is_some_and(|i| i.status == 400) =>
            {
                progress(&format!("{e} Enter the code again."));
            }
            Err(e) => return Err(e),
        }
    }
    bail!("the email check code was refused {EMAIL_CHECK_TRIES} times; run the join again for a new code")
}

/// The join's email gate: an unverified host gets the verify commands, a
/// verified one goes on. The returned `me` lets `proof_for_key` run the fresh
/// check the index calls due (`emailCheckRequired`) only when it must request
/// a provision — a cached one needs none. An index without the flag asks only
/// for verified — the request's `email_check_required` refusal still runs it.
async fn require_verified_email(
    index: &IndexClient,
    session: &HostSession,
    progress: &(dyn Fn(&str) + Send + Sync),
) -> Result<Value> {
    progress("Checking host email verification...");
    let me = index.me(session).await?;
    if me.get("emailVerified").and_then(Value::as_bool) != Some(true) {
        bail!("host email is not verified; run `ad4m unyt verify-email --code <code>` (or `ad4m unyt verify-email --resend`), then `ad4m --admin-credential <credential> unyt join`");
    }
    Ok(me)
}

/// Save the proof before handing it to the executor; installation failure keeps it for retry.
/// `pow` solves a challenge the index demands a proof of work for; `read_code`
/// asks the operator for the code of the fresh email check the index may
/// require (the CLI reads stdin, the TUI names its verify keys); `progress`
/// receives each step as a line (the CLI prints to stderr, the TUI shows it in
/// its status line). A proof that cannot be cached fails with a
/// [`ProvisionNotSaved`] carrying the provision.
pub async fn join_with<A, AF, J, JF, P, PF, R, RF>(
    session_file: &Path,
    agent_key: A,
    join: J,
    pow: P,
    read_code: R,
    progress: &(dyn Fn(&str) + Send + Sync),
) -> Result<Value>
where
    A: FnOnce() -> AF,
    AF: Future<Output = Result<String>>,
    J: FnOnce(Value) -> JF,
    JF: Future<Output = Result<Value>>,
    P: FnMut(Value) -> PF,
    PF: Future<Output = Result<PowOutcome>>,
    R: FnMut() -> RF,
    RF: Future<Output = Result<String>>,
{
    let session = load_session(session_file)?;
    let index = IndexClient::new(&session.index)?;
    let me = require_verified_email(&index, &session, progress).await?;
    progress("Reading the executor Unyt agent key...");
    let key = agent_key().await?;
    let provision = proof_for_key(
        ProofTarget {
            index: &index,
            session: &session,
            session_file,
            key: &key,
            me: &me,
        },
        pow,
        read_code,
        progress,
    )
    .await?;
    progress("Submitting the provision to the executor for verification and installation...");
    join(provision).await
}

/// Reset only the selected host session and its exact provision-cache names.
/// No data-folder traversal: agent keys, perspectives and the executor DB are not files here.
fn remove_reset_caches(path: &Path) -> Result<()> {
    let name = path
        .file_name()
        .context("session path must name a file")?
        .to_string_lossy();
    let dir = path
        .parent()
        .filter(|p| !p.as_os_str().is_empty())
        .unwrap_or(Path::new("."));
    if dir.is_dir() {
        let is_proof = proof_file_name(&name);
        for entry in std::fs::read_dir(dir)? {
            let entry = entry?;
            if is_proof(&entry.file_name()) && entry.file_type()?.is_file() {
                std::fs::remove_file(entry.path())?;
            }
        }
    }
    Ok(())
}

/// `runtime.unytReset` is the one RPC that decides: it is admitted only for the admin
/// credential on a local connection, and it generates the new Unyt key and removes the
/// wallet cell. The host account and the local session are deleted only after it
/// succeeded — a refused or failed reset leaves both in place. A failed remote delete
/// keeps the session, so the still-existing account stays reachable and reset retries.
async fn reset_with<R, F>(path: &Path, reset: R) -> Result<String>
where
    R: FnOnce() -> F,
    F: Future<Output = Result<String>>,
{
    let key = reset().await.with_context(|| {
        "the host account and the local session were not deleted because the executor reset failed"
    })?;
    match std::fs::read(path) {
        Ok(bytes) => {
            let session: HostSession = serde_json::from_slice(&bytes)?;
            IndexClient::new(&session.index)?
                .delete_host(&session)
                .await?;
            // Failed removal is not success: the file still names the deleted host.
            if let SessionRemoval::Failed(detail) = remove_session_if_unchanged(path, &session) {
                bail!(
                    "could not remove the host session at {}; it still names the deleted host ({detail})",
                    path.display()
                );
            }
        }
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
        Err(e) => return Err(e.into()),
    }
    remove_reset_caches(path)?;
    Ok(key)
}

/// The balance line shown before the reset warning: what the wallet holds, or
/// why it cannot be read — the reset does not fail on it.
async fn wallet_balance_notice(balance: impl Future<Output = Result<Value>>) -> String {
    match balance.await {
        Ok(ledger) => format!("Wallet balance: {ledger}"),
        Err(e) => {
            format!(
                "Could not read the wallet balance ({e:#}); the reset deletes the wallet anyway."
            )
        }
    }
}

fn confirm_reset(yes: bool) -> Result<()> {
    use std::io::IsTerminal;
    confirm_reset_with(yes, std::io::stdin().is_terminal(), |answer| {
        Ok(std::io::stdin().read_line(answer).map(|_| ())?)
    })
}

/// The body of [`confirm_reset`] with the terminal check and the answer read
/// injected (tests).
fn confirm_reset_with(
    yes: bool,
    terminal: bool,
    read: impl FnOnce(&mut String) -> Result<()>,
) -> Result<()> {
    use std::io::Write;
    eprintln!("This deletes your hosting account and Unyt wallet source chain. Wallet history and access to its funds are lost. AD4M identity and perspectives are kept.");
    if yes {
        return Ok(());
    }
    if !terminal {
        bail!("reset not confirmed; pass --yes to delete the Unyt wallet");
    }
    eprint!("Reset Unyt? [y/N] ");
    std::io::stderr().flush()?;
    let mut answer = String::new();
    read(&mut answer)?;
    if !matches!(answer.trim().to_ascii_lowercase().as_str(), "y" | "yes") {
        bail!("reset cancelled");
    }
    Ok(())
}

/// The params `unytPowStatus`/`unytPowCancel` share: `agentKey` when given, else
/// the executor resolves its stored Unyt key.
fn pow_key_params(agent_key: Option<&str>) -> Value {
    agent_key.map_or_else(|| json!({}), |key| json!({ "agentKey": key }))
}

/// `runtime.unytPowStatus` for `agent_key` (absent: the executor's stored Unyt key).
async fn pow_status_call(client: &Ad4mClient, agent_key: Option<&str>) -> Result<Value> {
    client
        .ws()
        .call_value("runtime.unytPowStatus", pow_key_params(agent_key))
        .await
}

/// Poll the run until it leaves `running`, printing a progress line per poll on
/// stderr; the last status (a solved one carries `proof`). `want` pins the run
/// by its challenge; `None` adopts the run the first poll sees.
async fn watch_pow(
    client: &Ad4mClient,
    agent_key: Option<&str>,
    want: Option<&str>,
) -> Result<Value> {
    watch_pow_with(|| pow_status_call(client, agent_key), want).await
}

/// [`watch_pow`] with the status call injected (tests).
async fn watch_pow_with<S, SF>(get_status: S, want: Option<&str>) -> Result<Value>
where
    S: Fn() -> SF,
    SF: Future<Output = Result<Value>>,
{
    let mut want = want.map(str::to_string);
    loop {
        let status = get_status().await?;
        if let Some(challenge) = status.get("challenge").and_then(Value::as_str) {
            match &want {
                None => want = Some(challenge.to_string()),
                Some(w) if w != challenge => {
                    bail!(
                        "the executor's pow run was replaced by another challenge's while it was watched (`ad4m unyt pow-status` shows the run that is there now)"
                    )
                }
                _ => {}
            }
        }
        if status.get("state").and_then(Value::as_str) != Some("running") {
            return Ok(status);
        }
        eprintln!(
            "solving: {}/{} nonces, {} tries, {:.1}s",
            status["solutionsFound"],
            status["solutionsTotal"],
            status["tries"],
            status["elapsedMs"].as_f64().unwrap_or(0.0) / 1000.0
        );
        tokio::time::sleep(std::time::Duration::from_secs(2)).await;
    }
}

/// `runtime.unytPowStatus` for the executor's stored Unyt key (`null` when no run).
async fn executor_pow_status(ws: &WsRpcClient) -> Result<Value> {
    ws.call_value("runtime.unytPowStatus", json!({}))
        .await
        .context("the executor's proof-of-work status could not be read")
}

/// `runtime.unytPowStart` for `challenge`. A refusal says the solver runs on the
/// executor machine and needs the admin credential.
async fn executor_pow_start(ws: &WsRpcClient, challenge: Value) -> Result<Value> {
    ws.call_value("runtime.unytPowStart", json!({ "challenge": challenge }))
        .await
        .map_err(|e| {
            match e.downcast_ref::<ad4m_client::ws_rpc::RpcCallError>() {
                Some(rpc) if rpc.code == 403 => e.context(
                    "the executor refused the proof-of-work solve: it runs on the executor machine and needs the admin credential (--admin-credential <credential>)",
                ),
                _ => e.context("the executor's proof-of-work solve could not be started"),
            }
        })
}

/// How a solve of the index's challenge ended: the run's proof, or a solve
/// that crossed the challenge's deadline — the run's status went `expired`, or
/// `unytPowStart` refused the challenge `pow_expired` because its deadline had
/// already passed. The expiry is typed, not an error, so the join's
/// challenge-fetch can take a fresh one instead of dying on it.
#[derive(Debug, PartialEq)]
pub(crate) enum PowOutcome {
    /// The `{challenge, nonces}` proof body for `request-membrane-proof`.
    Solved(Value),
    /// The deadline landed before a proof: mid-run, or before the run started.
    Expired,
}

/// The join's `pow`: run the executor's solve of `challenge` to its proof. A
/// run already going or solved for this same challenge is used as it stands; a
/// running one for another challenge is an error, not a second run.
pub(crate) async fn executor_pow_solve(
    ws: &WsRpcClient,
    challenge: &Value,
    progress: &(dyn Fn(&str) + Send + Sync),
) -> Result<PowOutcome> {
    executor_pow_solve_with(
        || executor_pow_status(ws),
        |c| executor_pow_start(ws, c),
        challenge,
        progress,
    )
    .await
}

/// [`executor_pow_solve`] with the two executor calls injected (tests).
async fn executor_pow_solve_with<St, StF, P, PF>(
    get_status: St,
    start: P,
    challenge: &Value,
    progress: &(dyn Fn(&str) + Send + Sync),
) -> Result<PowOutcome>
where
    St: Fn() -> StF,
    StF: Future<Output = Result<Value>>,
    P: FnOnce(Value) -> PF,
    PF: Future<Output = Result<Value>>,
{
    let want = challenge.get("challenge").and_then(Value::as_str);
    let run_for = |status: &Value| {
        status.get("challenge").and_then(Value::as_str) == want && status.get("challenge").is_some()
    };
    let mut status = get_status().await?;
    if status.get("state").and_then(Value::as_str) == Some("running") && !run_for(&status) {
        bail!(
            "the executor is already solving a different pow challenge (`ad4m unyt pow-status` shows it, `ad4m unyt pow-cancel` stops it); run the join again once it ends"
        );
    }
    // Null, a terminal run (it is replaced by a start) and a run for another
    // challenge all take a start; only a running or solved run for this
    // challenge is reused.
    if !(run_for(&status)
        && matches!(
            status.get("state").and_then(Value::as_str),
            Some("running" | "solved")
        ))
    {
        progress("Starting the executor's proof-of-work solve on its worker threads...");
        status = match start(challenge.clone()).await {
            Ok(s) => s,
            Err(e) => {
                let rpc = e.downcast_ref::<ad4m_client::ws_rpc::RpcCallError>();
                // The challenge crossed its deadline between the index's issue
                // and this start: the executor refuses it `pow_expired`. The
                // same answer as a run that expired mid-solve — the bare
                // resend takes the next of the two challenges.
                if rpc.is_some_and(|r| {
                    r.code == 400
                        && r.data
                            .as_ref()
                            .and_then(|d| d.get("code"))
                            .and_then(Value::as_str)
                            == Some("pow_expired")
                }) {
                    return Ok(PowOutcome::Expired);
                }
                // A parallel start registered a run between the status read
                // and this one: adopt it when it is this challenge's.
                if rpc.is_some_and(|r| r.code == 409) {
                    let now = get_status().await?;
                    if run_for(&now) {
                        now
                    } else {
                        return Err(e);
                    }
                } else {
                    return Err(e);
                }
            }
        };
    }
    let mut announced = false;
    loop {
        let state = status.get("state").and_then(Value::as_str);
        match state {
            Some("solved") if run_for(&status) => {
                return status
                    .get("proof")
                    .filter(|p| !p.is_null())
                    .cloned()
                    .map(PowOutcome::Solved)
                    .ok_or_else(|| anyhow!("the executor's pow run solved without a proof"));
            }
            Some("running") if run_for(&status) => {
                if !announced {
                    progress(
                        "Solving the index's proof of work on the executor — it can take minutes. Interrupting leaves the run going there: `ad4m unyt pow-status` shows it, `ad4m unyt join` uses the solved proof, `ad4m unyt pow-cancel` stops it.",
                    );
                    announced = true;
                } else {
                    progress(&format!(
                        "solving the index's proof of work: {}/{} nonces, {} tries, {:.1}s",
                        status["solutionsFound"],
                        status["solutionsTotal"],
                        status["tries"],
                        status["elapsedMs"].as_f64().unwrap_or(0.0) / 1000.0
                    ));
                }
                tokio::time::sleep(std::time::Duration::from_secs(2)).await;
                status = get_status().await?;
            }
            Some("running") => {
                bail!("the executor's pow run changed to another challenge while this join waited")
            }
            Some("solved") => {
                bail!(
                    "the executor's pow run for this challenge was replaced by another challenge's"
                )
            }
            Some("cancelled") => bail!("the executor's proof-of-work run was cancelled"),
            // The deadline landed while the executor hashed: no proof left to
            // send, but a fresh challenge is a normal answer, not a dead join.
            // The status must be this challenge's — a run another command put
            // in its place can end expired too, and that is a replacement.
            Some("expired") if run_for(&status) => return Ok(PowOutcome::Expired),
            Some("expired") => bail!(
                "the executor's pow run for this challenge was replaced by another challenge's"
            ),
            Some("failed") => bail!(
                "the executor's proof-of-work run failed: {}",
                status
                    .get("error")
                    .and_then(Value::as_str)
                    .unwrap_or("unknown error")
            ),
            _ => bail!("unexpected proof-of-work status: {status}"),
        }
    }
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
            let removal = remove_session_if_unchanged(&path, &s);
            println!("{} (index {})", removal.notice(&s.host_id), s.index);
        }
        UnytFunctions::Reset { yes } => {
            // Show what the wallet holds before asking to delete it. The read is
            // best-effort: a wallet that cannot be read is still reset.
            if let Some(c) = client.as_ref() {
                eprintln!(
                    "{}",
                    wallet_balance_notice(
                        c.ws().call_value("runtime.unytWalletBalance", json!({}))
                    )
                    .await
                );
            }
            confirm_reset(yes)?;
            let c = need_client()?;
            let key = reset_with(&path, || async {
                c.ws().call::<String>("runtime.unytReset", json!({})).await
            })
            .await?;
            println!("Unyt reset. New Unyt agent key: {key}. AD4M identity and perspectives kept. Run host-signup, verify-email, then join (no --replace needed).");
        }
        UnytFunctions::AgentKey => {
            let key: String = need_client()?
                .ws()
                .call("runtime.unytAgentKey", json!({}))
                .await?;
            println!("{key}");
        }
        UnytFunctions::Proposals => {
            let proposals = need_client()?
                .ws()
                .call_value("runtime.unytIncomingProposals", json!({}))
                .await?;
            println!("{}", serde_json::to_string_pretty(&proposals)?);
        }
        UnytFunctions::Commit { proposal } => {
            let commitment: String = need_client()?
                .ws()
                .call("runtime.unytCommit", json!({ "proposal": proposal }))
                .await?;
            println!("{commitment}");
        }
        UnytFunctions::TestnetSigner { key_file } => {
            let (_, signer) = rust_executor::unyt_join::load_or_create_testnet_signer(&key_file)
                .map_err(|e| anyhow!("{e}"))?;
            println!("{signer}");
        }
        UnytFunctions::TestnetProvision {
            key_file,
            seed,
            progenitor,
            agent_key,
            out,
        } => {
            let (signing, signer) =
                rust_executor::unyt_join::load_or_create_testnet_signer(&key_file)
                    .map_err(|e| anyhow!("{e}"))?;
            let (dna_hash, provision) = rust_executor::unyt_join::testnet_provision(
                &signing,
                &seed,
                &progenitor,
                &agent_key,
            )
            .await
            .map_err(|e| anyhow!("{e}"))?;
            export_no_clobber(&out, &provision)?;
            println!("{}", json!({ "signer": signer, "dnaHash": dna_hash }));
        }
        UnytFunctions::RequestProof { out } => {
            let s = load_session(&path)?;
            let c = need_client()?;
            let key: String = c.ws().call("runtime.unytAgentKey", json!({})).await?;
            let index = IndexClient::new(&s.index)?;
            let me = require_verified_email(&index, &s, &eprint_progress).await?;
            let ws = c.ws().clone();
            let provision = proof_for_key(
                ProofTarget {
                    index: &index,
                    session: &s,
                    session_file: &path,
                    key: &key,
                    me: &me,
                },
                move |challenge: Value| {
                    let ws = ws.clone();
                    async move { executor_pow_solve(&ws, &challenge, &eprint_progress).await }
                },
                || std::future::ready(read_email_code()),
                &eprint_progress,
            )
            .await
            .map_err(print_unsaved_provision)?;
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
            let ws = c.ws().clone();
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
                    move |challenge: Value| {
                        let ws = ws.clone();
                        async move { executor_pow_solve(&ws, &challenge, &eprint_progress).await }
                    },
                    || std::future::ready(read_email_code()),
                    &eprint_progress,
                )
                .await
                .map_err(print_unsaved_provision)?
            };
            println!("{}", serde_json::to_string_pretty(&result)?);
            println!("Installing in the background: run `ad4m --admin-credential <credential> unyt status`.");
        }
        UnytFunctions::Status => {
            match load_session(&path) {
                Ok(s) => match IndexClient::new(&s.index)?.me(&s).await {
                    Ok(me) => {
                        let due =
                            me.get("emailCheckRequired").and_then(Value::as_bool) == Some(true);
                        println!(
                            "host: {} on {} (email verified: {}{})",
                            s.host_id,
                            s.index,
                            me.get("emailVerified").unwrap_or(&Value::Null),
                            if due {
                                ", fresh email check due at join (a saved provision skips it)"
                            } else {
                                ""
                            }
                        )
                    }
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
        UnytFunctions::PowStart {
            challenge,
            challenge_file,
            wait,
        } => {
            let c = need_client()?;
            let challenge: Value = if let Some(text) = challenge {
                serde_json::from_str(&text).context("invalid --challenge JSON")?
            } else if let Some(file) = challenge_file {
                serde_json::from_slice(
                    &std::fs::read(&file)
                        .with_context(|| format!("cannot read {}", file.display()))?,
                )
                .context("invalid --challenge-file JSON")?
            } else {
                let s = load_session(&path)?;
                let key: String = c.ws().call("runtime.unytAgentKey", json!({})).await?;
                match IndexClient::new(&s.index)?.pow_challenge(&s, &key).await? {
                    Some(challenge) => challenge,
                    None => {
                        println!(
                            "The index requires no proof of work for this host and key; `ad4m unyt join` runs without one."
                        );
                        return Ok(());
                    }
                }
            };
            let status = c
                .ws()
                .call_value("runtime.unytPowStart", json!({ "challenge": challenge }))
                .await?;
            println!("{}", serde_json::to_string_pretty(&status)?);
            if wait {
                let status =
                    watch_pow(c, status["agentKey"].as_str(), status["challenge"].as_str()).await?;
                println!("{}", serde_json::to_string_pretty(&status)?);
            }
        }
        UnytFunctions::PowStatus { agent_key, watch } => {
            let c = need_client()?;
            let status = if watch {
                watch_pow(c, agent_key.as_deref(), None).await?
            } else {
                pow_status_call(c, agent_key.as_deref()).await?
            };
            println!("{}", serde_json::to_string_pretty(&status)?);
        }
        UnytFunctions::PowCancel { agent_key } => {
            let status = need_client()?
                .ws()
                .call_value(
                    "runtime.unytPowCancel",
                    pow_key_params(agent_key.as_deref()),
                )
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

    /// A `read_code` callback for joins that must not ask for one — calling it fails the join.
    fn code_must_not_run() -> impl FnMut() -> std::future::Ready<Result<String>> {
        || std::future::ready(Err(anyhow!("the code reader must not run")))
    }

    /// A `read_code` that hands out each canned answer, then fails — an
    /// exhausted queue proves the join stopped asking.
    fn canned_codes(
        codes: Vec<&'static str>,
    ) -> impl FnMut() -> std::future::Ready<Result<String>> {
        let codes = std::sync::Mutex::new(std::collections::VecDeque::from(codes));
        move || {
            let next = codes.lock().unwrap().pop_front().expect("a canned code");
            std::future::ready(Ok(next.to_string()))
        }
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

    #[tokio::test]
    async fn reset_deletes_host_and_exact_caches_but_keeps_ad4m_files() {
        for (status, body) in [(204, ""), (404, r#"{"error":"Host not found"}"#)] {
            let mut server = mockito::Server::new_async().await;
            let session = session(&server);
            let deleted = server
                .mock("DELETE", "/hosts/h1")
                .match_header("authorization", "Bearer tok")
                .with_status(status)
                .with_body(body)
                .create_async()
                .await;
            let dir = tempfile::tempdir().unwrap();
            let path = dir.path().join("hosting-session.json");
            save_session(&path, &session).unwrap();
            let proof = dir.path().join(format!(
                "hosting-session.json.proof-{}.json",
                "a".repeat(64)
            ));
            std::fs::write(&proof, "old proof").unwrap();
            let keep = [
                "agent.json",
                "ad4m.sqlite",
                "operator.json",
                "perspectives.json",
                "executor.lock",
                "hosting-session.json.proof-backup.json",
                "manual-provision.json",
            ];
            for name in keep {
                std::fs::write(dir.path().join(name), "keep").unwrap();
            }
            let result = reset_with(&path, || async { Ok("fresh-unyt-key".into()) })
                .await
                .unwrap();
            assert_eq!(result, "fresh-unyt-key");
            assert!(!path.exists());
            assert!(!proof.exists());
            for name in keep {
                assert_eq!(
                    std::fs::read_to_string(dir.path().join(name)).unwrap(),
                    "keep"
                );
            }
            deleted.assert_async().await;
        }
    }

    #[tokio::test]
    async fn reset_without_session_still_clears_proofs_and_renews_key() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        let proof = dir
            .path()
            .join(format!("session.json.proof-{}.json", "b".repeat(64)));
        std::fs::write(&proof, "stale").unwrap();
        assert_eq!(
            reset_with(&path, || async { Ok("new".into()) })
                .await
                .unwrap(),
            "new"
        );
        assert!(!proof.exists());
        // Retry after a disconnected/unavailable executor does not require the deleted login.
        assert!(
            reset_with(&path, || async { bail!("executor unavailable") })
                .await
                .is_err()
        );
    }

    /// The wallet is reset first: an index failure afterwards keeps the session, so the
    /// still-existing account stays reachable and a retry renews the key again.
    #[tokio::test]
    async fn reset_keeps_the_session_when_the_index_delete_fails() {
        let mut server = mockito::Server::new_async().await;
        let session = session(&server);
        let deleted = server
            .mock("DELETE", "/hosts/h1")
            .with_status(401)
            .with_body(r#"{"error":"expired token"}"#)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &session).unwrap();
        let reset_ran = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
        let flag = reset_ran.clone();
        let result = reset_with(&path, || async move {
            flag.store(true, std::sync::atomic::Ordering::SeqCst);
            Ok("fresh-unyt-key".into())
        })
        .await;
        assert!(result.is_err());
        assert!(reset_ran.load(std::sync::atomic::Ordering::SeqCst));
        assert_eq!(load_session(&path).unwrap(), session);
        deleted.assert_async().await;
    }

    /// A 404 that does not name a missing host is an older index (or a proxy), not a
    /// deleted account. The wallet was already reset; the session stays so the account
    /// remains reachable and the delete can be retried.
    #[tokio::test]
    async fn reset_stops_before_cleanup_on_a_generic_delete_404() {
        for body in ["", "<html>404 Not Found</html>", r#"{"error":"Not Found"}"#] {
            let mut server = mockito::Server::new_async().await;
            let session = session(&server);
            let deleted = server
                .mock("DELETE", "/hosts/h1")
                .with_status(404)
                .with_body(body)
                .expect(1)
                .create_async()
                .await;
            let dir = tempfile::tempdir().unwrap();
            let path = dir.path().join("session.json");
            save_session(&path, &session).unwrap();
            let err = reset_with(&path, || async { Ok("fresh-unyt-key".into()) })
                .await
                .unwrap_err();
            let msg = err.to_string();
            assert!(
                msg.contains("404") && msg.contains("older version"),
                "{body}: {msg}"
            );
            assert_eq!(load_session(&path).unwrap(), session);
            deleted.assert_async().await;
        }
    }

    /// The session file is readable and its directory is not writable: unlink fails, and
    /// reset must not report success.
    #[cfg(unix)]
    #[tokio::test]
    async fn reset_reports_a_session_file_that_cannot_be_removed() {
        use std::os::unix::fs::PermissionsExt;
        let mut server = mockito::Server::new_async().await;
        let session = session(&server);
        let deleted = server
            .mock("DELETE", "/hosts/h1")
            .match_header("authorization", "Bearer tok")
            .with_status(204)
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hosting-session.json");
        save_session(&path, &session).unwrap();
        let dir_path = dir.path().to_path_buf();
        std::fs::set_permissions(&dir_path, std::fs::Permissions::from_mode(0o555)).unwrap();
        struct Restore(std::path::PathBuf);
        impl Drop for Restore {
            fn drop(&mut self) {
                let _ = std::fs::set_permissions(&self.0, std::fs::Permissions::from_mode(0o755));
            }
        }
        let _restore = Restore(dir_path);
        let err = reset_with(&path, || async { Ok("fresh-unyt-key".into()) })
            .await
            .unwrap_err();
        let msg = err.to_string();
        assert!(
            msg.contains("could not remove the host session") && msg.contains("deleted host"),
            "{msg}"
        );
        assert_eq!(load_session(&path).unwrap(), session);
        deleted.assert_async().await;
    }

    /// The executor reset decides: when it is refused or fails, the host account and the
    /// session stay — the remote delete is never attempted.
    #[tokio::test]
    async fn reset_keeps_the_host_account_when_the_executor_reset_fails() {
        let mut server = mockito::Server::new_async().await;
        let session = session(&server);
        let deleted = server
            .mock("DELETE", "/hosts/h1")
            .expect(0)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("hosting-session.json");
        save_session(&path, &session).unwrap();
        let err = reset_with(&path, || async {
            bail!("RPC error 403: Admin credential required")
        })
        .await
        .unwrap_err();
        assert!(err.to_string().contains("not deleted"), "{err}");
        assert_eq!(load_session(&path).unwrap(), session);
        deleted.assert_async().await;
    }

    #[test]
    fn reset_requires_local_admin_and_explicit_confirmation() {
        let reset = UnytFunctions::Reset { yes: false };
        assert!(!reset.index_only());
        assert!(reset.needs_local_executor());
        assert!(reset.check_auth(None, true).is_err());
        assert!(reset.check_auth(None, false).is_err());
        assert!(reset.check_auth(Some("admin"), false).is_ok());
        confirm_reset(true).unwrap();
    }

    /// Without --yes on a non-terminal stdin there is no prompt to answer: refuse
    /// before the executor's reset runs.
    #[test]
    fn reset_refuses_without_yes_when_there_is_no_terminal() {
        let asked = std::cell::Cell::new(false);
        let err = confirm_reset_with(false, false, |_| {
            asked.set(true);
            Ok(())
        })
        .unwrap_err()
        .to_string();
        assert!(!asked.get(), "no read on a non-terminal stdin");
        assert!(err.contains("pass --yes"), "{err}");

        let yes = confirm_reset_with(false, true, |a| {
            *a = "y\n".into();
            Ok(())
        });
        assert!(yes.is_ok());
        let no = confirm_reset_with(false, true, |a| {
            *a = "\n".into();
            Ok(())
        })
        .unwrap_err()
        .to_string();
        assert!(no.contains("cancelled"), "{no}");
        confirm_reset_with(true, false, |_| panic!("no read with --yes")).unwrap();
    }

    /// The balance line shows the ledger as returned, and a failed read is a
    /// notice, not a refusal — the reset deletes the wallet anyway.
    #[tokio::test]
    async fn reset_balance_notice_shows_the_ledger_or_the_read_error() {
        assert_eq!(
            wallet_balance_notice(async { Ok(json!({ "balance": "10 HF" })) }).await,
            r#"Wallet balance: {"balance":"10 HF"}"#
        );
        let err = wallet_balance_notice(async { Err(anyhow!("no unyt cell")) }).await;
        assert!(
            err.contains("no unyt cell") && err.contains("deletes the wallet anyway"),
            "{err}"
        );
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
                index: default_index(),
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
            .request_proof(&s, "uhCAkMe", None)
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
            .request_proof(&s, "uhCAkMe", None)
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
            .request_proof(&s, "uhCAkMe", None)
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
            pow_must_not_run(),
            code_must_not_run(),
            &|_| {},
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
            pow_must_not_run(),
            code_must_not_run(),
            &|_| {},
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
            pow_must_not_run(),
            code_must_not_run(),
            &|_| {},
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

    // ── The fresh email check in the join ──────────────────────────────────

    #[tokio::test]
    async fn join_does_the_email_check_the_index_says_is_due() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true,"emailCheckRequired":true}"#)
            .create_async()
            .await;
        // The check inside the join: the index mails a code, the operator's
        // entry is confirmed — only then is the proof requested.
        let resend = server
            .mock("POST", "/hosts/resend-verification")
            .expect(1)
            .create_async()
            .await;
        let verify = server
            .mock("POST", "/hosts/verify-email")
            .match_body(mockito::Matcher::Json(json!({ "token": "654321" })))
            .expect(1)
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
        save_session(&path, &s).unwrap();
        let out = join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |p| async move {
                assert_eq!(p, provision());
                Ok(json!({"installed": true}))
            },
            pow_must_not_run(),
            canned_codes(vec!["654321"]),
            &|_| {},
        )
        .await
        .unwrap();
        assert_eq!(out, json!({"installed": true}));
        resend.assert_async().await;
        verify.assert_async().await;
        request.assert_async().await;
    }

    #[tokio::test]
    async fn a_stale_check_refusal_during_the_join_rechecks_and_resends() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true,"emailCheckRequired":false}"#)
            .create_async()
            .await;
        // `me` thought the check still fresh, but the proof request is refused
        // for a stale one (it went stale mid-join): recheck, then send again.
        // `refused` is created before `ok`: the second send falls through to `ok`.
        let refused = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .with_status(403)
            .with_body(
                r#"{"error":"A fresh email check is required","code":"email_check_required"}"#,
            )
            .expect(1)
            .create_async()
            .await;
        let resend = server
            .mock("POST", "/hosts/resend-verification")
            .expect(1)
            .create_async()
            .await;
        let verify = server
            .mock("POST", "/hosts/verify-email")
            .match_body(mockito::Matcher::Json(json!({ "token": "654321" })))
            .expect(1)
            .create_async()
            .await;
        let ok = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .with_body(provision().to_string())
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        let out = join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |_| async { Ok(json!({"installed": true})) },
            pow_must_not_run(),
            canned_codes(vec!["654321"]),
            &|_| {},
        )
        .await
        .unwrap();
        assert_eq!(out, json!({"installed": true}));
        refused.assert_async().await;
        resend.assert_async().await;
        verify.assert_async().await;
        ok.assert_async().await;
    }

    #[tokio::test]
    async fn a_refused_email_check_code_is_asked_for_again() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true,"emailCheckRequired":true}"#)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/resend-verification")
            .expect(1)
            .create_async()
            .await;
        let wrong = server
            .mock("POST", "/hosts/verify-email")
            .match_body(mockito::Matcher::Json(json!({ "token": "111111" })))
            .with_status(400)
            .with_body(r#"{"error":"Invalid verification token"}"#)
            .expect(1)
            .create_async()
            .await;
        let right = server
            .mock("POST", "/hosts/verify-email")
            .match_body(mockito::Matcher::Json(json!({ "token": "654321" })))
            .expect(1)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .with_body(provision().to_string())
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |_| async { Ok(json!({"installed": true})) },
            pow_must_not_run(),
            canned_codes(vec!["111111", "654321"]),
            &|_| {},
        )
        .await
        .unwrap();
        wrong.assert_async().await;
        right.assert_async().await;
    }

    #[tokio::test]
    async fn a_stay_refused_email_check_code_stops_the_join_before_the_request() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true,"emailCheckRequired":true}"#)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/resend-verification")
            .expect(1)
            .create_async()
            .await;
        let verify = server
            .mock("POST", "/hosts/verify-email")
            .with_status(400)
            .with_body(r#"{"error":"Invalid verification token"}"#)
            .expect(3)
            .create_async()
            .await;
        let request = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .expect(0)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        let err = join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |_| async { panic!("must not install") },
            pow_must_not_run(),
            canned_codes(vec!["111111", "222222", "333333"]),
            &|_| {},
        )
        .await
        .unwrap_err()
        .to_string();
        verify.assert_async().await;
        request.assert_async().await;
        assert!(err.contains("refused"), "{err}");
    }

    #[tokio::test]
    async fn an_email_check_without_a_code_reader_fails_after_sending_the_code() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true,"emailCheckRequired":true}"#)
            .create_async()
            .await;
        // The code is mailed before the reader runs: a headless caller goes to
        // `verify-email --code` with it, then joins again.
        let resend = server
            .mock("POST", "/hosts/resend-verification")
            .expect(1)
            .create_async()
            .await;
        let request = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .expect(0)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        let err = join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |_| async { panic!("must not install") },
            pow_must_not_run(),
            || std::future::ready(Err(anyhow!("no code reader on this run"))),
            &|_| {},
        )
        .await
        .unwrap_err()
        .to_string();
        resend.assert_async().await;
        request.assert_async().await;
        assert!(err.contains("no code reader"), "{err}");
    }

    #[test]
    fn a_join_off_a_terminal_names_the_verify_commands() {
        let err = read_email_code_from(false).unwrap_err().to_string();
        for needle in ["verify-email --code", "verify-email --resend", "unyt join"] {
            assert!(err.contains(needle), "{needle}\n{err}");
        }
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
            pow_must_not_run(),
            code_must_not_run(),
            &|_| {},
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
            pow_must_not_run(),
            code_must_not_run(),
            &|_| {},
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
    async fn a_retry_on_a_saved_provision_asks_for_no_fresh_email_check() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true,"emailCheckRequired":true}"#)
            .expect(2)
            .create_async()
            .await;
        // The first join requests a provision, so it runs the check the index
        // calls due; the retry reuses the saved provision and asks for none.
        let resend = server
            .mock("POST", "/hosts/resend-verification")
            .expect(1)
            .create_async()
            .await;
        let verify = server
            .mock("POST", "/hosts/verify-email")
            .match_body(mockito::Matcher::Json(json!({ "token": "654321" })))
            .expect(1)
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
        save_session(&path, &s).unwrap();
        let err = join_with(
            &path,
            || async { Ok("uhCAkMe".into()) },
            |_| async { bail!("executor unavailable") },
            pow_must_not_run(),
            canned_codes(vec!["654321"]),
            &|_| {},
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
            pow_must_not_run(),
            code_must_not_run(),
            &|_| {},
        )
        .await
        .unwrap();
        assert_eq!(out, json!({"installed":true}));
        resend.assert_async().await;
        verify.assert_async().await;
        request.assert_async().await;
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
            proof_for_key(
                ProofTarget {
                    index: &index,
                    session: &s,
                    session_file: &path,
                    key: "key-b",
                    me: &json!({}),
                },
                pow_must_not_run(),
                code_must_not_run(),
                &|_| {}
            )
            .await
            .unwrap(),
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
        let err = proof_for_key(
            ProofTarget {
                index: &index,
                session: &other,
                session_file: &path,
                key: "key-b",
                me: &json!({}),
            },
            pow_must_not_run(),
            code_must_not_run(),
            &|_| {},
        )
        .await
        .unwrap_err()
        .to_string();
        assert!(err.contains("another account"), "{err}");
        request.assert_async().await;
    }

    #[test]
    fn proof_cache_name_stays_short_for_real_identities() {
        let s = HostSession {
            index: default_index(),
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
        assert_eq!(
            remove_session_if_unchanged(&path, &a),
            SessionRemoval::Replaced
        );
        assert_eq!(load_session(&path).unwrap(), b);
        assert_eq!(
            remove_session_if_unchanged(&path, &b),
            SessionRemoval::Removed
        );
        assert!(!path.exists());
        // Already gone counts as removed, not as a failure.
        assert_eq!(
            remove_session_if_unchanged(&path, &b),
            SessionRemoval::Removed
        );
        // An unreadable session is reported, not silently claimed removed.
        std::fs::write(&path, "not json").unwrap();
        assert!(matches!(
            remove_session_if_unchanged(&path, &b),
            SessionRemoval::Failed(_)
        ));
        assert!(path.exists());
        assert!(SessionRemoval::Replaced.notice("a").contains("kept"));
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn join_reports_progress_and_hands_back_an_uncached_proof() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true}"#)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let cache_dir = dir.path().join("sessions");
        std::fs::create_dir(&cache_dir).unwrap();
        let locked = cache_dir.clone();
        server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .with_body_from_request(move |_| {
                // Storage breaks after the precheck, while the index issues the proof.
                use std::os::unix::fs::PermissionsExt;
                std::fs::set_permissions(&locked, std::fs::Permissions::from_mode(0o500)).unwrap();
                provision().to_string().into()
            })
            .create_async()
            .await;
        let path = cache_dir.join("session.json");
        save_session(&path, &session(&server)).unwrap();
        let lines = std::sync::Mutex::new(Vec::<String>::new());
        let err = join_with(
            &path,
            || async { Ok("uhCAkMe".into()) },
            |_| async { panic!("must not install an uncached proof") },
            pow_must_not_run(),
            code_must_not_run(),
            &|m| lines.lock().unwrap().push(m.to_string()),
        )
        .await
        .unwrap_err();
        {
            use std::os::unix::fs::PermissionsExt;
            std::fs::set_permissions(&cache_dir, std::fs::Permissions::from_mode(0o700)).unwrap();
        }
        let lost = err.downcast::<ProvisionNotSaved>().unwrap();
        assert_eq!(lost.provision, provision());
        let lines = lines.into_inner().unwrap();
        assert!(lines.iter().any(|l| l.contains("Checking host email")));
        assert!(lines.iter().any(|l| l.contains("Requesting a provision")));
        // The TUI exports it privately.
        let recovery = dir.path().join("recovery");
        let file = export_recovered_provision(&recovery, &lost.provision).unwrap();
        let back: Value = serde_json::from_slice(&std::fs::read(&file).unwrap()).unwrap();
        assert_eq!(back, provision());
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mode = |p: &Path| std::fs::metadata(p).unwrap().permissions().mode() & 0o777;
            assert_eq!(mode(&file), 0o600);
            assert_eq!(mode(&recovery), 0o700);
        }
        let second = export_recovered_provision(&recovery, &lost.provision).unwrap();
        assert_ne!(file, second);
    }

    #[tokio::test]
    async fn index_deadline_covers_stalled_response_body_reads() {
        use std::time::Duration;
        let mut server = mockito::Server::new_async().await;
        server
            .mock("GET", "/hosts/me")
            .with_chunked_body(|writer| {
                writer.write_all(b"{")?;
                writer.flush()?;
                std::thread::sleep(Duration::from_millis(300));
                writer.write_all(b"}")
            })
            .create_async()
            .await;
        let index = IndexClient::with_timeouts(
            &server.url(),
            Duration::from_millis(100),
            Duration::from_millis(100),
        )
        .unwrap();
        let error = tokio::time::timeout(Duration::from_secs(2), index.me(&session(&server)))
            .await
            .expect("request deadline must release the caller")
            .unwrap_err();
        assert!(
            error.chain().any(|cause| cause
                .downcast_ref::<reqwest::Error>()
                .is_some_and(|e| e.is_timeout())),
            "{error:#}"
        );
    }

    #[test]
    fn index_requests_have_connect_and_total_timeouts() {
        assert_eq!(INDEX_CONNECT_TIMEOUT, std::time::Duration::from_secs(15));
        assert_eq!(INDEX_TOTAL_TIMEOUT, std::time::Duration::from_secs(30));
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

    #[test]
    fn commit_needs_the_admin_credential_and_a_local_executor() {
        let commit = UnytFunctions::Commit {
            proposal: "uhCkk".into(),
        };
        assert!(commit.needs_local_executor());
        assert!(!commit.index_only());
        // Not even a tokenless loopback executor lets it through: it moves funds.
        let err = commit.check_auth(None, true).unwrap_err().to_string();
        assert!(err.contains("moves funds"), "{err}");
        assert!(commit.check_auth(Some(""), true).is_err());
        assert!(commit.check_auth(Some("credential"), false).is_ok());
    }

    #[test]
    fn proposals_is_a_read_that_a_tokenless_loopback_executor_allows() {
        assert!(!UnytFunctions::Proposals.needs_local_executor());
        assert!(UnytFunctions::Proposals.check_auth(None, true).is_ok());
        assert!(UnytFunctions::Proposals.check_auth(None, false).is_err());
    }

    #[tokio::test]
    async fn the_testnet_commands_need_no_executor_and_sign_for_the_given_agent() {
        let dir = tempfile::tempdir().unwrap();
        let key_file = dir.path().join("signer.key");
        let signer = UnytFunctions::TestnetSigner {
            key_file: key_file.clone(),
        };
        assert!(signer.index_only());
        assert!(signer.check_auth(None, false).is_ok());
        run(None, signer).await.unwrap();
        assert!(key_file.exists());

        let agent = rust_executor::unyt_join::agent_from_core([11u8; 32]).to_string();
        let progenitor = rust_executor::unyt_join::agent_from_core([12u8; 32]).to_string();
        let out = dir.path().join("provision.json");
        let provision = UnytFunctions::TestnetProvision {
            key_file: key_file.clone(),
            seed: "seed-a".into(),
            progenitor: progenitor.clone(),
            agent_key: agent.clone(),
            out: out.clone(),
        };
        assert!(provision.index_only());
        run(None, provision).await.unwrap();
        let written: Value = serde_json::from_slice(&std::fs::read(&out).unwrap()).unwrap();
        let modifiers = &written["roles"]["alliance"]["dna_modifiers"];
        assert_eq!(modifiers["network_seed"], "seed-a");
        assert_eq!(modifiers["properties"]["progenitor_pubkey"], progenitor);
        assert!(written["roles"]["alliance"]["membrane_proof"].is_string());

        // The file is never overwritten.
        let again = UnytFunctions::TestnetProvision {
            key_file,
            seed: "seed-a".into(),
            progenitor,
            agent_key: agent,
            out,
        };
        assert!(run(None, again).await.is_err());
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

    /// `init --reset`'s cleanup: the session file the resolver names and its
    /// `*.proof-*.json` caches go; the folder, unrelated files and another
    /// session's caches stay — an `AD4M_HOSTING_SESSION` override may point into
    /// a directory of other files.
    #[test]
    fn remove_saved_session_drops_only_the_session_and_its_caches() {
        let held_dir = tempfile::tempdir().unwrap();
        let held = rust_executor::exit::DataFolderLock::take(held_dir.path()).unwrap();
        let dir = tempfile::tempdir().unwrap();
        let session = dir.path().join("my-session.json");
        save_session(
            &session,
            &HostSession {
                index: "https://i".into(),
                host_id: "h".into(),
                auth_token: "t".into(),
                email: "e".into(),
            },
        )
        .unwrap();
        let proof = proof_path(
            &session,
            &HostSession {
                index: "https://i".into(),
                host_id: "h".into(),
                auth_token: "t".into(),
                email: "e".into(),
            },
            "key",
        );
        std::fs::write(&proof, "{}").unwrap();
        std::fs::write(dir.path().join("unrelated.txt"), "keep me").unwrap();
        std::fs::write(dir.path().join("other.json.proof-x.json"), "{}").unwrap();
        std::fs::create_dir_all(dir.path().join("nested")).unwrap();

        remove_saved_session(&session, &held).unwrap();
        assert!(!session.exists());
        assert!(!proof.exists());
        assert!(dir.path().join("unrelated.txt").exists());
        assert!(dir.path().join("other.json.proof-x.json").exists());
        assert!(dir.path().join("nested").exists());
        // Missing everything is fine.
        remove_saved_session(&session, &held).unwrap();
        remove_saved_session(&dir.path().join("absent").join("s.json"), &held).unwrap();
        assert!(dir.path().exists(), "the folder itself is never removed");
    }

    /// Whatever resolves to the lock the reset holds is never unlinked: the
    /// session path naming `<data>/executor.lock` itself, or another name for
    /// the same file — a hard link (a case-folded spelling resolves the same
    /// way on a case-insensitive volume). A session file that is a *different*
    /// `executor.lock` — another data folder's, which has its own live holder
    /// — is refused by the name it has on disk.
    #[test]
    fn remove_saved_session_never_removes_the_held_lock() {
        let dir = tempfile::tempdir().unwrap();
        let held = rust_executor::exit::DataFolderLock::take(dir.path()).unwrap();
        let lock = dir.path().join("executor.lock");
        remove_saved_session(&lock, &held).unwrap();
        assert!(lock.exists(), "the held lock is kept");

        // A proof cache that is the held lock's file is skipped too.
        let session = dir.path().join("session.json");
        let cache = dir
            .path()
            .join(format!("session.json.proof-{}.json", "a".repeat(64)));
        std::fs::hard_link(&lock, &cache).unwrap();
        remove_saved_session(&session, &held).unwrap();
        assert!(
            cache.exists() && lock.exists(),
            "the lock's cache-name stays"
        );

        // Another name for the held file, outside the folder.
        let outside = tempfile::tempdir().unwrap();
        let alias = outside.path().join("other-session.json");
        std::fs::hard_link(&lock, &alias).unwrap();
        remove_saved_session(&alias, &held).unwrap();
        assert!(alias.exists() && lock.exists(), "the file is kept");

        // Another data folder's lock, not the held file: refused by name.
        let other_dir = tempfile::tempdir().unwrap();
        let other_lock = other_dir.path().join("executor.lock");
        std::fs::write(&other_lock, "").unwrap();
        let err = remove_saved_session(&other_lock, &held)
            .unwrap_err()
            .to_string();
        assert!(err.contains("executor.lock"), "{err}");
        assert!(other_lock.exists(), "another folder's lock is kept");
    }

    /// A FIFO in the cleanup's candidates — here the session path itself —
    /// cannot hold the cleanup: the held-lock check compares file identity
    /// from metadata and never opens the candidate, while opening a FIFO
    /// would wait for a writer that may never come. Completion is the
    /// assertion; the bound only keeps a regression from hanging the suite.
    #[cfg(unix)]
    #[test]
    fn remove_saved_session_does_not_block_on_a_fifo() {
        let held_dir = tempfile::tempdir().unwrap();
        let held = rust_executor::exit::DataFolderLock::take(held_dir.path()).unwrap();
        let dir = tempfile::tempdir().unwrap();
        let session = dir.path().join("session.json");
        assert!(std::process::Command::new("mkfifo")
            .arg(&session)
            .status()
            .unwrap()
            .success());
        let (done_tx, done_rx) = std::sync::mpsc::channel();
        std::thread::spawn({
            let session = session.clone();
            move || {
                let _ = done_tx.send(remove_saved_session(&session, &held));
            }
        });
        done_rx
            .recv_timeout(std::time::Duration::from_secs(15))
            .expect("the cleanup did not return")
            .expect("the cleanup failed");
        assert!(!session.exists(), "the FIFO the session named is removed");
    }

    /// The cache predicate matches the exact name `proof_path` writes —
    /// `<sel>.proof-<64 lowercase hex>.json`: another session's file that merely
    /// starts like a cache, `<sel>.proof-backup.json`, survives, as do names
    /// with a hash that is short or not lowercase.
    #[test]
    fn remove_saved_session_keeps_files_named_only_like_a_cache() {
        let dir = tempfile::tempdir().unwrap();
        let session = dir.path().join("sel");
        let s = HostSession {
            index: "https://i".into(),
            host_id: "h".into(),
            auth_token: "t".into(),
            email: "e".into(),
        };
        save_session(&session, &s).unwrap();
        let cache = proof_path(&session, &s, "key");
        std::fs::write(&cache, "{}").unwrap();

        // Another session saved under a name the loose prefix match would take
        // for a cache of `sel`.
        let backup = dir.path().join("sel.proof-backup.json");
        save_session(
            &backup,
            &HostSession {
                host_id: "h2".into(),
                ..s.clone()
            },
        )
        .unwrap();
        let short = dir
            .path()
            .join(format!("sel.proof-{}.json", "a".repeat(63)));
        let upper = dir
            .path()
            .join(format!("sel.proof-{}.json", "A".repeat(64)));
        std::fs::write(&short, "{}").unwrap();
        std::fs::write(&upper, "{}").unwrap();

        let held_dir = tempfile::tempdir().unwrap();
        let held = rust_executor::exit::DataFolderLock::take(held_dir.path()).unwrap();
        remove_saved_session(&session, &held).unwrap();
        assert!(!session.exists());
        assert!(!cache.exists(), "the real cache goes");
        assert_eq!(
            load_session(&backup).unwrap().host_id,
            "h2",
            "the other session survives"
        );
        assert!(short.exists());
        assert!(upper.exists());
    }

    /// `session_path` is the one resolver — the only place
    /// `AD4M_HOSTING_SESSION` is read: an override wins, else the config dir's
    /// `ad4m/hosting-session.json`. `init --reset` cleans the session through
    /// it so an override path is removed too.
    #[test]
    fn the_session_path_honours_ad4m_hosting_session() {
        let dir = tempfile::tempdir().unwrap();
        let override_path = dir.path().join("custom/session.json");
        assert_eq!(
            session_path_for(Some(override_path.clone())),
            override_path,
            "an AD4M_HOSTING_SESSION-style override wins"
        );
        let default = session_path_for(None);
        assert_eq!(default.file_name().unwrap(), "hosting-session.json");
        assert_eq!(default.parent().unwrap().file_name().unwrap(), "ad4m");
    }

    /// Whether a session path resolves inside the reset's canonical target —
    /// the check `init --reset` refuses on, so the cleanup can never remove a
    /// file the reset keeps (the held `executor.lock` above all). Both sides
    /// resolve against the existing filesystem, so an equal spelling — a
    /// symlinked ancestor here; a case-folded name on a case-insensitive
    /// volume — lands inside too, and a missing tail resolves through its
    /// canonical ancestor.
    #[test]
    fn session_in_reset_target_resolves_through_the_filesystem() {
        let dir = tempfile::tempdir().unwrap();
        let target = dir.path().join("data");
        std::fs::create_dir(&target).unwrap();
        let canonical_target = target.canonicalize().unwrap();
        let inside = |p: &Path| session_in_reset_target(p, &canonical_target).unwrap();
        assert!(inside(&target.join("executor.lock")));
        assert!(inside(&target.join("session.json")));
        assert!(
            inside(&target.join("missing").join("deep").join("s.json")),
            "a missing tail inside resolves inside"
        );
        assert!(inside(&target), "the folder itself counts");
        assert!(
            !inside(&dir.path().join("s.json")),
            "a sibling stays outside"
        );
        #[cfg(unix)]
        {
            let alias = dir.path().join("alias");
            std::os::unix::fs::symlink(&target, &alias).unwrap();
            assert!(
                inside(&alias.join("executor.lock")),
                "a symlinked parent resolves inside"
            );
        }
        // A `..` in a missing tail cannot be resolved — the check errors, so
        // the reset is refused rather than guessed at.
        let err = session_in_reset_target(
            &target.join("missing").join("..").join("s"),
            &canonical_target,
        )
        .unwrap_err()
        .to_string();
        assert!(err.contains("AD4M_HOSTING_SESSION"), "{err}");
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
        // Nothing else (no temp file) remains.
        let mut names: Vec<_> = std::fs::read_dir(dir.path())
            .unwrap()
            .map(|entry| entry.unwrap().file_name().to_string_lossy().into_owned())
            .collect();
        names.sort();
        let mut expected: Vec<_> = (0..8).map(|i| format!("a.{i}")).collect();
        expected.sort();
        assert_eq!(names, expected);
    }

    #[test]
    fn the_default_index_is_the_selected_universes_seed_index() {
        let seed = rust_executor::runtime_service::embedded_seed(
            rust_executor::runtime_service::selected_universe(),
        );
        let named: Value = serde_json::from_str(seed).unwrap();
        assert_eq!(
            default_index(),
            named["hostingIndex"]
                .as_str()
                .unwrap()
                .trim_end_matches('/')
        );
    }

    #[test]
    fn every_universe_seed_names_a_hosting_index_of_its_own() {
        use ad4m_ldk::universe::Universe::*;
        let indexes: Vec<String> = [Development, Staging, Production]
            .into_iter()
            .map(|n| index_of_seed(rust_executor::runtime_service::embedded_seed(n)).unwrap())
            .collect();
        for index in &indexes {
            assert!(index.starts_with("https://"), "{index}");
        }
    }

    #[test]
    fn a_seed_without_a_hosting_index_names_none() {
        assert_eq!(index_of_seed("{}"), None);
        assert_eq!(index_of_seed("not json"), None);
    }

    #[test]
    fn a_connected_executor_names_the_index_of_its_universe() {
        let mut universe = ad4m_client::types::UniverseDescriptor {
            name: "development".to_string(),
            seed_hash: "sha256:test".to_string(),
            hosting_index: "https://hosting-dev.coasys.app/".to_string(),
            ..Default::default()
        };
        assert_eq!(
            index_of_universe_info(Some(&universe)).as_deref(),
            Some("https://hosting-dev.coasys.app")
        );
        assert_eq!(index_of_universe_info(None), None);
        universe.hosting_index.clear();
        assert_eq!(index_of_universe_info(Some(&universe)), None);
    }

    #[tokio::test]
    async fn pow_challenge_posts_the_agent_key_and_reads_required() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        let m = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkKEY" })))
            .with_status(200)
            .with_body(
                r#"{"required":true,"algorithm":"argon2id-v1","challenge":"ch","subject":"index-account:h1","agent_key":"uhCAkKEY","difficulty":6000,"solutions":8,"memory_kib":65536,"passes":1,"expires_at":"2999-01-01T00:00:00Z"}"#,
            )
            .create_async()
            .await;
        let challenge = IndexClient::new(&server.url())
            .unwrap()
            .pow_challenge(&s, "uhCAkKEY")
            .await
            .unwrap()
            .expect("required:true answers the challenge");
        m.assert_async().await;
        assert_eq!(challenge["challenge"], "ch");
        assert_eq!(challenge["memory_kib"], 65536);
        assert!(
            challenge.get("required").is_none(),
            "the required flag is not part of the challenge body"
        );
    }

    #[tokio::test]
    async fn pow_challenge_not_required_is_no_challenge() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        let m = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_status(200)
            .with_body(r#"{"required":false}"#)
            .create_async()
            .await;
        let challenge = IndexClient::new(&server.url())
            .unwrap()
            .pow_challenge(&s, "uhCAkKEY")
            .await
            .unwrap();
        m.assert_async().await;
        assert_eq!(challenge, None);
    }

    #[test]
    fn pow_start_and_cancel_need_the_local_admin_credential() {
        for command in [
            UnytFunctions::PowStart {
                challenge: None,
                challenge_file: None,
                wait: false,
            },
            UnytFunctions::PowCancel { agent_key: None },
        ] {
            assert!(command.check_auth(None, false).is_err());
            assert!(command.check_auth(None, true).is_err());
            assert!(command.check_auth(Some("admin"), false).is_ok());
            assert!(
                command.needs_local_executor(),
                "{command:?} calls a local-only method"
            );
            assert!(!command.index_only());
        }
    }

    #[test]
    fn pow_status_is_an_operator_read() {
        let status = UnytFunctions::PowStatus {
            agent_key: None,
            watch: false,
        };
        assert!(status.check_auth(None, false).is_err());
        assert!(status.check_auth(None, true).is_ok());
        assert!(status.check_auth(Some("admin"), false).is_ok());
        assert!(!status.needs_local_executor());
        assert!(!status.index_only());
    }

    #[test]
    fn pow_start_needs_a_session_only_when_it_fetches_the_challenge() {
        let _env = EnvGuard::new();
        std::env::set_var(SESSION_ENV, "/nonexistent-dir/no-session.json");
        let fetch = UnytFunctions::PowStart {
            challenge: None,
            challenge_file: None,
            wait: false,
        };
        assert!(fetch.preflight().is_err());
        for given in [
            UnytFunctions::PowStart {
                challenge: Some("{}".into()),
                challenge_file: None,
                wait: false,
            },
            UnytFunctions::PowStart {
                challenge: None,
                challenge_file: Some("challenge.json".into()),
                wait: false,
            },
        ] {
            given.preflight().unwrap();
        }
    }

    // ── The proof of work in the join ─────────────────────────────────────

    /// A `pow` callback for joins that must not solve — calling it fails the join.
    fn pow_must_not_run() -> impl FnMut(Value) -> std::future::Ready<Result<PowOutcome>> {
        |_| std::future::ready(Err(anyhow!("the pow solver must not run")))
    }

    /// A `pow` callback that records each challenge it gets and solves it to
    /// `{challenge: <id>, nonces: [7, 8]}`.
    fn recording_pow(
        asked: std::sync::Arc<std::sync::Mutex<Vec<Value>>>,
    ) -> impl FnMut(Value) -> std::future::Ready<Result<PowOutcome>> {
        move |challenge: Value| {
            asked.lock().unwrap().push(challenge.clone());
            let id = challenge["challenge"].clone();
            std::future::ready(Ok(PowOutcome::Solved(
                json!({ "challenge": id, "nonces": [7, 8] }),
            )))
        }
    }

    /// A `pow-challenge` answer (`required: true`) the index issues for `key`.
    fn required_pow_challenge(s: &HostSession, key: &str, id: &str) -> String {
        json!({
            "required": true,
            "algorithm": "argon2id-v1",
            "challenge": id,
            "subject": format!("index-account:{}", s.host_id),
            "agent_key": key,
            "difficulty": 4,
            "solutions": 2,
            "memory_kib": 8,
            "passes": 1,
            "expires_at": "2999-01-01T00:00:00Z",
        })
        .to_string()
    }

    fn challenge_json(id: &str) -> Value {
        json!({
            "algorithm": "argon2id-v1",
            "challenge": id,
            "subject": "index-account:h1",
            "agent_key": "uhCAkMe",
            "difficulty": 4,
            "solutions": 2,
            "memory_kib": 8,
            "passes": 1,
            "expires_at": "2999-01-01T00:00:00Z",
        })
    }

    /// A `unytPowStatus` body: the run `unytPowStart` reports.
    fn pow_run_status(id: &str, state: &str) -> Value {
        json!({
            "state": state,
            "agentKey": "uhCAkMe",
            "challenge": id,
            "solutionsFound": 1,
            "solutionsTotal": 2,
            "tries": 50,
            "threads": 1,
            "startedAt": "2999-01-01T00:00:00Z",
            "elapsedMs": 100,
        })
    }

    fn pow_solved_status(id: &str) -> Value {
        let mut status = pow_run_status(id, "solved");
        status["solutionsFound"] = json!(2);
        status["proof"] = json!({ "challenge": id, "nonces": [7, 8] });
        status
    }

    /// The proof a `PowOutcome` is expected to carry: `Expired` is a test bug here.
    fn solved(outcome: PowOutcome) -> Value {
        match outcome {
            PowOutcome::Solved(proof) => proof,
            PowOutcome::Expired => panic!("expected a solved proof, got Expired"),
        }
    }

    /// `executor_pow_solve_with`'s status call: pops one canned answer per call —
    /// an exhausted queue fails instead of hanging a poll loop.
    fn canned_statuses(
        statuses: Vec<Result<Value>>,
    ) -> impl Fn() -> std::future::Ready<Result<Value>> {
        let statuses = std::sync::Mutex::new(std::collections::VecDeque::from(statuses));
        move || {
            let next = statuses
                .lock()
                .unwrap()
                .pop_front()
                .expect("a canned status");
            std::future::ready(next)
        }
    }

    #[tokio::test]
    async fn join_solves_the_index_pow_and_sends_it_with_the_proof_request() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true}"#)
            .create_async()
            .await;
        // The bare request is refused; the one carrying the proof gets the provision.
        let bare = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkMe" })))
            .with_status(403)
            .with_body(r#"{"error":"A proof of work is required.","code":"pow_required"}"#)
            .expect(1)
            .create_async()
            .await;
        let challenge = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkMe" })))
            .with_body(required_pow_challenge(&s, "uhCAkMe", "ch-1"))
            .expect(1)
            .create_async()
            .await;
        let with_pow = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::PartialJson(json!({
                "agent_key": "uhCAkMe",
                "pow": { "challenge": "ch-1", "nonces": [7, 8] }
            })))
            .with_body(provision().to_string())
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        let asked = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
        let out = join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |p| async move {
                assert_eq!(p, provision());
                Ok(json!({"installed": true}))
            },
            recording_pow(asked.clone()),
            code_must_not_run(),
            &|_| {},
        )
        .await
        .unwrap();
        assert_eq!(out, json!({"installed": true}));
        bare.assert_async().await;
        challenge.assert_async().await;
        with_pow.assert_async().await;
        // The solver got the challenge body, not the index's `required` envelope.
        let asked = asked.lock().unwrap();
        assert_eq!(asked.len(), 1);
        assert_eq!(asked[0]["challenge"], "ch-1");
        assert!(asked[0].get("required").is_none());
    }

    #[tokio::test]
    async fn a_join_on_an_index_without_pow_never_asks_for_one() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true}"#)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkMe" })))
            .with_body(provision().to_string())
            .expect(1)
            .create_async()
            .await;
        let challenge = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .expect(0)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |_| async { Ok(json!({"installed": true})) },
            pow_must_not_run(),
            code_must_not_run(),
            &|_| {},
        )
        .await
        .unwrap();
        challenge.assert_async().await;
    }

    #[tokio::test]
    async fn a_busy_index_gets_the_same_proof_again_after_retry_after() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true}"#)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkMe" })))
            .with_status(403)
            .with_body(r#"{"error":"A proof of work is required.","code":"pow_required"}"#)
            .expect(1)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_body(required_pow_challenge(&s, "uhCAkMe", "ch-1"))
            .expect(1)
            .create_async()
            .await;
        let pow_body = mockito::Matcher::PartialJson(json!({
            "pow": { "challenge": "ch-1" }
        }));
        // `busy` is created before `ok`: the first matching call hits it, the
        // resend falls through to `ok`.
        let busy = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(pow_body.clone())
            .with_status(503)
            .with_header("retry-after", "0")
            .with_body(r#"{"error":"Proof of work verification in progress","code":"pow_busy"}"#)
            .expect(1)
            .create_async()
            .await;
        let ok = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(pow_body)
            .with_body(provision().to_string())
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        let asked = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
        join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |_| async { Ok(json!({"installed": true})) },
            recording_pow(asked.clone()),
            code_must_not_run(),
            &|_| {},
        )
        .await
        .unwrap();
        busy.assert_async().await;
        ok.assert_async().await;
        // The resend used the same one solve.
        assert_eq!(asked.lock().unwrap().len(), 1);
    }

    #[tokio::test]
    async fn a_stay_busy_index_stops_the_join_after_bounded_resends() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true}"#)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkMe" })))
            .with_status(403)
            .with_body(r#"{"error":"A proof of work is required.","code":"pow_required"}"#)
            .expect(1)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_body(required_pow_challenge(&s, "uhCAkMe", "ch-1"))
            .expect(1)
            .create_async()
            .await;
        let busy = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::PartialJson(json!({
                "pow": { "challenge": "ch-1" }
            })))
            .with_status(503)
            .with_header("retry-after", "0")
            .with_body(r#"{"error":"Proof of work verification in progress","code":"pow_busy"}"#)
            .expect(5) // the first send plus four resends, then the join stops
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        let err = join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |_| async { panic!("must not install") },
            recording_pow(std::sync::Arc::new(std::sync::Mutex::new(Vec::new()))),
            code_must_not_run(),
            &|_| {},
        )
        .await
        .unwrap_err()
        .to_string();
        busy.assert_async().await;
        assert!(err.contains("pow_busy"), "{err}");
    }

    #[tokio::test]
    async fn a_dead_challenge_buys_one_fresh_solve() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true}"#)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkMe" })))
            .with_status(403)
            .with_body(r#"{"error":"A proof of work is required.","code":"pow_required"}"#)
            .expect(1)
            .create_async()
            .await;
        // Two challenges: the second pow-challenge call gets the later mock.
        let ch1 = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_body(required_pow_challenge(&s, "uhCAkMe", "ch-1"))
            .expect(1)
            .create_async()
            .await;
        let ch2 = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_body(required_pow_challenge(&s, "uhCAkMe", "ch-2"))
            .expect(1)
            .create_async()
            .await;
        let expired = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::PartialJson(json!({
                "pow": { "challenge": "ch-1" }
            })))
            .with_status(400)
            .with_body(r#"{"error":"Proof of work challenge expired","code":"pow_expired"}"#)
            .expect(1)
            .create_async()
            .await;
        let ok = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::PartialJson(json!({
                "pow": { "challenge": "ch-2" }
            })))
            .with_body(provision().to_string())
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        let asked = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
        join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |_| async { Ok(json!({"installed": true})) },
            recording_pow(asked.clone()),
            code_must_not_run(),
            &|_| {},
        )
        .await
        .unwrap();
        ch1.assert_async().await;
        ch2.assert_async().await;
        expired.assert_async().await;
        ok.assert_async().await;
        let asked = asked.lock().unwrap();
        assert_eq!(asked.len(), 2);
        assert_eq!(asked[0]["challenge"], "ch-1");
        assert_eq!(asked[1]["challenge"], "ch-2");
    }

    /// The executor can end a run `expired` without a proof: the deadline
    /// crossed while it hashed. That is no dead join — the next bare request
    /// is refused and its refusal takes the second of the two challenges.
    #[tokio::test]
    async fn a_solve_that_expires_buys_the_fresh_challenge() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true}"#)
            .create_async()
            .await;
        // The bare request before the first solve and the bare resend the
        // expiry leaves are both refused.
        let bare = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkMe" })))
            .with_status(403)
            .with_body(r#"{"error":"A proof of work is required.","code":"pow_required"}"#)
            .expect(2)
            .create_async()
            .await;
        let ch1 = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_body(required_pow_challenge(&s, "uhCAkMe", "ch-1"))
            .expect(1)
            .create_async()
            .await;
        let ch2 = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_body(required_pow_challenge(&s, "uhCAkMe", "ch-2"))
            .expect(1)
            .create_async()
            .await;
        let with_pow = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::PartialJson(json!({
                "pow": { "challenge": "ch-2", "nonces": [7, 8] }
            })))
            .with_body(provision().to_string())
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        let asked = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
        let asked2 = asked.clone();
        join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |p| async move {
                assert_eq!(p, provision());
                Ok(json!({"installed": true}))
            },
            // ch-1's deadline lands mid-solve; ch-2 solves.
            move |challenge: Value| {
                asked2.lock().unwrap().push(challenge.clone());
                let id = challenge["challenge"].clone();
                std::future::ready(Ok(if id == "ch-1" {
                    PowOutcome::Expired
                } else {
                    PowOutcome::Solved(json!({ "challenge": id, "nonces": [7, 8] }))
                }))
            },
            code_must_not_run(),
            &|_| {},
        )
        .await
        .unwrap();
        bare.assert_async().await;
        ch1.assert_async().await;
        ch2.assert_async().await;
        with_pow.assert_async().await;
        let asked = asked.lock().unwrap();
        assert_eq!(asked.len(), 2);
        assert_eq!(asked[0]["challenge"], "ch-1");
        assert_eq!(asked[1]["challenge"], "ch-2");
    }

    #[tokio::test]
    async fn a_second_dead_challenge_stops_the_join() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true}"#)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkMe" })))
            .with_status(403)
            .with_body(r#"{"error":"A proof of work is required.","code":"pow_required"}"#)
            .expect(1)
            .create_async()
            .await;
        let ch1 = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_body(required_pow_challenge(&s, "uhCAkMe", "ch-1"))
            .expect(1)
            .create_async()
            .await;
        let ch2 = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_body(required_pow_challenge(&s, "uhCAkMe", "ch-2"))
            .expect(1)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::PartialJson(json!({
                "pow": { "challenge": "ch-1" }
            })))
            .with_status(400)
            .with_body(r#"{"error":"Proof of work challenge expired","code":"pow_expired"}"#)
            .expect(1)
            .create_async()
            .await;
        let dead2 = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::PartialJson(json!({
                "pow": { "challenge": "ch-2" }
            })))
            .with_status(400)
            .with_body(
                r#"{"error":"Unknown proof of work challenge","code":"pow_unknown_challenge"}"#,
            )
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        let asked = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
        let err = join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |_| async { panic!("must not install") },
            recording_pow(asked.clone()),
            code_must_not_run(),
            &|_| {},
        )
        .await
        .unwrap_err()
        .to_string();
        ch1.assert_async().await;
        ch2.assert_async().await;
        dead2.assert_async().await;
        assert!(err.contains("pow_unknown_challenge"), "{err}");
        assert_eq!(asked.lock().unwrap().len(), 2);
    }

    #[tokio::test]
    async fn a_pow_required_that_outlives_the_proof_stops_after_two_challenges() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true}"#)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkMe" })))
            .with_status(403)
            .with_body(r#"{"error":"A proof of work is required.","code":"pow_required"}"#)
            .expect(1)
            .create_async()
            .await;
        for id in ["ch-1", "ch-2"] {
            server
                .mock("POST", "/hosts/h1/request-membrane-proof")
                .match_body(mockito::Matcher::PartialJson(json!({
                    "pow": { "challenge": id }
                })))
                .with_status(403)
                .with_body(r#"{"error":"A proof of work is required.","code":"pow_required"}"#)
                .expect(1)
                .create_async()
                .await;
        }
        let ch1 = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_body(required_pow_challenge(&s, "uhCAkMe", "ch-1"))
            .expect(1)
            .create_async()
            .await;
        let ch2 = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_body(required_pow_challenge(&s, "uhCAkMe", "ch-2"))
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        let asked = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
        let err = join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |_| async { panic!("must not install") },
            recording_pow(asked.clone()),
            code_must_not_run(),
            &|_| {},
        )
        .await
        .unwrap_err()
        .to_string();
        ch1.assert_async().await;
        ch2.assert_async().await;
        assert!(err.contains("pow_required"), "{err}");
        // Two solves, no third: a puzzle that keeps dying is not looped.
        assert_eq!(asked.lock().unwrap().len(), 2);
    }

    #[tokio::test]
    async fn unrecoverable_pow_refusals_name_their_code() {
        for (status, code) in [
            (409, "pow_used"),
            (400, "pow_invalid"),
            (400, "pow_too_many_tries"),
            (400, "pow_wrong_binding"),
            (400, "pow_malformed"),
        ] {
            let mut server = mockito::Server::new_async().await;
            let s = session(&server);
            server
                .mock("GET", "/hosts/me")
                .with_body(r#"{"emailVerified":true}"#)
                .create_async()
                .await;
            server
                .mock("POST", "/hosts/h1/request-membrane-proof")
                .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkMe" })))
                .with_status(403)
                .with_body(r#"{"error":"A proof of work is required.","code":"pow_required"}"#)
                .expect(1)
                .create_async()
                .await;
            server
                .mock("POST", "/hosts/h1/pow-challenge")
                .with_body(required_pow_challenge(&s, "uhCAkMe", "ch-1"))
                .expect(1)
                .create_async()
                .await;
            let refused = server
                .mock("POST", "/hosts/h1/request-membrane-proof")
                .match_body(mockito::Matcher::PartialJson(json!({
                    "pow": { "challenge": "ch-1" }
                })))
                .with_status(status)
                .with_body(format!(r#"{{"error":"refused","code":"{code}"}}"#))
                .expect(1)
                .create_async()
                .await;
            let dir = tempfile::tempdir().unwrap();
            let path = dir.path().join("session.json");
            save_session(&path, &s).unwrap();
            let err = join_with(
                &path,
                || async { Ok("uhCAkMe".to_string()) },
                |_| async { panic!("must not install") },
                recording_pow(std::sync::Arc::new(std::sync::Mutex::new(Vec::new()))),
                code_must_not_run(),
                &|_| {},
            )
            .await
            .unwrap_err()
            .to_string();
            refused.assert_async().await;
            assert!(err.contains(code), "{code}: {err}");
        }
    }

    #[tokio::test]
    async fn a_pow_challenge_for_another_key_is_not_solved() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("GET", "/hosts/me")
            .with_body(r#"{"emailVerified":true}"#)
            .create_async()
            .await;
        server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::Json(json!({ "agent_key": "uhCAkMe" })))
            .with_status(403)
            .with_body(r#"{"error":"A proof of work is required.","code":"pow_required"}"#)
            .expect(1)
            .create_async()
            .await;
        let challenge = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_body(required_pow_challenge(&s, "uhCAkOTHER", "ch-1"))
            .expect(1)
            .create_async()
            .await;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("session.json");
        save_session(&path, &s).unwrap();
        let asked = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
        let err = join_with(
            &path,
            || async { Ok("uhCAkMe".to_string()) },
            |_| async { panic!("must not install") },
            recording_pow(asked.clone()),
            code_must_not_run(),
            &|_| {},
        )
        .await
        .unwrap_err()
        .to_string();
        challenge.assert_async().await;
        assert!(err.contains("uhCAkOTHER"), "{err}");
        assert!(
            asked.lock().unwrap().is_empty(),
            "no solve of a foreign key"
        );
    }

    #[tokio::test]
    async fn request_proof_sends_the_pow_body_when_given() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        let m = server
            .mock("POST", "/hosts/h1/request-membrane-proof")
            .match_body(mockito::Matcher::Json(json!({
                "agent_key": "uhCAkMe",
                "pow": { "challenge": "ch-1", "nonces": [7, 8] }
            })))
            .with_body(provision().to_string())
            .create_async()
            .await;
        let got = IndexClient::new(&server.url())
            .unwrap()
            .request_proof(
                &s,
                "uhCAkMe",
                Some(&json!({ "challenge": "ch-1", "nonces": [7, 8] })),
            )
            .await
            .unwrap();
        m.assert_async().await;
        assert_eq!(got, provision());
    }

    #[tokio::test]
    async fn pow_challenge_on_an_index_without_the_route_is_not_required() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        let m = server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_status(404)
            .with_body("Cannot POST /hosts/h1/pow-challenge")
            .create_async()
            .await;
        let challenge = IndexClient::new(&server.url())
            .unwrap()
            .pow_challenge(&s, "uhCAkKEY")
            .await
            .unwrap();
        m.assert_async().await;
        assert_eq!(challenge, None);
    }

    #[tokio::test]
    async fn pow_challenge_a_missing_host_is_still_an_error() {
        let mut server = mockito::Server::new_async().await;
        let s = session(&server);
        server
            .mock("POST", "/hosts/h1/pow-challenge")
            .with_status(404)
            .with_body(r#"{"error":"Host not found"}"#)
            .create_async()
            .await;
        let err = IndexClient::new(&server.url())
            .unwrap()
            .pow_challenge(&s, "uhCAkKEY")
            .await
            .unwrap_err()
            .to_string();
        assert!(err.contains("Host not found"), "{err}");
    }

    #[tokio::test]
    async fn a_solved_run_for_this_challenge_gives_its_proof() {
        let proof = solved(
            executor_pow_solve_with(
                canned_statuses(vec![Ok(pow_solved_status("ch-1"))]),
                |_| std::future::ready(Err(anyhow!("unytPowStart must not run"))),
                &challenge_json("ch-1"),
                &|_| {},
            )
            .await
            .unwrap(),
        );
        assert_eq!(proof, json!({ "challenge": "ch-1", "nonces": [7, 8] }));
    }

    #[tokio::test(start_paused = true)]
    async fn a_run_for_this_challenge_is_polled_to_its_proof() {
        let progress = std::sync::Mutex::new(Vec::<String>::new());
        let proof = solved(
            executor_pow_solve_with(
                canned_statuses(vec![
                    Ok(pow_run_status("ch-1", "running")),
                    Ok(pow_solved_status("ch-1")),
                ]),
                |_| std::future::ready(Err(anyhow!("unytPowStart must not run"))),
                &challenge_json("ch-1"),
                &|m| progress.lock().unwrap().push(m.to_string()),
            )
            .await
            .unwrap(),
        );
        assert_eq!(proof["nonces"], json!([7, 8]));
        // The wait line names the commands that watch or stop the run.
        let progress = progress.into_inner().unwrap();
        assert!(
            progress.iter().any(|l| l.contains("pow-status")),
            "{progress:?}"
        );
        assert!(
            progress.iter().any(|l| l.contains("pow-cancel")),
            "{progress:?}"
        );
    }

    #[tokio::test(start_paused = true)]
    async fn no_run_starts_a_solve_of_this_challenge() {
        let started = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
        let started2 = started.clone();
        let proof = solved(
            executor_pow_solve_with(
                canned_statuses(vec![Ok(Value::Null), Ok(pow_solved_status("ch-1"))]),
                move |c: Value| {
                    started2.lock().unwrap().push(c);
                    std::future::ready(Ok(pow_run_status("ch-1", "running")))
                },
                &challenge_json("ch-1"),
                &|_| {},
            )
            .await
            .unwrap(),
        );
        assert_eq!(proof["challenge"], "ch-1");
        assert_eq!(
            started.lock().unwrap().as_slice(),
            &[challenge_json("ch-1")]
        );
    }

    #[tokio::test]
    async fn a_run_for_another_challenge_blocks_the_solve() {
        let err = executor_pow_solve_with(
            canned_statuses(vec![Ok(pow_run_status("other", "running"))]),
            |_| std::future::ready(Err(anyhow!("unytPowStart must not run"))),
            &challenge_json("ch-1"),
            &|_| {},
        )
        .await
        .unwrap_err()
        .to_string();
        assert!(err.contains("a different pow challenge"), "{err}");
        assert!(err.contains("pow-cancel"), "{err}");
    }

    #[tokio::test(start_paused = true)]
    async fn a_start_conflict_adopts_the_run_that_appeared() {
        let proof = solved(
            executor_pow_solve_with(
                canned_statuses(vec![
                    Ok(Value::Null),
                    Ok(pow_run_status("ch-1", "running")),
                    Ok(pow_solved_status("ch-1")),
                ]),
                |_| {
                    std::future::ready(Err(anyhow::Error::new(ad4m_client::ws_rpc::RpcCallError {
                        code: 409,
                        message: "a pow run is already in progress".into(),
                        data: None,
                    })))
                },
                &challenge_json("ch-1"),
                &|_| {},
            )
            .await
            .unwrap(),
        );
        assert_eq!(proof["challenge"], "ch-1");
    }

    #[tokio::test]
    async fn a_start_conflict_for_another_challenge_surfaces() {
        let err = executor_pow_solve_with(
            canned_statuses(vec![
                Ok(Value::Null),
                Ok(pow_run_status("other", "running")),
            ]),
            |_| {
                std::future::ready(Err(anyhow::Error::new(ad4m_client::ws_rpc::RpcCallError {
                    code: 409,
                    message: "a pow run is already in progress".into(),
                    data: None,
                })))
            },
            &challenge_json("ch-1"),
            &|_| {},
        )
        .await
        .unwrap_err()
        .to_string();
        assert!(err.contains("already in progress"), "{err}");
    }

    /// The challenge can cross its deadline between its fetch and the
    /// executor's start: `unytPowStart` refuses it `pow_expired` — the same
    /// outcome as a run that expired mid-solve, so the join's challenge-fetch
    /// takes a fresh one instead of dying. The `code` in `error.data` is the
    /// signal, not the message text.
    #[tokio::test]
    async fn a_start_refused_pow_expired_reports_expired() {
        let outcome = executor_pow_solve_with(
            canned_statuses(vec![Ok(Value::Null)]),
            |_| {
                std::future::ready(Err(anyhow::Error::new(ad4m_client::ws_rpc::RpcCallError {
                    code: 400,
                    message: "pow challenge expired at 2020-01-01T00:00:00Z".into(),
                    data: Some(json!({ "code": "pow_expired" })),
                })))
            },
            &challenge_json("ch-1"),
            &|_| {},
        )
        .await
        .unwrap();
        assert_eq!(outcome, PowOutcome::Expired);
    }

    /// Every other invalid-challenge refusal stays an error: only the tagged
    /// `pow_expired` buys a fresh challenge — not a bare 400, not another
    /// refusal code, not the tag on a different status.
    #[tokio::test]
    async fn a_start_refused_for_another_reason_stays_an_error() {
        for (code, data, next) in [
            (400, None, None),
            (400, Some(json!({ "code": "pow_invalid" })), None),
            (
                409,
                Some(json!({ "code": "pow_expired" })),
                Some(pow_run_status("other", "running")),
            ),
        ] {
            let mut statuses = vec![Ok(Value::Null)];
            if let Some(status) = next {
                statuses.push(Ok(status));
            }
            let err = executor_pow_solve_with(
                canned_statuses(statuses),
                move |_| {
                    let data = data.clone();
                    std::future::ready(Err(anyhow::Error::new(ad4m_client::ws_rpc::RpcCallError {
                        code,
                        message: "the pow start was refused".into(),
                        data,
                    })))
                },
                &challenge_json("ch-1"),
                &|_| {},
            )
            .await
            .unwrap_err()
            .to_string();
            assert!(err.contains("the pow start was refused"), "{err}");
        }
    }

    #[tokio::test]
    async fn a_terminal_run_stops_the_join() {
        for (state, needle) in [
            ("cancelled", "cancelled"),
            ("failed", "proof-of-work run failed"),
        ] {
            let err = executor_pow_solve_with(
                canned_statuses(vec![Ok(pow_run_status("ch-1", state))]),
                move |_| std::future::ready(Ok(pow_run_status("ch-1", state))),
                &challenge_json("ch-1"),
                &|_| {},
            )
            .await
            .unwrap_err()
            .to_string();
            assert!(err.contains(needle), "{state}: {err}");
        }
    }

    /// An `expired` status that belongs to another challenge's run is a
    /// replacement, not this challenge's deadline: a parallel command can
    /// swap the run while this join waits, and only its own run's expiry buys
    /// a fresh challenge.
    #[tokio::test(start_paused = true)]
    async fn an_expired_run_for_another_challenge_is_a_replacement() {
        let err = executor_pow_solve_with(
            canned_statuses(vec![
                Ok(pow_run_status("ch-1", "running")),
                Ok(pow_run_status("other", "expired")),
            ]),
            |_| std::future::ready(Err(anyhow!("unytPowStart must not run"))),
            &challenge_json("ch-1"),
            &|_| {},
        )
        .await
        .unwrap_err()
        .to_string();
        assert!(err.contains("replaced"), "{err}");
    }

    /// A run that crossed the challenge's deadline is no error to the join:
    /// the outcome reports it so the request's next refusal buys a fresh one.
    /// (A run already expired when first read is terminal — a start replaces
    /// it; the deadline matters when it lands mid-solve.)
    #[tokio::test(start_paused = true)]
    async fn an_expired_run_reports_expired_for_a_fresh_challenge() {
        let outcome = executor_pow_solve_with(
            canned_statuses(vec![
                Ok(pow_run_status("ch-1", "running")),
                Ok(pow_run_status("ch-1", "expired")),
            ]),
            |_| std::future::ready(Err(anyhow!("unytPowStart must not run"))),
            &challenge_json("ch-1"),
            &|_| {},
        )
        .await
        .unwrap();
        assert_eq!(outcome, PowOutcome::Expired);
    }

    #[tokio::test]
    async fn a_failed_run_carries_its_error() {
        let mut failed = pow_run_status("ch-1", "failed");
        failed["error"] = json!("out of threads");
        let err = executor_pow_solve_with(
            canned_statuses(vec![Ok(Value::Null)]),
            move |_| std::future::ready(Ok(failed.clone())),
            &challenge_json("ch-1"),
            &|_| {},
        )
        .await
        .unwrap_err()
        .to_string();
        assert!(err.contains("out of threads"), "{err}");
    }

    #[tokio::test(start_paused = true)]
    async fn a_watch_returns_the_terminal_status_of_the_pinned_run() {
        let status = watch_pow_with(
            canned_statuses(vec![
                Ok(pow_run_status("ch-1", "running")),
                Ok(pow_solved_status("ch-1")),
            ]),
            Some("ch-1"),
        )
        .await
        .unwrap();
        assert_eq!(
            status["proof"],
            json!({ "challenge": "ch-1", "nonces": [7, 8] })
        );
    }

    #[tokio::test(start_paused = true)]
    async fn a_watch_stops_when_the_pinned_run_is_replaced() {
        // The run `pow-start --wait` began was cancelled and another challenge's
        // started: the status of that other run is no answer for the wait.
        let err = watch_pow_with(
            canned_statuses(vec![
                Ok(pow_run_status("ch-1", "running")),
                Ok(pow_solved_status("other")),
            ]),
            Some("ch-1"),
        )
        .await
        .unwrap_err()
        .to_string();
        assert!(err.contains("replaced"), "{err}");
    }

    #[tokio::test(start_paused = true)]
    async fn a_watch_without_a_pin_adopts_the_first_run_it_sees() {
        let status = watch_pow_with(canned_statuses(vec![Ok(pow_solved_status("ch-9"))]), None)
            .await
            .unwrap();
        assert_eq!(status["challenge"], "ch-9");
        // ...and a null status (no run) ends the watch at once.
        let status = watch_pow_with(canned_statuses(vec![Ok(Value::Null)]), None)
            .await
            .unwrap();
        assert_eq!(status, Value::Null);
    }
}
