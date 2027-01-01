//! `ad4m unyt …`: join the HoloFuel (Unyt) network and use the executor's Unyt wallet.
//!
//! `join --email` asks the local executor to join (`runtime.unytJoin`): the executor sends
//! its Unyt agent key and the email to the identity services of its universe, signed with
//! its main agent's membrane; identity services check that the Coasys ID was vouched with
//! that email and answer with the joining provision, which the executor checks and installs.
//! The CLI never talks to identity services or to the joining service itself.

use ad4m_client::Ad4mClient;
use anyhow::{anyhow, bail, Context, Result};
use clap::Subcommand;
use serde::Serialize;
use serde_json::{json, Value};
use std::future::Future;
use std::path::{Path, PathBuf};

#[derive(Debug, Subcommand)]
pub enum UnytFunctions {
    /// Join HoloFuel: the executor gets its joining provision from the identity services of
    /// its universe, then checks and installs it.
    #[command(
        long_about = "Join HoloFuel in one step. The executor must have joined a Coasys ID (`ad4m-executor claim` or `ad4m-executor link-code`). It sends its Unyt agent key and --email to the identity services of its universe, signed by its main agent; identity services check that the Coasys ID was vouched with that email and answer with a membrane proof, which the executor checks and installs in the background. Needs the admin credential and must run on the executor machine. --replace destroys the previous cell's source chain."
    )]
    Join {
        /// The email address the Coasys ID was vouched with.
        #[arg(long)]
        email: String,
        /// Remove an installed wallet cell for another (or an unknown) DNA and install the
        /// new one. Its local source chain is lost. Without this the executor refuses (409).
        #[arg(long)]
        replace: bool,
    },
    /// Network seed, DNA hash, peers and own ledger.
    Status,
    /// Delete the wallet source chain and renew only the Unyt key.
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
    /// --out and print `{signer, dnaHash}`. It is the document identity services answer to
    /// `runtime.unytJoin`: a test network's stand-in for identity services serves it. Needs
    /// no executor.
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
}

impl UnytFunctions {
    pub fn check_auth(&self, admin: Option<&str>, tokenless: bool) -> Result<()> {
        if self.needs_no_executor() || admin.is_some_and(|s| !s.is_empty()) {
            return Ok(());
        }
        if matches!(self, Self::Join { .. } | Self::Reset { .. }) {
            bail!("unyt join/reset needs the local admin credential: use --admin-credential <credential>; an app capability cannot join the wallet");
        }
        if matches!(self, Self::Commit { .. }) {
            bail!("unyt commit moves funds: it needs the local admin credential (--admin-credential <credential>)");
        }
        if !tokenless {
            bail!("Unyt wallet commands are operator-only: use --admin-credential <credential>, or explicitly --no-capability for reads on a tokenless loopback executor; app capabilities do not grant wallet access");
        }
        Ok(())
    }

    /// `join`, `commit` and `reset` call local-only RPCs (`runtime.unytJoin`,
    /// `runtime.unytCommit`, `runtime.unytReset`).
    pub fn needs_local_executor(&self) -> bool {
        matches!(
            self,
            Self::Join { .. } | Self::Commit { .. } | Self::Reset { .. }
        )
    }

    /// The test-network commands: they need no executor connection.
    pub fn needs_no_executor(&self) -> bool {
        matches!(
            self,
            UnytFunctions::TestnetSigner { .. } | UnytFunctions::TestnetProvision { .. }
        )
    }
}

/// The params of `runtime.unytJoin`: the email, and `replace` only when it is set.
pub fn join_params(email: &str, replace: bool) -> Value {
    if replace {
        json!({ "email": email, "replace": true })
    } else {
        json!({ "email": email })
    }
}

/// Write a provision to a new file without replacing any existing one.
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

/// `runtime.unytJoin`, `runtime.unytCommit` and `runtime.unytReset` are local-only: through a
/// non-loopback executor URL they fail with 403. Refuse before connecting.
pub fn require_loopback_executor(executor_url: &str) -> Result<()> {
    let url = reqwest::Url::parse(executor_url).context("invalid executor URL")?;
    let loopback = match url.host() {
        Some(url::Host::Ipv4(ip)) => ip.is_loopback(),
        Some(url::Host::Ipv6(ip)) => ip.is_loopback(),
        Some(url::Host::Domain(host)) => host.eq_ignore_ascii_case("localhost"),
        None => false,
    };
    if !loopback {
        bail!("unyt join, commit and reset must run on the executor machine (their RPCs are local-only); {executor_url} is not a loopback address");
    }
    Ok(())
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
    eprintln!("This deletes your Unyt wallet source chain. Wallet history and access to its funds are lost. AD4M identity and perspectives are kept.");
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

pub async fn run(client: Option<Ad4mClient>, command: UnytFunctions) -> Result<()> {
    let need_client = || {
        client
            .as_ref()
            .ok_or_else(|| anyhow!("no executor connection"))
    };
    match command {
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
            let key: String = need_client()?
                .ws()
                .call("runtime.unytReset", json!({}))
                .await?;
            println!("Unyt reset. New Unyt agent key: {key}. AD4M identity and perspectives kept. Run `unyt join --email <email>` (no --replace needed).");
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
        UnytFunctions::Join { email, replace } => {
            eprintln!("Asking the identity services of this executor's universe for a joining provision...");
            let result = need_client()?
                .ws()
                .call_value("runtime.unytJoin", join_params(&email, replace))
                .await?;
            println!("{}", serde_json::to_string_pretty(&result)?);
            println!("Installing in the background: run `ad4m --admin-credential <credential> unyt status`.");
        }
        UnytFunctions::Status => {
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

    fn provision() -> Value {
        json!({
            "membrane_proofs": { "alliance": "cHJvb2Y=" },
            "roles": { "alliance": { "membrane_proof": "cHJvb2Y=", "dna_modifiers": { "network_seed": "prod-1-0-0" } } },
            "network_config": { "bootstrap_url": "https://bs.test" }
        })
    }

    #[test]
    fn reset_requires_local_admin_and_explicit_confirmation() {
        let reset = UnytFunctions::Reset { yes: false };
        assert!(!reset.needs_no_executor());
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

    #[test]
    fn provision_export_never_overwrites_an_existing_file() {
        let dir = tempfile::tempdir().unwrap();
        let existing = dir.path().join("existing.json");
        std::fs::write(&existing, b"keep").unwrap();
        assert!(export_no_clobber(&existing, &provision()).is_err());
        assert_eq!(std::fs::read(&existing).unwrap(), b"keep");
        let out = dir.path().join("provision.json");
        export_no_clobber(&out, &provision()).unwrap();
        let read: Value = serde_json::from_slice(&std::fs::read(&out).unwrap()).unwrap();
        assert_eq!(read, provision());
    }

    #[test]
    fn join_requires_a_loopback_executor() {
        assert!(require_loopback_executor("ws://127.0.0.1:12000/graphql").is_ok());
        assert!(require_loopback_executor("ws://localhost:12000/graphql").is_ok());
        assert!(require_loopback_executor("ws://[::1]:12000/graphql").is_ok());
        let err = require_loopback_executor("wss://exec.example.org/graphql")
            .unwrap_err()
            .to_string();
        assert!(err.contains("local-only"), "{err}");
        assert!(UnytFunctions::Join {
            email: "person@example.com".into(),
            replace: false
        }
        .needs_local_executor());
    }

    /// `join` sends the email, and `replace` only when it is set: the executor's
    /// params refuse unknown fields, and no provision travels from the CLI.
    #[test]
    fn join_sends_the_email_and_replace_only_when_set() {
        assert_eq!(
            join_params("person@example.com", false),
            json!({ "email": "person@example.com" })
        );
        assert_eq!(
            join_params("person@example.com", true),
            json!({ "email": "person@example.com", "replace": true })
        );
    }

    #[test]
    fn commit_needs_the_admin_credential_and_a_local_executor() {
        let commit = UnytFunctions::Commit {
            proposal: "uhCkk".into(),
        };
        assert!(commit.needs_local_executor());
        assert!(!commit.needs_no_executor());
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
        assert!(signer.needs_no_executor());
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
        assert!(provision.needs_no_executor());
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

    /// `join` takes `--email` (required) and `--replace`; the host account
    /// commands and `--provision-file` are gone.
    #[test]
    fn join_takes_an_email_and_the_host_account_commands_are_gone() {
        use clap::{CommandFactory, Parser};
        #[derive(Debug, Parser)]
        struct Args {
            #[command(subcommand)]
            command: UnytFunctions,
        }
        Args::command().debug_assert();
        let args = Args::try_parse_from([
            "ad4m-unyt",
            "join",
            "--email",
            "person@example.com",
            "--replace",
        ])
        .unwrap();
        assert!(matches!(
            args.command,
            UnytFunctions::Join { ref email, replace: true } if email == "person@example.com"
        ));
        assert!(Args::try_parse_from(["ad4m-unyt", "join"]).is_err());
        assert!(Args::try_parse_from(["ad4m-unyt", "join", "--provision-file", "p.json"]).is_err());
        for gone in [
            "host-signup",
            "verify-email",
            "login",
            "delete-host",
            "request-proof",
        ] {
            assert!(
                Args::try_parse_from(["ad4m-unyt", gone]).is_err(),
                "{gone} is no command"
            );
        }
        let help = Args::try_parse_from(["ad4m-unyt", "join", "--help"])
            .unwrap_err()
            .to_string();
        assert!(
            help.contains("vouched") && help.contains("--email"),
            "{help}"
        );
    }

    #[test]
    fn unyt_auth_rejects_app_capabilities_before_the_connect_flow() {
        let join = UnytFunctions::Join {
            email: "person@example.com".into(),
            replace: false,
        };
        assert!(join
            .check_auth(None, false)
            .unwrap_err()
            .to_string()
            .contains("local admin credential"));
        assert!(join.check_auth(None, true).is_err());
        assert!(join.check_auth(Some("admin"), false).is_ok());
        for read in [UnytFunctions::Status, UnytFunctions::AgentKey] {
            assert!(read.check_auth(None, false).is_err());
            assert!(read.check_auth(None, true).is_ok());
            assert!(read.check_auth(Some("admin"), false).is_ok());
        }
    }
}
