#![allow(dead_code)]
extern crate ad4m_client;
extern crate anyhow;
extern crate chrono;
extern crate clap;
extern crate dirs;
extern crate rand;
extern crate regex;
extern crate rustyline;
extern crate tokio;

mod formatting;
mod login;
mod startup;
mod util;

mod agent;
mod expression;
mod languages;
mod neighbourhoods;
mod perspectives;
mod repl;
mod runtime;
mod tui;
mod unyt;

use crate::{
    agent::*, expression::*, languages::*, neighbourhoods::*, perspectives::*, runtime::*,
};
use ad4m_client::connect::normalize_base_url;
use ad4m_client::Ad4mClient;
use anyhow::{bail, Context, Result};
use clap::{Parser, Subcommand};
use startup::executor_data_path;

/// AD4M command line interface.
/// https://ad4m.dev
///                                                                                                                               .xXKkd:'                         
///                                                                                                                              .oNOccx00x;.                      
///                                                                                                                              ;KK;  .ck0Oxdolc;..               
///                                                                                                                              lWk:oOK0OxdoxOOO0KOd;.            
///                                                                                                                              dWkdkl,.    .o0x;'cxK0l.          
///       .,ldxxxxxxoc.         .cdxxxxxxxxxxxdoc,.             'oxo'     ;dx;     .;dxxxo:.               .;odxxx:             .dWk'         .dNx.  'o0O:         
///      .xNWNKKKKKXWWK:       'OWWX0000000000KNWWKo.          ,0WNd.     dWWd.    .oWMNXNWKc.            :0WWXNMMk.           :dxX0,      .,cllOXo:oooxkd,        
///     .xWWk,......lXMK;      ;XMK:. . .  ....':kNWK;        ,0MNo.      oWWd.    .oWMk':0MNo.          cXMXc'dWMx.          ,0KlxNd. .;dO00kd;cK0c:loxkOko:.     
///     cNM0'        oNMk.     ;XM0'             .lXM0'      ;0MNo.       oWWd.    .oWMx. ,0MNl         :KMX:  lWMx.         .dWx.'kkcd0Kxc'.   .kK:    .;dkO0d,   
///    ,KMX:         .kWWo.    ;XM0'              .kMNc     ;KMNo.        oWWd.    .oWWd.  ;KMXl       :KMXc   lWMx.         .ONc  ;kX0o.       .xXc     'kk::kKx,
///   .kWWo.          ,KMX:    ;XM0'              .OMNc    ;KMNo.         oWWd.    .oWMd.   ;KMXc     ;KMXc    lWMx.         .ONc.cKKddx:.      .OK;     ,00, .c00c
///   lNMO.            lNMO'   ;XM0'             .dNMO.   :KMMKocccccccccl0WM0l;.  .oWMx.    :KMXc   ;0MNl     lWMx.         .dNxlKO,.,x0Ol'    :Kk.     cXk'.:d0x;
///  ;KMK;             .xWWd.  ;XMXc..........';o0WWO,   ;0WWWWWWWWWWWWWWWMMMMW0,  .oWWd.     :XMXl,c0MNl.     lWMx.          ,0Xxc'    'lk0ko:;lx:.    ,OKookko,.
/// .kMNo               ,0MXc  .kWMWNNNNNXNNNNNWWXk:.    .,;;;;;;;;;;;;;,:OMWO:'   .oWMd.      :0WWWWWKc.      lWMx.           ;0Kc.      .':okOOOkkxdcck0l,:,.    
/// .co:.                ,ll,   .;lllloolllllllc;.                        'll'      'll,        .;cll;.        'll,            ,dOKx,        ;xd:,,;cox0k;         
///                                                                                                                           .d0lck0kc,.  ,xKk;..':dOkc.          
///                                                                                                                           .dNo..,lddllk0Oxddxkkxl,.            
///                                                                                                                            lXk;';cdO0ko,':lc:,.                
///                                                                                                                            'x0Okkdl:'.                         
///                                                                                                                             .,'..                               
/// This is a full featured AD4M client.
/// Provides all means of interacting with the AD4M executor / agent.
/// See help of commands for more information.
#[derive(Parser, Debug)]
#[command(author, version, verbatim_doc_comment)]
struct ClapApp {
    #[command(subcommand)]
    domain: Domain,

    /// Don't request/use capability token - provide empty string
    #[arg(short, long, action)]
    no_capability: bool,

    /// Override default executor URL look-up and provide custom URL
    #[arg(short, long, env = "AD4M_EXECUTOR_URL")]
    executor_url: Option<String>,

    /// Provide admin credential to gain all capabilities
    #[arg(short, long)]
    admin_credential: Option<String>,

    /// Permit a plaintext executor that is not on loopback.
    /// Applies to every command, including `login`.
    #[arg(long, global = true)]
    allow_insecure_remote: bool,
}

#[derive(Debug, Subcommand)]
enum Domain {
    /// Functions related to local agent / user
    Agent {
        #[command(subcommand)]
        command: AgentFunctions,
    },

    /// See, create, and manage Languages
    Languages {
        #[command(subcommand)]
        command: Option<LanguageFunctions>,
    },

    /// Add, remove and access Perspectives / add and remove links
    Perspectives {
        #[command(subcommand)]
        command: Option<PerspectiveFunctions>,
    },
    /// Publish perspectives as Neighbourhoods and join Neighbourhoods
    Neighbourhoods {
        #[command(subcommand)]
        command: NeighbourhoodFunctions,
    },
    /// Access various states of the local AD4M executor
    Runtime {
        #[command(subcommand)]
        command: RuntimeFunctions,
    },
    /// Create and get language expressions
    Expression {
        #[command(subcommand)]
        command: ExpressionFunctions,
    },
    /// Print the executor log
    Log,
    /// Join the HoloFuel (Unyt) network through the AD4M hosting index
    #[command(
        long_about = "Join HoloFuel through the AD4M hosting index.\n\nNew account:\n  ad4m unyt host-signup --email you@example.org\n  ad4m unyt verify-email --code 123456        # code from the signup email; --resend sends a new one\n  ad4m --admin-credential <credential> unyt join\n  ad4m --admin-credential <credential> unyt status\n\nExisting account:\n  ad4m unyt login --email you@example.org\n  ad4m --admin-credential <credential> unyt join\n  ad4m --admin-credential <credential> unyt status\n\nsignup, login, verify-email and delete-host talk only to the index. join and the wallet reads need the executor's admin credential, and join must run on the executor machine. request-proof is an advanced/debug step."
    )]
    Unyt {
        #[command(subcommand)]
        command: unyt::UnytFunctions,
    },

    /// Log in to an executor and store a token for that URL
    Login {
        /// Executor URL (`http://` or `ws://`)
        url: Option<String>,

        /// Email for a multi-user executor
        #[arg(long)]
        email: Option<String>,
    },
    /// Forget the stored token and remembered target (no server-side revocation).
    Logout { url: Option<String> },
    /// Admin and debug screens: executor status, perspectives, and links
    Tui,
}

/// The capability token for `domain`. `--admin-credential` wins, then
/// `--no-capability`. `lock`, `unlock`, and `generate` send a stored token
/// when there is one, and an empty token when there is not.
fn command_token(
    domain: &Domain,
    admin_credential: Option<&str>,
    no_capability: bool,
    stored: Option<&str>,
    loopback: bool,
    executor_url: &str,
) -> Result<String> {
    if let Some(admin_credential) = admin_credential {
        return Ok(admin_credential.to_string());
    }
    if no_capability {
        return Ok(String::new());
    }
    match domain {
        Domain::Log | Domain::Login { .. } | Domain::Logout { .. } => Ok(String::new()),
        Domain::Agent {
            command:
                AgentFunctions::Lock | AgentFunctions::Unlock { .. } | AgentFunctions::Generate { .. },
        } => Ok(stored.unwrap_or("").to_string()),
        _ => match stored {
            Some(token) => Ok(token.to_string()),
            None if loopback => Ok(String::new()),
            None => {
                bail!("No token stored for {executor_url}. Run `ad4m login {executor_url}`.")
            }
        },
    }
}

async fn get_ad4m_client(args: &ClapApp, domain: &Domain) -> Result<(Ad4mClient, String)> {
    let executor_url = normalize_base_url(&if let Some(custom_url) = args.executor_url.clone() {
        custom_url
    } else {
        crate::startup::get_executor_url()?
    });

    // Before the token is copied into the socket URL. `login` calls this
    // same function. Every command, including `tui`, comes through here.
    login::credential_transport(&executor_url, args.allow_insecure_remote)?;

    // `log` and `login` must not read the store: `stored_token` adopts and writes.
    // A credential a command presents is looked up under the executor's live
    // seed, read anonymously first — the URL may serve another universe now.
    let stored = if args.admin_credential.is_some() || args.no_capability {
        None
    } else {
        match domain {
            Domain::Log | Domain::Login { .. } | Domain::Logout { .. } => None,
            _ => login::verified_token(&executor_url).await?,
        }
    };
    let cap_token = command_token(
        domain,
        args.admin_credential.as_deref(),
        args.no_capability,
        stored.as_deref(),
        login::is_loopback(&executor_url),
        &executor_url,
    )?;

    let ad4m_client = Ad4mClient::connect(executor_url.clone(), cap_token)
        .await
        .with_context(|| format!("cannot connect to {executor_url}"))?;

    Ok((ad4m_client, executor_url))
}

#[tokio::main(flavor = "multi_thread")]
async fn main() -> Result<()> {
    dispatch(ClapApp::parse()).await
}

async fn dispatch(args: ClapApp) -> Result<()> {
    // `log` reads a local file. It does not open a socket, so a plaintext
    // remote URL must not refuse it: the transport check is for a credential
    // that is about to travel.
    if let Domain::Log = args.domain {
        return print_executor_log();
    }

    if let Domain::Unyt { command } = &args.domain {
        command.preflight()?;
        command.check_auth(args.admin_credential.as_deref(), args.no_capability)?;
        if command.needs_local_executor() {
            // unytJoin is local-only: refuse before the index registers a key and issues a proof.
            let url = match &args.executor_url {
                Some(url) => url.clone(),
                None => crate::startup::get_executor_url()?,
            };
            unyt::require_loopback_executor(&url)?;
        }
        if command.index_only() {
            if let Domain::Unyt { command } = args.domain {
                unyt::run(None, command).await?;
            }
            return Ok(());
        }
    }

    if let Domain::Logout { url } = &args.domain {
        let target = match url.as_deref().or(args.executor_url.as_deref()) {
            Some(url) => normalize_base_url(url),
            None => startup::get_executor_url()?,
        };
        ad4m_client::connect::TokenStore::new(startup::token_dir())
            .logout(&target, login::APP_NAME)?;
        println!("Logged out of {target}");
        return Ok(());
    }
    if let Domain::Login { url, email } = &args.domain {
        if url.is_none() && email.is_none() && args.admin_credential.is_none() {
            let target = match args.executor_url.as_deref() {
                Some(url) => normalize_base_url(url),
                None => startup::get_executor_url()?,
            };
            println!("Current target: {target}");
            return Ok(());
        }
        let Some(url) = url.as_deref().or(args.executor_url.as_deref()) else {
            if email.is_some() || args.admin_credential.is_some() {
                bail!("login with credentials needs an executor URL");
            }
            println!("Current target: {}", startup::get_executor_url()?);
            return Ok(());
        };
        return login::login(
            url,
            email.clone(),
            args.admin_credential.as_deref(),
            args.allow_insecure_remote,
        )
        .await;
    }

    let (ad4m_client, executor_url) = get_ad4m_client(&args, &args.domain).await?;

    match args.domain {
        Domain::Login { .. } | Domain::Logout { .. } => unreachable!("login returns above"),
        Domain::Agent { command } => agent::run(ad4m_client, command).await?,
        Domain::Languages { command } => languages::run(ad4m_client, command).await?,
        Domain::Perspectives { command } => perspectives::run(ad4m_client, command).await?,
        Domain::Neighbourhoods { command } => neighbourhoods::run(ad4m_client, command).await?,
        Domain::Runtime { command } => runtime::run(ad4m_client, command).await?,
        Domain::Expression { command } => expression::run(ad4m_client, command).await?,
        Domain::Unyt { command } => unyt::run(Some(ad4m_client), command).await?,
        Domain::Tui => {
            let auth = if args.admin_credential.is_some() {
                "admin credential (--admin-credential)".to_string()
            } else if args.no_capability {
                "none (--no-capability)".to_string()
            } else if login::verified_token(&executor_url).await?.is_some() {
                "stored token (ad4m login)".to_string()
            } else {
                "none (loopback without a stored token)".to_string()
            };
            let cli =
                tui::admin::CliSettings::collect(&executor_url, auth, args.allow_insecure_remote);
            tui::run(ad4m_client, executor_url, cli).await?;
        }
        Domain::Log => unreachable!("log returns above"),
    }

    Ok(())
}

fn print_executor_log() -> Result<()> {
    let file = executor_data_path().join("ad4m.log");
    let log = std::fs::read_to_string(file.clone()).with_context(|| {
        format!(
            "Could not read log file `{}`!\nIs AD4M executor running?",
            file.display()
        )
    })?;
    println!("{}", log);
    Ok(())
}

#[cfg(test)]
mod client_transport_tests {
    use super::*;
    use crate::agent::AgentFunctions;
    use crate::login::transport_probe;
    use crate::runtime::RuntimeFunctions;
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::Arc;
    use std::time::Duration;
    use tokio::io::AsyncReadExt;

    const SECRET: &str = "admin-secret-should-not-travel";
    /// The seed hash the fixtures' token keys are written under.
    const SEED: &str = "sha256:test-seed";

    struct TokenDirGuard {
        previous: Option<std::ffi::OsString>,
    }

    impl TokenDirGuard {
        fn set(path: &std::path::Path) -> Self {
            let previous = std::env::var_os("AD4M_TOKEN_DIR");
            std::env::set_var("AD4M_TOKEN_DIR", path);
            Self { previous }
        }
    }

    impl Drop for TokenDirGuard {
        fn drop(&mut self) {
            match self.previous.take() {
                Some(value) => std::env::set_var("AD4M_TOKEN_DIR", value),
                None => std::env::remove_var("AD4M_TOKEN_DIR"),
            }
        }
    }

    async fn hold_token_dir() -> (
        tokio::sync::MutexGuard<'static, ()>,
        tempfile::TempDir,
        TokenDirGuard,
    ) {
        let lock = transport_probe::token_dir_lock().await;
        let dir = tempfile::tempdir().unwrap();
        let guard = TokenDirGuard::set(dir.path());
        transport_probe::reset();
        (lock, dir, guard)
    }

    fn runtime_app(url: &str, admin: Option<&str>, allow: bool) -> ClapApp {
        ClapApp {
            domain: Domain::Runtime {
                command: RuntimeFunctions::Info,
            },
            no_capability: false,
            executor_url: Some(url.to_string()),
            admin_credential: admin.map(str::to_string),
            allow_insecure_remote: allow,
        }
    }

    async fn connect_error(app: &ClapApp) -> String {
        match tokio::time::timeout(Duration::from_secs(3), get_ad4m_client(app, &app.domain)).await
        {
            Ok(Err(err)) => err.to_string(),
            Ok(Ok(_)) => panic!("connected to {app:?}"),
            Err(_) => panic!("blocked on a socket instead of returning"),
        }
    }

    fn assert_shared_check(allow: bool) {
        assert_eq!(
            transport_probe::calls(),
            1,
            "get_ad4m_client did not call the shared transport check"
        );
        assert_eq!(transport_probe::last_allow(), allow);
    }

    /// Explicit `--admin-credential` to a plaintext remote must not open a socket.
    #[tokio::test]
    async fn explicit_admin_remote_plaintext_is_refused() {
        let (_lock, _dir, _guard) = hold_token_dir().await;
        let app = runtime_app("http://203.0.113.55:9", Some(SECRET), false);
        let msg = connect_error(&app).await;
        assert!(
            msg.contains("plaintext"),
            "expected a plaintext refusal, got {msg}"
        );
        assert!(
            !msg.contains(SECRET),
            "the admin credential leaked into the error: {msg}"
        );
        assert_shared_check(false);
    }

    /// A token stored for that URL must not travel over plaintext either.
    #[tokio::test]
    async fn stored_token_remote_plaintext_is_refused() {
        let (_lock, dir, _guard) = hold_token_dir().await;
        let url = "http://203.0.113.55:9";
        ad4m_client::connect::TokenStore::new(dir.path())
            .set_token(url, SEED, crate::login::APP_NAME, SECRET)
            .unwrap();
        let app = runtime_app(url, None, false);
        let msg = connect_error(&app).await;
        assert!(
            msg.contains("plaintext"),
            "expected a plaintext refusal, got {msg}"
        );
        assert!(
            !msg.contains(SECRET),
            "the stored token leaked into the error: {msg}"
        );
        assert_shared_check(false);
    }

    /// Loopback plaintext is still allowed, and the credential may be dialed.
    #[tokio::test]
    async fn loopback_plaintext_is_allowed() {
        let (_lock, _dir, _guard) = hold_token_dir().await;
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = listener.local_addr().unwrap().port();
        let seen = Arc::new(AtomicBool::new(false));
        let seen_task = Arc::clone(&seen);
        let secret = SECRET.to_string();
        tokio::spawn(async move {
            let accepted = tokio::time::timeout(Duration::from_secs(2), listener.accept()).await;
            let Ok(Ok((mut sock, _))) = accepted else {
                return;
            };
            let mut got = String::new();
            let deadline = tokio::time::Instant::now() + Duration::from_secs(1);
            while tokio::time::Instant::now() < deadline {
                let mut buf = [0u8; 1024];
                match tokio::time::timeout(Duration::from_millis(200), sock.read(&mut buf)).await {
                    Ok(Ok(0)) | Ok(Err(_)) | Err(_) => break,
                    Ok(Ok(n)) => {
                        got.push_str(&String::from_utf8_lossy(&buf[..n]));
                        if got.contains(&secret) {
                            seen_task.store(true, Ordering::SeqCst);
                            break;
                        }
                    }
                }
            }
        });

        let app = runtime_app(&format!("http://127.0.0.1:{port}"), Some(SECRET), false);
        let msg = connect_error(&app).await;
        assert!(!msg.contains("plaintext"), "loopback was refused: {msg}");
        assert!(
            !msg.contains(SECRET),
            "credential leaked into the error: {msg}"
        );
        assert!(
            seen.load(Ordering::SeqCst),
            "loopback did not dial the admin credential: {msg}"
        );
        assert_shared_check(false);
    }

    /// TLS to a non-loopback host is allowed. `0.0.0.0` is not loopback; the dial is refused at once.
    #[tokio::test]
    async fn tls_remote_is_allowed() {
        let (_lock, _dir, _guard) = hold_token_dir().await;
        let app = runtime_app("https://0.0.0.0:1", Some(SECRET), false);
        let msg = connect_error(&app).await;
        assert!(
            !msg.contains("plaintext"),
            "TLS was refused as plaintext: {msg}"
        );
        assert!(
            !msg.contains(SECRET),
            "credential leaked into the error: {msg}"
        );
        assert_shared_check(false);
    }

    /// The global flag lets an explicit admin credential dial plaintext.
    #[tokio::test]
    async fn allow_insecure_remote_lets_explicit_admin_dial_plaintext() {
        let (_lock, _dir, _guard) = hold_token_dir().await;
        let app = runtime_app("http://0.0.0.0:1", Some(SECRET), true);
        let msg = connect_error(&app).await;
        assert!(
            !msg.contains("plaintext"),
            "the flag did not permit plaintext: {msg}"
        );
        assert!(
            !msg.contains(SECRET),
            "credential leaked into the error: {msg}"
        );
        assert_shared_check(true);
    }

    /// `ad4m log` reads `ad4m.log` in the executor's default data folder (`~/.ad4m`, or the
    /// folder of the universe this build belongs to). A plaintext remote URL must not
    /// refuse it, and the command must not dial.
    #[tokio::test]
    async fn log_reads_the_file_without_connecting() {
        let (_lock, _dir, _guard) = hold_token_dir().await;
        let home = tempfile::tempdir().unwrap();
        let previous = std::env::var_os("HOME");
        std::env::set_var("HOME", home.path());
        let log_dir = executor_data_path();
        assert!(log_dir.starts_with(home.path()));
        std::fs::create_dir_all(&log_dir).unwrap();
        std::fs::write(log_dir.join("ad4m.log"), "hello-from-log\n").unwrap();
        let app = ClapApp {
            domain: Domain::Log,
            no_capability: false,
            executor_url: Some("http://203.0.113.55:9".to_string()),
            admin_credential: Some(SECRET.to_string()),
            allow_insecure_remote: false,
        };
        let result = tokio::time::timeout(Duration::from_secs(3), dispatch(app)).await;
        match previous {
            Some(value) => std::env::set_var("HOME", value),
            None => std::env::remove_var("HOME"),
        }
        match result {
            Ok(Ok(())) => {}
            Ok(Err(err)) => panic!("log failed: {err}"),
            Err(_) => panic!("log blocked on a socket"),
        }
        assert_eq!(transport_probe::calls(), 0, "log ran the transport check");
    }

    #[test]
    fn allow_insecure_remote_is_a_global_flag() {
        for argv in [
            vec!["ad4m", "--allow-insecure-remote", "runtime", "info"],
            vec!["ad4m", "runtime", "--allow-insecure-remote", "info"],
            vec!["ad4m", "runtime", "info", "--allow-insecure-remote"],
            vec![
                "ad4m",
                "--allow-insecure-remote",
                "login",
                "http://203.0.113.55:9",
            ],
            vec![
                "ad4m",
                "login",
                "http://203.0.113.55:9",
                "--allow-insecure-remote",
            ],
        ] {
            let app = ClapApp::try_parse_from(&argv).unwrap_or_else(|err| {
                panic!("failed to parse {argv:?}: {err}");
            });
            assert!(app.allow_insecure_remote, "flag was not set for {argv:?}");
        }
        let app = ClapApp::try_parse_from(["ad4m", "runtime", "info"]).unwrap();
        assert!(!app.allow_insecure_remote);
    }

    #[test]
    fn lock_unlock_and_generate_send_a_stored_token() {
        let url = "https://remote.example:12000";
        let stored = Some("session-token");
        let commands = [
            AgentFunctions::Lock,
            AgentFunctions::Unlock {
                passphrase: None,
                holochain: None,
            },
            AgentFunctions::Generate { passphrase: None },
        ];
        for command in commands {
            let token =
                command_token(&Domain::Agent { command }, None, false, stored, false, url).unwrap();
            assert_eq!(token, "session-token", "a stored token must be sent");
        }
        let empty = command_token(
            &Domain::Agent {
                command: AgentFunctions::Lock,
            },
            None,
            false,
            None,
            false,
            url,
        )
        .unwrap();
        assert_eq!(empty, "", "no stored token stays an empty token");
        let admin = command_token(
            &Domain::Agent {
                command: AgentFunctions::Lock,
            },
            Some("admin-credential"),
            false,
            stored,
            false,
            url,
        )
        .unwrap();
        assert_eq!(admin, "admin-credential");
        let err = command_token(
            &Domain::Runtime {
                command: RuntimeFunctions::Info,
            },
            None,
            false,
            None,
            false,
            url,
        )
        .unwrap_err();
        assert!(
            err.to_string().contains("No token stored"),
            "a remote command with no token still refuses: {err}"
        );
    }
}

#[cfg(test)]
mod command_tests {
    use super::*;

    #[test]
    fn allow_insecure_remote_reaches_tui() {
        for argv in [
            ["ad4m", "--allow-insecure-remote", "tui"],
            ["ad4m", "tui", "--allow-insecure-remote"],
        ] {
            let app = ClapApp::try_parse_from(argv).unwrap();
            assert!(app.allow_insecure_remote);
            assert!(matches!(app.domain, Domain::Tui));
        }
    }

    #[test]
    fn tui_is_a_command() {
        let app = ClapApp::try_parse_from(["ad4m", "tui"]).unwrap();
        assert!(matches!(app.domain, Domain::Tui));
    }
}

#[cfg(test)]
mod tests {
    // Lives here, not in unyt.rs: unyt.rs is also compiled into the `ad4m-executor`
    // binary, whose `ClapApp` has no `unyt` subcommand.
    #[test]
    fn unyt_help_shows_the_new_and_existing_account_flows() {
        use clap::Parser;
        let help = super::ClapApp::try_parse_from(["ad4m", "unyt", "--help"])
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
}

/// `perspectives.rs`: that module is in the `ad4m-executor` binary too, which has no `ClapApp`.
#[cfg(test)]
mod add_link_order_tests {
    #[test]
    fn add_link_documented_examples_match_parser() {
        use clap::Parser;

        for (documentation, expected_source, expected_target, expected_predicate) in [
            (
                include_str!("../README.md"),
                "<source>",
                "<target>",
                "<predicate>",
            ),
            (
                include_str!("../../docs-src/pages/developer-guides/cli.mdx"),
                "Alice",
                "Bob",
                "knows",
            ),
        ] {
            let example = documentation
                .lines()
                .find(|line| line.starts_with("ad4m perspectives add-link "))
                .unwrap();
            let args = example.split_whitespace().map(|arg| arg.trim_matches('"'));
            let app = crate::ClapApp::try_parse_from(args).unwrap();
            let crate::Domain::Perspectives {
                command:
                    Some(crate::perspectives::PerspectiveFunctions::AddLink {
                        id,
                        source,
                        target,
                        predicate,
                        status,
                    }),
            } = app.domain
            else {
                panic!("expected add-link command");
            };
            assert_eq!(id, "<perspective-UUID>");
            assert_eq!(source, expected_source);
            assert_eq!(target, expected_target);
            assert_eq!(predicate.as_deref(), Some(expected_predicate));
            assert_eq!(status, None);
        }
    }

    #[test]
    fn add_link_help_matches_positional_order() {
        use clap::Parser;

        let help = crate::ClapApp::try_parse_from(["ad4m", "perspectives", "add-link", "--help"])
            .unwrap_err();
        assert_eq!(help.kind(), clap::error::ErrorKind::DisplayHelp);
        assert!(help
            .to_string()
            .contains("<ID> <SOURCE> <TARGET> [PREDICATE] [STATUS]"));

        let app = crate::ClapApp::try_parse_from([
            "ad4m",
            "perspectives",
            "add-link",
            "id",
            "source",
            "target",
        ])
        .unwrap();
        let crate::Domain::Perspectives {
            command:
                Some(crate::perspectives::PerspectiveFunctions::AddLink {
                    source,
                    target,
                    predicate,
                    status,
                    ..
                }),
        } = app.domain
        else {
            panic!("expected add-link command");
        };
        assert_eq!(source, "source");
        assert_eq!(target, "target");
        assert_eq!(predicate, None);
        assert_eq!(status, None);
    }
}
