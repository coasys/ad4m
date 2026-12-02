#![allow(dead_code)]

#[cfg(not(target_env = "msvc"))]
#[global_allocator]
static GLOBAL: tikv_jemallocator::Jemalloc = tikv_jemallocator::Jemalloc;

// Tune jemalloc to return freed memory to the OS more aggressively. jemalloc
// reads `MALLOC_CONF` (or, with tikv-jemallocator's prefixed symbols on
// macOS/Linux, `_RJEM_MALLOC_CONF`) at process start. With the defaults,
// peak allocations from bursty work — most notably SPARQL queries that
// materialise the full link set into a Vec<DecoratedLinkExpression> — sit
// in jemalloc arenas indefinitely, inflating RSS even after the Rust-side
// memory has been dropped. The wind tunnel was attributing this to a leak:
// RSS would step up ~5–7 MB per query and never come back down within the
// monitor window.
//
// jemalloc reads its config on first allocation, which happens before
// main(), so the only reliable way to apply this from the binary itself
// is to override the static `malloc_conf` symbol that jemalloc looks up
// at init time. With tikv-jemallocator the symbol is exposed as
// `_rjem_malloc_conf` on prefixed builds (default on macOS/Linux).
//
// Operators / test harnesses can override these defaults by exporting
// `_RJEM_MALLOC_CONF=...` (or `MALLOC_CONF=...` on unprefixed builds)
// before launching ad4m-executor.
//
// - background_thread:true   purge runs on a background thread
// - dirty_decay_ms:1000      release dirty pages 10× faster than default
// - muzzy_decay_ms:1000      same for muzzy pages
#[cfg(not(target_env = "msvc"))]
#[allow(non_upper_case_globals)]
#[export_name = "_rjem_malloc_conf"]
pub static _rjem_malloc_conf: Option<&'static [u8]> =
    Some(b"background_thread:true,dirty_decay_ms:1000,muzzy_decay_ms:1000\0");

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
mod identity;
mod startup;
mod util;

mod agent;
mod bootstrap_publish;
mod dev;
mod expression;
mod languages;
mod neighbourhoods;
mod perspectives;
mod repl;
mod run_config;
mod runtime;
mod storage;

use anyhow::Result;
use clap::{Parser, Subcommand};
use dev::DevFunctions;
use run_config::{process_env, ResolvedRun, RunArgs};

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
    #[arg(short, long)]
    executor_url: Option<String>,

    /// Provide admin credential to gain all capabilities
    #[arg(short, long)]
    admin_credential: Option<String>,
}

#[derive(Debug, Subcommand)]
enum Domain {
    /// Print the executor log
    Log,
    Dev {
        #[command(subcommand)]
        command: DevFunctions,
    },
    Init {
        #[arg(short, long, action)]
        data_path: Option<String>,
        #[arg(short, long, action)]
        network_bootstrap_seed: Option<String>,
        /// The did:scid of the identity that operates this executor. Recorded only while the
        /// data folder has no operator; another identity never replaces it (only the recorded
        /// operator can). On a data folder already initialized, only the operator is recorded
        /// (the seed stays, unless --network-bootstrap-seed is given too). The operator is
        /// recorded in this data folder: give `init` the same --data-path that `run` uses.
        #[arg(long)]
        operator: Option<String>,
    },
    /// Join an identity: claim an offer link (or offer string) its app opened, show the match
    /// code, and wait until the app confirms. Needs the operator's admin credential
    /// (`--admin-credential` or AD4M_ADMIN_CREDENTIAL) and an operator recorded with
    /// `init --operator` (a `--custody-channel` executor at its first run needs none).
    Claim {
        /// The offer link (`https://coasys.id/o#coasys:offer:1:…`) or the offer string.
        offer: String,
        /// A name for this executor the app shows on its confirm card.
        #[arg(long)]
        hint: Option<String>,
        /// Claim and print the match code, without waiting for the confirmation.
        #[arg(long, action)]
        no_wait: bool,
    },
    Run(RunArgs),
    /// Give this executor a new main wallet key (a revoked server links again with it). Runs
    /// only on the executor's own machine: it reaches the executor on a loopback address with
    /// the admin credential from AD4M_ADMIN_CREDENTIAL_FILE (or --admin-credential,
    /// AD4M_ADMIN_CREDENTIAL). The old key stays for history.
    Rekey,
    /// Show this executor's device string and its QR code for an app to scan (for a server
    /// with no address an app can reach). The executor reads its pre-join inbox for 5 minutes;
    /// once it claimed the offer the app sent, this prints the identity and the match code, and waits
    /// until the app confirms. Runs only on the executor's own machine, with the admin
    /// credential (as `rekey`), and needs an operator recorded with `init --operator` (a
    /// `--custody-channel` executor at its first run needs none).
    LinkCode,
    /// Inspect the settings `run` would start with
    Config {
        #[command(subcommand)]
        command: ConfigCommand,
    },
    /// The operator secret that encrypts this executor's data at rest: make one, unlock a
    /// sealed executor with it, or read the storage status
    Storage {
        #[command(subcommand)]
        command: storage::StorageCommand,
    },
    /// Local AI without a running executor
    LocalAi {
        #[command(subcommand)]
        command: LocalAiCommand,
    },
}

#[derive(Debug, Subcommand)]
enum LocalAiCommand {
    /// Download the runtimes and models `ai.localInstall` would, into a store, and keep the
    /// selection in a state directory, starting nothing (the Docker image's INCLUDE_MODELS).
    /// An executor with that store (`local_ai_dir`) and that state (`<app data>/local-ai`)
    /// starts them with no download.
    Install {
        /// The store of runtimes and models.
        #[arg(long)]
        store: std::path::PathBuf,
        /// Where the selection goes.
        #[arg(long)]
        state: std::path::PathBuf,
        /// cpu, cuda, metal, vulkan or rocm. Default: the best one detected here.
        #[arg(long, value_parser = parse_device)]
        device: Option<rust_executor::ai_service::local::hardware::Backend>,
        /// The services, comma-separated: llm, embeddings, stt. Default: every one the plan
        /// offers.
        #[arg(long, value_delimiter = ',', value_parser = parse_service)]
        services: Option<Vec<rust_executor::ai_service::local::data::Service>>,
    },
}

fn parse_device(
    value: &str,
) -> Result<rust_executor::ai_service::local::hardware::Backend, String> {
    serde_json::from_value(serde_json::Value::String(value.to_string()))
        .map_err(|_| format!("`{value}` is not a device: cpu, cuda, metal, vulkan or rocm"))
}

fn parse_service(value: &str) -> Result<rust_executor::ai_service::local::data::Service, String> {
    serde_json::from_value(serde_json::Value::String(value.to_string()))
        .map_err(|_| format!("`{value}` is not a service: llm, embeddings or stt"))
}

/// `local-ai install`: the download, its progress on stdout (one line per item per 10 %).
async fn local_ai_install(
    store: std::path::PathBuf,
    state: std::path::PathBuf,
    device: Option<rust_executor::ai_service::local::hardware::Backend>,
    services: Option<Vec<rust_executor::ai_service::local::data::Service>>,
) -> Result<()> {
    let last = std::sync::Mutex::new(None::<(String, u64)>);
    rust_executor::ai_service::local::install_into(store, state, device, services, move |step| {
        let item = step.item.unwrap_or_default();
        let percent = (step.item_done_bytes * 100)
            .checked_div(step.item_total_bytes)
            .unwrap_or(0);
        let mut last = last.lock().unwrap_or_else(|p| p.into_inner());
        if last
            .as_ref()
            .is_some_and(|(i, p)| *i == item && percent / 10 == p / 10)
        {
            return;
        }
        println!("local AI: {} {item} {percent}%", step.phase);
        *last = Some((item, percent));
    })
    .await
}

#[derive(Debug, Subcommand)]
enum ConfigCommand {
    /// Print the merged settings (config file < AD4M_* env < flags) as JSON,
    /// with every secret replaced by "<redacted>". Takes the flags of `run`.
    Print(RunArgs),
}

/// `storage unlock`: refuses a secret given as an argument or in the environment, reads it from
/// the terminal, and prints what the executor answered.
async fn storage_unlock(
    executor_url: Option<String>,
    admin_credential: Option<String>,
    given: &[String],
) -> Result<()> {
    storage::refuse_given_secret("unlock", given, process_env)?;
    let executor_url = match executor_url {
        Some(url) => url,
        None => startup::get_executor_url()?,
    };
    let token = identity::admin_credential(admin_credential, process_env)?;
    let secret = storage::read_secret_from_terminal("Storage secret")?;
    println!("{}", storage::unlock(&executor_url, &token, &secret).await?);
    Ok(())
}

/// `storage rotate-secret`: refuses a secret given as an argument or in the environment, reads
/// the current secret and the new one (twice) from the terminal, and prints the fingerprints.
async fn storage_rotate_secret(
    executor_url: Option<String>,
    admin_credential: Option<String>,
    given: &[String],
) -> Result<()> {
    storage::refuse_given_secret("rotate-secret", given, process_env)?;
    let executor_url = match executor_url {
        Some(url) => url,
        None => startup::get_executor_url()?,
    };
    let token = identity::admin_credential(admin_credential, process_env)?;
    let current = storage::read_secret_from_terminal("Current storage secret")?;
    let new = storage::read_secret_from_terminal("New storage secret")?;
    let confirmed = storage::read_secret_from_terminal("New storage secret again")?;
    println!(
        "{}",
        storage::rotate_secret(&executor_url, &token, &current, &new, &confirmed).await?
    );
    Ok(())
}

/// The exit code for a command line clap does not run: 0 for `--help` and `--version`, else 78
/// (`ExitReason::ConfigRefused`), as for a refused config file: an invalid flag or `AD4M_*`
/// variable fails the same way at every start, so a supervisor does not retry it.
fn command_line_exit_code(error: &clap::Error) -> i32 {
    match error.kind() {
        clap::error::ErrorKind::DisplayHelp | clap::error::ErrorKind::DisplayVersion => 0,
        _ => rust_executor::exit::ExitReason::ConfigRefused.code(),
    }
}

#[tokio::main(flavor = "multi_thread")]
async fn main() -> Result<()> {
    // Before anything holds a key: no core file, no debugger attach.
    #[cfg(unix)]
    if let Err(e) = rust_executor::exit::forbid_core_dumps() {
        eprintln!("Cannot turn off core dumps: {e}");
        std::process::exit(1);
    }
    let args = ClapApp::try_parse().unwrap_or_else(|e| {
        let code = command_line_exit_code(&e);
        let _ = e.print();
        std::process::exit(code);
    });

    if let Domain::Dev { command } = args.domain {
        dev::run(command).await?;
        return Ok(());
    };

    if let Domain::Init {
        data_path,
        network_bootstrap_seed,
        operator,
    } = args.domain
    {
        let with_operator = operator.is_some();
        let done = identity::init_with_operator(
            data_path,
            network_bootstrap_seed,
            operator.as_deref(),
            |data_path, seed| {
                rust_executor::init::init(data_path, seed)
                    .map_err(|e| anyhow::anyhow!("Failed to initialize AD4M executor: {e}"))?;
                println!("Successfully initialized AD4M executor!");
                Ok(())
            },
        );
        if let Err(e) = done {
            eprintln!("{e}");
            std::process::exit(1);
        }
        if with_operator {
            // The device key comes with the agent (`agent.generate`, after `run`), and only a
            // running executor reads its pre-join inbox: the device string comes from there.
            println!(
                "To link it: start it (`ad4m-executor run`), then claim an offer with \
                 `ad4m-executor claim <link>`, or show its device string and QR code with \
                 `ad4m-executor link-code`."
            );
        }
        return Ok(());
    };

    if let Domain::Claim {
        offer,
        hint,
        no_wait,
    } = args.domain
    {
        let executor_url = match args.executor_url {
            Some(url) => url,
            None => startup::get_executor_url()?,
        };
        // No credential: an executor started with --insecure-no-admin-credential, where the
        // empty token on loopback is the operator.
        let token = args
            .admin_credential
            .or_else(|| std::env::var("AD4M_ADMIN_CREDENTIAL").ok())
            .unwrap_or_default();
        if let Err(e) = identity::claim(&executor_url, &token, &offer, hint, no_wait).await {
            eprintln!("{e}");
            std::process::exit(1);
        }
        return Ok(());
    }

    if let Domain::Rekey = args.domain {
        let executor_url = match args.executor_url {
            Some(url) => url,
            None => startup::get_executor_url()?,
        };
        let rekeyed = match identity::admin_credential(args.admin_credential, |name| {
            std::env::var(name).ok()
        }) {
            Ok(token) => identity::rekey(&executor_url, &token).await,
            Err(e) => Err(e),
        };
        if let Err(e) = rekeyed {
            eprintln!("{e}");
            std::process::exit(1);
        }
        return Ok(());
    }

    if let Domain::LinkCode = args.domain {
        let executor_url = match args.executor_url {
            Some(url) => url,
            None => startup::get_executor_url()?,
        };
        let shown = match identity::admin_credential(args.admin_credential, |name| {
            std::env::var(name).ok()
        }) {
            Ok(token) => identity::link_code(&executor_url, &token).await,
            Err(e) => Err(e),
        };
        if let Err(e) = shown {
            eprintln!("{e}");
            std::process::exit(1);
        }
        return Ok(());
    }

    if let Domain::Storage { command } = args.domain {
        let done = match command {
            storage::StorageCommand::NewSecret => {
                println!("{}", &*storage::new_secret_text());
                Ok(())
            }
            storage::StorageCommand::Unlock { given } => {
                storage_unlock(args.executor_url, args.admin_credential, &given).await
            }
            storage::StorageCommand::RotateSecret { given } => {
                storage_rotate_secret(args.executor_url, args.admin_credential, &given).await
            }
            storage::StorageCommand::Reset { data_path, confirm } => {
                let data_dir = data_path.unwrap_or_else(startup::executor_data_path);
                storage::reset(&data_dir, confirm.as_deref()).map(|text| println!("{text}"))
            }
            storage::StorageCommand::Status => {
                async {
                    let executor_url = match args.executor_url {
                        Some(url) => url,
                        None => startup::get_executor_url()?,
                    };
                    let token = identity::admin_credential(args.admin_credential, process_env)?;
                    println!("{}", storage::status(&executor_url, &token).await?);
                    Ok(())
                }
                .await
            }
        };
        if let Err(e) = done {
            eprintln!("{e:#}");
            std::process::exit(1);
        }
        return Ok(());
    }

    if let Domain::Config {
        command: ConfigCommand::Print(run_args),
    } = args.domain
    {
        let resolved = run_args.resolve(process_env)?;
        println!(
            "{}",
            serde_json::to_string_pretty(&resolved.redacted_json())?
        );
        return Ok(());
    }

    if let Domain::LocalAi {
        command:
            LocalAiCommand::Install {
                store,
                state,
                device,
                services,
            },
    } = args.domain
    {
        if let Err(e) = local_ai_install(store, state, device, services).await {
            eprintln!("Local AI install failed: {e:#}");
            std::process::exit(1);
        }
        println!("Local AI installed.");
        return Ok(());
    }

    if let Domain::Run(run_args) = args.domain {
        // A config the executor refuses exits 78 (`ExitReason::ConfigRefused`): a supervisor
        // does not retry it.
        let refused = |message: String| -> ! {
            eprintln!("{message}");
            exit(rust_executor::exit::ExitReason::ConfigRefused.code());
        };
        let ResolvedRun {
            mut config,
            unlock_passphrase,
        } = run_args
            .resolve(process_env)
            .unwrap_or_else(|e| refused(format!("{e:#}")));
        let mut checked = config.clone();
        checked.prepare();
        if let Err(message) = checked.check_admin_credential() {
            refused(message);
        }
        // The custody credential is the first line of stdin, read here before anything else
        // reads stdin: never the environment or a flag, which other processes (and the admin
        // credential's host file reads) can see. Only that line leaves the process's buffered
        // stdin; `--watch-stdin`'s watcher reads on from the same buffer.
        if config.custody_channel == Some(true) {
            let read = rust_executor::config::read_custody_credential(
                &mut std::io::stdin().lock(),
                &checked.admin_credential,
            );
            config.custody_credential = Some(read.unwrap_or_else(|message| refused(message)));
        }
        drop(checked);
        let startup = tokio::spawn(async move { rust_executor::run(config).await }).await;
        // Exit 1 when the REST API fails (e.g. the port is taken), instead of
        // running on with no API.
        match startup {
            Ok(api_thread) => rust_executor::exit_when_api_fails(api_thread),
            Err(e) => {
                eprintln!("rust_executor::run panicked during startup: {e}");
                exit(1);
            }
        }
        if let Some(passphrase) = unlock_passphrase {
            tokio::spawn(rust_executor::unlock_agent_at_startup(passphrase));
        }

        // SIGINT and SIGTERM are handled by `rust_executor::run`, which shuts down within a
        // deadline. Do not install another handler here: one replaces the other, and the
        // `ctrlc` handler that used to sit here printed to stdout first, which panics once the
        // launcher holding the other end of the pipe is gone, so the executor then ignored
        // every signal but SIGKILL.
        use std::process::exit;
        use std::time::Duration;
        use tokio::time::sleep;

        loop {
            sleep(Duration::from_secs(2)).await;
        }
    };

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::run_config::tests::lock_env;

    fn run_admin_credential(argv: &[&str]) -> Option<String> {
        let app = ClapApp::try_parse_from(argv).expect("argv parses");
        match app.domain {
            Domain::Run(run) => run.admin_credential,
            other => panic!("expected the run subcommand, got {other:?}"),
        }
    }

    /// `--admin-credential` on the command line is visible in `ps` and shell
    /// history, so the documented way to pass it is the environment. Both
    /// must land in the same field, the explicit flag winning when both are
    /// set.
    #[test]
    fn run_reads_the_admin_credential_from_the_environment() {
        let _env = lock_env();
        std::env::set_var("AD4M_ADMIN_CREDENTIAL", "from-env");
        assert_eq!(
            run_admin_credential(&["ad4m-executor", "run"]).as_deref(),
            Some("from-env")
        );
        assert_eq!(
            run_admin_credential(&["ad4m-executor", "run", "--admin-credential", "from-flag"])
                .as_deref(),
            Some("from-flag"),
            "an explicit flag overrides the environment"
        );
        std::env::remove_var("AD4M_ADMIN_CREDENTIAL");
        assert_eq!(
            run_admin_credential(&["ad4m-executor", "run"]),
            None,
            "no flag and no variable means no credential"
        );
    }

    fn run_insecure_no_admin_credential(argv: &[&str]) -> bool {
        let app = ClapApp::try_parse_from(argv).expect("argv parses");
        match app.domain {
            Domain::Run(run) => run.insecure_no_admin_credential,
            other => panic!("expected the run subcommand, got {other:?}"),
        }
    }

    /// The testing flag is off unless set on the command line or through
    /// AD4M_INSECURE_NO_ADMIN_CREDENTIAL with a truthy value.
    #[test]
    fn run_reads_the_testing_flag_from_argv_and_environment() {
        let _env = lock_env();
        std::env::remove_var("AD4M_INSECURE_NO_ADMIN_CREDENTIAL");
        assert!(!run_insecure_no_admin_credential(&["ad4m-executor", "run"]));
        assert!(run_insecure_no_admin_credential(&[
            "ad4m-executor",
            "run",
            "--insecure-no-admin-credential"
        ]));
        std::env::set_var("AD4M_INSECURE_NO_ADMIN_CREDENTIAL", "true");
        assert!(run_insecure_no_admin_credential(&["ad4m-executor", "run"]));
        std::env::set_var("AD4M_INSECURE_NO_ADMIN_CREDENTIAL", "false");
        assert!(!run_insecure_no_admin_credential(&["ad4m-executor", "run"]));
        std::env::remove_var("AD4M_INSECURE_NO_ADMIN_CREDENTIAL");
    }

    /// An "off" variable leaves the mode off. Anything but `true` never
    /// enables it; unknown values are rejected. An empty variable is an
    /// error that names it, as for every other `AD4M_<FLAG>`.
    #[test]
    fn only_true_enables_the_testing_flag() {
        let _env = lock_env();
        for off in ["0", "false", "no", "off"] {
            std::env::set_var("AD4M_INSECURE_NO_ADMIN_CREDENTIAL", off);
            assert!(
                !run_insecure_no_admin_credential(&[
                    "ad4m-executor",
                    "run",
                    "--admin-credential",
                    "secret"
                ]),
                "{off:?}"
            );
        }
        for invalid in ["1", "TRUE", "yes"] {
            std::env::set_var("AD4M_INSECURE_NO_ADMIN_CREDENTIAL", invalid);
            assert!(
                ClapApp::try_parse_from(["ad4m-executor", "run"]).is_err(),
                "{invalid:?}"
            );
        }
        std::env::set_var("AD4M_INSECURE_NO_ADMIN_CREDENTIAL", "");
        let err = ClapApp::try_parse_from(["ad4m-executor", "run", "--admin-credential", "secret"])
            .expect_err("an empty variable is an error");
        assert!(
            err.to_string()
                .contains("AD4M_INSECURE_NO_ADMIN_CREDENTIAL is set but empty"),
            "{err}"
        );
        std::env::remove_var("AD4M_INSECURE_NO_ADMIN_CREDENTIAL");
        assert!(!run_insecure_no_admin_credential(&[
            "ad4m-executor",
            "run",
            "--insecure-no-admin-credential=false"
        ]));
        assert!(run_insecure_no_admin_credential(&[
            "ad4m-executor",
            "run",
            "--insecure-no-admin-credential",
            "--localhost",
            "true"
        ]));
    }

    /// The help text must not echo the variable's value.
    #[test]
    fn run_help_hides_the_environment_value() {
        let _env = lock_env();
        std::env::set_var("AD4M_ADMIN_CREDENTIAL", "s3cret-value");
        let err = ClapApp::try_parse_from(["ad4m-executor", "run", "--help"])
            .expect_err("--help exits through an error");
        let help = err.to_string();
        std::env::remove_var("AD4M_ADMIN_CREDENTIAL");
        assert!(help.contains("AD4M_ADMIN_CREDENTIAL"), "{help}");
        assert!(!help.contains("s3cret-value"), "{help}");
    }

    /// A command line clap refuses exits 78 like a refused config; help is not a refusal.
    #[test]
    fn a_refused_command_line_exits_78_and_help_exits_0() {
        let _env = lock_env();
        let code = |argv: &[&str]| {
            command_line_exit_code(
                &ClapApp::try_parse_from(argv).expect_err("clap does not run it"),
            )
        };
        assert_eq!(code(&["ad4m-executor", "run", "--port", "not-a-port"]), 78);
        assert_eq!(code(&["ad4m-executor", "run", "--no-such-flag"]), 78);
        std::env::set_var("AD4M_APP_DATA_PATH", "");
        let empty = code(&["ad4m-executor", "run", "--insecure-no-admin-credential"]);
        std::env::remove_var("AD4M_APP_DATA_PATH");
        assert_eq!(empty, 78);
        assert_eq!(code(&["ad4m-executor", "run", "--help"]), 0);
    }

    fn parse_run(argv: &[&str]) -> RunArgs {
        match ClapApp::try_parse_from(argv).expect("argv parses").domain {
            Domain::Run(run) => run,
            other => panic!("expected the run subcommand, got {other:?}"),
        }
    }

    /// A config file's SMTP block, with the password from the environment,
    /// reaches the executor's `Ad4mConfig.smtp_config`, so a headless node
    /// can send verification emails like the launcher does.
    #[test]
    fn run_config_takes_smtp_from_the_config_file() {
        let _env = lock_env();
        let dir = std::env::temp_dir().join(format!("ad4m-cli-smtp-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let path = dir.join("executor-config.json");
        std::fs::write(
            &path,
            r#"{
                "multi_user_config": {
                    "enabled": true,
                    "tls_config": null,
                    "smtp_config": {
                        "enabled": true,
                        "host": "smtp.example",
                        "port": 465,
                        "username": "ad4m@example",
                        "from_address": "ad4m@example"
                    }
                }
            }"#,
        )
        .unwrap();
        std::env::set_var("AD4M_CONFIG", &path);
        std::env::set_var("AD4M_SMTP_PASSWORD", "smtp-secret");
        let config = parse_run(&["ad4m-executor", "run"])
            .resolve(crate::run_config::process_env)
            .map(|resolved| resolved.config);
        std::env::remove_var("AD4M_CONFIG");
        std::env::remove_var("AD4M_SMTP_PASSWORD");
        let _ = std::fs::remove_dir_all(&dir);

        let config = config.expect("the config resolves");
        assert_eq!(config.enable_multi_user, Some(true));
        let smtp = config
            .smtp_config
            .expect("the config file's SMTP settings reach Ad4mConfig");
        assert!(smtp.enabled);
        assert_eq!(smtp.host, "smtp.example");
        assert_eq!(smtp.port, 465);
        assert_eq!(smtp.username, "ad4m@example");
        assert_eq!(smtp.from_address, "ad4m@example");
        assert_eq!(smtp.password, "smtp-secret");
    }
}
