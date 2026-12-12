//! What `ad4m-executor run` starts the executor with. Three sources, a later
//! one winning per setting: the config file (`--config` / `AD4M_CONFIG`),
//! then `AD4M_<FLAG>` environment variables, then flags. clap resolves env
//! against flags; [`RunArgs::resolve`] lays the result over the file.
//! Secrets never come from the file or a flag (bar the legacy
//! `--admin-credential`): see [`ExecutorSecrets::from_env`].
//! `ad4m-executor config print` shows the merged result, secrets redacted.

use anyhow::{bail, Context, Result};
use clap::builder::{BoolValueParser, PathBufValueParser, StringValueParser, TypedValueParser};
use clap::error::ErrorKind;
use clap::parser::ValueSource;
use clap::value_parser;
use rust_executor::ai_service::local::hardware::Backend;
use rust_executor::config_file::{
    parse_ice_servers, ExecutorConfigFile, ExecutorSecrets, REDACTED,
};
use rust_executor::Ad4mConfig;
use std::path::PathBuf;

/// Refuses an empty or whitespace-only value, then parses with `P`. clap
/// hands an empty `AD4M_<FLAG>` to the parser as `""`, so without this
/// `AD4M_APP_DATA_PATH=${DATA_DIR}` with `DATA_DIR` unset would lay `""`
/// over the file and put the data directory under the working directory
/// (and `" "` would create a directory named ` ` there). The error names the
/// variable or the flag the value came from, never the value.
#[derive(Clone)]
struct NonEmpty<P>(P);

fn non_empty<P: TypedValueParser>(parser: P) -> NonEmpty<P> {
    NonEmpty(parser)
}

impl<P: TypedValueParser> TypedValueParser for NonEmpty<P> {
    type Value = P::Value;

    fn parse_ref(
        &self,
        cmd: &clap::Command,
        arg: Option<&clap::Arg>,
        value: &std::ffi::OsStr,
    ) -> Result<Self::Value, clap::Error> {
        self.parse_ref_(cmd, arg, value, ValueSource::CommandLine)
    }

    fn parse_ref_(
        &self,
        cmd: &clap::Command,
        arg: Option<&clap::Arg>,
        value: &std::ffi::OsStr,
        source: ValueSource,
    ) -> Result<Self::Value, clap::Error> {
        let blank = value.to_str().is_some_and(|value| value.trim().is_empty());
        if !blank {
            return self.0.parse_ref_(cmd, arg, value, source);
        }
        let var = arg
            .and_then(|arg| arg.get_env())
            .map(|var| var.to_string_lossy());
        let flag = arg.and_then(|arg| arg.get_long());
        let message = match (source, var, flag) {
            (ValueSource::EnvVariable, Some(var), _) => {
                format!("{var} is set but empty or only whitespace: unset it or give it a value")
            }
            (_, _, Some(flag)) => {
                format!("--{flag} needs a value, not an empty or whitespace-only string")
            }
            _ => "an empty or whitespace-only value is not allowed".to_string(),
        };
        Err(clap::Error::raw(ErrorKind::ValueValidation, message).format(&mut cmd.clone()))
    }
}

/// Flags of `ad4m-executor run`. Each also reads `AD4M_<FLAG>`, e.g.
/// `--mcp-port` reads `AD4M_MCP_PORT`. Each goes through [`non_empty`], so
/// an empty or whitespace-only variable or flag value is an error rather
/// than a value.
#[derive(clap::Args, Debug)]
pub struct RunArgs {
    /// JSON config file with the launcher's key names (see the docs'
    /// "Executor config file" page). There is no default path.
    #[arg(long, env = "AD4M_CONFIG", value_parser = non_empty(PathBufValueParser::new()))]
    pub config: Option<PathBuf>,
    #[arg(
        short,
        long,
        action,
        env = "AD4M_APP_DATA_PATH",
        value_parser = non_empty(StringValueParser::new())
    )]
    pub app_data_path: Option<String>,
    #[arg(
        short,
        long,
        action,
        env = "AD4M_NETWORK_BOOTSTRAP_SEED",
        value_parser = non_empty(StringValueParser::new())
    )]
    pub network_bootstrap_seed: Option<String>,
    #[arg(
        short,
        long,
        action,
        env = "AD4M_LANGUAGE_LANGUAGE_ONLY",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub language_language_only: Option<bool>,
    #[arg(
        long,
        action,
        env = "AD4M_RUN_DAPP_SERVER",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub run_dapp_server: Option<bool>,
    #[arg(
        short = 'p',
        long = "port",
        action,
        env = "AD4M_PORT",
        value_parser = non_empty(value_parser!(u16))
    )]
    pub port: Option<u16>,
    #[arg(long, action, env = "AD4M_HC_ADMIN_PORT", value_parser = non_empty(value_parser!(u16)))]
    pub hc_admin_port: Option<u16>,
    #[arg(long, action, env = "AD4M_HC_APP_PORT", value_parser = non_empty(value_parser!(u16)))]
    pub hc_app_port: Option<u16>,
    #[arg(
        long,
        action,
        env = "AD4M_HC_USE_BOOTSTRAP",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub hc_use_bootstrap: Option<bool>,
    #[arg(
        long,
        action,
        env = "AD4M_HC_USE_LOCAL_PROXY",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub hc_use_local_proxy: Option<bool>,
    #[arg(long, action, env = "AD4M_HC_USE_MDNS", value_parser = non_empty(BoolValueParser::new()))]
    pub hc_use_mdns: Option<bool>,
    #[arg(long, action, env = "AD4M_HC_USE_PROXY", value_parser = non_empty(BoolValueParser::new()))]
    pub hc_use_proxy: Option<bool>,
    #[arg(long, action, env = "AD4M_HC_PROXY_URL", value_parser = non_empty(StringValueParser::new()))]
    pub hc_proxy_url: Option<String>,
    #[arg(
        long,
        action,
        env = "AD4M_HC_BOOTSTRAP_URL",
        value_parser = non_empty(StringValueParser::new())
    )]
    pub hc_bootstrap_url: Option<String>,
    #[arg(long, action, env = "AD4M_HC_RELAY_URL", value_parser = non_empty(StringValueParser::new()))]
    pub hc_relay_url: Option<String>,
    #[arg(
        short,
        long,
        action,
        env = "AD4M_CONNECT_HOLOCHAIN",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub connect_holochain: Option<bool>,
    #[arg(long, action, env = "AD4M_RUN_HOLOCHAIN", value_parser = non_empty(BoolValueParser::new()))]
    pub run_holochain: Option<bool>,
    /// Admin credential granting full capabilities to whoever presents it.
    /// Required: `run` refuses to start without one unless
    /// --insecure-no-admin-credential is set.
    /// Prefer AD4M_ADMIN_CREDENTIAL_FILE (or the AD4M_ADMIN_CREDENTIAL
    /// environment variable): a flag value is visible to every user on the
    /// host via `ps` and stays in shell history. Must not be empty.
    #[arg(
        long,
        action,
        env = "AD4M_ADMIN_CREDENTIAL",
        hide_env_values = true,
        value_parser = non_empty(StringValueParser::new())
    )]
    pub admin_credential: Option<String>,
    /// For tests and local development only: start without an admin
    /// credential. An empty token then has full admin access on a loopback
    /// listener, so anyone who can reach it there (or through a proxy that
    /// sets no forwarding header) controls the executor. On `--localhost
    /// false`, the TLS listener, or with a forwarding header it is anonymous.
    /// AD4M_INSECURE_NO_ADMIN_CREDENTIAL enables it only with `true`;
    /// `false`, `0`, `no` or `off` leave it off. Must not be empty.
    #[arg(
        long,
        env = "AD4M_INSECURE_NO_ADMIN_CREDENTIAL",
        action = clap::ArgAction::Set,
        num_args = 0..=1,
        default_value = "false",
        default_missing_value = "true",
        value_parser = non_empty(parse_insecure_flag)
    )]
    pub insecure_no_admin_credential: bool,
    #[arg(long, action, env = "AD4M_LOCALHOST", value_parser = non_empty(BoolValueParser::new()))]
    pub localhost: Option<bool>,
    #[arg(
        long,
        action,
        env = "AD4M_TLS_CERT_FILE",
        value_parser = non_empty(StringValueParser::new())
    )]
    pub tls_cert_file: Option<String>,
    #[arg(long, action, env = "AD4M_TLS_KEY_FILE", value_parser = non_empty(StringValueParser::new()))]
    pub tls_key_file: Option<String>,
    /// HTTPS/WSS port. Default: the RPC port + 1.
    #[arg(long, action, env = "AD4M_TLS_PORT", value_parser = non_empty(value_parser!(u16)))]
    pub tls_port: Option<u16>,
    #[arg(
        long,
        action,
        env = "AD4M_LOG_HOLOCHAIN_METRICS",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub log_holochain_metrics: Option<bool>,
    #[arg(
        long,
        action,
        env = "AD4M_ENABLE_MULTI_USER",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub enable_multi_user: Option<bool>,
    #[arg(long, action, env = "AD4M_ENABLE_MCP", value_parser = non_empty(BoolValueParser::new()))]
    pub enable_mcp: Option<bool>,
    #[arg(long, action, env = "AD4M_MCP_PORT", value_parser = non_empty(value_parser!(u16)))]
    pub mcp_port: Option<u16>,
    /// Grant capability requests without the user confirming them. Default:
    /// true without --config (the CLI's historic behaviour), false with it.
    #[arg(
        long,
        action,
        env = "AD4M_AUTO_PERMIT_CAP_REQUESTS",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub auto_permit_cap_requests: Option<bool>,
    /// Expose dynamic per-class SHACL tools ({class}_create, {class}_set_{prop}, …)
    /// over MCP in addition to the static instance_* tools. Default: false.
    #[arg(
        long,
        num_args = 0..=1,
        default_missing_value = "true",
        env = "AD4M_DYNAMIC_CLASS_TOOLS",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub dynamic_class_tools: Option<bool>,
    /// Write the executor PID to this file on startup (removed on clean shutdown).
    /// Useful for test harnesses that need targeted process cleanup.
    #[arg(long, env = "AD4M_PID_FILE", value_parser = non_empty(StringValueParser::new()))]
    pub pid_file: Option<String>,
    /// Stop gracefully (exit 0) when stdin reaches its end. A supervisor holds the pipe open
    /// and never writes; when the supervisor ends, the pipe closes and the executor stops.
    #[arg(
        long,
        action,
        env = "AD4M_WATCH_STDIN",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub watch_stdin: Option<bool>,
    /// Serve the custody channel: the desktop app's custody service, which keeps the master key,
    /// reads the main agent's device keys and the joined inbox's messages, still sealed to the
    /// custody service's own key (it opens them itself; the executor never holds a master key).
    /// The service presents a custody credential of its own, which the executor reads from the
    /// first line of stdin at start, on a loopback listener; the admin credential does not open
    /// the channel. Refused together with multi-user mode, without the credential, and with
    /// `--localhost false` and no TLS (exit 78).
    #[arg(
        long,
        num_args = 0..=1,
        default_missing_value = "true",
        env = "AD4M_CUSTODY_CHANNEL",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub custody_channel: Option<bool>,
    /// Write the executor's log to rotated files in this folder (`executor-0.log` is this
    /// run; five runs kept). Default: stdout.
    #[arg(long, env = "AD4M_LOG_DIR", value_parser = non_empty(StringValueParser::new()))]
    pub log_dir: Option<String>,
    /// An origin clients reach this executor at (`public_origins`), e.g.
    /// `https://ad4m.example.org`; repeat it or separate with commas. A key login or a session
    /// renewal is accepted only when its signed statement's audience names one of them — the
    /// check restricts the signed audience, not the caller's location. Default: only this
    /// executor's own loopback origins as the audience — and only on a loopback listener:
    /// a remote caller may sign one too, so on a listener the network reaches (TLS, or
    /// `localhost` off) key login is refused without this.
    #[arg(
        long = "public-origin",
        env = "AD4M_PUBLIC_ORIGINS",
        value_delimiter = ',',
        value_parser = non_empty(StringValueParser::new())
    )]
    pub public_origins: Option<Vec<String>>,
    /// Shut down once the process that started the executor is gone, however it ended
    /// (SIGKILLed, crashed, exited without stopping the executor). For launchers and test
    /// harnesses. Linux and macOS only; no effect on Windows. Default: false
    #[arg(
        long,
        num_args = 0..=1,
        default_missing_value = "true",
        env = "AD4M_EXIT_WITH_PARENT",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub exit_with_parent: Option<bool>,
    /// Local DID for this SFU node in a cascade cluster. Required alongside
    /// --sfu-cascade-listen to enable cascade gossip.
    #[arg(long, env = "AD4M_SFU_LOCAL_DID", value_parser = non_empty(StringValueParser::new()))]
    pub sfu_local_did: Option<String>,
    /// Capacity hint published by this SFU node in every announce.
    #[arg(
        long,
        env = "AD4M_SFU_MAX_PARTICIPANTS_PER_NODE",
        value_parser = non_empty(value_parser!(u32))
    )]
    pub sfu_max_participants_per_node: Option<u32>,
    /// Local `host:port` the cascade gossip listener binds.
    #[arg(
        long,
        env = "AD4M_SFU_CASCADE_LISTEN",
        value_parser = non_empty(StringValueParser::new())
    )]
    pub sfu_cascade_listen: Option<String>,
    /// Peer SFU nodes as `did=host:port`, comma separated. The gossip listener
    /// accepts connections only from these hosts, so each peer must connect
    /// from the address it is listed under (not through NAT).
    #[arg(
        long,
        env = "AD4M_SFU_CASCADE_PEERS",
        value_delimiter = ',',
        value_parser = non_empty(StringValueParser::new())
    )]
    pub sfu_cascade_peers: Option<Vec<String>>,
    /// IP address the SFU media server binds its UDP socket to, and the only
    /// one it offers. Default: 127.0.0.1 and the LAN address (the default
    /// route's interface, detected again at each call), both offered, so
    /// browsers that skip loopback (Firefox) and other machines on the LAN
    /// reach the media. `127.0.0.1` keeps media on this machine.
    #[arg(long, env = "AD4M_SFU_BIND_ADDR", value_parser = non_empty(StringValueParser::new()))]
    pub sfu_bind_addr: Option<String>,
    /// STUN server (`host:port`) the SFU asks once at startup for its public
    /// address. Unset: no probe, and a public bind address reports
    /// reachability "unknown".
    #[arg(
        long,
        env = "AD4M_SFU_STUN_SERVER",
        value_parser = non_empty(StringValueParser::new())
    )]
    pub sfu_stun_server: Option<String>,
    /// ICE servers (STUN and TURN) callers get from `sfu.getConfig`, as a JSON
    /// array: `[{"urls":["turns:host:443?transport=tcp"],"secret":"s"}]`. With
    /// `secret` (the relay's shared secret), each member gets their own
    /// short-lived credential; a relay with a fixed one takes `username` and
    /// `credential` instead. A flag is visible to other users of this machine:
    /// give a secret or credential in the variable or the config file. Unset:
    /// none, and the SDK uses public STUN.
    #[arg(
        long,
        env = "AD4M_SFU_ICE_SERVERS",
        hide_env_values = true,
        value_parser = non_empty(StringValueParser::new())
    )]
    pub sfu_ice_servers: Option<String>,
    /// UDP port the SFU binds. Default: a free port, chosen at each start.
    /// Fix it to forward it from a router; startup fails when it is taken.
    #[arg(long, env = "AD4M_SFU_UDP_PORT", value_parser = non_empty(value_parser!(u16)))]
    pub sfu_udp_port: Option<u16>,
    /// Public IP the SFU offers callers next to its bind address, for an SFU
    /// behind NAT. Default: the address the STUN probe reports.
    #[arg(
        long,
        env = "AD4M_SFU_PUBLIC_ADDR",
        value_parser = non_empty(StringValueParser::new())
    )]
    pub sfu_public_addr: Option<String>,
    /// DID of the cascade node that takes redirected joins first; others
    /// get joins only when it is full. Unset: the least-loaded node.
    #[arg(
        long,
        env = "AD4M_SFU_PREFERRED_NODE",
        value_parser = non_empty(StringValueParser::new())
    )]
    pub sfu_preferred_node: Option<String>,
    /// Run the SFU service (rooms, sessions, the media loop, the cascade) in
    /// a child process with its own CPU budget. RPC auth, the call policy
    /// and ICE credentials stay on the executor. Default: in-process.
    #[arg(long, action, env = "AD4M_SFU_PROCESS", value_parser = non_empty(BoolValueParser::new()))]
    pub sfu_process: Option<bool>,
    /// Use the SFU service of another executor at this `ws://` or `wss://`
    /// URL (its `sfu_service_public_url`) and run no SFU service here.
    #[arg(
        long,
        env = "AD4M_SFU_SERVICE_URL",
        value_parser = non_empty(StringValueParser::new())
    )]
    pub sfu_service_url: Option<String>,
    /// The URL other executors reach this executor's SFU service at. With
    /// `--sfu-service-listen`, the service listens for other executors.
    #[arg(
        long,
        env = "AD4M_SFU_SERVICE_PUBLIC_URL",
        value_parser = non_empty(StringValueParser::new())
    )]
    pub sfu_service_public_url: Option<String>,
    /// The `host:port` the SFU service listens on for other executors, with
    /// TLS when the executor has a TLS certificate and key.
    #[arg(
        long,
        env = "AD4M_SFU_SERVICE_LISTEN",
        value_parser = non_empty(StringValueParser::new())
    )]
    pub sfu_service_listen: Option<String>,
    /// The identity store's base URL (`identity.storeUrl`), given to the agent language.
    /// Default: the store the network's seed names (`identityStore` in the seed `init`
    /// wrote; this build's seed names `https://store.ad4m.dev`); without one, no store.
    #[arg(
        long,
        env = "AD4M_IDENTITY_STORE_URL",
        value_parser = non_empty(StringValueParser::new())
    )]
    pub identity_store_url: Option<String>,
    /// The identity store's head keys (`identity.storeKeys`, Ed25519 multikeys), comma
    /// separated: a head from the store counts only when one of them signed it. Default: the
    /// seed's store keys when `--identity-store-url` is unset too; none for another store.
    #[arg(
        long,
        env = "AD4M_IDENTITY_STORE_KEYS",
        value_delimiter = ',',
        value_parser = non_empty(StringValueParser::new())
    )]
    pub identity_store_keys: Option<Vec<String>>,
    /// Let the `src` of a DID URL that `identity.resolve` reads reach loopback and private
    /// addresses (`identity.allowPrivateSrc`). Off by default; for tests and local development.
    #[arg(
        long,
        action,
        env = "AD4M_IDENTITY_ALLOW_PRIVATE_SRC",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub identity_allow_private_src: Option<bool>,
    /// The per-user store of local AI runtimes and models. Default:
    /// `~/.local/share/ad4m/local-ai` (Linux), `~/Library/Application
    /// Support/ad4m/local-ai` (macOS), `%LOCALAPPDATA%\ad4m\local-ai` (Windows).
    #[arg(long, env = "AD4M_LOCAL_AI_DIR", value_parser = non_empty(StringValueParser::new()))]
    pub local_ai_dir: Option<String>,
    /// Start the installed local AI runtimes with the executor. Default: true. It never
    /// installs or downloads anything: install with `ad4m-executor local-ai install` or
    /// `ai.localInstall`.
    #[arg(
        long,
        action,
        env = "AD4M_LOCAL_AI_AUTOSTART",
        value_parser = non_empty(BoolValueParser::new())
    )]
    pub local_ai_autostart: Option<bool>,
    /// The device local AI runs its models on: cpu, cuda, metal, vulkan or rocm. Default:
    /// the best one detected.
    #[arg(
        long,
        env = "AD4M_LOCAL_AI_DEVICE",
        value_parser = non_empty(parse_local_ai_device)
    )]
    pub local_ai_device: Option<Backend>,
}

/// A `local_ai_device` value: the names the config file takes.
fn parse_local_ai_device(value: &str) -> Result<Backend, String> {
    serde_json::from_value(serde_json::Value::String(value.to_string()))
        .map_err(|_| format!("`{value}` is not a device: cpu, cuda, metal, vulkan or rocm"))
}

/// Only the literal `true` enables the insecure mode; the usual "off"
/// spellings disable it. Anything else is an error rather than a guess. An
/// empty value never gets here: [`non_empty`] names the variable or flag.
fn parse_insecure_flag(value: &str) -> Result<bool, String> {
    match value {
        "true" => Ok(true),
        "false" | "0" | "no" | "off" => Ok(false),
        other => Err(format!(
            "`{other}`: use `true` to enable, or `false`, `0`, `no` or `off` to disable"
        )),
    }
}

/// The executor config plus the one secret `run` uses itself rather than
/// handing to the executor's config.
pub struct ResolvedRun {
    pub config: Ad4mConfig,
    pub unlock_passphrase: Option<String>,
}

fn overlay<T: Clone>(slot: &mut Option<T>, value: &Option<T>) {
    if value.is_some() {
        slot.clone_from(value);
    }
}

impl RunArgs {
    /// The config file with env and flag values laid over it.
    fn merged_file(&self) -> Result<ExecutorConfigFile> {
        let mut file = match &self.config {
            Some(path) => ExecutorConfigFile::load(path)?,
            None => ExecutorConfigFile::default(),
        };
        overlay(&mut file.app_data_path, &self.app_data_path);
        overlay(&mut file.port, &self.port);
        overlay(&mut file.hc_admin_port, &self.hc_admin_port);
        overlay(&mut file.hc_app_port, &self.hc_app_port);
        overlay(&mut file.localhost, &self.localhost);
        overlay(&mut file.run_dapp_server, &self.run_dapp_server);
        overlay(&mut file.mcp_enabled, &self.enable_mcp);
        overlay(&mut file.mcp_port, &self.mcp_port);
        overlay(&mut file.sfu_bind_addr, &self.sfu_bind_addr);
        overlay(&mut file.sfu_udp_port, &self.sfu_udp_port);
        overlay(&mut file.sfu_public_addr, &self.sfu_public_addr);
        overlay(&mut file.sfu_stun_server, &self.sfu_stun_server);
        if let Some(json) = &self.sfu_ice_servers {
            let servers = parse_ice_servers(json)
                .map_err(anyhow::Error::msg)
                .context("invalid --sfu-ice-servers / AD4M_SFU_ICE_SERVERS")?;
            file.sfu_ice_servers = Some(servers);
        }
        overlay(&mut file.sfu_process, &self.sfu_process);
        overlay(&mut file.sfu_service_url, &self.sfu_service_url);
        overlay(
            &mut file.sfu_service_public_url,
            &self.sfu_service_public_url,
        );
        overlay(&mut file.sfu_service_listen, &self.sfu_service_listen);
        overlay(&mut file.log_dir, &self.log_dir);
        overlay(&mut file.public_origins, &self.public_origins);
        if self.identity_store_url.is_some()
            || self.identity_store_keys.is_some()
            || self.identity_allow_private_src.is_some()
        {
            let identity = file.identity.get_or_insert_with(Default::default);
            overlay(&mut identity.store_url, &self.identity_store_url);
            overlay(&mut identity.store_keys, &self.identity_store_keys);
            overlay(
                &mut identity.allow_private_src,
                &self.identity_allow_private_src,
            );
        }
        overlay(&mut file.local_ai_dir, &self.local_ai_dir);
        overlay(&mut file.local_ai_autostart, &self.local_ai_autostart);
        overlay(&mut file.local_ai_device, &self.local_ai_device);
        overlay(
            &mut file.auto_permit_cap_requests,
            &self.auto_permit_cap_requests,
        );
        if self.config.is_none() && file.auto_permit_cap_requests.is_none() {
            file.auto_permit_cap_requests = Some(true);
        }

        if let Some(enabled) = self.enable_multi_user {
            file.multi_user_config
                .get_or_insert_with(Default::default)
                .enabled = enabled;
        }
        if self.tls_cert_file.is_some() || self.tls_key_file.is_some() || self.tls_port.is_some() {
            let tls = file
                .multi_user_config
                .get_or_insert_with(Default::default)
                .tls_config
                .get_or_insert_with(Default::default);
            if let Some(cert) = &self.tls_cert_file {
                tls.cert_file_path.clone_from(cert);
                tls.enabled = true;
            }
            if let Some(key) = &self.tls_key_file {
                tls.key_file_path.clone_from(key);
                tls.enabled = true;
            }
            overlay(&mut tls.tls_port, &self.tls_port);
        }
        if let Some(tls) = file
            .multi_user_config
            .as_ref()
            .and_then(|m| m.tls_config.as_ref())
        {
            if tls.enabled && (tls.cert_file_path.is_empty() || tls.key_file_path.is_empty()) {
                bail!(
                    "TLS needs both a certificate and a key: --tls-cert-file and \
                     --tls-key-file, or tls_config.cert_file_path and key_file_path"
                );
            }
        }
        Ok(file)
    }

    /// The config file's keys that a flag or an `AD4M_*` variable overrides at this start: a
    /// write to the file (`runtime.setConfig`) would not take effect while the override stays.
    fn pinned_keys(&self) -> Vec<String> {
        let tls =
            self.tls_cert_file.is_some() || self.tls_key_file.is_some() || self.tls_port.is_some();
        let identity = self.identity_store_url.is_some()
            || self.identity_store_keys.is_some()
            || self.identity_allow_private_src.is_some();
        [
            ("app_data_path", self.app_data_path.is_some()),
            ("port", self.port.is_some()),
            ("hc_admin_port", self.hc_admin_port.is_some()),
            ("hc_app_port", self.hc_app_port.is_some()),
            ("localhost", self.localhost.is_some()),
            ("run_dapp_server", self.run_dapp_server.is_some()),
            ("mcp_enabled", self.enable_mcp.is_some()),
            ("mcp_port", self.mcp_port.is_some()),
            ("sfu_bind_addr", self.sfu_bind_addr.is_some()),
            ("sfu_udp_port", self.sfu_udp_port.is_some()),
            ("sfu_public_addr", self.sfu_public_addr.is_some()),
            ("sfu_stun_server", self.sfu_stun_server.is_some()),
            ("sfu_ice_servers", self.sfu_ice_servers.is_some()),
            ("sfu_service_url", self.sfu_service_url.is_some()),
            (
                "sfu_service_public_url",
                self.sfu_service_public_url.is_some(),
            ),
            ("sfu_service_listen", self.sfu_service_listen.is_some()),
            ("identity", identity),
            (
                "auto_permit_cap_requests",
                self.auto_permit_cap_requests.is_some(),
            ),
            ("multi_user_config", self.enable_multi_user.is_some() || tls),
            ("log_dir", self.log_dir.is_some()),
            ("public_origins", self.public_origins.is_some()),
        ]
        .into_iter()
        .filter(|(_, pinned)| *pinned)
        .map(|(key, _)| key.to_string())
        .collect()
    }

    /// Resolves the settings `run` starts with. `env` looks up a variable
    /// (`std::env::var` outside tests) for the secrets; clap has already
    /// read the `AD4M_<FLAG>` ones.
    pub fn resolve(self, env: impl Fn(&str) -> Option<String>) -> Result<ResolvedRun> {
        let file = self.merged_file()?;
        let pinned = self.pinned_keys();
        let mut secrets =
            ExecutorSecrets::from_env(env, &file).context("cannot read the executor's secrets")?;
        // A flag beats the environment, as for every other setting.
        if let Some(credential) = &self.admin_credential {
            secrets.admin_credential = Some(credential.clone().into());
        }

        let mut config = file.to_ad4m_config(&secrets)?;
        let merged = serde_json::to_value(&file)?;
        config.config_overrides = pinned
            .iter()
            .filter_map(|key| Some((key.clone(), merged.get(key)?.clone())))
            .collect();
        config.network_bootstrap_seed = self.network_bootstrap_seed;
        config.language_language_only = self.language_language_only;
        config.hc_use_bootstrap = self.hc_use_bootstrap;
        config.hc_use_local_proxy = self.hc_use_local_proxy;
        config.hc_use_mdns = self.hc_use_mdns;
        config.hc_use_proxy = self.hc_use_proxy;
        config.hc_proxy_url = self.hc_proxy_url;
        config.hc_bootstrap_url = self.hc_bootstrap_url;
        config.hc_relay_url = self.hc_relay_url;
        config.connect_holochain = self.connect_holochain;
        config.run_holochain = self.run_holochain;
        config.log_holochain_metrics = self.log_holochain_metrics;
        config.dynamic_class_tools = self.dynamic_class_tools;
        config.pid_file = self.pid_file;
        config.watch_stdin = self.watch_stdin;
        config.custody_channel = self.custody_channel;
        config.exit_with_parent = self.exit_with_parent;
        config.config_file = self.config.clone();
        config.pinned_config_keys = pinned;
        // The custody credential is not resolved here: `run` reads it from stdin
        // (`read_custody_credential`), and `ExecutorSecrets::from_env` refused it in the
        // environment.
        rust_executor::config::refuse_custody_channel_with_multi_user(
            config.custody_channel == Some(true),
            config.enable_multi_user == Some(true),
        )
        .map_err(anyhow::Error::msg)?;
        config.insecure_no_admin_credential = Some(self.insecure_no_admin_credential);
        config.sfu_local_did = self.sfu_local_did;
        config.sfu_max_participants_per_node = self.sfu_max_participants_per_node;
        config.sfu_cascade_listen = self.sfu_cascade_listen;
        config.sfu_cascade_peers = self.sfu_cascade_peers;
        config.sfu_preferred_node = self.sfu_preferred_node;
        Ok(ResolvedRun {
            config,
            unlock_passphrase: secrets.unlock_passphrase,
        })
    }
}

impl ResolvedRun {
    /// `config print`: the config with every default filled in, secrets
    /// replaced by `"<redacted>"` (unset ones stay `null`).
    pub fn redacted_json(&self) -> serde_json::Value {
        let mut config = self.config.clone();
        config.prepare();
        let mut json = config.redacted_json();
        json["unlockPassphrase"] = match self.unlock_passphrase {
            Some(_) => REDACTED.into(),
            None => serde_json::Value::Null,
        };
        json
    }
}

/// `std::env::var`, as the lookup [`RunArgs::resolve`] takes; a custody credential variable of
/// a non-Unicode value still reads as set ([`rust_executor::config_file::process_env`]).
pub fn process_env(name: &str) -> Option<String> {
    rust_executor::config_file::process_env(name)
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use clap::Parser;
    use rust_executor::config_file::{MultiUserSettings, TlsSettings};
    use std::path::Path;
    use std::sync::{Mutex, MutexGuard};

    /// The process environment is global and clap reads it, so every test
    /// that sets an `AD4M_*` variable holds this lock. Poisoning is
    /// irrelevant: it guards variables, not an invariant.
    static ENV: Mutex<()> = Mutex::new(());

    pub(crate) fn lock_env() -> MutexGuard<'static, ()> {
        ENV.lock().unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    /// Sets variables for the life of the guard, removing them on drop.
    struct EnvVars(Vec<&'static str>);

    impl EnvVars {
        fn set(vars: &[(&'static str, &str)]) -> Self {
            for (name, value) in vars {
                std::env::set_var(name, value);
            }
            EnvVars(vars.iter().map(|(name, _)| *name).collect())
        }
    }

    impl Drop for EnvVars {
        fn drop(&mut self) {
            for name in &self.0 {
                std::env::remove_var(name);
            }
        }
    }

    #[derive(Parser)]
    struct Cli {
        #[command(flatten)]
        run: RunArgs,
    }

    fn resolve(argv: &[&str], env: &[(&'static str, &str)]) -> Result<ResolvedRun> {
        let _vars = EnvVars::set(env);
        let mut full = vec!["ad4m-executor"];
        full.extend_from_slice(argv);
        Cli::try_parse_from(full)?.run.resolve(process_env)
    }

    fn credential_is(resolved: &ResolvedRun, expected: &str) -> bool {
        resolved
            .config
            .admin_credential
            .as_ref()
            .is_some_and(|c| c.expose_for_compare(expected))
    }

    fn scratch_dir(name: &str) -> PathBuf {
        let dir =
            std::env::temp_dir().join(format!("ad4m-run-config-{}-{}", name, std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        dir
    }

    fn write_config(dir: &Path, json: &str) -> String {
        let path = dir.join("executor-config.json");
        std::fs::write(&path, json).unwrap();
        path.to_string_lossy().into_owned()
    }

    /// The run contract's flags reach the executor: `--watch-stdin true`, `--custody-channel`,
    /// `--log-dir`, the config file's path, and the keys a flag or variable pins, with the
    /// values they pin.
    #[test]
    fn the_run_contract_flags_reach_the_executor() {
        let _env = lock_env();
        let dir = scratch_dir("run-contract");
        let config = write_config(&dir, r#"{"mcp_port": 3001, "port": 12000}"#);
        let resolved = resolve(
            &[
                "--config",
                &config,
                "--watch-stdin",
                "true",
                "--custody-channel",
                "--log-dir",
                "/data/adam/logs",
                "--port",
                "12100",
                "--admin-credential",
                "secret",
            ],
            &[("AD4M_MCP_PORT", "3002")],
        )
        .unwrap()
        .config;
        assert_eq!(resolved.watch_stdin, Some(true));
        assert_eq!(resolved.custody_channel, Some(true));
        // The custody credential is read from stdin after the resolve, by `run` only.
        assert!(resolved.custody_credential.is_none());
        assert_eq!(resolved.log_dir.as_deref(), Some("/data/adam/logs"));
        assert_eq!(resolved.config_file.as_deref(), Some(Path::new(&config)));
        let mut pinned = resolved.pinned_config_keys.clone();
        pinned.sort();
        assert_eq!(pinned, vec!["log_dir", "mcp_port", "port"]);
        // What they lay over the file, for `runtime.setConfig` to check a write with.
        assert_eq!(
            serde_json::Value::Object(resolved.config_overrides),
            serde_json::json!({"log_dir": "/data/adam/logs", "mcp_port": 3002, "port": 12100})
        );
        std::fs::remove_dir_all(&dir).unwrap();
    }

    /// The custody channel never runs with multi-user mode: `run` refuses the pair, from flags
    /// or from the config file.
    #[test]
    fn the_custody_channel_with_multi_user_mode_is_refused() {
        let _env = lock_env();
        let flags = resolve(
            &["--custody-channel", "--enable-multi-user", "true"],
            &[("AD4M_ADMIN_CREDENTIAL", "secret")],
        )
        .err()
        .expect("refused");
        assert_eq!(
            flags.to_string(),
            rust_executor::config::CUSTODY_CHANNEL_WITH_MULTI_USER_ERROR
        );
        let dir = scratch_dir("custody-multi-user");
        let config = write_config(&dir, r#"{"multi_user_config": {"enabled": true}}"#);
        assert!(resolve(
            &["--config", &config, "--custody-channel"],
            &[("AD4M_ADMIN_CREDENTIAL", "secret")]
        )
        .is_err());
        assert!(resolve(
            &["--config", &config],
            &[("AD4M_ADMIN_CREDENTIAL", "secret")]
        )
        .is_ok());
        std::fs::remove_dir_all(&dir).unwrap();
    }

    /// The custody credential never comes from the environment: `run` refuses
    /// `AD4M_CUSTODY_CREDENTIAL` or `AD4M_CUSTODY_CREDENTIAL_FILE`, with or without the channel,
    /// naming the variable. Without them the channel resolves; `run` then reads the credential
    /// from stdin.
    #[test]
    fn the_custody_credential_in_the_environment_is_refused() {
        let _env = lock_env();
        for variable in rust_executor::config::CUSTODY_CREDENTIAL_VARIABLES {
            for argv in [&["--custody-channel"][..], &[]] {
                let refused = resolve(
                    argv,
                    &[("AD4M_ADMIN_CREDENTIAL", "secret"), (variable, "custody")],
                )
                .err()
                .expect("refused");
                let message = format!("{refused:#}");
                let expected =
                    rust_executor::config::custody_credential_in_environment_error(variable);
                assert!(message.contains(&expected), "{message}");
                assert!(!message.contains("\"custody\""), "{message}");
            }
        }
        assert!(resolve(
            &["--custody-channel"],
            &[("AD4M_ADMIN_CREDENTIAL", "secret")]
        )
        .is_ok());
        assert!(resolve(&[], &[("AD4M_ADMIN_CREDENTIAL", "secret")]).is_ok());
    }

    #[cfg(unix)]
    fn write_secret(path: &Path, content: &str) -> String {
        use std::os::unix::fs::PermissionsExt;
        std::fs::write(path, content).unwrap();
        std::fs::set_permissions(path, std::fs::Permissions::from_mode(0o600)).unwrap();
        path.to_string_lossy().into_owned()
    }

    #[test]
    fn a_flag_beats_the_environment_which_beats_the_file() {
        let _env = lock_env();
        let dir = scratch_dir("precedence");
        let config = write_config(
            &dir,
            r#"{"port": 14400, "mcp_enabled": true, "mcp_port": 14403, "hc_admin_port": 14401,
                "app_data_path": "/from/file"}"#,
        );

        let only_file = resolve(&["--config", &config], &[]).unwrap().config;
        assert_eq!(only_file.port, Some(14400));
        assert_eq!(only_file.mcp_port, Some(14403));
        assert_eq!(only_file.enable_mcp, Some(true));
        assert_eq!(only_file.app_data_path.as_deref(), Some("/from/file"));

        let env_over_file = resolve(
            &["--config", &config],
            &[("AD4M_PORT", "14500"), ("AD4M_ENABLE_MCP", "false")],
        )
        .unwrap()
        .config;
        assert_eq!(env_over_file.port, Some(14500));
        assert_eq!(env_over_file.enable_mcp, Some(false));
        assert_eq!(env_over_file.mcp_port, Some(14403), "untouched by env");

        let flag_over_env = resolve(
            &["--config", &config, "--port", "14600"],
            &[("AD4M_PORT", "14500")],
        )
        .unwrap()
        .config;
        assert_eq!(flag_over_env.port, Some(14600));
        assert_eq!(flag_over_env.hc_admin_port, Some(14401));

        let config_from_env = resolve(&[], &[("AD4M_CONFIG", &config)]).unwrap().config;
        assert_eq!(config_from_env.port, Some(14400));
        std::fs::remove_dir_all(&dir).unwrap();
    }

    fn merged(argv: &[&str], env: &[(&'static str, &str)]) -> ExecutorConfigFile {
        let _vars = EnvVars::set(env);
        let mut full = vec!["ad4m-executor"];
        full.extend_from_slice(argv);
        Cli::try_parse_from(full)
            .unwrap()
            .run
            .merged_file()
            .unwrap()
    }

    /// Every config-file key with a flag, one row each: its JSON pointer,
    /// its variable, its flag, and two values unlike the file's (`true`
    /// for the booleans).
    const OVERRIDABLE: &[(&str, &str, &str, &str, &str)] = &[
        (
            "/app_data_path",
            "AD4M_APP_DATA_PATH",
            "--app-data-path",
            "/b",
            "/c",
        ),
        ("/port", "AD4M_PORT", "--port", "14200", "14300"),
        (
            "/hc_admin_port",
            "AD4M_HC_ADMIN_PORT",
            "--hc-admin-port",
            "14201",
            "14301",
        ),
        (
            "/hc_app_port",
            "AD4M_HC_APP_PORT",
            "--hc-app-port",
            "14202",
            "14302",
        ),
        (
            "/localhost",
            "AD4M_LOCALHOST",
            "--localhost",
            "false",
            "true",
        ),
        (
            "/run_dapp_server",
            "AD4M_RUN_DAPP_SERVER",
            "--run-dapp-server",
            "false",
            "true",
        ),
        (
            "/auto_permit_cap_requests",
            "AD4M_AUTO_PERMIT_CAP_REQUESTS",
            "--auto-permit-cap-requests",
            "false",
            "true",
        ),
        (
            "/mcp_enabled",
            "AD4M_ENABLE_MCP",
            "--enable-mcp",
            "false",
            "true",
        ),
        ("/mcp_port", "AD4M_MCP_PORT", "--mcp-port", "14204", "14304"),
        (
            "/multi_user_config/enabled",
            "AD4M_ENABLE_MULTI_USER",
            "--enable-multi-user",
            "false",
            "true",
        ),
        (
            "/multi_user_config/tls_config/cert_file_path",
            "AD4M_TLS_CERT_FILE",
            "--tls-cert-file",
            "/b/cert",
            "/c/cert",
        ),
        (
            "/multi_user_config/tls_config/key_file_path",
            "AD4M_TLS_KEY_FILE",
            "--tls-key-file",
            "/b/key",
            "/c/key",
        ),
        (
            "/multi_user_config/tls_config/tls_port",
            "AD4M_TLS_PORT",
            "--tls-port",
            "14203",
            "14303",
        ),
        (
            "/sfu_bind_addr",
            "AD4M_SFU_BIND_ADDR",
            "--sfu-bind-addr",
            "192.168.0.20",
            "192.168.0.30",
        ),
        (
            "/sfu_udp_port",
            "AD4M_SFU_UDP_PORT",
            "--sfu-udp-port",
            "40001",
            "40002",
        ),
        (
            "/sfu_public_addr",
            "AD4M_SFU_PUBLIC_ADDR",
            "--sfu-public-addr",
            "203.0.113.20",
            "203.0.113.30",
        ),
        (
            "/sfu_stun_server",
            "AD4M_SFU_STUN_SERVER",
            "--sfu-stun-server",
            "stun.b.example:3478",
            "stun.c.example:3478",
        ),
        (
            "/sfu_ice_servers",
            "AD4M_SFU_ICE_SERVERS",
            "--sfu-ice-servers",
            r#"[{"urls":["turn:turn.b.example:3478"],"username":"b","credential":"b"}]"#,
            r#"[{"urls":["stun:stun.c.example:3478"]}]"#,
        ),
        (
            "/sfu_process",
            "AD4M_SFU_PROCESS",
            "--sfu-process",
            "false",
            "true",
        ),
        (
            "/sfu_service_url",
            "AD4M_SFU_SERVICE_URL",
            "--sfu-service-url",
            "wss://sfu-b.example",
            "wss://sfu-c.example",
        ),
        (
            "/sfu_service_public_url",
            "AD4M_SFU_SERVICE_PUBLIC_URL",
            "--sfu-service-public-url",
            "wss://sfu-b.example",
            "wss://sfu-c.example",
        ),
        (
            "/sfu_service_listen",
            "AD4M_SFU_SERVICE_LISTEN",
            "--sfu-service-listen",
            "0.0.0.0:12102",
            "0.0.0.0:12103",
        ),
        (
            "/identity/storeUrl",
            "AD4M_IDENTITY_STORE_URL",
            "--identity-store-url",
            "http://127.0.0.1:8081",
            "http://127.0.0.1:8082",
        ),
        (
            "/identity/allowPrivateSrc",
            "AD4M_IDENTITY_ALLOW_PRIVATE_SRC",
            "--identity-allow-private-src",
            "true",
            "false",
        ),
        (
            "/log_dir",
            "AD4M_LOG_DIR",
            "--log-dir",
            "/b/logs",
            "/c/logs",
        ),
        (
            "/local_ai_dir",
            "AD4M_LOCAL_AI_DIR",
            "--local-ai-dir",
            "/store-b",
            "/store-c",
        ),
        (
            "/local_ai_autostart",
            "AD4M_LOCAL_AI_AUTOSTART",
            "--local-ai-autostart",
            "false",
            "true",
        ),
        (
            "/local_ai_device",
            "AD4M_LOCAL_AI_DEVICE",
            "--local-ai-device",
            "vulkan",
            "cpu",
        ),
    ];

    /// For every row of [`OVERRIDABLE`]: the variable alone, the flag alone,
    /// and the flag over the variable each change that key and no other.
    /// The file is a struct literal, so a new `ExecutorConfigFile` field
    /// does not compile here until it is set, and then fails the
    /// completeness check until it has a row (or is listed as flagless).
    #[test]
    fn every_key_is_overridden_by_its_variable_and_flag_and_nothing_else() {
        let _env = lock_env();
        let dir = scratch_dir("precedence-table");
        let file = ExecutorConfigFile {
            app_data_path: Some("/a".into()),
            port: Some(14100),
            hc_admin_port: Some(14101),
            hc_app_port: Some(14102),
            localhost: Some(true),
            run_dapp_server: Some(true),
            auto_permit_cap_requests: Some(true),
            multi_user_config: Some(MultiUserSettings {
                enabled: true,
                smtp_config: None,
                tls_config: Some(TlsSettings {
                    enabled: true,
                    cert_file_path: "/a/cert".into(),
                    key_file_path: "/a/key".into(),
                    tls_port: Some(14103),
                }),
            }),
            log_config: Some([("holochain".to_string(), "warn".to_string())].into()),
            mcp_enabled: Some(true),
            mcp_port: Some(14104),
            sfu_bind_addr: Some("192.168.0.10".into()),
            sfu_udp_port: Some(40000),
            sfu_public_addr: Some("203.0.113.10".into()),
            sfu_stun_server: Some("stun.a.example:3478".into()),
            sfu_ice_servers: Some(vec![rust_executor::sfu::IceServerSetting {
                urls: vec!["stun:stun.a.example:3478".into()],
                ..Default::default()
            }]),
            sfu_process: Some(true),
            sfu_service_url: Some("wss://sfu-a.example".into()),
            sfu_service_public_url: Some("wss://sfu-a.example".into()),
            sfu_service_listen: Some("0.0.0.0:12101".into()),
            identity: Some(rust_executor::config_file::IdentityFileSettings {
                store_url: Some("http://127.0.0.1:8080".into()),
                store_keys: Some(vec!["z6MkA".into()]),
                allow_private_src: Some(false),
            }),
            log_dir: Some("/a/logs".into()),
            public_origins: Some(vec!["https://a.example".into()]),
            local_ai_dir: Some("/store-a".into()),
            local_ai_autostart: Some(true),
            local_ai_device: Some(Backend::Cuda),
            // File-only keys with no variable or flag, so unset here.
            ai_endpoints: None,
            ai_models: None,
            ai_defaults: None,
        };
        let file_json = serde_json::to_value(&file).unwrap();
        let config = write_config(&dir, &file_json.to_string());

        fn leaves(value: &serde_json::Value, at: String, out: &mut Vec<String>) {
            match value.as_object() {
                Some(object) => {
                    for (key, value) in object {
                        leaves(value, format!("{at}/{key}"), out);
                    }
                }
                None => out.push(at),
            }
        }
        let mut keys = Vec::new();
        leaves(&file_json, String::new(), &mut keys);
        let flagless = [
            "/log_config/holochain",
            "/multi_user_config/smtp_config",
            "/multi_user_config/tls_config/enabled",
            // A list: `identity_store_keys_take_a_comma_separated_list` covers it.
            "/identity/storeKeys",
            // A list: `public_origins_take_a_repeated_or_comma_separated_list` covers it.
            "/public_origins",
        ];
        for key in keys.iter().filter(|key| !flagless.contains(&key.as_str())) {
            assert!(
                OVERRIDABLE.iter().any(|row| row.0 == key),
                "{key} has no row in OVERRIDABLE"
            );
        }

        let as_json = |value: &str| {
            serde_json::from_str(value).unwrap_or_else(|_| serde_json::Value::from(value))
        };
        assert_eq!(
            serde_json::to_value(merged(&["--config", &config], &[])).unwrap(),
            file_json
        );
        for &(pointer, var, flag, b, c) in OVERRIDABLE {
            let expect = |value: &str| {
                let mut expected = file_json.clone();
                *expected.pointer_mut(pointer).unwrap() = as_json(value);
                expected
            };
            let actual = |argv: &[&str], env: &[(&'static str, &str)]| {
                let mut full = vec!["--config", config.as_str()];
                full.extend_from_slice(argv);
                serde_json::to_value(merged(&full, env)).unwrap()
            };
            assert_eq!(actual(&[], &[(var, b)]), expect(b), "{var} over the file");
            assert_eq!(actual(&[flag, b], &[]), expect(b), "{flag} over the file");
            assert_eq!(
                actual(&[flag, c], &[(var, b)]),
                expect(c),
                "{flag} over {var}"
            );
        }
        std::fs::remove_dir_all(&dir).unwrap();
    }

    /// `--identity-store-keys` / `AD4M_IDENTITY_STORE_KEYS` take a comma-separated list and
    /// replace the file's, the flag over the variable; both identity keys reach the config.
    #[test]
    fn identity_store_keys_take_a_comma_separated_list() {
        let _env = lock_env();
        let dir = scratch_dir("identity-keys");
        let config = write_config(
            &dir,
            r#"{"identity": {"storeUrl": "http://127.0.0.1:8080", "storeKeys": ["z6MkA"]}}"#,
        );
        let keys = |argv: &[&str], env: &[(&'static str, &str)]| {
            let mut full = vec!["--config", config.as_str()];
            full.extend_from_slice(argv);
            resolve(&full, env).unwrap().config.identity_store_keys
        };
        let list = |items: &[&str]| Some(items.iter().map(|s| s.to_string()).collect::<Vec<_>>());
        assert_eq!(keys(&[], &[]), list(&["z6MkA"]));
        assert_eq!(
            keys(&[], &[("AD4M_IDENTITY_STORE_KEYS", "z6MkB,z6MkC")]),
            list(&["z6MkB", "z6MkC"])
        );
        assert_eq!(
            keys(
                &["--identity-store-keys", "z6MkD"],
                &[("AD4M_IDENTITY_STORE_KEYS", "z6MkB")]
            ),
            list(&["z6MkD"])
        );
        let resolved = resolve(&["--config", &config], &[]).unwrap().config;
        assert_eq!(
            resolved.identity_store_url.as_deref(),
            Some("http://127.0.0.1:8080")
        );
        std::fs::remove_dir_all(&dir).unwrap();
    }

    /// A TURN credential given to `--sfu-ice-servers` reaches the config and
    /// the override that pins it, and neither is printed. A value that does not
    /// parse is refused, naming the source and never the credential.
    #[test]
    fn the_ice_servers_flag_reaches_the_config_and_its_credential_is_never_shown() {
        let _env = lock_env();
        let json = r#"[{"urls":["turn:turn.example.org:3478"],"username":"caller","credential":"turn-secret"}]"#;
        let resolved = resolve(&["--sfu-ice-servers", json], &[]).unwrap();
        let servers = resolved.config.sfu_ice_servers.as_ref().expect("set");
        assert_eq!(servers[0].credential.as_deref(), Some("turn-secret"));
        assert_eq!(resolved.config.pinned_config_keys, vec!["sfu_ice_servers"]);
        let printed = resolved.redacted_json();
        assert_eq!(printed["sfuIceServers"][0]["credential"], REDACTED);
        assert_eq!(
            printed["configOverrides"]["sfu_ice_servers"][0]["credential"],
            REDACTED
        );
        assert!(!printed.to_string().contains("turn-secret"), "{printed}");
        let logged = format!("{:?}", resolved.config);
        assert!(!logged.contains("turn-secret"), "{logged}");

        for bad in [
            // The whole array quoted once more: a string, not an array.
            serde_json::to_string(json).unwrap(),
            json.replace("credential", "credentail"),
            "turn:turn-secret@turn.example.org".to_string(),
        ] {
            let error = resolve(&[], &[("AD4M_SFU_ICE_SERVERS", &bad)])
                .err()
                .expect("refused");
            let error = format!("{error:#}");
            assert!(error.contains("AD4M_SFU_ICE_SERVERS"), "{error}");
            assert!(!error.contains("turn-secret"), "{error}");
        }

        // The same quoted array in the config file: the start error names the key only.
        let dir = scratch_dir("ice-servers");
        let quoted = serde_json::json!({ "sfu_ice_servers": json }).to_string();
        let config = write_config(&dir, &quoted);
        let error = resolve(&["--config", &config], &[]).err().expect("refused");
        let error = format!("{error:#}");
        assert!(error.contains("sfu_ice_servers"), "{error}");
        assert!(!error.contains("turn-secret"), "{error}");
        std::fs::remove_dir_all(&dir).unwrap();

        // A password inside a URL: refused at start, and never shown.
        let userinfo = r#"[{"urls":["turn:caller:turn-secret@turn.example.org:3478"]}]"#;
        let error = resolve(&["--sfu-ice-servers", userinfo], &[])
            .err()
            .expect("refused");
        let error = format!("{error:#}");
        assert!(error.contains("sfu_ice_servers"), "{error}");
        assert!(!error.contains("turn-secret"), "{error}");
    }

    /// A relay's shared secret given to `--sfu-ice-servers` reaches the config
    /// whole, through the override that pins it too, and is printed and logged
    /// by neither; beside a credential it stops the start.
    #[test]
    fn the_ice_servers_secret_reaches_the_config_and_is_never_shown() {
        let _env = lock_env();
        let json = r#"[{"urls":["turns:turn.example.org:443"],"secret":"shared-relay-secret"}]"#;
        let resolved = resolve(&["--sfu-ice-servers", json], &[]).unwrap();
        let servers = resolved.config.sfu_ice_servers.as_ref().expect("set");
        assert_eq!(
            servers[0].secret.as_ref().expect("set").expose(),
            "shared-relay-secret"
        );
        assert_eq!(
            resolved.config.config_overrides["sfu_ice_servers"][0]["secret"],
            "shared-relay-secret"
        );
        let printed = resolved.redacted_json();
        assert_eq!(printed["sfuIceServers"][0]["secret"], REDACTED);
        assert_eq!(
            printed["configOverrides"]["sfu_ice_servers"][0]["secret"],
            REDACTED
        );
        assert!(
            !printed.to_string().contains("shared-relay-secret"),
            "{printed}"
        );
        let logged = format!("{:?}", resolved.config);
        assert!(!logged.contains("shared-relay-secret"), "{logged}");

        let both = json.replace(r#""secret""#, r#""credential":"turn-password","secret""#);
        let error = resolve(&["--sfu-ice-servers", &both], &[])
            .err()
            .expect("refused");
        let error = format!("{error:#}");
        assert!(error.contains("sfu_ice_servers"), "{error}");
        assert!(!error.contains("shared-relay-secret"), "{error}");
        assert!(!error.contains("turn-password"), "{error}");
    }

    /// `--public-origin` (repeated or comma separated) / `AD4M_PUBLIC_ORIGINS` replace the
    /// file's `public_origins`, the flag over the variable.
    #[test]
    fn public_origins_take_a_repeated_or_comma_separated_list() {
        let _env = lock_env();
        let dir = scratch_dir("public-origins");
        let config = write_config(&dir, r#"{"public_origins": ["https://a.example"]}"#);
        let origins = |argv: &[&str], env: &[(&'static str, &str)]| {
            let mut full = vec!["--config", config.as_str()];
            full.extend_from_slice(argv);
            resolve(&full, env).unwrap().config.public_origins
        };
        let list = |items: &[&str]| Some(items.iter().map(|s| s.to_string()).collect::<Vec<_>>());
        assert_eq!(origins(&[], &[]), list(&["https://a.example"]));
        assert_eq!(
            origins(
                &[],
                &[(
                    "AD4M_PUBLIC_ORIGINS",
                    "https://b.example,https://c.example:8443"
                )]
            ),
            list(&["https://b.example", "https://c.example:8443"])
        );
        assert_eq!(
            origins(
                &[
                    "--public-origin",
                    "https://d.example",
                    "--public-origin",
                    "https://e.example"
                ],
                &[("AD4M_PUBLIC_ORIGINS", "https://b.example")]
            ),
            list(&["https://d.example", "https://e.example"])
        );
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn auto_permit_defaults_to_true_without_a_config_file_and_false_with_one() {
        let _env = lock_env();
        let dir = scratch_dir("auto-permit");
        let config = write_config(&dir, "{}");
        assert_eq!(
            resolve(&[], &[]).unwrap().config.auto_permit_cap_requests,
            Some(true)
        );
        assert!(!resolve(&["--config", &config], &[])
            .unwrap()
            .config
            .auto_permit_cap_requests
            .unwrap_or_default());
        assert_eq!(
            resolve(
                &["--config", &config, "--auto-permit-cap-requests", "true"],
                &[]
            )
            .unwrap()
            .config
            .auto_permit_cap_requests,
            Some(true)
        );
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn tls_flags_lay_over_the_file_and_the_port_defaults_to_port_plus_one() {
        let _env = lock_env();
        let dir = scratch_dir("tls");
        let config = write_config(
            &dir,
            r#"{"port": 14400, "multi_user_config": {"enabled": true, "smtp_config": null,
                "tls_config": {"enabled": true, "cert_file_path": "/file/cert.pem",
                               "key_file_path": "/file/key.pem", "tls_port": null}}}"#,
        );
        let tls = resolve(&["--config", &config], &[])
            .unwrap()
            .config
            .tls
            .unwrap();
        assert_eq!(
            (tls.cert_file_path.as_str(), tls.tls_port),
            ("/file/cert.pem", 14401)
        );

        let tls = resolve(
            &["--config", &config, "--tls-cert-file", "/flag/cert.pem"],
            &[("AD4M_TLS_PORT", "14999")],
        )
        .unwrap()
        .config
        .tls
        .unwrap();
        assert_eq!(
            (
                tls.cert_file_path.as_str(),
                tls.key_file_path.as_str(),
                tls.tls_port
            ),
            ("/flag/cert.pem", "/file/key.pem", 14999)
        );

        let no_file = resolve(
            &["--tls-cert-file", "c.pem", "--tls-key-file", "k.pem"],
            &[],
        )
        .unwrap()
        .config;
        assert_eq!(no_file.tls.unwrap().tls_port, 12001);

        let err = resolve(&["--tls-cert-file", "c.pem"], &[])
            .err()
            .expect("a certificate without a key is an error");
        assert!(err.to_string().contains("TLS needs both"), "{err}");
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn an_inline_secret_in_the_config_file_stops_run() {
        let _env = lock_env();
        let dir = scratch_dir("inline");
        let config = write_config(&dir, r#"{"admin_credential": "s3cret"}"#);
        let err = resolve(&["--config", &config], &[])
            .err()
            .expect("an inline secret is an error");
        let message = format!("{err:#}");
        assert!(
            message.contains("admin_credential is not allowed"),
            "{message}"
        );
        assert!(!message.contains("s3cret"), "{message}");
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn secrets_come_from_files_and_config_print_redacts_them() {
        let _env = lock_env();
        let dir = scratch_dir("secrets");
        let smtp = write_secret(&dir.join("smtp"), "smtp-secret\n");
        let admin = write_secret(&dir.join("admin"), "admin-secret\n");
        let unlock = write_secret(&dir.join("unlock"), "unlock-secret\n");
        let config = write_config(
            &dir,
            &format!(
                r#"{{"multi_user_config": {{"enabled": true, "tls_config": null,
                    "smtp_config": {{"enabled": true, "host": "smtp.example", "port": 465,
                        "username": "u", "from_address": "f", "password_file": "{smtp}"}}}}}}"#
            ),
        );
        let resolved = resolve(
            &["--config", &config],
            &[
                ("AD4M_ADMIN_CREDENTIAL_FILE", &admin),
                ("AD4M_UNLOCK_PASSPHRASE_FILE", &unlock),
            ],
        )
        .unwrap();
        assert!(credential_is(&resolved, "admin-secret"));
        assert_eq!(
            resolved.config.smtp_config.as_ref().unwrap().password,
            "smtp-secret"
        );
        assert_eq!(resolved.unlock_passphrase.as_deref(), Some("unlock-secret"));

        let printed = serde_json::to_string_pretty(&resolved.redacted_json()).unwrap();
        for secret in ["smtp-secret", "admin-secret", "unlock-secret"] {
            assert!(!printed.contains(secret), "{printed}");
        }
        let json = resolved.redacted_json();
        assert_eq!(json["adminCredential"], REDACTED);
        assert_eq!(json["smtpConfig"]["password"], REDACTED);
        assert_eq!(json["unlockPassphrase"], REDACTED);
        assert_eq!(json["smtpConfig"]["host"], "smtp.example");
        // The config names its file, whose folder name holds "secret": check the values.
        let debug = format!("{:?}", resolved.config);
        for secret in ["smtp-secret", "admin-secret", "unlock-secret"] {
            assert!(!debug.contains(secret), "{debug}");
        }

        // A flag beats AD4M_ADMIN_CREDENTIAL_FILE.
        let resolved = resolve(
            &["--config", &config, "--admin-credential", "from-flag"],
            &[("AD4M_ADMIN_CREDENTIAL_FILE", &admin)],
        )
        .unwrap();
        assert!(credential_is(&resolved, "from-flag"));

        let err = resolve(
            &["--config", &config],
            &[
                ("AD4M_ADMIN_CREDENTIAL", "a"),
                ("AD4M_ADMIN_CREDENTIAL_FILE", &admin),
            ],
        )
        .err()
        .expect("two sources for one secret is an error");
        assert!(format!("{err:#}").contains("set only one"), "{err:#}");
        std::fs::remove_dir_all(&dir).unwrap();
    }

    /// An empty admin credential would grant every capability to a client
    /// that sends no token, so it stops `run` from every source.
    #[cfg(unix)]
    #[test]
    fn an_empty_admin_credential_stops_run() {
        let _env = lock_env();
        let dir = scratch_dir("empty-admin");
        let empty = write_secret(&dir.join("admin"), "\n");
        let err = resolve(&[], &[("AD4M_ADMIN_CREDENTIAL_FILE", &empty)])
            .err()
            .expect("an empty credential file is an error");
        assert!(format!("{err:#}").contains("is empty"), "{err:#}");

        assert!(
            resolve(&["--admin-credential", ""], &[]).is_err(),
            "an empty --admin-credential is an error"
        );
        std::fs::remove_dir_all(&dir).unwrap();
    }

    /// An empty `AD4M_<FLAG>` (say `AD4M_APP_DATA_PATH=${DATA_DIR}` with
    /// `DATA_DIR` unset) is an error that names the variable, never a value
    /// laid over the file. An empty flag value is an error that names the
    /// flag. The test walks every flag, so a new one is covered too.
    #[test]
    fn an_empty_variable_or_flag_is_an_error_that_names_it() {
        use clap::CommandFactory;
        let _env = lock_env();
        let dir = scratch_dir("empty-value");
        let config = write_config(&dir, r#"{"app_data_path": "/from/file"}"#);
        // Every flag is checked before failing, so the message lists them all.
        let mut wrong = Vec::new();
        let mut check =
            |argv: &[&str], env: &[(&'static str, &str)], name: &str| match resolve(argv, env) {
                Ok(resolved) => wrong.push(format!(
                    "empty {name} accepted, app_data_path {:?}",
                    resolved.config.app_data_path
                )),
                Err(err) if !format!("{err:#}").contains(name) => {
                    wrong.push(format!("empty {name}: {}", format!("{err:#}").trim()))
                }
                Err(_) => {}
            };
        let mut checked = 0;
        for arg in Cli::command().get_arguments() {
            let Some(var) = arg.get_env().and_then(|var| var.to_str()) else {
                continue;
            };
            let var: &'static str = Box::leak(var.to_owned().into_boxed_str());
            let flag = format!("--{}", arg.get_long().unwrap());
            let file: &[&str] = if var == "AD4M_CONFIG" {
                &[]
            } else {
                &["--config", &config]
            };
            check(file, &[(var, "")], var);
            let mut argv = file.to_vec();
            argv.extend([flag.as_str(), ""]);
            check(&argv, &[], &flag);
            checked += 1;
        }
        assert!(wrong.is_empty(), "{}", wrong.join("\n"));
        assert_eq!(checked, 55, "every flag of run has a variable");
        std::fs::remove_dir_all(&dir).unwrap();
    }

    /// A whitespace-only value is as empty as `""`: `AD4M_APP_DATA_PATH=" "`
    /// would otherwise create a directory named ` ` under the working
    /// directory. Every flag and its variable refuse it, naming themselves.
    #[test]
    fn a_whitespace_only_variable_or_flag_is_an_error_that_names_it() {
        use clap::CommandFactory;
        let _env = lock_env();
        let dir = scratch_dir("blank-value");
        let config = write_config(&dir, r#"{"app_data_path": "/from/file"}"#);
        let mut wrong = Vec::new();
        for arg in Cli::command().get_arguments() {
            let Some(var) = arg.get_env().and_then(|var| var.to_str()) else {
                continue;
            };
            let var: &'static str = Box::leak(var.to_owned().into_boxed_str());
            let flag = format!("--{}", arg.get_long().unwrap());
            let file: &[&str] = if var == "AD4M_CONFIG" {
                &[]
            } else {
                &["--config", &config]
            };
            for blank in [" ", "\t", " \n "] {
                let mut argv = file.to_vec();
                argv.extend([flag.as_str(), blank]);
                for (name, result) in [
                    (var, resolve(file, &[(var, blank)])),
                    (flag.as_str(), resolve(&argv, &[])),
                ] {
                    match result {
                        Ok(resolved) => wrong.push(format!(
                            "{name}={blank:?} accepted, app_data_path {:?}",
                            resolved.config.app_data_path
                        )),
                        Err(err) if !format!("{err:#}").contains(name) => {
                            wrong.push(format!("{name}={blank:?}: {}", format!("{err:#}").trim()))
                        }
                        Err(_) => {}
                    }
                }
            }
        }
        assert!(wrong.is_empty(), "{}", wrong.join("\n"));
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn a_group_readable_secret_file_stops_run() {
        use std::os::unix::fs::PermissionsExt;
        let _env = lock_env();
        let dir = scratch_dir("mode");
        let unlock = write_secret(&dir.join("unlock"), "unlock-secret\n");
        std::fs::set_permissions(&unlock, std::fs::Permissions::from_mode(0o640)).unwrap();
        let err = resolve(&[], &[("AD4M_UNLOCK_PASSPHRASE_FILE", &unlock)])
            .err()
            .expect("a group-readable secret file is an error");
        let message = format!("{err:#}");
        assert!(message.contains("mode 0640"), "{message}");
        assert!(!message.contains("unlock-secret"), "{message}");
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
