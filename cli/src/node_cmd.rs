//! `ad4m-executor node`: the node agent of `rust_executor::node`. Off unless this command
//! runs. The secrets come from the environment: `EXECUTOR_TOKEN_KEY` (derives each tenant's token
//! for the hosting backend),
//! `AD4M_NODE_SECRET` (derives each tenant's admin credential) and `AD4M_NODE_CONTROL_TOKEN`
//! (the bearer of the control socket).

use anyhow::{anyhow, bail, Result};
use rust_executor::directory::client::DirectoryLink;
use rust_executor::node::fence::Fence;
use rust_executor::node::limits::TenantLimits;
use rust_executor::node::platform::PlatformLink;
use rust_executor::node::{NodeAgent, NodeConfig, NodeConfigSection};
use rust_executor::svc_kit::Backoff;
use std::net::SocketAddr;
use std::path::PathBuf;
use std::time::Duration;

/// Arguments of `node`. A flag overrides the `node` section of `--config`.
#[derive(Debug, clap::Args)]
#[command(
    about = "Run the node agent: supervise the instance executors of this machine",
    long_about = "Starts, stops, restarts and limits one executor process per instance, unlocks \
each one's agent itself, and proxies client connections to the running ones \
(/t/<instance>/<path>). An instance never suspends. Requests come in on the control socket \
(POST /node). Needs EXECUTOR_TOKEN_KEY (derives each instance's bearer token for the hosting \
backend; the backend holds the same key, and whoever holds it can mint every instance's token), \
AD4M_NODE_SECRET (derives each instance's admin \
credential and unlock passphrase) and AD4M_NODE_CONTROL_TOKEN in the environment. With \
PLATFORM_TENANT_STATE_URL set (and PLATFORM_SERVICE_TOKEN and PLATFORM_SERVICE_HMAC_SECRET), \
it tells the platform when a person joins or leaves an instance."
)]
pub struct NodeArgs {
    /// A config file whose `node` section holds these settings.
    #[arg(long)]
    pub config: Option<PathBuf>,
    /// Holds the tenants' data folders and node-state.json.
    #[arg(long)]
    pub data_root: Option<PathBuf>,
    /// The executor binary tenants run (default: this binary).
    #[arg(long)]
    pub executor_bin: Option<PathBuf>,
    /// The hosting backend, e.g. http://127.0.0.1:4000.
    #[arg(long)]
    pub hosting_backend_url: Option<String>,
    /// Control socket address (default 127.0.0.1:0).
    #[arg(long)]
    pub control_listen: Option<SocketAddr>,
    /// Proxy address (default 127.0.0.1:0).
    #[arg(long)]
    pub proxy_listen: Option<SocketAddr>,
    /// Memory limit per tenant, MiB. Enforced by a cgroup, or reported as not enforced.
    #[arg(long)]
    pub memory_mb: Option<u64>,
    /// Task (thread) limit per tenant. Enforced by a cgroup, or reported as not enforced.
    #[arg(long)]
    pub threads: Option<u32>,
    /// Open file descriptor limit per tenant process.
    #[arg(long)]
    pub fds: Option<u64>,
    /// Seconds between the snapshots of a running tenant, which a failover restores from
    /// (default: the config file's `snapshot_interval_secs`, else
    /// [`DEFAULT_SNAPSHOT_INTERVAL_SECS`]; 0 turns them off).
    #[arg(long)]
    pub snapshot_interval_secs: Option<u64>,
    /// The domain the gateway serves instances under (the gateway's --base-domain). Each tenant
    /// gets https://<instance>.<base-domain> as its public origin (http:// for a localhost base
    /// domain), the audience a key login must name. Default: the config file's `base_domain`,
    /// else tenants have no public origin.
    #[arg(long)]
    pub base_domain: Option<String>,
    /// Write the bound addresses here as JSON once the node listens.
    #[arg(long)]
    pub ports_file: Option<PathBuf>,
    /// Join this directory (e.g. http://127.0.0.1:4100): the node serves a tenant only while
    /// its lease holds. Needs --node-id and AD4M_DIRECTORY_NODE_TOKEN.
    #[arg(long, requires = "node_id")]
    pub directory_url: Option<String>,
    /// The name of this node in the directory.
    #[arg(long)]
    pub node_id: Option<String>,
    /// Milliseconds between lease renewals (default 3000).
    #[arg(long, default_value_t = 3000)]
    pub directory_renew_ms: u64,
}

/// The node's link to the platform, from the environment: `None` while
/// `PLATFORM_TENANT_STATE_URL` is unset; with it set, the token and the HMAC secret must be too.
fn platform_link(env: impl Fn(&str) -> Option<String>) -> Result<Option<PlatformLink>> {
    let need = |name: &str| {
        env(name)
            .filter(|v| !v.is_empty())
            .ok_or_else(|| anyhow!("{name} is not set (needed with PLATFORM_TENANT_STATE_URL)"))
    };
    let Some(url) = env("PLATFORM_TENANT_STATE_URL").filter(|v| !v.is_empty()) else {
        return Ok(None);
    };
    Ok(Some(PlatformLink {
        tenant_state_url: url,
        token: need("PLATFORM_SERVICE_TOKEN")?,
        hmac_secret: need("PLATFORM_SERVICE_HMAC_SECRET")?,
    }))
}

/// The interval of a node's live snapshots when neither the flag nor the config file sets one. A
/// failover restores the newest snapshot, so a tenant loses at most this much of its writes.
pub const DEFAULT_SNAPSHOT_INTERVAL_SECS: u64 = 300;

/// The flag, else the config file, else [`DEFAULT_SNAPSHOT_INTERVAL_SECS`]. 0 means none.
fn snapshot_interval(flag: Option<u64>, file: Option<u64>) -> u64 {
    flag.or(file).unwrap_or(DEFAULT_SNAPSHOT_INTERVAL_SECS)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_node_snapshots_by_default_and_0_turns_it_off() {
        assert_eq!(
            snapshot_interval(None, None),
            DEFAULT_SNAPSHOT_INTERVAL_SECS
        );
        assert_eq!(snapshot_interval(None, Some(60)), 60);
        assert_eq!(snapshot_interval(Some(10), Some(60)), 10);
        assert_eq!(snapshot_interval(Some(0), Some(60)), 0);
    }

    fn env(pairs: &'static [(&'static str, &'static str)]) -> impl Fn(&str) -> Option<String> {
        move |name| {
            pairs
                .iter()
                .find(|(k, _)| *k == name)
                .map(|(_, v)| v.to_string())
        }
    }

    #[test]
    fn the_platform_link_is_off_without_a_url() {
        assert!(platform_link(env(&[])).unwrap().is_none());
        const ONLY_SECRETS: &[(&str, &str)] = &[
            ("PLATFORM_SERVICE_TOKEN", "t"),
            ("PLATFORM_SERVICE_HMAC_SECRET", "s"),
        ];
        assert!(platform_link(env(ONLY_SECRETS)).unwrap().is_none());
    }

    #[test]
    fn the_platform_link_needs_the_token_and_the_secret_with_a_url() {
        const URL: &str = "http://127.0.0.1:1/v1/internal/tenant-state";
        const NO_SECRET: &[(&str, &str)] = &[
            ("PLATFORM_TENANT_STATE_URL", URL),
            ("PLATFORM_SERVICE_TOKEN", "t"),
        ];
        let error = platform_link(env(NO_SECRET)).err().unwrap();
        assert!(error.to_string().contains("PLATFORM_SERVICE_HMAC_SECRET"));
        const ALL: &[(&str, &str)] = &[
            ("PLATFORM_TENANT_STATE_URL", URL),
            ("PLATFORM_SERVICE_TOKEN", "t"),
            ("PLATFORM_SERVICE_HMAC_SECRET", "s"),
        ];
        let link = platform_link(env(ALL)).unwrap().unwrap();
        assert_eq!(link.tenant_state_url, URL);
    }
}

fn secret(name: &str) -> Result<String> {
    std::env::var(name)
        .ok()
        .filter(|v| !v.is_empty())
        .ok_or_else(|| anyhow!("{name} is not set"))
}

/// The settings of the file's `node` section and the flags, as a [`NodeConfig`].
fn resolve(args: NodeArgs) -> Result<(NodeConfig, Option<PathBuf>)> {
    let section = match &args.config {
        Some(path) => rust_executor::config_file::ExecutorConfigFile::load(path)?
            .node
            .unwrap_or_default(),
        None => NodeConfigSection::default(),
    };
    let data_root = args
        .data_root
        .or(section.data_root.map(PathBuf::from))
        .ok_or_else(|| anyhow!("--data-root (or node.data_root) is required"))?;
    let hosting_backend_base = args
        .hosting_backend_url
        .or(section.hosting_backend_url)
        .ok_or_else(|| {
            anyhow!("--hosting-backend-url (or node.hosting_backend_url) is required")
        })?;
    let executor_bin = match args
        .executor_bin
        .or(section.executor_bin.map(PathBuf::from))
    {
        Some(p) => p,
        None => std::env::current_exe()?,
    };
    let loopback = |addr: Option<SocketAddr>, text: Option<String>| -> Result<SocketAddr> {
        match (addr, text) {
            (Some(a), _) => Ok(a),
            (None, Some(t)) => t.parse().map_err(|e| anyhow!("{t:?}: {e}")),
            (None, None) => Ok("127.0.0.1:0".parse()?),
        }
    };
    let file_limits = section.limits.unwrap_or_default();
    let limits = TenantLimits {
        memory_mb: args.memory_mb.or(file_limits.memory_mb),
        threads: args.threads.or(file_limits.threads),
        fds: args.fds.or(file_limits.fds),
    };
    let directory = match (args.directory_url, args.node_id) {
        (Some(url), Some(node_id)) => {
            if !rust_executor::node::valid_tenant_name(&node_id) {
                bail!("--node-id {node_id:?} is not a valid name");
            }
            Some(DirectoryLink {
                url: url.trim_end_matches('/').to_string(),
                token: secret("AD4M_DIRECTORY_NODE_TOKEN")?,
                node_id,
                renew_every: Duration::from_millis(args.directory_renew_ms.max(50)),
                fence: std::sync::Arc::new(Fence::new()),
            })
        }
        _ => None,
    };
    let config = NodeConfig {
        executor_bin,
        data_root,
        hosting_backend_base: hosting_backend_base.trim_end_matches('/').to_string(),
        executor_token_key: secret("EXECUTOR_TOKEN_KEY")?,
        tenant_secret: secret("AD4M_NODE_SECRET")?,
        control_token: secret("AD4M_NODE_CONTROL_TOKEN")?,
        control_listen: loopback(args.control_listen, section.control_listen)?,
        proxy_listen: loopback(args.proxy_listen, section.proxy_listen)?,
        limits,
        backoff: Backoff {
            first_ms: 1000,
            max_ms: 30_000,
            stable_run_ms: 60_000,
        },
        directory,
        base_domain: args
            .base_domain
            .or(section.base_domain)
            .map(|d| d.trim().trim_end_matches('.').to_ascii_lowercase())
            .filter(|d| !d.is_empty()),
        platform: platform_link(|name| std::env::var(name).ok())?,
        max_failures: 5,
        snapshot_interval_secs: snapshot_interval(
            args.snapshot_interval_secs,
            section.snapshot_interval_secs,
        ),
    };
    Ok((config, args.ports_file))
}

pub async fn run(args: NodeArgs) -> Result<()> {
    // Without a logger every `log::` line of the node is lost, a refused report included.
    rust_executor::logging::init_cli_logging(None);
    let (config, ports_file) = resolve(args)?;
    let agent = NodeAgent::start(config).await.map_err(|e| anyhow!("{e}"))?;
    println!(
        "node agent listening: control {} proxy {}",
        agent.control_addr, agent.proxy_addr
    );
    if let Some(path) = ports_file {
        std::fs::write(
            path,
            serde_json::json!({
                "control": agent.control_addr.port(),
                "proxy": agent.proxy_addr.port(),
            })
            .to_string(),
        )?;
    }
    #[cfg(unix)]
    {
        let mut term = tokio::signal::unix::signal(tokio::signal::unix::SignalKind::terminate())?;
        tokio::select! {
            _ = tokio::signal::ctrl_c() => {}
            _ = term.recv() => {}
        }
    }
    #[cfg(not(unix))]
    tokio::signal::ctrl_c().await?;
    agent.shutdown().await;
    Ok(())
}
