//! `ad4m-executor node`: the node agent of `rust_executor::node`. Off unless this command
//! runs. The secrets come from the environment: `INTERNAL_API_TOKEN` (the hosting backend's),
//! `AD4M_NODE_SECRET` (derives each tenant's admin credential) and `AD4M_NODE_CONTROL_TOKEN`
//! (the bearer of the control socket).

use anyhow::{anyhow, bail, Result};
use rust_executor::directory::client::DirectoryLink;
use rust_executor::node::fence::Fence;
use rust_executor::node::idle::IdlePolicy;
use rust_executor::node::limits::TenantLimits;
use rust_executor::node::{NodeAgent, NodeConfig, NodeConfigSection};
use rust_executor::svc_kit::Backoff;
use std::net::SocketAddr;
use std::path::PathBuf;
use std::time::Duration;

/// Arguments of `node`. A flag overrides the `node` section of `--config`.
#[derive(Debug, clap::Args)]
#[command(
    about = "Run the node agent: supervise the tenant executors of this machine",
    long_about = "Starts, stops, restarts, limits, suspends and wakes one executor process per \
tenant, and proxies client connections to them (/t/<tenant>/<path>). Requests come in on the \
control socket (POST /node). Needs INTERNAL_API_TOKEN, AD4M_NODE_SECRET and \
AD4M_NODE_CONTROL_TOKEN in the environment."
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
    /// `never`, `after:<secs>` or `after-unless-triggers:<secs>` (default: after-unless-triggers
    /// 900).
    #[arg(long)]
    pub idle: Option<String>,
    /// Memory limit per tenant, MiB. Enforced by a cgroup, or reported as not enforced.
    #[arg(long)]
    pub memory_mb: Option<u64>,
    /// Task (thread) limit per tenant. Enforced by a cgroup, or reported as not enforced.
    #[arg(long)]
    pub threads: Option<u32>,
    /// Open file descriptor limit per tenant process.
    #[arg(long)]
    pub fds: Option<u64>,
    /// Seconds between idle checks (default 10).
    #[arg(long)]
    pub sweep_secs: Option<u64>,
    /// Seconds between the snapshots of a running tenant, which a failover restores from
    /// (default: the config file's `snapshot_interval_secs`, else none).
    #[arg(long)]
    pub snapshot_interval_secs: Option<u64>,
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

fn parse_idle(text: &str) -> Result<IdlePolicy> {
    if text == "never" {
        return Ok(IdlePolicy::Never);
    }
    let (kind, secs) = text.split_once(':').ok_or_else(|| {
        anyhow!("--idle: use never, after:<secs> or after-unless-triggers:<secs>")
    })?;
    let secs: u32 = secs
        .parse()
        .map_err(|_| anyhow!("--idle: seconds are not a number"))?;
    match kind {
        "after" => Ok(IdlePolicy::After { secs }),
        "after-unless-triggers" => Ok(IdlePolicy::AfterUnlessTriggers { secs }),
        _ => bail!("--idle: unknown policy {kind:?}"),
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
    let idle = match args.idle {
        Some(text) => parse_idle(&text)?,
        None => section.idle.unwrap_or_default(),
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
        internal_api_token: secret("INTERNAL_API_TOKEN")?,
        tenant_secret: secret("AD4M_NODE_SECRET")?,
        control_token: secret("AD4M_NODE_CONTROL_TOKEN")?,
        control_listen: loopback(args.control_listen, section.control_listen)?,
        proxy_listen: loopback(args.proxy_listen, section.proxy_listen)?,
        idle,
        limits,
        sweep_interval: Duration::from_secs(args.sweep_secs.or(section.sweep_secs).unwrap_or(10)),
        backoff: Backoff {
            first_ms: 1000,
            max_ms: 30_000,
            stable_run_ms: 60_000,
        },
        directory,
        max_failures: 5,
        snapshot_interval_secs: args
            .snapshot_interval_secs
            .or(section.snapshot_interval_secs)
            .unwrap_or(0),
    };
    Ok((config, args.ports_file))
}

pub async fn run(args: NodeArgs) -> Result<()> {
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_idle_flag_names_a_policy() {
        assert_eq!(parse_idle("never").unwrap(), IdlePolicy::Never);
        assert_eq!(
            parse_idle("after:30").unwrap(),
            IdlePolicy::After { secs: 30 }
        );
        assert_eq!(
            parse_idle("after-unless-triggers:900").unwrap(),
            IdlePolicy::AfterUnlessTriggers { secs: 900 }
        );
        assert!(parse_idle("after").is_err());
        assert!(parse_idle("sometimes:5").is_err());
    }
}
