//! `ad4m-executor gateway`: the front door of `rust_executor::gateway`. Off unless this command
//! runs. The secrets come from the environment: `AD4M_DIRECTORY_GATEWAY_TOKEN` (what the
//! gateway calls the directory with) and, optionally, `AD4M_GATEWAY_METRICS_TOKEN` (the bearer
//! of `GET /metrics`).

use anyhow::{anyhow, Result};
use rust_executor::gateway::{GatewayConfig, GatewayConfigSection, GatewayServer};
use std::net::SocketAddr;
use std::path::PathBuf;
use std::time::Duration;

#[derive(Debug, clap::Args)]
#[command(
    about = "Run the gateway: <instance>.<base-domain> in, the instance's node out (hosted executors)",
    long_about = "Names the instance by the request's host (<instance>.<base-domain>), asks the \
directory which node runs it and relays HTTP and WebSocket, unchanged, through that node's proxy: \
a client uses the same URLs as with a self-hosted executor. An instance the directory does not \
know is 404. A call that finds no node ready is held up to --hold-ms, then ends 429 overloaded. \
A WebSocket whose instance moves is closed with 1012 and the SDK connects again. Needs \
AD4M_DIRECTORY_GATEWAY_TOKEN in the environment."
)]
pub struct GatewayArgs {
    /// A config file with a `gateway` section (flags win).
    #[arg(long)]
    pub config: Option<PathBuf>,
    /// Listen address (default 127.0.0.1:0).
    #[arg(long)]
    pub listen: Option<SocketAddr>,
    /// The directory's address, e.g. http://127.0.0.1:4000.
    #[arg(long)]
    pub directory_url: Option<String>,
    /// The domain instances live under: `<instance>.<base-domain>`.
    #[arg(long)]
    pub base_domain: Option<String>,
    /// Milliseconds a call is held for a node that is not ready (default 5000).
    #[arg(long)]
    pub hold_ms: Option<u64>,
    /// Write the bound address here as JSON once the gateway listens.
    #[arg(long)]
    pub ports_file: Option<PathBuf>,
}

fn secret(name: &str) -> Result<String> {
    std::env::var(name)
        .ok()
        .filter(|v| !v.is_empty())
        .ok_or_else(|| anyhow!("{name} is not set"))
}

fn required<T>(flag: Option<T>, file: Option<T>, name: &str) -> Result<T> {
    flag.or(file)
        .ok_or_else(|| anyhow!("{name} is not set (flag or config file)"))
}

/// The file's `gateway` section and the flags, as a [`GatewayConfig`].
fn resolve(args: &GatewayArgs) -> Result<GatewayConfig> {
    let section = match &args.config {
        Some(path) => rust_executor::config_file::ExecutorConfigFile::load(path)?
            .gateway
            .unwrap_or_default(),
        None => GatewayConfigSection::default(),
    };
    let listen = match (args.listen, &section.listen) {
        (Some(listen), _) => listen,
        (None, Some(listen)) => listen
            .parse()
            .map_err(|e| anyhow!("gateway.listen {listen:?}: {e}"))?,
        (None, None) => "127.0.0.1:0".parse()?,
    };
    Ok(GatewayConfig {
        listen,
        directory_url: required(
            args.directory_url.clone(),
            section.directory_url,
            "--directory-url",
        )?
        .trim_end_matches('/')
        .to_string(),
        directory_token: secret("AD4M_DIRECTORY_GATEWAY_TOKEN")?,
        base_domain: required(
            args.base_domain.clone(),
            section.base_domain,
            "--base-domain",
        )?
        .to_ascii_lowercase(),
        hold_deadline: Duration::from_millis(args.hold_ms.or(section.hold_ms).unwrap_or(5000)),
        metrics_token: std::env::var("AD4M_GATEWAY_METRICS_TOKEN")
            .ok()
            .filter(|v| !v.is_empty()),
        shard: None,
    })
}

pub async fn run(args: GatewayArgs) -> Result<()> {
    let config = resolve(&args)?;
    // Every session holds two sockets.
    #[cfg(unix)]
    rust_executor::fd_limit::raise_fd_limit_at_startup();
    let server = GatewayServer::start(config)
        .await
        .map_err(|e| anyhow!("{e}"))?;
    println!("gateway listening: {}", server.addr);
    if let Some(path) = args.ports_file {
        std::fs::write(
            path,
            serde_json::json!({ "gateway": server.addr.port() }).to_string(),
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
    server.stop();
    Ok(())
}
