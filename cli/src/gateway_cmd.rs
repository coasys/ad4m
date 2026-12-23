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
    about = "Run the gateway: platform token in, the tenant's node out (hosted executors)",
    long_about = "Checks a platform access token once per request or connection (Authorization \
Bearer, or the access_token query parameter), asks the directory which node runs the tenant and \
relays HTTP and WebSocket through that node's proxy. A call that finds no node ready is held up \
to --hold-ms, then ends 429 overloaded. A WebSocket whose tenant moves keeps its socket: the \
gateway replays its subscriptions on the new node. Needs AD4M_DIRECTORY_GATEWAY_TOKEN in the \
environment."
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
    /// The platform's token keys: a JWKS file with Ed25519 keys.
    #[arg(long)]
    pub jwks: Option<PathBuf>,
    /// The `iss` a token must carry.
    #[arg(long)]
    pub issuer: Option<String>,
    /// The `aud` a token must carry.
    #[arg(long)]
    pub audience: Option<String>,
    /// Seconds of clock skew a token's times may have (default 30).
    #[arg(long)]
    pub skew_secs: Option<u64>,
    /// Milliseconds a call is held for a node that is not ready (default 5000).
    #[arg(long)]
    pub hold_ms: Option<u64>,
    /// Memory a tenant asks of its node, MiB (default 256).
    #[arg(long)]
    pub tenant_memory_mb: Option<u32>,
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
        jwks_path: required(
            args.jwks.clone(),
            section.jwks_path.map(PathBuf::from),
            "--jwks",
        )?,
        issuer: required(args.issuer.clone(), section.issuer, "--issuer")?,
        audience: required(args.audience.clone(), section.audience, "--audience")?,
        skew_secs: args.skew_secs.or(section.skew_secs).unwrap_or(30),
        hold_deadline: Duration::from_millis(args.hold_ms.or(section.hold_ms).unwrap_or(5000)),
        tenant_memory_mb: args
            .tenant_memory_mb
            .or(section.tenant_memory_mb)
            .unwrap_or(256),
        metrics_token: std::env::var("AD4M_GATEWAY_METRICS_TOKEN")
            .ok()
            .filter(|v| !v.is_empty()),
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
