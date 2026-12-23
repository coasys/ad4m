//! `ad4m-executor directory`: the tenant directory of `rust_executor::directory`. Off unless this
//! command runs. The secrets come from the environment: `AD4M_DIRECTORY_NODE_TOKEN` (nodes
//! heartbeat with it), `AD4M_DIRECTORY_GATEWAY_TOKEN` (the gateway places and moves with it) and
//! `AD4M_NODE_CONTROL_TOKEN` (the directory calls the nodes with it).

use anyhow::{anyhow, Result};
use rust_executor::directory::placer::Strategy;
use rust_executor::directory::server::{DirectoryConfig, DirectoryServer};
use rust_executor::svc_kit::CallerProof;
use std::net::SocketAddr;
use std::path::PathBuf;
use std::sync::Arc;
use std::time::Duration;

#[derive(Debug, clap::Args)]
#[command(
    about = "Run the tenant directory: which node runs which tenant (hosted executors)",
    long_about = "Keeps one lease per node and one epoch per tenant, places tenants on nodes and \
moves them to another node when a lease runs out. One process, not replicated. Requests come \
in on POST /directory. Needs AD4M_DIRECTORY_NODE_TOKEN, AD4M_DIRECTORY_GATEWAY_TOKEN and \
AD4M_NODE_CONTROL_TOKEN in the environment."
)]
pub struct DirectoryArgs {
    /// The SQLite file of the placements.
    #[arg(long)]
    pub db_path: PathBuf,
    /// Listen address (default 127.0.0.1:0).
    #[arg(long, default_value = "127.0.0.1:0")]
    pub listen: SocketAddr,
    /// Milliseconds a lease lasts from a heartbeat.
    #[arg(long, default_value_t = 10_000)]
    pub lease_ms: u64,
    /// `most-free-memory` or `first-fit`.
    #[arg(long, default_value = "most-free-memory")]
    pub strategy: String,
    /// Requests in flight past this are answered `overloaded`.
    #[arg(long, default_value_t = 256)]
    pub max_in_flight: usize,
    /// Milliseconds a move may take; a longer one is abandoned and the tenant runs on its old
    /// node again.
    #[arg(long, default_value_t = 120_000)]
    pub move_deadline_ms: u64,
    /// Write the bound address here as JSON once the directory listens.
    #[arg(long)]
    pub ports_file: Option<PathBuf>,
}

fn secret(name: &str) -> Result<String> {
    std::env::var(name)
        .ok()
        .filter(|v| !v.is_empty())
        .ok_or_else(|| anyhow!("{name} is not set"))
}

pub async fn run(args: DirectoryArgs) -> Result<()> {
    let strategy = Strategy::parse(&args.strategy)
        .ok_or_else(|| anyhow!("--strategy: use most-free-memory or first-fit"))?;
    let proof = CallerProof::new(
        secret("AD4M_DIRECTORY_NODE_TOKEN")?,
        secret("AD4M_DIRECTORY_GATEWAY_TOKEN")?,
    )
    .map_err(|e| anyhow!("{e}"))?;
    let config = DirectoryConfig {
        db_path: args
            .db_path
            .to_str()
            .ok_or_else(|| anyhow!("--db-path is not text"))?
            .to_string(),
        listen: args.listen,
        lease: Duration::from_millis(args.lease_ms),
        strategy,
        proof,
        node_control_token: secret("AD4M_NODE_CONTROL_TOKEN")?,
        max_in_flight: args.max_in_flight,
        tick: Duration::from_millis(100),
        ensure_deadline_ms: 60_000,
        move_deadline: Duration::from_millis(args.move_deadline_ms),
        // One JSON line per failover, for the tests that measure it.
        on_failover: Arc::new(|event| {
            if let Ok(line) = serde_json::to_string(event) {
                println!("failover {line}");
            }
        }),
    };
    let server = DirectoryServer::start(config)
        .await
        .map_err(|e| anyhow!("{e}"))?;
    println!("directory listening: {}", server.addr);
    if let Some(path) = args.ports_file {
        std::fs::write(
            path,
            serde_json::json!({ "directory": server.addr.port() }).to_string(),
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
