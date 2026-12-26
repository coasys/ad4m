//! `ad4m-executor directory`: the tenant directory of `rust_executor::directory`. Off unless this
//! command runs. The secrets come from the environment: `AD4M_DIRECTORY_NODE_TOKEN` (nodes
//! heartbeat with it), `AD4M_DIRECTORY_GATEWAY_TOKEN` (the gateway places and moves with it) and
//! `AD4M_NODE_CONTROL_TOKEN` (the directory calls the nodes with it).

use anyhow::{anyhow, bail, Result};
use rust_executor::directory::client::DirectoryClient;
use rust_executor::directory::server::{DirectoryConfig, DirectoryServer};
use rust_executor::node::supervisor::tenant_admin_credential;
use rust_executor::shard::balancer::{Balancer, BalancerConfig, Decision, Marks};
use rust_executor::shard::mover::Mover;
use rust_executor::svc_kit::CallerProof;
use std::net::SocketAddr;
use std::path::PathBuf;
use std::sync::Arc;
use std::time::Duration;

#[derive(Debug, clap::Args)]
#[command(
    about = "Run the tenant directory: which node runs which instance (hosted executors)",
    long_about = "Keeps one lease per node and one epoch per instance, places registered instances \
on the node with the most free memory and moves them to another node when a lease runs out. One process, not replicated. Requests come \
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
    /// Milliseconds a move may take; a longer one is abandoned and the tenant runs on its old
    /// node again.
    #[arg(long, default_value_t = 120_000)]
    pub move_deadline_ms: u64,
    /// Write the bound address here as JSON once the directory listens.
    #[arg(long)]
    pub ports_file: Option<PathBuf>,
    /// Turn the shard balancer on: look at the fleet this often (milliseconds) and move one
    /// perspective off an instance that is too hot. Absent: off. Needs `--balancer-capacity` and
    /// `AD4M_NODE_SECRET` (the balancer calls the instances as their operator).
    #[arg(long, requires = "balancer_capacity")]
    pub balancer_interval_ms: Option<u64>,
    /// The writes per second one instance takes at a load of 1.0.
    #[arg(long)]
    pub balancer_capacity: Option<f64>,
    /// An instance at this share of its capacity is too hot.
    #[arg(long, default_value_t = 0.8)]
    pub balancer_high: f64,
    /// An instance takes a perspective only if it stays under this share of its capacity.
    #[arg(long, default_value_t = 0.5)]
    pub balancer_low: f64,
    /// Milliseconds a moved perspective stays where it is.
    #[arg(long, default_value_t = 600_000)]
    pub balancer_cooldown_ms: u64,
    /// Milliseconds a shard may stay `moving` before the balancer ends the move: its mover died
    /// (this directory was killed while the balancer moved it). Longer than any move.
    #[arg(long, default_value_t = 2_700_000)]
    pub balancer_stale_move_ms: u64,
}

/// The balancer's config, or `None` when the balancer is off.
fn balancer_config(args: &DirectoryArgs) -> Result<Option<BalancerConfig>> {
    let Some(interval) = args.balancer_interval_ms else {
        return Ok(None);
    };
    let capacity = args
        .balancer_capacity
        .filter(|c| *c > 0.0)
        .ok_or_else(|| anyhow!("--balancer-capacity must be above 0"))?;
    if interval == 0 {
        bail!("--balancer-interval-ms must be above 0");
    }
    if !(args.balancer_low > 0.0 && args.balancer_low < args.balancer_high) {
        bail!("--balancer-low must be above 0 and below --balancer-high");
    }
    Ok(Some(BalancerConfig {
        interval: Duration::from_millis(interval),
        capacity,
        marks: Marks {
            high: args.balancer_high,
            low: args.balancer_low,
        },
        cooldown: Duration::from_millis(args.balancer_cooldown_ms),
        stale_move: Duration::from_millis(args.balancer_stale_move_ms),
    }))
}

fn secret(name: &str) -> Result<String> {
    std::env::var(name)
        .ok()
        .filter(|v| !v.is_empty())
        .ok_or_else(|| anyhow!("{name} is not set"))
}

pub async fn run(args: DirectoryArgs) -> Result<()> {
    let balancer = balancer_config(&args)?;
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
        proof,
        node_control_token: secret("AD4M_NODE_CONTROL_TOKEN")?,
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
    if let Some(config) = balancer {
        let node_secret = secret("AD4M_NODE_SECRET")?;
        let mover = Mover {
            directory: DirectoryClient::new(
                &format!("http://127.0.0.1:{}", server.addr.port()),
                &secret("AD4M_DIRECTORY_GATEWAY_TOKEN")?,
            ),
            credentials: Arc::new(move |instance| tenant_admin_credential(&node_secret, instance)),
        };
        // One JSON line per look, for the tests and for whoever reads the log.
        let on_decision = Arc::new(|decision: &Decision| {
            if let Ok(line) = serde_json::to_string(decision) {
                println!("balancer {line}");
            }
        });
        tokio::spawn(Balancer::new(server.directory.clone(), mover, config, on_decision).run());
    }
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
