//! `ad4m-executor hosting-backend`: serves the file-backed hosting backend of
//! `rust_executor::hosting_backend` for tests.

use anyhow::{anyhow, Result};
use std::net::SocketAddr;
use std::path::PathBuf;

/// Arguments of `hosting-backend`.
#[derive(Debug, clap::Args)]
#[command(
    about = "Serve a file-backed hosting backend (wallet keys, key-value rows, snapshots) for tests",
    long_about = "FOR TESTS ONLY. Serves the routes a hosted executor (WALLET_BACKEND=shared, \
DB_BACKEND=shared) calls, from plain files under --root. It holds throwaway keys in plain \
text, listens on loopback only, and keeps the latest snapshot of each key. Never point it at \
real keys. The bearer token comes from the INTERNAL_API_TOKEN environment variable, never from \
the command line."
)]
pub struct HostingBackendArgs {
    /// Address to listen on; loopback only. Port 0 picks a free port.
    #[arg(long, default_value = "127.0.0.1:0")]
    pub listen: SocketAddr,
    /// Folder for keys, rows and snapshots.
    #[arg(long)]
    pub root: PathBuf,
    /// Write the bound port here once the server listens.
    #[arg(long)]
    pub port_file: Option<PathBuf>,
}

pub async fn run(args: HostingBackendArgs) -> Result<()> {
    let token = std::env::var("INTERNAL_API_TOKEN")
        .ok()
        .filter(|t| !t.is_empty())
        .ok_or_else(|| anyhow!("INTERNAL_API_TOKEN is not set"))?;
    let backend = rust_executor::hosting_backend::serve(
        rust_executor::hosting_backend::HostingBackendConfig {
            root: args.root,
            internal_api_token: token,
        },
        args.listen,
    )
    .await?;
    println!("hosting backend (tests only) listening on {}", backend.addr);
    if let Some(port_file) = args.port_file {
        std::fs::write(port_file, backend.addr.port().to_string())?;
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
    backend.task.abort();
    Ok(())
}
