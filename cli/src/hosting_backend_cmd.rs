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
real keys. Each instance sends its own bearer token (<instance>.<hex HMAC-SHA256 of the instance \
under EXECUTOR_TOKEN_KEY>, the format of the Coasys platform Worker); the server takes the \
instance from the verified token, so an instance reads only its own data. The key comes from the \
EXECUTOR_TOKEN_KEY environment variable, never from the command line; whoever holds it can mint \
every instance's token."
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
    let token_key = std::env::var("EXECUTOR_TOKEN_KEY")
        .ok()
        .filter(|t| !t.is_empty())
        .ok_or_else(|| anyhow!("EXECUTOR_TOKEN_KEY is not set"))?;
    let backend = rust_executor::hosting_backend::serve(
        rust_executor::hosting_backend::HostingBackendConfig {
            root: args.root,
            executor_token_key: token_key,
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
