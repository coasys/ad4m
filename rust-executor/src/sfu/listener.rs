//! The SFU service's listener for executors on the network.
//!
//! An executor with `sfu_service_public_url` and `sfu_service_listen` set
//! runs its SFU service with this listener: other executors (with
//! `sfu_service_url` set to the public URL) connect to it over a WebSocket
//! and send the same contract their own service would get. Each text frame
//! carries one message of [`super::process`]: a [`ToService::Request`] from
//! the executor, a [`FromService::Reply`] or [`FromService::Event`] from the
//! service. A [`ToService::Start`] on a network connection is refused.
//!
//! The listener follows the executor's TLS practice: with the executor's
//! `tls` certificate and key it serves `wss`, else cleartext `ws` for a TLS
//! proxy in front of it. Each connection is one connection of the
//! [`SfuHub`], with its checks, routes and resume window.

use std::net::SocketAddr;
use std::sync::Arc;

use axum::extract::ws::{Message, WebSocket, WebSocketUpgrade};
use axum::extract::State;
use axum::response::Response;
use axum::routing::get;
use axum::Router;
use futures::{SinkExt, StreamExt};
use log::{error, info, warn};
use serde::{Deserialize, Serialize};
use tokio::sync::mpsc;

use super::contract::{SfuError, SfuEventSink};
use super::hub::SfuHub;
use super::process::{FromService, ToService};

/// The certificate and key of the listener, PEM files.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuListenTls {
    pub cert_file_path: String,
    pub key_file_path: String,
}

/// Where the service listens for executors, and the URL they reach it at.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuListenConfig {
    /// The socket address to bind, `host:port`.
    pub address: String,
    /// The URL executors connect to. It is the audience of every join
    /// statement this service accepts.
    pub public_url: String,
    /// Serve `wss` with this certificate; cleartext `ws` when `None`.
    pub tls: Option<SfuListenTls>,
}

/// Bind `config.address` and serve executors on it, for `hub`. Returns the
/// bound address. Fails when the address cannot be bound or the certificate
/// cannot be read.
pub async fn listen(hub: Arc<SfuHub>, config: &SfuListenConfig) -> Result<SocketAddr, String> {
    let listener = tokio::net::TcpListener::bind(&config.address)
        .await
        .map_err(|e| format!("The SFU service cannot listen on {}: {e}", config.address))?;
    serve(hub, listener, config).await
}

/// Serve executors on the bound `listener`, for `hub`, as `config` says.
/// Returns the bound address.
pub(crate) async fn serve(
    hub: Arc<SfuHub>,
    listener: tokio::net::TcpListener,
    config: &SfuListenConfig,
) -> Result<SocketAddr, String> {
    let address = listener
        .local_addr()
        .map_err(|e| format!("The SFU listener has no address: {e}"))?;
    let app = Router::new().fallback(get(upgrade)).with_state(hub);
    match &config.tls {
        Some(tls) => {
            let rustls = axum_server::tls_rustls::RustlsConfig::from_pem_file(
                &tls.cert_file_path,
                &tls.key_file_path,
            )
            .await
            .map_err(|e| {
                format!(
                    "The SFU listener cannot read certificate {} and key {}: {e}",
                    tls.cert_file_path, tls.key_file_path
                )
            })?;
            // axum-server serves a std socket; `into_std` leaves it non-blocking.
            let listener = listener
                .into_std()
                .map_err(|e| format!("The SFU listener socket: {e}"))?;
            tokio::spawn(async move {
                if let Err(e) = axum_server::from_tcp_rustls(listener, rustls)
                    .serve(app.into_make_service())
                    .await
                {
                    error!("The SFU listener on {address} stopped: {e}");
                }
            });
        }
        None => {
            tokio::spawn(async move {
                if let Err(e) = axum::serve(listener, app).await {
                    error!("The SFU listener on {address} stopped: {e}");
                }
            });
        }
    }
    info!(
        "SFU service listens for executors on {address} ({}{})",
        config.public_url,
        if config.tls.is_some() { ", TLS" } else { "" }
    );
    Ok(address)
}

async fn upgrade(ws: WebSocketUpgrade, State(hub): State<Arc<SfuHub>>) -> Response {
    ws.on_upgrade(move |socket| serve_connection(hub, socket))
}

/// Serve one executor until its socket closes.
async fn serve_connection(hub: Arc<SfuHub>, socket: WebSocket) {
    let (mut sender, mut receiver) = socket.split();
    let (out_tx, mut out_rx) = mpsc::unbounded_channel::<FromService>();
    let sink: SfuEventSink = {
        let out_tx = out_tx.clone();
        Arc::new(move |event| {
            let _ = out_tx.send(FromService::Event { event });
        })
    };
    let conn = hub.connect(sink);
    info!("SFU: executor connection {conn} opened");
    // One channel carries the events and the replies, so a reply goes out
    // after the events its request made.
    tokio::spawn(async move {
        while let Some(message) = out_rx.recv().await {
            let text = match serde_json::to_string(&message) {
                Ok(text) => text,
                Err(e) => {
                    warn!("SFU: a message to connection {conn} is not JSON: {e}");
                    continue;
                }
            };
            if sender.send(Message::Text(text.into())).await.is_err() {
                break;
            }
        }
    });
    while let Some(Ok(message)) = receiver.next().await {
        let text = match message {
            Message::Text(text) => text,
            Message::Close(_) => break,
            _ => continue,
        };
        match serde_json::from_str::<ToService>(&text) {
            Ok(ToService::Request { id, request }) => {
                let (hub, out_tx) = (hub.clone(), out_tx.clone());
                // Requests run side by side, as on the executor's own service.
                tokio::spawn(async move {
                    let result = hub.handle(conn, request, Arc::new(|| true)).await;
                    let _ = out_tx.send(FromService::Reply { id, result });
                });
            }
            Ok(ToService::Start { .. }) => {
                warn!("SFU: connection {conn} sent a start message; closing it");
                break;
            }
            Err(e) => {
                let id = serde_json::from_str::<serde_json::Value>(&text)
                    .ok()
                    .and_then(|value| value.get("id").and_then(|id| id.as_u64()));
                if let Some(id) = id {
                    let _ = out_tx.send(FromService::Reply {
                        id,
                        result: Err(SfuError::Failed(format!(
                            "The SFU service could not read the request: {e}"
                        ))),
                    });
                }
            }
        }
    }
    info!("SFU: executor connection {conn} closed");
    hub.disconnect(conn);
}
