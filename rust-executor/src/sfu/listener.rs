//! The SFU service's listener for executors on the network.
//!
//! An executor with `sfu_service_public_url` and `sfu_service_listen` set
//! runs its SFU service with this listener: other executors (with
//! `sfu_service_url` set to the public URL) connect to it over a WebSocket
//! and send the same contract their own service would get. Each text frame
//! carries one message of [`super::link`]: a request from the executor, a
//! reply or an event from the service ([`serve_message`]). The service
//! ignores a start message.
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

use super::hub::SfuHub;
use super::link::{event_sink, serve_message, Outbox};

/// The largest request an executor can send. The longest ones carry an SDP
/// or a data channel message.
const MAX_REQUEST_BYTES: usize = 1 << 20;

/// How many messages and unanswered requests may wait for one executor. It
/// is above what a resume sends at once (the events the hub held).
const BACKLOG_LIMIT: usize = 4096;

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
    ws.max_message_size(MAX_REQUEST_BYTES)
        .on_upgrade(move |socket| serve_connection(hub, socket))
}

/// Serve one executor until its socket closes, or until it leaves more than
/// [`BACKLOG_LIMIT`] messages and requests waiting.
async fn serve_connection(hub: Arc<SfuHub>, socket: WebSocket) {
    let (mut sender, mut receiver) = socket.split();
    let (out, mut messages) = Outbox::new(BACKLOG_LIMIT);
    let conn = hub.connect(event_sink(&out));
    info!("SFU: executor connection {conn} opened");
    // One channel carries the events and the replies, so a reply goes out
    // after the events its request made.
    let written = out.clone();
    let writer = tokio::spawn(async move {
        while let Some(message) = messages.recv().await {
            match serde_json::to_string(&message) {
                Ok(text) => {
                    if sender.send(Message::Text(text.into())).await.is_err() {
                        break;
                    }
                }
                Err(e) => warn!("SFU: a message to connection {conn} is not JSON: {e}"),
            }
            written.done();
        }
    });
    loop {
        let message = tokio::select! {
            _ = out.overflowed() => {
                warn!("SFU: executor connection {conn} does not read what it asks for; closing it");
                break;
            }
            message = receiver.next() => message,
        };
        let text = match message {
            Some(Ok(Message::Text(text))) => text,
            Some(Ok(Message::Close(_))) | Some(Err(_)) | None => break,
            Some(Ok(_)) => continue,
        };
        serve_message(&hub, conn, text.as_bytes(), &out);
    }
    // The writer may wait on a peer that reads nothing.
    writer.abort();
    info!("SFU: executor connection {conn} closed");
    hub.disconnect(conn);
}

#[cfg(test)]
mod tests {
    use std::time::Duration;

    use futures::{SinkExt, StreamExt};
    use tokio_tungstenite::tungstenite::Message;

    use crate::sfu::client::tests::{channel_sink, listening_hub};
    use crate::sfu::contract::SfuRequest;
    use crate::sfu::hub::RESUME_WINDOW;
    use crate::sfu::link::ToService;

    #[tokio::test]
    async fn an_executor_that_reads_nothing_is_disconnected() {
        let (sink, _events) = channel_sink();
        let (hub, url) = listening_hub(sink, RESUME_WINDOW).await;
        let (socket, _) = tokio_tungstenite::connect_async(&url).await.unwrap();
        let (mut sender, _receiver) = socket.split();
        let request = serde_json::to_string(&ToService::Request {
            id: 1,
            request: SfuRequest::Status,
        })
        .unwrap();

        tokio::time::timeout(Duration::from_secs(60), async {
            while sender
                .send(Message::Text(request.clone().into()))
                .await
                .is_ok()
            {}
        })
        .await
        .expect("the service closes the socket");
        hub.service().shutdown().await;
    }

    #[tokio::test]
    async fn a_request_over_the_size_limit_closes_the_socket() {
        let (sink, _events) = channel_sink();
        let (hub, url) = listening_hub(sink, RESUME_WINDOW).await;
        let (mut socket, _) = tokio_tungstenite::connect_async(&url).await.unwrap();
        let oversize = "a".repeat(super::MAX_REQUEST_BYTES + 1);
        let _ = socket.send(Message::Text(oversize.into())).await;

        let next = tokio::time::timeout(Duration::from_secs(10), socket.next())
            .await
            .expect("the service closes the socket");
        assert!(
            !matches!(next, Some(Ok(Message::Text(_)))),
            "the service answered {next:?}"
        );
        hub.service().shutdown().await;
    }
}
