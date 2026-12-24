//! A small client of an executor's WebSocket RPC, for the mover: one socket, one call at a time,
//! the reply matched by id. Frames that are not the reply (events) are skipped.

use futures::{SinkExt, StreamExt};
use serde_json::{json, Value};
use std::time::{Duration, Instant};
use tokio::net::TcpStream;
use tokio_tungstenite::tungstenite::client::IntoClientRequest;
use tokio_tungstenite::tungstenite::Message;
use tokio_tungstenite::{MaybeTlsStream, WebSocketStream};

pub struct ShardRpc {
    ws: WebSocketStream<MaybeTlsStream<TcpStream>>,
    seq: u64,
}

impl ShardRpc {
    /// Opens the socket at `url` (an executor's `/api/v1/ws` with its credential, or a node
    /// proxy's `/t/<instance>/api/v1/ws`).
    pub async fn open(url: &str) -> Result<ShardRpc, String> {
        let request = url.into_client_request().map_err(|e| e.to_string())?;
        let (ws, _) = tokio_tungstenite::connect_async(request)
            .await
            .map_err(|e| e.to_string())?;
        Ok(ShardRpc { ws, seq: 0 })
    }

    /// The `result` of the call. An `error` reply is `Err("<code>: <message>")`.
    pub async fn call(
        &mut self,
        method: &str,
        params: Value,
        limit: Duration,
    ) -> Result<Value, String> {
        self.seq += 1;
        let id = format!("shard-{}", self.seq);
        self.ws
            .send(Message::text(
                json!({"id": id, "type": method, "params": params}).to_string(),
            ))
            .await
            .map_err(|e| e.to_string())?;
        let end = Instant::now() + limit;
        loop {
            let left = end.saturating_duration_since(Instant::now());
            let next = tokio::time::timeout(left, self.ws.next())
                .await
                .map_err(|_| format!("{method}: no reply within {limit:?}"))?;
            match next {
                Some(Ok(Message::Text(text))) => {
                    let frame: Value =
                        serde_json::from_str(text.as_str()).map_err(|e| e.to_string())?;
                    if frame["id"] != id.as_str() {
                        continue;
                    }
                    if let Some(error) = frame.get("error") {
                        return Err(format!(
                            "{}: {}",
                            error["code"],
                            error["message"].as_str().unwrap_or("")
                        ));
                    }
                    return Ok(frame["result"].clone());
                }
                Some(Ok(Message::Close(frame))) => {
                    return Err(format!("{method}: the socket closed: {frame:?}"))
                }
                Some(Ok(_)) => {}
                Some(Err(e)) => return Err(format!("{method}: {e}")),
                None => return Err(format!("{method}: the socket ended")),
            }
        }
    }

    pub async fn close(mut self) {
        let _ = self.ws.close(None).await;
    }
}
