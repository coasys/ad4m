//! One RPC connection of the web executor: [`connect`]. The Worker opens one per `WorkerSocket`
//! and feeds it the socket's text frames from `postMessage`.
//!
//! The loop is native's own (`api::rpc_session`: `Connection` + `serve`), so `ping`,
//! `request.cancel`, the `events.watch` filter, the live queries bound to the connection and
//! its query slots behave as on the axum socket. `serve` builds the connection's events from
//! its context, as for the axum socket: this side supplies only frames in and frames out.
//!
//! The connection's token selects its session and capabilities, as on the axum socket: the
//! same `RequestContext::open(token, &None, Loopback)` call `api/auth.rs` makes, with a fresh
//! `connection_id`. An empty token is the operator (a loopback caller on an executor with no
//! admin credential). A token that opens no session is refused with the close code native
//! closes the socket with (1008, or 1013 for a locked wallet).
//!
//! No JS type is named here: the `web-executor` crate wraps it.

use std::sync::Arc;

use futures::channel::mpsc as futures_mpsc;

use crate::agent::capabilities::ListenerReach;
use crate::api::rpc_session::{serve, Connection, Written};
use crate::types::RequestContext;

/// The page's end of one connection: frames in with [`send`](Self::send), and
/// [`close`](Self::close) (or a drop) to end it.
pub struct Socket {
    input: futures_mpsc::UnboundedSender<String>,
    connection_id: String,
}

impl Socket {
    /// Hands one client frame (`{"id", "type", "params"}`, `{"type": "ping"}`, ...) to the
    /// loop. `false` once the connection has ended.
    pub fn send(&self, frame: String) -> bool {
        self.input.unbounded_send(frame).is_ok()
    }

    /// Ends the connection. Live queries end. Calls that open one, and `user.loginWithKey`,
    /// are cancelled. The other calls finish, and their replies still leave the core.
    pub fn close(&self) {
        self.input.close_channel();
    }

    /// The connection's id: its live queries are bound to it.
    pub fn connection_id(&self) -> &str {
        &self.connection_id
    }
}

impl Drop for Socket {
    fn drop(&mut self) {
        self.close();
    }
}

/// Why [`connect`] opened no connection: the close code and reason the socket gets, as
/// native `ws_rpc` closes a refused socket.
#[derive(Debug)]
pub struct Refused {
    pub code: u16,
    pub reason: String,
}

/// Close code for a connection opened before `boot` (RFC 6455 "internal error").
const CLOSE_NOT_BOOTED: u16 = 1011;

/// Opens a connection for `token` (the socket URL's `?token=`; empty for the operator).
/// Every frame the loop sends (replies, `pong`, events) goes to `on_frame` as its text.
/// `on_closed(session_ended)` runs once, after the loop has ended and the last reply has gone
/// out; `session_ended` is true when the token expired or was revoked (native closes that
/// socket with 1008 `token_ended_frame`), false for any other end. Refused
/// before `boot`, and for a token that opens no session.
pub fn connect(
    token: &str,
    on_frame: impl Fn(String) + 'static,
    on_closed: impl FnOnce(bool) + 'static,
) -> Result<Socket, Refused> {
    let handlers = super::boot::handlers().ok_or(Refused {
        code: CLOSE_NOT_BOOTED,
        reason: "the web executor is not booted".into(),
    })?;
    let mut ctx =
        RequestContext::open(token, &None, ListenerReach::Loopback).map_err(|e| Refused {
            code: e.close_code(),
            reason: e.to_string(),
        })?;
    let connection_id = uuid::Uuid::new_v4().to_string();
    // Live queries opened on this connection belong to it and end when it closes.
    ctx.connection_id = Some(connection_id.clone());
    let ctx = Arc::new(ctx);

    let (input, incoming) = futures_mpsc::unbounded::<String>();
    let (tx, mut out) = tokio::sync::mpsc::unbounded_channel::<String>();
    let conn = Connection::new(handlers, ctx.clone(), tx);
    // The writer's half of the connection stats, the same helper native `ws_rpc` calls.
    let stats = conn.stats.clone();
    let session_over = conn.session_over.clone();
    let writer_ctx = ctx.clone();
    crate::rt::spawn(async move {
        while let Some(frame) = out.recv().await {
            let written = Written::of(&frame);
            on_frame(frame);
            stats.wrote(written, Some(&writer_ctx), out.len());
        }
        on_closed(session_over.is_cancelled());
    });
    crate::rt::spawn(serve(conn, incoming));
    Ok(Socket {
        input,
        connection_id,
    })
}
