//! The proxy: a client's HTTP or WebSocket connection, relayed to the tenant's executor.
//!
//! A client connects to the proxy and its first request names the tenant in the path:
//! `/t/<tenant>/<path>`. The proxy reads the request head, wakes the tenant if it is suspended
//! ([`Supervisor::connection`]) and holds the connection until the executor is ready. It then
//! sends the head to the executor's loopback port with the `/t/<tenant>` prefix removed, and
//! copies bytes both ways until either side closes. Every byte counts as activity for the
//! tenant's idle clock, and the open connection counts until it ends.
//!
//! The relay does not read HTTP past the first head: a WebSocket upgrade, a keep-alive
//! connection and a plain request all work the same, and the connection stays with the one
//! tenant it named.

use super::supervisor::Supervisor;
use super::NodeError;
use std::net::SocketAddr;
use std::sync::Arc;
use std::time::Duration;
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::{TcpListener, TcpStream};
use tokio::task::JoinHandle;

/// The biggest request head the proxy reads.
const MAX_HEAD: usize = 16 * 1024;
/// How long a client may take to send its first head.
const HEAD_TIMEOUT: Duration = Duration::from_secs(30);

/// Listens on `listen` and relays until the returned task is aborted.
pub async fn serve(
    listen: SocketAddr,
    supervisor: Arc<Supervisor>,
) -> Result<(SocketAddr, JoinHandle<()>), NodeError> {
    let listener = TcpListener::bind(listen)
        .await
        .map_err(|e| NodeError::Other(format!("proxy socket: {e}")))?;
    let addr = listener
        .local_addr()
        .map_err(|e| NodeError::Other(e.to_string()))?;
    let task = tokio::spawn(async move {
        loop {
            let Ok((stream, _)) = listener.accept().await else {
                continue;
            };
            let supervisor = supervisor.clone();
            tokio::spawn(async move {
                if let Err(e) = relay(stream, supervisor).await {
                    log::debug!("node proxy: connection ended: {e}");
                }
            });
        }
    });
    Ok((addr, task))
}

/// The tenant a request path names and the path the executor gets.
pub fn route(target: &str) -> Option<(&str, String)> {
    let rest = target.strip_prefix("/t/")?;
    let end = rest.find(['/', '?']).unwrap_or(rest.len());
    let (tenant, tail) = rest.split_at(end);
    if tenant.is_empty() {
        return None;
    }
    let path = if tail.is_empty() || tail.starts_with('?') {
        format!("/{tail}")
    } else {
        tail.to_string()
    };
    Some((tenant, path))
}

async fn respond(stream: &mut TcpStream, status: &str, message: &str) {
    let body = format!("{message}\n");
    let head = format!(
        "HTTP/1.1 {status}\r\nContent-Type: text/plain\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
        body.len()
    );
    let _ = stream.write_all(head.as_bytes()).await;
    let _ = stream.shutdown().await;
}

fn refusal(e: &NodeError) -> &'static str {
    match e {
        NodeError::UnknownTenant(_) | NodeError::BadTenantName(_) => "404 Not Found",
        NodeError::Drained(_) => "410 Gone",
        NodeError::Fenced(_) => "421 Misdirected Request",
        _ => "503 Service Unavailable",
    }
}

fn fenced(e: NodeError) -> std::io::Error {
    std::io::Error::new(std::io::ErrorKind::PermissionDenied, e.to_string())
}

async fn relay(mut client: TcpStream, supervisor: Arc<Supervisor>) -> std::io::Result<()> {
    // The head, up to the blank line. Bytes after it (a client that sent more) go on.
    let mut buffer = Vec::with_capacity(2048);
    let head_end = loop {
        if let Some(at) = find_head_end(&buffer) {
            break at;
        }
        if buffer.len() >= MAX_HEAD {
            respond(
                &mut client,
                "431 Request Header Fields Too Large",
                "head too big",
            )
            .await;
            return Ok(());
        }
        let mut chunk = [0u8; 2048];
        let read = tokio::time::timeout(HEAD_TIMEOUT, client.read(&mut chunk)).await;
        match read {
            Ok(Ok(0)) | Err(_) => return Ok(()),
            Ok(Ok(n)) => buffer.extend_from_slice(&chunk[..n]),
            Ok(Err(e)) => return Err(e),
        }
    };
    let head = String::from_utf8_lossy(&buffer[..head_end]).into_owned();
    let line_end = head.find("\r\n").unwrap_or(head.len());
    let request_line = &head[..line_end];
    let mut parts = request_line.split(' ');
    let (Some(method), Some(target), Some(version)) = (parts.next(), parts.next(), parts.next())
    else {
        respond(&mut client, "400 Bad Request", "not an HTTP request").await;
        return Ok(());
    };
    let Some((tenant, path)) = route(target) else {
        respond(&mut client, "404 Not Found", "use /t/<tenant>/<path>").await;
        return Ok(());
    };

    // Wake and hold: this is the whole of "the first request wakes the tenant".
    let (port, guard) = match supervisor.connection(tenant).await {
        Ok(ok) => ok,
        Err(e) => {
            respond(&mut client, refusal(&e), &e.to_string()).await;
            return Ok(());
        }
    };
    let mut upstream = match TcpStream::connect(("127.0.0.1", port)).await {
        Ok(s) => s,
        Err(e) => {
            respond(&mut client, "502 Bad Gateway", &format!("the tenant: {e}")).await;
            return Ok(());
        }
    };
    let rewritten = format!("{method} {path} {version}{}", &head[line_end..]);
    upstream.write_all(rewritten.as_bytes()).await?;
    upstream.write_all(&buffer[head_end..]).await?;

    let (mut client_read, mut client_write) = client.into_split();
    let (mut upstream_read, mut upstream_write) = upstream.into_split();
    let up = async {
        let mut chunk = vec![0u8; 16 * 1024];
        loop {
            let n = client_read.read(&mut chunk).await?;
            if n == 0 {
                return std::io::Result::Ok(());
            }
            // A connection opened under a lease outlives it: a node that was paused finds its
            // lease over before it forwards another byte.
            supervisor.admits(tenant).map_err(fenced)?;
            guard.touch();
            upstream_write.write_all(&chunk[..n]).await?;
        }
    };
    let down = async {
        let mut chunk = vec![0u8; 16 * 1024];
        loop {
            let n = upstream_read.read(&mut chunk).await?;
            if n == 0 {
                return std::io::Result::Ok(());
            }
            supervisor.admits(tenant).map_err(fenced)?;
            guard.touch();
            client_write.write_all(&chunk[..n]).await?;
        }
    };
    // Either side closing ends the relay: a WebSocket close, a tenant that stopped.
    let ended = tokio::select! {
        r = up => r,
        r = down => r,
    };
    drop(guard);
    ended
}

/// Where the blank line ends the head, as the length of the head with it.
fn find_head_end(buffer: &[u8]) -> Option<usize> {
    buffer
        .windows(4)
        .position(|w| w == b"\r\n\r\n")
        .map(|i| i + 4)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_path_names_the_tenant_and_the_executor_gets_the_rest() {
        assert_eq!(
            route("/t/acme/api/v1/ws"),
            Some(("acme", "/api/v1/ws".to_string()))
        );
        assert_eq!(route("/t/acme"), Some(("acme", "/".to_string())));
        assert_eq!(route("/t/acme?x=1"), Some(("acme", "/?x=1".to_string())));
        assert_eq!(
            route("/t/acme/health?x=1"),
            Some(("acme", "/health?x=1".to_string()))
        );
        assert_eq!(route("/health"), None);
        assert_eq!(route("/t//x"), None);
    }

    #[test]
    fn the_head_ends_at_the_blank_line() {
        assert_eq!(
            find_head_end(b"GET / HTTP/1.1\r\nA: b\r\n\r\nrest"),
            Some(24)
        );
        assert_eq!(find_head_end(b"GET / HTTP/1.1\r\nA: b\r\n"), None);
    }
}
