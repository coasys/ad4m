//! `httpFetch` from `ad4m:host` (host.js), run inside a real language isolate
//! against local TCP servers that stall at different points (#1041).

use super::JsCore;
use std::io::{Read, Write};
use std::net::TcpListener;
use std::sync::mpsc;
use std::time::{Duration, Instant};

/// Longer than host.js's `HTTP_FETCH_TIMEOUT_MS` (10 s) by a margin; without a
/// timeout in host.js a stalled server holds the call open indefinitely, so
/// the test fails here instead of hanging.
const SETTLE_BOUND: Duration = Duration::from_secs(20);

/// What the local server sends after reading the request, before it stops
/// writing and holds the connection open until the test ends.
enum Reply {
    Nothing,
    Partial(&'static str),
    Full(&'static str),
}

/// Serve one connection on 127.0.0.1. The returned sender keeps the socket
/// open; dropping it lets the server thread exit.
fn serve_once(reply: Reply) -> (String, mpsc::Sender<()>) {
    let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
    let url = format!("http://{}/probe", listener.local_addr().unwrap());
    let (hold_tx, hold_rx) = mpsc::channel::<()>();
    std::thread::spawn(move || {
        let (mut stream, _) = listener.accept().expect("accept");
        let mut buf = [0u8; 4096];
        let _ = stream.read(&mut buf);
        let bytes = match reply {
            Reply::Nothing => "",
            Reply::Partial(s) | Reply::Full(s) => s,
        };
        let _ = stream.write_all(bytes.as_bytes());
        let _ = stream.flush();
        if !matches!(reply, Reply::Full(_)) {
            let _ = hold_rx.recv();
        }
    });
    (url, hold_tx)
}

async fn language_isolate() -> (JsCore, tempfile::TempDir) {
    // Deno's fetch client needs a process-level provider; `lib.rs` installs
    // it at executor start, which unit tests skip.
    let _ = rustls::crypto::aws_lc_rs::default_provider().install_default();
    let dir = tempfile::tempdir().expect("tempdir");
    let js = JsCore::new_for_language(dir.path().to_path_buf(), false);
    js.init_for_language().await.expect("bootstrap");
    js.load_module_from_source(
        "https://ad4m.language/http-fetch-test/bundle.js",
        r#"import { httpFetch } from "ad4m:host"; globalThis.__httpFetch = httpFetch;"#.to_string(),
        0,
        crate::agent::AgentContext::main_agent(),
    )
    .await
    .expect("load test bundle");
    (js, dir)
}

/// Run `httpFetch(url, "GET")` and return `ok:<json>` or `err:<message>`,
/// with the wall time it took. Fails the test if the call has not settled
/// within [`SETTLE_BOUND`].
async fn fetch(js: &JsCore, url: &str) -> (String, Duration) {
    let url_lit = serde_json::to_string(url).unwrap();
    let script = format!(
        r#"globalThis.__httpFetch({url_lit}, "GET", "", "").then(
            r => "ok:" + JSON.stringify(r),
            e => "err:" + (e && e.message))"#
    );
    let started = Instant::now();
    let out = tokio::time::timeout(SETTLE_BOUND, js.execute(&script)).await;
    let elapsed = started.elapsed();
    let out = out.unwrap_or_else(|_| {
        panic!("httpFetch({url}) did not settle within {SETTLE_BOUND:?}: no timeout in host.js")
    });
    (out.expect("script ran"), elapsed)
}

fn assert_timed_out(result: &str, url: &str) {
    assert!(
        result.starts_with("err:") && result.contains("timed out") && result.contains(url),
        "expected a timeout error naming {url}, got: {result}"
    );
}

/// A server that never sends headers and one that stalls in the body both
/// end in the timeout error. That error reaches the executor log and clients,
/// so it names the host and path but never the URL's credentials or query
/// string. Each stalled call waits the full `HTTP_FETCH_TIMEOUT_MS`, so the
/// two run at the same time in one isolate.
#[tokio::test]
async fn http_fetch_times_out_when_the_server_stalls_and_redacts_the_url() {
    let (js, _dir) = language_isolate().await;
    let (no_headers_url, _hold_headers) = serve_once(Reply::Nothing);
    let secret_url = format!(
        "{}?token=SECRET",
        no_headers_url.replacen("http://", "http://user:hunter2@", 1)
    );
    let (stalled_body_url, _hold_body) = serve_once(Reply::Partial(
        "HTTP/1.1 200 OK\r\nContent-Length: 1000\r\n\r\npartial",
    ));
    let urls = serde_json::to_string(&[&secret_url, &stalled_body_url]).unwrap();
    let script = format!(
        r#"Promise.all({urls}.map(url => globalThis.__httpFetch(url, "GET", "", "").then(
            r => "ok:" + JSON.stringify(r),
            e => "err:" + (e && e.message)))).then(JSON.stringify)"#
    );
    let started = Instant::now();
    let out = tokio::time::timeout(SETTLE_BOUND, js.execute(&script))
        .await
        .unwrap_or_else(|_| {
            panic!("httpFetch did not settle within {SETTLE_BOUND:?}: no timeout in host.js")
        })
        .expect("script ran");
    let elapsed = started.elapsed();
    let results: Vec<String> = serde_json::from_str(&out).expect("a JSON list of results");
    assert_eq!(results.len(), 2, "{results:?}");
    assert_timed_out(&results[0], &no_headers_url);
    assert!(
        !results[0].contains("hunter2") && !results[0].contains("SECRET"),
        "timeout error leaks URL credentials or query: {}",
        results[0]
    );
    assert_timed_out(&results[1], &stalled_body_url);
    assert!(elapsed < SETTLE_BOUND, "took {elapsed:?}");
}

/// A fetch that fails for another reason names the redacted URL. The
/// runtime's own "fetch failed" does not say which call failed.
#[tokio::test]
async fn http_fetch_other_errors_name_the_redacted_url() {
    let (js, _dir) = language_isolate().await;
    let url = {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        format!("http://{}/probe", listener.local_addr().unwrap())
    };
    let secret_url = format!(
        "{}?token=SECRET",
        url.replacen("http://", "http://user:hunter2@", 1)
    );
    let (result, _) = fetch(&js, &secret_url).await;
    assert!(
        result.starts_with("err:") && !result.contains("timed out") && result.contains(&url),
        "expected a non-timeout error naming {url}, got: {result}"
    );
    assert!(
        !result.contains("hunter2") && !result.contains("SECRET"),
        "fetch error leaks URL credentials or query: {result}"
    );
}

/// The runtime's error for a URL it cannot parse quotes the raw URL,
/// credentials and query included; it must not reach the caller as is.
#[tokio::test]
async fn http_fetch_invalid_url_error_does_not_leak_credentials_or_query() {
    let (js, _dir) = language_isolate().await;
    let (result, _) = fetch(
        &js,
        "http://user:hunter2@127.0.0.1:99999/probe?token=SECRET",
    )
    .await;
    assert!(
        result.starts_with("err:"),
        "expected an error, got: {result}"
    );
    assert!(
        !result.contains("hunter2") && !result.contains("SECRET"),
        "fetch error leaks URL credentials or query: {result}"
    );
}

/// host.js's `HTTP_FETCH_MAX_BYTES`.
const HOST_MAX_BYTES: usize = 32 * 1024 * 1024;

/// Run `httpFetch(url, "GET", "", "", maxBytes)` and return `ok:<status>:<body length>` or
/// `err:<code>:<message>`.
async fn fetch_capped(js: &JsCore, url: &str, max_bytes: Option<usize>) -> String {
    let url_lit = serde_json::to_string(url).unwrap();
    let max = max_bytes.map_or("undefined".to_string(), |m| m.to_string());
    let script = format!(
        r#"globalThis.__httpFetch({url_lit}, "GET", "", "", {max}).then(
            r => "ok:" + r.status + ":" + r.body.length,
            e => "err:" + (e && e.code) + ":" + (e && e.message))"#
    );
    tokio::time::timeout(SETTLE_BOUND, js.execute(&script))
        .await
        .unwrap_or_else(|_| panic!("httpFetch({url}) did not settle within {SETTLE_BOUND:?}"))
        .expect("script ran")
}

/// Serve one connection with a chunked 200 whose body would be `total` bytes of `x`, in
/// 64 KiB chunks, counting the body bytes written until the client goes away.
fn serve_chunked(total: usize) -> (String, std::sync::Arc<std::sync::atomic::AtomicUsize>) {
    use std::sync::atomic::{AtomicUsize, Ordering};
    let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
    let url = format!("http://{}/big", listener.local_addr().unwrap());
    let sent = std::sync::Arc::new(AtomicUsize::new(0));
    let counter = sent.clone();
    std::thread::spawn(move || {
        let (mut stream, _) = listener.accept().expect("accept");
        let mut buf = [0u8; 4096];
        let _ = stream.read(&mut buf);
        if stream
            .write_all(b"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n")
            .is_err()
        {
            return;
        }
        let chunk = vec![b'x'; 64 * 1024];
        let mut left = total;
        while left > 0 {
            let n = left.min(chunk.len());
            let framed = [
                format!("{n:x}\r\n").as_bytes(),
                &chunk[..n],
                b"\r\n".as_slice(),
            ]
            .concat();
            if stream.write_all(&framed).is_err() {
                return;
            }
            counter.fetch_add(n, Ordering::SeqCst);
            left -= n;
        }
        let _ = stream.write_all(b"0\r\n\r\n");
        let _ = stream.flush();
    });
    (url, sent)
}

/// A body past the caller's `maxBytes` is refused (`too-large`) while it streams: the server
/// meant to send 256 MiB and could write only a little past the limit before the client went
/// away.
#[tokio::test]
async fn http_fetch_refuses_a_reply_over_max_bytes_before_reading_it_all() {
    let (js, _dir) = language_isolate().await;
    let limit = 1024 * 1024;
    let total = 256 * 1024 * 1024;
    let (url, sent) = serve_chunked(total);
    let result = fetch_capped(&js, &url, Some(limit)).await;
    assert!(
        result.starts_with("err:too-large:") && result.contains(&url),
        "expected a too-large refusal naming {url}, got: {result}"
    );
    tokio::time::sleep(Duration::from_millis(500)).await;
    let sent = sent.load(std::sync::atomic::Ordering::SeqCst);
    assert!(
        sent < 32 * 1024 * 1024,
        "the server wrote {sent} of {total} bytes: the body was read past the limit"
    );
}

/// Without `maxBytes` the host-wide limit applies, and a larger `maxBytes` does not raise it.
#[tokio::test]
async fn http_fetch_refuses_a_reply_over_the_host_limit() {
    let (js, _dir) = language_isolate().await;
    for max in [None, Some(HOST_MAX_BYTES * 4)] {
        let (url, _) = serve_chunked(HOST_MAX_BYTES + 1);
        let result = fetch_capped(&js, &url, max).await;
        assert!(
            result.starts_with("err:too-large:") && result.contains(&HOST_MAX_BYTES.to_string()),
            "maxBytes {max:?}: expected a too-large refusal at the host limit, got: {result}"
        );
    }
}

/// A `Content-Length` over the limit is refused at once, without waiting for the body.
#[tokio::test]
async fn http_fetch_refuses_a_declared_length_over_the_limit_at_once() {
    let (js, _dir) = language_isolate().await;
    let (url, _hold) = serve_once(Reply::Partial(
        "HTTP/1.1 200 OK\r\nContent-Length: 2000000\r\n\r\nxxxx",
    ));
    let started = Instant::now();
    let result = fetch_capped(&js, &url, Some(1_000_000)).await;
    assert!(
        result.starts_with("err:too-large:"),
        "expected a too-large refusal, got: {result}"
    );
    assert!(
        started.elapsed() < Duration::from_secs(5),
        "waited for the body"
    );
}

/// A body of exactly the limit passes, streamed or with its length declared.
#[tokio::test]
async fn http_fetch_takes_a_reply_at_the_limit() {
    let (js, _dir) = language_isolate().await;
    let limit = 1024 * 1024 + 7;
    let (url, _) = serve_chunked(limit);
    assert_eq!(
        fetch_capped(&js, &url, Some(limit)).await,
        format!("ok:200:{limit}")
    );

    let body = "y".repeat(limit);
    let reply: &'static str = Box::leak(
        format!("HTTP/1.1 200 OK\r\nContent-Length: {limit}\r\nConnection: close\r\n\r\n{body}")
            .into_boxed_str(),
    );
    let (url, _hold) = serve_once(Reply::Full(reply));
    assert_eq!(
        fetch_capped(&js, &url, Some(limit)).await,
        format!("ok:200:{limit}")
    );
}

/// Serve one connection with a 200 whose body is `len` bytes of `x`, gzip-compressed, with
/// `Content-Encoding: gzip` and the compressed length as `Content-Length`.
fn serve_gzip(len: usize) -> String {
    use flate2::{write::GzEncoder, Compression};
    let mut encoder = GzEncoder::new(Vec::new(), Compression::best());
    encoder.write_all(&vec![b'x'; len]).unwrap();
    let body = encoder.finish().unwrap();
    let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
    let url = format!("http://{}/gzip", listener.local_addr().unwrap());
    std::thread::spawn(move || {
        let (mut stream, _) = listener.accept().expect("accept");
        let mut buf = [0u8; 4096];
        let _ = stream.read(&mut buf);
        let head = format!(
            "HTTP/1.1 200 OK\r\nContent-Encoding: gzip\r\nContent-Length: {}\r\nConnection: close\r\n\r\n",
            body.len()
        );
        let _ = stream.write_all(head.as_bytes());
        let _ = stream.write_all(&body);
        let _ = stream.flush();
    });
    url
}

/// `maxBytes` counts the decompressed body: Deno's fetch decompresses a gzip reply and its
/// body stream yields only the decompressed bytes, which `readCapped` counts. A reply of a few
/// kilobytes on the wire (its declared length far under the limit) that decompresses past the
/// limit is refused `too-large`; one that decompresses under it passes at its decompressed
/// length.
#[tokio::test]
async fn http_fetch_counts_the_decompressed_bytes_of_a_gzip_reply() {
    let (js, _dir) = language_isolate().await;
    let limit = 1024 * 1024;

    let url = serve_gzip(limit * 8);
    let result = fetch_capped(&js, &url, Some(limit)).await;
    assert!(
        result.starts_with("err:too-large:") && result.contains(&limit.to_string()),
        "expected a too-large refusal of the decompressed body, got: {result}"
    );

    let under = limit / 2;
    let url = serve_gzip(under);
    assert_eq!(
        fetch_capped(&js, &url, Some(limit)).await,
        format!("ok:200:{under}")
    );
}

#[tokio::test]
async fn http_fetch_returns_status_and_body_from_a_prompt_server() {
    let (js, _dir) = language_isolate().await;
    let (url, _hold) = serve_once(Reply::Full(
        "HTTP/1.1 404 Not Found\r\nContent-Length: 5\r\nConnection: close\r\n\r\nnope!",
    ));
    let (result, _) = fetch(&js, &url).await;
    assert_eq!(result, r#"ok:{"status":404,"body":"nope!"}"#);
}

/// Run `httpFetch(url, method, "", body)` and return `ok:<status>:<body length>` or
/// `err:<message>`, with the wall time it took, within `bound`.
async fn fetch_with_body(
    js: &JsCore,
    url: &str,
    method: &str,
    body: &str,
    bound: Duration,
) -> (String, Duration) {
    let url_lit = serde_json::to_string(url).unwrap();
    let method_lit = serde_json::to_string(method).unwrap();
    let body_lit = serde_json::to_string(body).unwrap();
    let script = format!(
        r#"globalThis.__httpFetch({url_lit}, {method_lit}, "", {body_lit}).then(
            r => "ok:" + r.status + ":" + r.body.length,
            e => "err:" + (e && e.message))"#
    );
    let started = Instant::now();
    let out = tokio::time::timeout(bound, js.execute(&script))
        .await
        .unwrap_or_else(|_| panic!("httpFetch({url}) did not settle within {bound:?}"));
    (out.expect("script ran"), started.elapsed())
}

/// The reply body arrives in `chunks` chunks of `chunk_bytes`, `gap` apart, after the
/// headers. With `chunks` = 0 the server drips one byte per `gap` until the client goes.
fn serve_trickle(chunks: usize, chunk_bytes: usize, gap: Duration) -> String {
    let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
    let url = format!("http://{}/trickle", listener.local_addr().unwrap());
    std::thread::spawn(move || {
        let (mut stream, _) = listener.accept().expect("accept");
        let mut buf = [0u8; 4096];
        let _ = stream.read(&mut buf);
        let (length, chunk) = if chunks == 0 {
            (1 << 20, vec![b'x'; 1])
        } else {
            (chunks * chunk_bytes, vec![b'x'; chunk_bytes])
        };
        let head =
            format!("HTTP/1.1 200 OK\r\nContent-Length: {length}\r\nConnection: close\r\n\r\n");
        let _ = stream.write_all(head.as_bytes());
        for _ in 0..length / chunk.len() {
            std::thread::sleep(gap);
            if stream
                .write_all(&chunk)
                .and_then(|_| stream.flush())
                .is_err()
            {
                return;
            }
        }
    });
    url
}

/// Reads a request with a `Content-Length` body at `bytes_per_s`, then answers 200: the
/// response headers come only after the whole body arrived, as from a slow uplink.
fn serve_slow_reader(bytes_per_s: usize) -> String {
    let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
    let url = format!("http://{}/commit", listener.local_addr().unwrap());
    std::thread::spawn(move || {
        let (mut stream, _) = listener.accept().expect("accept");
        let mut head = Vec::new();
        let mut byte = [0u8; 1];
        while !head.ends_with(b"\r\n\r\n") {
            if stream.read(&mut byte).unwrap_or(0) == 0 {
                return;
            }
            head.push(byte[0]);
        }
        let head = String::from_utf8_lossy(&head).to_ascii_lowercase();
        let length: usize = head
            .lines()
            .find_map(|l| l.strip_prefix("content-length:"))
            .and_then(|v| v.trim().parse().ok())
            .expect("a Content-Length body");
        let step = bytes_per_s / 10;
        let mut buf = vec![0u8; step];
        let mut read = 0;
        while read < length {
            let want = step.min(length - read);
            match stream.read(&mut buf[..want]) {
                Ok(0) | Err(_) => return,
                Ok(n) => read += n,
            }
            std::thread::sleep(Duration::from_millis(100));
        }
        let _ = stream
            .write_all(b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok");
    });
    url
}

/// A steady reply longer than `HTTP_FETCH_TIMEOUT_MS` in total succeeds: 16 chunks of
/// 128 KiB, 1 s apart (2 MiB in 16 s, twice `HTTP_FETCH_MIN_BYTES_PER_S`). Before, a fixed
/// 10 s deadline failed it.
#[tokio::test]
async fn http_fetch_waits_while_the_reply_body_keeps_arriving() {
    let (js, _dir) = language_isolate().await;
    let url = serve_trickle(16, 128 * 1024, Duration::from_secs(1));
    let (result, elapsed) = fetch_with_body(&js, &url, "GET", "", Duration::from_secs(40)).await;
    assert_eq!(result, format!("ok:200:{}", 16 * 128 * 1024));
    assert!(
        elapsed > Duration::from_secs(12),
        "the reply took {elapsed:?}"
    );
}

/// A server that drips one byte every 2 s never stalls for `HTTP_FETCH_TIMEOUT_MS`, but it
/// runs over the call's budget (10 s plus its bytes at 64 KiB/s) and is cut off there.
#[tokio::test]
async fn http_fetch_cuts_off_a_reply_that_drips() {
    let (js, _dir) = language_isolate().await;
    let url = serve_trickle(0, 1, Duration::from_secs(2));
    let (result, elapsed) = fetch_with_body(&js, &url, "GET", "", SETTLE_BOUND).await;
    assert!(
        result.starts_with("err:") && result.contains("timed out") && result.contains("budget"),
        "expected a timeout over the budget, got: {result}"
    );
    assert!(
        elapsed < Duration::from_secs(15),
        "the drip held the call for {elapsed:?}"
    );
}

/// An upload that takes longer than `HTTP_FETCH_TIMEOUT_MS` succeeds: the call's budget
/// grows with the body, at `HTTP_FETCH_MIN_BYTES_PER_S` (64 KiB/s). 1.5 MB read at
/// 100 kB/s takes 15 s; the budget is 10 s + 23 s.
#[tokio::test]
async fn http_fetch_waits_for_an_upload_longer_than_the_stall_timeout() {
    let (js, _dir) = language_isolate().await;
    let url = serve_slow_reader(100_000);
    let body = "x".repeat(1_500_000);
    let (result, elapsed) =
        fetch_with_body(&js, &url, "POST", &body, Duration::from_secs(60)).await;
    assert_eq!(result, "ok:200:2");
    assert!(
        elapsed > Duration::from_secs(12),
        "the upload took {elapsed:?}"
    );
}
