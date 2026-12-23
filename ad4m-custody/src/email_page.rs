//! The email check's page and the loopback listener that takes its answer.
//!
//! The universe's identity services show the email page (`<site>/email`, the site is the
//! universe's `identityServices`): the person types the address, the captcha and the code there,
//! and the page sends the one-use vouching token back to this computer, bound to the DID the page
//! was opened for. Custody opens the page in the system browser and listens for the answer here:
//!
//! - the page URL is `<site>/email?did=…&state=…&return=…`, each parameter once;
//! - `state` is 32 random characters of `A-Za-z0-9_-`, made for this one listener;
//! - `return` is `http://127.0.0.1:<port>/email` of this listener, which binds the loopback only,
//!   on a port the OS chose, before the browser opens;
//! - the answer is one `GET /email?state=…&token=…` or `GET /email?state=…&error=cancelled`.
//!
//! The listener takes one answer, and only when `state` is the one it made (compared in constant
//! time). Every other request (another path, a wrong or missing state, extra or repeated
//! parameters, another method, `/favicon.ico`) is answered `404` and ignored, and the listener
//! goes on waiting. After the answer, or after [`LIFETIME`], it stops listening. The page it
//! answers the browser with loads nothing from the web.
//!
//! The token, the state and the address are never logged, and no `Debug` here prints them. The
//! address never reaches this computer at all.
//!
//! Known limit: the page URL, with `state`, goes to the OS opener as an argument, so another
//! local account can read it in the process list while the opener runs. With it, that account can
//! end the check (`error=cancelled`) or send a token it got for this DID with its own address.
//! This needs a second account on the same computer at that moment.

use std::net::{Ipv4Addr, SocketAddr};
use std::time::Duration;

use rand_core::{OsRng, RngCore};
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::{TcpListener, TcpStream};
use tokio::sync::oneshot;
use tokio::task::{JoinHandle, JoinSet};
use tokio::time::Instant;
use url::Url;
use zeroize::Zeroizing;

/// How long a listener waits for the answer, from the moment it is bound.
pub const LIFETIME: Duration = Duration::from_secs(30 * 60);

/// The path of the page on the site and of the answer on this computer.
const PATH: &str = "/email";

/// The most of a request this listener reads: the request line and the headers of a browser fit
/// in far less.
const MAX_REQUEST: usize = 4096;

/// How long a client may take to send its request, and to take the answer.
const IO_TIMEOUT: Duration = Duration::from_secs(5);

/// The longest token taken. The site's token is 32 random bytes in text.
const MAX_TOKEN: usize = 512;

/// The characters of a `state`.
const STATE_ALPHABET: &[u8; 64] =
    b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_-";

/// The characters of `state`, as many as the site accepts (16 to 128) and the OS RNG makes safe.
const STATE_LEN: usize = 32;

/// The page the browser shows after an answer. No script, no link, nothing loaded.
const DONE_PAGE: &str = "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">\
<meta name=\"viewport\" content=\"width=device-width,initial-scale=1\"><title>Done</title>\
<style>body{font:16px system-ui,sans-serif;margin:3rem;text-align:center}</style></head>\
<body><p>You can close this window.</p></body></html>";

/// What the listener took, or why it stopped.
#[derive(Clone, PartialEq, Eq)]
pub enum PageAnswer {
    /// The one-use vouching token for this DID.
    Token(Zeroizing<String>),
    /// The person cancelled on the page (`error=cancelled`).
    Cancelled,
    /// [`LIFETIME`] passed with no answer.
    TimedOut,
}

/// Never the token.
impl std::fmt::Debug for PageAnswer {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            PageAnswer::Token(_) => "PageAnswer::Token(…)",
            PageAnswer::Cancelled => "PageAnswer::Cancelled",
            PageAnswer::TimedOut => "PageAnswer::TimedOut",
        })
    }
}

/// Why the page could not be set up.
#[derive(Debug, thiserror::Error)]
pub enum EmailPageError {
    #[error("the identity services' address is not a web address")]
    BadSite,
    #[error("no loopback port could be bound: {0}")]
    Bind(String),
}

/// A listener on the loopback for one answer of the email page.
pub struct EmailListener {
    url: String,
    port: u16,
    answer: oneshot::Receiver<PageAnswer>,
    task: JoinHandle<()>,
}

/// Never the state, which the URL holds.
impl std::fmt::Debug for EmailListener {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("EmailListener")
            .field("port", &self.port)
            .finish_non_exhaustive()
    }
}

impl Drop for EmailListener {
    fn drop(&mut self) {
        self.task.abort();
    }
}

impl EmailListener {
    /// Binds the loopback on a free port and starts listening, for the page of `site` (the
    /// identity services' base URL) to answer for `did`, for [`LIFETIME`].
    pub async fn bind(site: &str, did: &str) -> Result<EmailListener, EmailPageError> {
        Self::bind_for(site, did, LIFETIME).await
    }

    /// [`EmailListener::bind`] with the time to wait for the answer named.
    pub async fn bind_for(
        site: &str,
        did: &str,
        lifetime: Duration,
    ) -> Result<EmailListener, EmailPageError> {
        let listener = bind_loopback().await?;
        let port = listener
            .local_addr()
            .map_err(|e| EmailPageError::Bind(e.to_string()))?
            .port();
        let state = new_state();
        let url = page_url(site, did, &state, port)?;
        let (tx, answer) = oneshot::channel();
        let task = tokio::spawn(serve(listener, port, state, tx, Instant::now() + lifetime));
        Ok(EmailListener {
            url,
            port,
            answer,
            task,
        })
    }

    /// The page's address, for the system browser. It holds the state.
    pub fn url(&self) -> &str {
        &self.url
    }

    /// The loopback port this listener took.
    pub fn port(&self) -> u16 {
        self.port
    }

    /// Waits for the answer or the end of the listener's time, when the serving task closes the
    /// port whether or not anyone waits. Safe to drop and call again until it has answered; not
    /// to be called after it has.
    pub async fn answer(&mut self) -> PageAnswer {
        (&mut self.answer).await.unwrap_or(PageAnswer::TimedOut)
    }
}

/// Binds `127.0.0.1:0`; the OS gives a port of 1024 or more, and one below is not kept.
async fn bind_loopback() -> Result<TcpListener, EmailPageError> {
    let mut last = String::from("the OS gave a port below 1024");
    for _ in 0..8 {
        match TcpListener::bind(SocketAddr::from((Ipv4Addr::LOCALHOST, 0))).await {
            Ok(listener) => match listener.local_addr() {
                Ok(addr) if addr.port() >= 1024 => return Ok(listener),
                Ok(_) => {}
                Err(e) => last = e.to_string(),
            },
            Err(e) => last = e.to_string(),
        }
    }
    Err(EmailPageError::Bind(last))
}

/// A new state: [`STATE_LEN`] characters of [`STATE_ALPHABET`].
fn new_state() -> Zeroizing<String> {
    let mut bytes = Zeroizing::new([0u8; STATE_LEN]);
    OsRng.fill_bytes(&mut bytes[..]);
    Zeroizing::new(
        bytes
            .iter()
            .map(|b| char::from(STATE_ALPHABET[usize::from(b & 63)]))
            .collect(),
    )
}

/// `<site>/email?did=…&state=…&return=http://127.0.0.1:<port>/email`, each value percent-encoded.
pub fn page_url(site: &str, did: &str, state: &str, port: u16) -> Result<String, EmailPageError> {
    let mut url = Url::parse(site.trim()).map_err(|_| EmailPageError::BadSite)?;
    if !matches!(url.scheme(), "https" | "http") || url.cannot_be_a_base() {
        return Err(EmailPageError::BadSite);
    }
    url.set_path(PATH);
    url.set_query(None);
    url.set_fragment(None);
    url.query_pairs_mut()
        .append_pair("did", did)
        .append_pair("state", state)
        .append_pair("return", &format!("http://127.0.0.1:{port}{PATH}"));
    Ok(url.into())
}

/// Accepts connections until one carries the right answer, sends it, and returns, which closes
/// the port. Each connection is read on its own, so a slow client holds no one up. At `deadline`
/// it returns without an answer: the port closes, and the dropped sender reads as `TimedOut`.
async fn serve(
    listener: TcpListener,
    port: u16,
    state: Zeroizing<String>,
    tx: oneshot::Sender<PageAnswer>,
    deadline: Instant,
) {
    let host = format!("127.0.0.1:{port}");
    let mut connections: JoinSet<Option<(PageAnswer, TcpStream)>> = JoinSet::new();
    loop {
        tokio::select! {
            () = tokio::time::sleep_until(deadline) => return,
            accepted = listener.accept() => {
                // No limit on connections: with one, slow local clients could crowd out the
                // browser's answer. Each connection ends within `IO_TIMEOUT`.
                if let Ok((stream, _)) = accepted {
                    connections.spawn(read_one(stream, host.clone(), state.clone()));
                }
            }
            Some(done) = connections.join_next(), if !connections.is_empty() => {
                if let Ok(Some((answer, mut stream))) = done {
                    // The browser is answered, then the port closes with this task.
                    let _ = tokio::time::timeout(IO_TIMEOUT, respond(&mut stream, 200, DONE_PAGE)).await;
                    let _ = tx.send(answer);
                    return;
                }
            }
        }
    }
}

/// Reads one request. A right answer comes back with its stream, to be answered; anything else
/// is answered `404` here and gives `None`.
async fn read_one(
    mut stream: TcpStream,
    host: String,
    state: Zeroizing<String>,
) -> Option<(PageAnswer, TcpStream)> {
    let head = tokio::time::timeout(IO_TIMEOUT, read_head(&mut stream))
        .await
        .ok()
        .flatten();
    let answer = head.as_deref().and_then(|h| parse(h, &host, &state));
    match answer {
        Some(answer) => Some((answer, stream)),
        None => {
            let _ = tokio::time::timeout(IO_TIMEOUT, respond(&mut stream, 404, "")).await;
            None
        }
    }
}

/// The request line and headers, up to [`MAX_REQUEST`] bytes; `None` when the client sent more,
/// or closed before the end of the headers.
async fn read_head(stream: &mut TcpStream) -> Option<Zeroizing<Vec<u8>>> {
    let mut buf = Zeroizing::new(Vec::with_capacity(512));
    let mut chunk = [0u8; 512];
    loop {
        let n = stream.read(&mut chunk).await.ok()?;
        if n == 0 {
            return None;
        }
        buf.extend_from_slice(&chunk[..n]);
        if buf.windows(4).any(|w| w == b"\r\n\r\n") {
            return Some(buf);
        }
        if buf.len() >= MAX_REQUEST {
            return None;
        }
    }
}

/// The answer a request carries, or `None` when it is not the page's answer for `state`.
fn parse(head: &[u8], host: &str, state: &str) -> Option<PageAnswer> {
    let text = std::str::from_utf8(head).ok()?;
    let mut lines = text.split("\r\n");
    let mut request = lines.next()?.split(' ');
    let (method, target, version) = (request.next()?, request.next()?, request.next()?);
    if method != "GET" || request.next().is_some() || !matches!(version, "HTTP/1.1" | "HTTP/1.0") {
        return None;
    }
    // A page of another site reaching this port by a name of its own (DNS rebinding) is not the
    // page: the browser sends the address it was given.
    let mut hosts = lines
        .take_while(|l| !l.is_empty())
        .filter_map(|l| l.split_once(':'))
        .filter(|(name, _)| name.eq_ignore_ascii_case("host"))
        .map(|(_, value)| value.trim());
    if hosts.next() != Some(host) || hosts.next().is_some() {
        return None;
    }
    let (path, query) = target.split_once('?')?;
    if path != PATH {
        return None;
    }
    let pairs: Vec<(String, Zeroizing<String>)> = url::form_urlencoded::parse(query.as_bytes())
        .map(|(k, v)| (k.into_owned(), Zeroizing::new(v.into_owned())))
        .collect();
    if pairs.len() != 2 {
        return None;
    }
    let one = |name: &str| {
        let mut found = pairs.iter().filter(|(k, _)| k == name);
        let value = found.next().map(|(_, v)| v);
        found.next().is_none().then_some(value).flatten()
    };
    if !same(one("state")?.as_bytes(), state.as_bytes()) {
        return None;
    }
    match (one("token"), one("error")) {
        (Some(token), None) if !token.is_empty() && token.len() <= MAX_TOKEN => {
            Some(PageAnswer::Token(token.clone()))
        }
        (None, Some(error)) if error.as_str() == "cancelled" => Some(PageAnswer::Cancelled),
        _ => None,
    }
}

/// Equal bytes, in time that depends on the length only.
fn same(a: &[u8], b: &[u8]) -> bool {
    a.len() == b.len() && a.iter().zip(b).fold(0u8, |d, (x, y)| d | (x ^ y)) == 0
}

/// One HTTP/1.1 answer, the connection closed after it. The page loads nothing, and is not
/// kept.
async fn respond(stream: &mut TcpStream, status: u16, body: &str) {
    let (reason, kind) = match status {
        200 => ("OK", "text/html; charset=utf-8"),
        _ => ("Not Found", "text/plain; charset=utf-8"),
    };
    let head = format!(
        "HTTP/1.1 {status} {reason}\r\nContent-Type: {kind}\r\nContent-Length: {}\r\n\
         Content-Security-Policy: default-src 'none'; style-src 'unsafe-inline'\r\n\
         Referrer-Policy: no-referrer\r\nCache-Control: no-store\r\n\
         X-Content-Type-Options: nosniff\r\nConnection: close\r\n\r\n",
        body.len()
    );
    let _ = stream.write_all(head.as_bytes()).await;
    let _ = stream.write_all(body.as_bytes()).await;
    let _ = stream.shutdown().await;
}

/// How the app opens the page: the system browser. `true` when it was asked to.
pub fn open_in_browser(url: &str) -> bool {
    #[cfg(test)]
    if let Some(opened) = tests::opened(url) {
        return opened;
    }
    open::that_detached(url).is_ok()
}

/// The time a listener waits, [`LIFETIME`] except in a test that names another.
pub fn lifetime() -> Duration {
    #[cfg(test)]
    if let Some(lifetime) = tests::lifetime() {
        return lifetime;
    }
    LIFETIME
}

#[cfg(test)]
pub(crate) mod tests {
    use std::cell::RefCell;

    use super::*;

    thread_local! {
        static OPENED: RefCell<Option<Vec<String>>> = const { RefCell::new(None) };
        static SHORTER: RefCell<Option<Duration>> = const { RefCell::new(None) };
    }

    /// The test's own browser: from here on this thread's opens are recorded (and succeed)
    /// instead of reaching a real browser.
    pub(crate) fn record_opens() {
        OPENED.with(|o| *o.borrow_mut() = Some(Vec::new()));
    }

    /// The URLs opened on this thread since [`record_opens`].
    pub(crate) fn opens() -> Vec<String> {
        OPENED.with(|o| o.borrow().clone().unwrap_or_default())
    }

    /// This thread's listeners wait `lifetime`.
    pub(crate) fn set_lifetime(lifetime: Duration) {
        SHORTER.with(|l| *l.borrow_mut() = Some(lifetime));
    }

    pub(super) fn opened(url: &str) -> Option<bool> {
        OPENED.with(|o| {
            o.borrow_mut().as_mut().map(|v| {
                v.push(url.to_string());
                true
            })
        })
    }

    pub(super) fn lifetime() -> Option<Duration> {
        SHORTER.with(|l| *l.borrow())
    }

    /// The `state` and the `return` port of a page URL.
    pub(crate) fn parts(url: &str) -> (String, u16) {
        let url = Url::parse(url).unwrap();
        let get = |name: &str| {
            url.query_pairs()
                .find(|(k, _)| k == name)
                .map(|(_, v)| v.into_owned())
                .unwrap()
        };
        let back = Url::parse(&get("return")).unwrap();
        (get("state"), back.port().unwrap())
    }

    /// A GET of `target` on `port`, as a browser sends it; the whole answer.
    pub(crate) async fn get(port: u16, target: &str) -> String {
        request(port, &format!("GET {target} HTTP/1.1"), port).await
    }

    async fn request(port: u16, line: &str, host_port: u16) -> String {
        let mut stream = TcpStream::connect(("127.0.0.1", port)).await.unwrap();
        stream
            .write_all(format!("{line}\r\nHost: 127.0.0.1:{host_port}\r\n\r\n").as_bytes())
            .await
            .unwrap();
        let mut out = Vec::new();
        let _ = stream.read_to_end(&mut out).await;
        String::from_utf8_lossy(&out).into_owned()
    }

    async fn listener() -> (EmailListener, String, u16) {
        let listener = EmailListener::bind("https://dev.coasys.id", "did:scid:coasys:1:abc")
            .await
            .unwrap();
        let (state, port) = parts(listener.url());
        (listener, state, port)
    }

    fn status(answer: &str) -> &str {
        answer.lines().next().unwrap_or_default()
    }

    #[test]
    fn the_page_url_follows_the_sites_rules() {
        let url = page_url(
            "https://dev.coasys.id/",
            "did:scid:coasys:1:a b",
            "S-_1",
            4000,
        )
        .unwrap();
        assert_eq!(
            url,
            "https://dev.coasys.id/email?did=did%3Ascid%3Acoasys%3A1%3Aa+b&state=S-_1&return=http%3A%2F%2F127.0.0.1%3A4000%2Femail"
        );
        assert!(matches!(
            page_url("mailto:a@b.c", "d", "s", 4000),
            Err(EmailPageError::BadSite)
        ));
        assert!(matches!(
            page_url("not a url", "d", "s", 4000),
            Err(EmailPageError::BadSite)
        ));
    }

    #[tokio::test]
    async fn a_listener_binds_the_loopback_on_a_free_port_with_a_state_the_site_accepts() {
        let (listener, state, port) = listener().await;
        assert!(port >= 1024);
        assert_eq!(listener.port(), port);
        assert!((16..=128).contains(&state.len()));
        assert!(state
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-'));
        let (other, other_state, other_port) = self::listener().await;
        assert_ne!((state, port), (other_state, other_port));
        drop(other);
    }

    #[tokio::test]
    async fn the_right_answer_is_taken_once_and_the_listener_closes() {
        let (mut listener, state, port) = listener().await;
        let page = get(port, &format!("/email?state={state}&token=tok-1")).await;
        assert_eq!(status(&page), "HTTP/1.1 200 OK");
        assert!(page.contains("You can close this window."));
        assert!(page.contains("default-src 'none'"));
        assert!(!page.contains("src=") && !page.contains("href="), "{page}");
        assert_eq!(
            listener.answer().await,
            PageAnswer::Token(Zeroizing::new("tok-1".into()))
        );
        // The listener is gone: a second right answer finds no one to take it.
        drop(listener);
        assert!(TcpStream::connect(("127.0.0.1", port)).await.is_err());
    }

    #[tokio::test]
    async fn a_second_right_answer_is_not_taken() {
        let (mut listener, state, port) = listener().await;
        let first = get(port, &format!("/email?state={state}&token=first")).await;
        assert_eq!(status(&first), "HTTP/1.1 200 OK");
        // Whether the connection is refused or closed unanswered, the page is not served again.
        let second = async {
            let Ok(mut stream) = TcpStream::connect(("127.0.0.1", port)).await else {
                return String::new();
            };
            let line = format!(
                "GET /email?state={state}&token=second HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\n\r\n"
            );
            let _ = stream.write_all(line.as_bytes()).await;
            let mut out = Vec::new();
            let _ = stream.read_to_end(&mut out).await;
            String::from_utf8_lossy(&out).into_owned()
        }
        .await;
        assert!(!second.contains("200 OK"), "{second}");
        assert_eq!(
            listener.answer().await,
            PageAnswer::Token(Zeroizing::new("first".into()))
        );
    }

    #[tokio::test]
    async fn every_other_request_is_ignored_and_the_listener_keeps_waiting() {
        let (mut listener, state, port) = listener().await;
        let wrong = "X".repeat(state.len());
        for target in [
            "/favicon.ico".to_string(),
            "/email".to_string(),
            format!("/email?state={wrong}&token=nope"),
            "/email?token=nope".to_string(),
            format!("/email?state={state}"),
            format!("/email?state={state}&token="),
            format!("/email?state={state}&state={state}&token=nope"),
            format!("/email?state={state}&token=a&token=b"),
            format!("/email?state={state}&token=a&extra=1"),
            format!("/email?state={state}&token=a&error=cancelled"),
            format!("/email?state={state}&error=other"),
            format!("/email/?state={state}&token=nope"),
            format!("/other?state={state}&token=nope"),
        ] {
            let answer = get(port, &target).await;
            assert_eq!(status(&answer), "HTTP/1.1 404 Not Found", "{target}");
            assert!(!answer.contains("You can close"), "{target}");
        }
        // Not a GET, and a Host that is not this listener's.
        let post = request(
            port,
            &format!("POST /email?state={state}&token=nope HTTP/1.1"),
            port,
        )
        .await;
        assert_eq!(status(&post), "HTTP/1.1 404 Not Found");
        let rebound = request(
            port,
            &format!("GET /email?state={state}&token=nope HTTP/1.1"),
            port + 1,
        )
        .await;
        assert_eq!(status(&rebound), "HTTP/1.1 404 Not Found");
        // Still listening: nothing was taken, and the right answer is.
        assert!(
            tokio::time::timeout(Duration::from_millis(50), listener.answer())
                .await
                .is_err()
        );
        get(port, &format!("/email?state={state}&token=tok-2")).await;
        assert_eq!(
            listener.answer().await,
            PageAnswer::Token(Zeroizing::new("tok-2".into()))
        );
    }

    #[tokio::test]
    async fn the_page_can_cancel_and_percent_encoding_is_read() {
        let (mut listener, state, port) = listener().await;
        let page = get(port, &format!("/email?error=cancelled&state={state}")).await;
        assert_eq!(status(&page), "HTTP/1.1 200 OK");
        assert_eq!(listener.answer().await, PageAnswer::Cancelled);

        let (mut listener, state, port) = self::listener().await;
        get(port, &format!("/email?token=a%2Bb%2Fc%3D&state={state}")).await;
        assert_eq!(
            listener.answer().await,
            PageAnswer::Token(Zeroizing::new("a+b/c=".into()))
        );
    }

    #[tokio::test]
    async fn a_listener_stops_when_its_time_is_up() {
        let mut listener = EmailListener::bind_for(
            "https://dev.coasys.id",
            "did:scid:coasys:1:abc",
            Duration::from_millis(100),
        )
        .await
        .unwrap();
        assert_eq!(listener.answer().await, PageAnswer::TimedOut);
        assert_eq!(LIFETIME, Duration::from_secs(30 * 60));
        let port = listener.port();
        drop(listener);
        assert!(TcpStream::connect(("127.0.0.1", port)).await.is_err());
    }

    #[tokio::test]
    async fn the_port_closes_at_the_deadline_with_nobody_waiting() {
        // Nobody polls `answer()` and the handle is kept: the serving task still closes the port.
        let listener = EmailListener::bind_for(
            "https://dev.coasys.id",
            "did:scid:coasys:1:abc",
            Duration::from_millis(100),
        )
        .await
        .unwrap();
        let port = listener.port();
        tokio::time::sleep(Duration::from_millis(300)).await;
        assert!(TcpStream::connect(("127.0.0.1", port)).await.is_err());
        drop(listener);
    }

    #[tokio::test]
    async fn a_slow_client_does_not_hold_the_right_answer_up() {
        let (mut listener, state, port) = listener().await;
        // Connects and sends nothing.
        let _idle = TcpStream::connect(("127.0.0.1", port)).await.unwrap();
        get(port, &format!("/email?state={state}&token=tok-3")).await;
        assert_eq!(
            listener.answer().await,
            PageAnswer::Token(Zeroizing::new("tok-3".into()))
        );
    }

    #[test]
    fn nothing_prints_the_token_or_the_state() {
        let token = PageAnswer::Token(Zeroizing::new("secret-token-value".into()));
        assert!(!format!("{token:?}").contains("secret-token-value"));
        let rt = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap();
        rt.block_on(async {
            let (listener, state, _) = listener().await;
            assert!(!format!("{listener:?}").contains(&state));
        });
    }
}
