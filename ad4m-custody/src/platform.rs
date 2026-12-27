//! The email check of the identity services' vouching service (`POST /api/vouch/email/start` and
//! `/verify`), which the custody service calls before it makes a new identity. The service
//! sends a code to the address and gives a one-use token for the right code. The token goes to
//! the executor with event #0 (`identity.publish`'s `vouchToken`), or later through
//! `identity.attachNote`; it never goes to the identity store from here.
//!
//! The custody service calls the vouching service, not the identity window: the window's CSP
//! lets it reach only its host's IPC. The base URL is the `identityServices` of the executor's
//! universe (`runtime.info`).

use std::time::Duration;

use serde::de::DeserializeOwned;
use serde::Deserialize;
use serde_json::{json, Value};
use zeroize::Zeroizing;

/// How long one call to the service may take.
const TIMEOUT: Duration = Duration::from_secs(30);

/// Why a call to the vouching service did not give what was asked.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PlatformError {
    /// The code is wrong (`400 code`). `tries_left`: how many more codes the service takes.
    WrongCode { tries_left: u32 },
    /// Too many wrong codes (`429 tries`): the code is spent, and a new one must be sent.
    TooManyTries,
    /// The code is expired (`410 expired`).
    Expired,
    /// The address already vouches for another identity (`409 already-vouched`).
    AlreadyVouched,
    /// Any other answer: its HTTP status and its `error`, when it has one.
    Refused { status: u16, error: Option<String> },
    /// The service did not answer.
    Unreachable(String),
}

/// The vouching service of one universe's identity services.
pub struct Platform {
    base: String,
    http: reqwest::Client,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Refusal {
    error: Option<String>,
    tries_left: Option<u32>,
}

#[derive(Deserialize)]
struct Issued {
    token: String,
}

impl Platform {
    /// The identity services at `base` (`https://coasys.id`, no path); a trailing `/` is
    /// removed.
    pub fn new(base: &str) -> Self {
        let http = reqwest::Client::builder()
            .timeout(TIMEOUT)
            .build()
            .expect("an HTTP client with a timeout only");
        Platform {
            base: base.trim().trim_end_matches('/').to_string(),
            http,
        }
    }

    /// `POST /api/vouch/email/start {email, did}`: the service sends a code to `email`. It
    /// answers `202` for every address, known or not.
    pub async fn start(&self, email: &str, did: &str) -> Result<(), PlatformError> {
        self.post(
            "/api/vouch/email/start",
            json!({ "email": email, "did": did }),
        )
        .await
        .map(|_: serde::de::IgnoredAny| ())
    }

    /// `POST /api/vouch/email/verify {email, did, code}`: the one-use token for the right code,
    /// bound to `did`.
    pub async fn verify(
        &self,
        email: &str,
        did: &str,
        code: &str,
    ) -> Result<Zeroizing<String>, PlatformError> {
        let issued: Issued = self
            .post(
                "/api/vouch/email/verify",
                json!({ "email": email, "did": did, "code": code }),
            )
            .await?;
        Ok(Zeroizing::new(issued.token))
    }

    /// `body` to `path`, the answer read as a `T`; an empty answer reads as `null` (`start`'s
    /// `202`). One that is not a `T` is `Refused` with its status and `unreadable answer`.
    async fn post<T: DeserializeOwned>(&self, path: &str, body: Value) -> Result<T, PlatformError> {
        let response = self
            .http
            .post(format!("{}{path}", self.base))
            .json(&body)
            .send()
            .await
            .map_err(|e| PlatformError::Unreachable(e.without_url().to_string()))?;
        let status = response.status().as_u16();
        let text = response
            .text()
            .await
            .map_err(|e| PlatformError::Unreachable(e.without_url().to_string()))?;
        if (200..300).contains(&status) {
            let text = if text.trim().is_empty() {
                "null"
            } else {
                &text
            };
            return serde_json::from_str(text).map_err(|_| PlatformError::Refused {
                status,
                error: Some("unreadable answer".into()),
            });
        }
        let refusal: Option<Refusal> = serde_json::from_str(&text).ok();
        let error = refusal.as_ref().and_then(|r| r.error.clone());
        Err(match (status, error.as_deref()) {
            (400, Some("code")) => PlatformError::WrongCode {
                tries_left: refusal.and_then(|r| r.tries_left).unwrap_or(0),
            },
            (429, Some("tries")) => PlatformError::TooManyTries,
            (410, _) => PlatformError::Expired,
            (409, Some("already-vouched")) => PlatformError::AlreadyVouched,
            _ => PlatformError::Refused { status, error },
        })
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use std::sync::{Arc, Mutex};
    use tokio::io::{AsyncReadExt, AsyncWriteExt};
    use tokio::net::TcpListener;

    /// One request the fake service took: its path and its JSON body.
    pub(crate) type Taken = Arc<Mutex<Vec<(String, Value)>>>;

    /// A service on a local port that answers each request with the next of `answers` (status
    /// and body), and keeps what it was sent. It answers `500` when it has no answer left.
    pub(crate) async fn fake_platform(answers: Vec<(u16, Value)>) -> (Platform, Taken) {
        let (url, taken) = fake_service(answers).await;
        (Platform::new(&url), taken)
    }

    /// [`fake_platform`]'s service, as the base URL it is reached at (an executor's
    /// `identityServices`).
    pub(crate) async fn fake_service(answers: Vec<(u16, Value)>) -> (String, Taken) {
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = listener.local_addr().unwrap().port();
        let taken: Taken = Arc::default();
        let kept = taken.clone();
        tokio::spawn(async move {
            let mut answers = answers.into_iter();
            loop {
                let Ok((mut socket, _)) = listener.accept().await else {
                    return;
                };
                let Some((path, body)) = read_request(&mut socket).await else {
                    continue;
                };
                kept.lock().unwrap().push((path, body));
                let (status, answer) = answers.next().unwrap_or((500, json!({})));
                let text = answer.to_string();
                let response = format!(
                    "HTTP/1.1 {status} X\r\ncontent-type: application/json\r\ncontent-length: {}\r\nconnection: close\r\n\r\n{text}",
                    text.len()
                );
                let _ = socket.write_all(response.as_bytes()).await;
                let _ = socket.shutdown().await;
            }
        });
        (format!("http://127.0.0.1:{port}"), taken)
    }

    async fn read_request(socket: &mut tokio::net::TcpStream) -> Option<(String, Value)> {
        let mut bytes = Vec::new();
        let mut chunk = [0u8; 4096];
        loop {
            let read = socket.read(&mut chunk).await.ok()?;
            if read == 0 {
                return None;
            }
            bytes.extend_from_slice(&chunk[..read]);
            let text = String::from_utf8_lossy(&bytes).to_string();
            let Some(end) = text.find("\r\n\r\n") else {
                continue;
            };
            let head = &text[..end];
            let length = head
                .lines()
                .find_map(|line| {
                    let (name, value) = line.split_once(':')?;
                    name.eq_ignore_ascii_case("content-length")
                        .then(|| value.trim().parse::<usize>().ok())?
                })
                .unwrap_or(0);
            if bytes.len() < end + 4 + length {
                continue;
            }
            let path = head.lines().next()?.split(' ').nth(1)?.to_string();
            let body = serde_json::from_slice(&bytes[end + 4..end + 4 + length]).ok()?;
            return Some((path, body));
        }
    }

    #[test]
    fn a_trailing_slash_of_the_base_is_removed() {
        assert_eq!(
            Platform::new(" https://coasys.id/ ").base,
            "https://coasys.id"
        );
    }

    #[tokio::test]
    async fn start_and_verify_send_the_contract_and_read_the_token() {
        let (platform, taken) =
            fake_platform(vec![(202, json!({})), (200, json!({ "token": "t-1" }))]).await;
        platform.start("a@example.org", "did:scid:x").await.unwrap();
        let token = platform
            .verify("a@example.org", "did:scid:x", "123456")
            .await
            .unwrap();
        assert_eq!(token.as_str(), "t-1");
        assert_eq!(
            *taken.lock().unwrap(),
            vec![
                (
                    "/api/vouch/email/start".to_string(),
                    json!({ "email": "a@example.org", "did": "did:scid:x" })
                ),
                (
                    "/api/vouch/email/verify".to_string(),
                    json!({ "email": "a@example.org", "did": "did:scid:x", "code": "123456" })
                ),
            ]
        );
    }

    #[tokio::test]
    async fn each_refusal_of_verify_is_read_as_its_own_error() {
        let (platform, _) = fake_platform(vec![
            (400, json!({ "error": "code", "triesLeft": 3 })),
            (429, json!({ "error": "tries" })),
            (410, json!({ "error": "expired" })),
            (409, json!({ "error": "already-vouched" })),
            (500, json!({ "error": "internal" })),
        ])
        .await;
        let verify = || platform.verify("a@example.org", "did:scid:x", "000000");
        assert_eq!(
            verify().await.unwrap_err(),
            PlatformError::WrongCode { tries_left: 3 }
        );
        assert_eq!(verify().await.unwrap_err(), PlatformError::TooManyTries);
        assert_eq!(verify().await.unwrap_err(), PlatformError::Expired);
        assert_eq!(verify().await.unwrap_err(), PlatformError::AlreadyVouched);
        assert_eq!(
            verify().await.unwrap_err(),
            PlatformError::Refused {
                status: 500,
                error: Some("internal".into())
            }
        );
    }

    #[tokio::test]
    async fn a_service_that_does_not_answer_is_unreachable() {
        // A port nothing listens on: bound, then let go.
        let port = {
            let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
            listener.local_addr().unwrap().port()
        };
        let platform = Platform::new(&format!("http://127.0.0.1:{port}"));
        assert!(matches!(
            platform.start("a@example.org", "did:scid:x").await,
            Err(PlatformError::Unreachable(_))
        ));
    }
}
