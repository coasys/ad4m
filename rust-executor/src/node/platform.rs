//! The node agent's calls to the Coasys platform's service routes (`/v1/internal/*`).
//!
//! A call carries three headers, as the platform checks them:
//!
//! ```text
//!   Authorization:      Bearer <service token>
//!   X-Coasys-Timestamp: <milliseconds since the unix epoch>
//!   X-Coasys-Signature: v1=<lower-case hex HMAC-SHA256>
//! ```
//!
//! The signature covers `timestamp \n METHOD \n path \n body`: the timestamp header's text, the
//! upper-case method, the URL's path (no host, no query) and the exact body that is sent. The
//! key is the bytes of the service HMAC secret.

use hmac::{Hmac, Mac};
use serde_json::json;
use sha2::Sha256;
use std::time::{Duration, SystemTime, UNIX_EPOCH};

/// Where the platform is and how the node proves itself to it. No `Debug`: it holds credentials.
#[derive(Clone)]
pub struct PlatformLink {
    /// The URL of `POST /v1/internal/tenant-state` (`PLATFORM_TENANT_STATE_URL`).
    pub tenant_state_url: String,
    /// `PLATFORM_SERVICE_TOKEN`.
    pub token: String,
    /// `PLATFORM_SERVICE_HMAC_SECRET`.
    pub hmac_secret: String,
}

/// The `X-Coasys-Signature` value for a call.
pub fn signature(secret: &str, timestamp: &str, method: &str, path: &str, body: &str) -> String {
    let mut mac =
        Hmac::<Sha256>::new_from_slice(secret.as_bytes()).expect("HMAC takes a key of any length");
    mac.update(timestamp.as_bytes());
    mac.update(b"\n");
    mac.update(method.to_ascii_uppercase().as_bytes());
    mac.update(b"\n");
    mac.update(path.as_bytes());
    mac.update(b"\n");
    mac.update(body.as_bytes());
    format!("v1={}", hex::encode(mac.finalize().into_bytes()))
}

/// How the platform answered a report that did not succeed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReportError {
    /// The platform could not be reached or failed (5xx, 408, 429), or it found nothing (404:
    /// `unknown-account` and `no-executor` can change later, and a wrong URL must not count as
    /// answered): send the report again later.
    Retry(String),
    /// The platform understood the report and refused it (a transition it does not allow,
    /// bad credentials): sending it again gets the same answer.
    Rejected(String),
}

pub struct PlatformClient {
    link: PlatformLink,
    http: reqwest::Client,
}

impl PlatformClient {
    pub fn new(link: PlatformLink) -> PlatformClient {
        PlatformClient {
            link,
            http: reqwest::Client::new(),
        }
    }

    /// Reports that the person `did` is `state` (`pending`, `active`, `held` or `detached`) on
    /// an executor of this node.
    pub async fn report_tenant_state(&self, did: &str, state: &str) -> Result<(), ReportError> {
        let url = reqwest::Url::parse(&self.link.tenant_state_url)
            .map_err(|e| ReportError::Rejected(format!("the tenant-state URL: {e}")))?;
        let body = json!({"did": did, "state": state}).to_string();
        let timestamp = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map(|d| d.as_millis())
            .unwrap_or(0)
            .to_string();
        let signed = signature(
            &self.link.hmac_secret,
            &timestamp,
            "POST",
            url.path(),
            &body,
        );
        let response = self
            .http
            .post(url)
            .bearer_auth(&self.link.token)
            .header("x-coasys-timestamp", timestamp)
            .header("x-coasys-signature", signed)
            .header("content-type", "application/json")
            .timeout(Duration::from_secs(15))
            .body(body)
            .send()
            .await
            .map_err(|e| ReportError::Retry(e.to_string()))?;
        let status = response.status();
        if status.is_success() {
            return Ok(());
        }
        let text = response.text().await.unwrap_or_default();
        let message = format!("{status}: {text}");
        if status.is_server_error() || matches!(status.as_u16(), 404 | 408 | 429) {
            Err(ReportError::Retry(message))
        } else {
            Err(ReportError::Rejected(message))
        }
    }
}
