//! Events that wait in the identity store, and a guardian's approval of a `recover`.
//!
//! A `guard` and a `recover` (key log format 2) do not join the log when they are posted: the
//! store holds them for a delay, and the owner's master key can cancel them. The store's routes
//! are `POST /v1/logs/{scid}/pending` (no signature: the store checks the event itself),
//! `GET .../pending` (signed by any key of the identity) and `POST .../pending/{id}/cancel`
//! (signed by the current master key). The executor calls them with its own HTTP client, as
//! [`super::store_protocol`] does for the health route: the agent language's identity interface
//! has no pending calls.
//!
//! `identity.approveRecovery` signs an approval with this agent's device key. It signs only a
//! `recover` that extends the owner's log at the head the executor itself reads from the store
//! (an approval pins one head, so a guardian never signs for a state it cannot see), and only for
//! the operator or the custody channel (the guard table in `api/AGENTS.md`).

use std::time::Duration;

use ad4m_identity_core::recovery::{approval_statement, sign_approval};
use ad4m_identity_core::vrc::is_nonce;
use ad4m_identity_core::{scid_of, GuardianHead};
use base64::Engine;

use super::device::WalletSigner;
use super::service::{cache_error, error, IdentityService};
use super::types::{
    convert, ApprovalHead, ApprovalRequest, PendingChange, RecoveryApproval, SignedRequest,
};
use super::vrc::{from_core, to_core};
use crate::agent::AgentContext;
use crate::api::ws_handler::WsRpcError;

const CALL_TIMEOUT: Duration = Duration::from_secs(10);

/// The `X-Coasys-Request` header value of `request`: base64url of its canonical JSON.
fn header_of(request: &ad4m_ldk::identity::SignedRequest) -> Result<String, WsRpcError> {
    let value = serde_json::to_value(request).map_err(|e| WsRpcError::internal(e.to_string()))?;
    let text =
        ad4m_hash_chain::canonical_json(&value).map_err(|e| WsRpcError::internal(e.to_string()))?;
    Ok(base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(text))
}

/// The answer of the store: the JSON of a 2xx, else an error that keeps the store's status and
/// words.
async fn answer<T: serde::de::DeserializeOwned>(reply: reqwest::Response) -> Result<T, WsRpcError> {
    let status = reply.status();
    let body = reply.text().await.map_err(|e| {
        error(
            502,
            format!("store-unavailable: the answer did not arrive: {e}"),
        )
    })?;
    if !status.is_success() {
        return Err(error(status.as_u16(), format!("store-refused: {body}")));
    }
    serde_json::from_str(&body).map_err(|e| {
        error(
            502,
            format!("store-unavailable: the answer does not parse: {e}"),
        )
    })
}

fn client() -> Result<reqwest::Client, WsRpcError> {
    reqwest::Client::builder()
        .timeout(CALL_TIMEOUT)
        .redirect(reqwest::redirect::Policy::none())
        .build()
        .map_err(|e| WsRpcError::internal(e.to_string()))
}

impl IdentityService {
    fn store_base(&self) -> Result<String, WsRpcError> {
        self.store_info()
            .map(|store| store.url.trim_end_matches('/').to_string())
            .ok_or_else(|| error(409, "no-store: this executor has no identity store"))
    }

    /// `identity.pending`: the identity's pending events, asked of the store with this agent's
    /// device key.
    pub async fn pending(&self, agent: &AgentContext) -> Result<Vec<PendingChange>, WsRpcError> {
        let position = self.bound_position(agent).await?;
        let base = self.store_base()?;
        let path = format!("/v1/logs/{}/pending", position.scid);
        let request = position.request("GET", &path, b"")?;
        let reply = client()?
            .get(format!("{base}{path}"))
            .header("X-Coasys-Request", header_of(&request)?)
            .send()
            .await
            .map_err(|e| error(502, format!("store-unavailable: {e}")))?;
        answer(reply).await
    }

    /// `identity.postPending`: a `guard` or `recover` goes to the store's waiting list. The event
    /// names its identity (`scid`); the store checks everything, so no key signs the call.
    pub async fn post_pending(
        &self,
        event: serde_json::Value,
    ) -> Result<PendingChange, WsRpcError> {
        let base = self.store_base()?;
        let scid = event
            .get("scid")
            .and_then(serde_json::Value::as_str)
            .ok_or_else(|| WsRpcError::bad_request("event: the event names no scid"))?
            .to_string();
        let text = ad4m_hash_chain::canonical_json(&event)
            .map_err(|e| WsRpcError::bad_request(format!("event: {e}")))?;
        let reply = client()?
            .post(format!("{base}/v1/logs/{scid}/pending"))
            .body(text)
            .send()
            .await
            .map_err(|e| error(502, format!("store-unavailable: {e}")))?;
        answer(reply).await
    }

    /// `identity.cancelPending`: the master key's `request` goes to the store as it is signed:
    /// its path names the identity and the event, so the store refuses it anywhere else.
    pub async fn cancel_pending(
        &self,
        id: &str,
        request: &SignedRequest,
    ) -> Result<PendingChange, WsRpcError> {
        let base = self.store_base()?;
        let signed: ad4m_ldk::identity::SignedRequest =
            convert(request).map_err(|e| WsRpcError::bad_request(format!("request: {e}")))?;
        let suffix = format!("/pending/{id}/cancel");
        if !signed.req.path.ends_with(&suffix) || signed.req.method != "POST" {
            return Err(WsRpcError::bad_request(format!(
                "request: it is not a POST of {suffix}"
            )));
        }
        let reply = client()?
            .post(format!("{base}{}", signed.req.path))
            .header("X-Coasys-Request", header_of(&signed)?)
            .send()
            .await
            .map_err(|e| error(502, format!("store-unavailable: {e}")))?;
        answer(reply).await
    }

    /// `identity.approveRecovery`: this agent's device key approves the `recover` of
    /// `request.owner` to `request.new_master`. 409 when the owner's log is not at `request.prev`.
    pub async fn approve_recovery(
        &self,
        agent: &AgentContext,
        request: &ApprovalRequest,
    ) -> Result<RecoveryApproval, WsRpcError> {
        let position = self.bound_position(agent).await?;
        let owner_scid = scid_of(&request.owner)
            .ok_or_else(|| {
                WsRpcError::bad_request(format!(
                    "owner: {} is not a did:scid:coasys:1",
                    request.owner
                ))
            })?
            .to_string();
        let owner = self
            .cache
            .refresh(self.backend.as_ref(), &owner_scid)
            .await
            .map_err(cache_error)?;
        if owner.head().hash != request.prev {
            return Err(error(
                409,
                "log-moved: the owner's log is at another head than the request names",
            ));
        }
        // The app checked the credential against both logs; the executor checks what it can
        // not leave to the app: that it links this identity and the owner, and the nonce.
        let vrc = to_core(&request.vrc)?;
        if vrc.partner_of(&position.did) != Some(request.owner.as_str()) {
            return Err(WsRpcError::bad_request(
                "vrc: the credential does not link this identity and the owner",
            ));
        }
        if !is_nonce(&request.nonce) {
            return Err(WsRpcError::bad_request(
                "nonce: it is not 16 bytes of base58btc",
            ));
        }
        let statement = approval_statement(
            &owner,
            &position.did,
            &GuardianHead {
                seq: position.head.seq,
                hash: position.head.hash.clone(),
            },
            &request.new_master,
            &request.next,
            &request.nonce,
            &vrc,
        );
        let signer =
            WalletSigner::new(&position.agent).map_err(|e| WsRpcError::internal(e.to_string()))?;
        let approval = sign_approval(&statement, &position.key_id, vrc, &signer)
            .map_err(|e| WsRpcError::internal(e.to_string()))?;
        signer
            .check()
            .map_err(|e| WsRpcError::internal(e.to_string()))?;
        Ok(RecoveryApproval {
            guardian: approval.guardian,
            key_id: approval.key_id,
            head: ApprovalHead {
                seq: approval.head.seq,
                hash: approval.head.hash,
            },
            nonce: approval.nonce,
            vrc: from_core(
                approval.vrc.as_ref().ok_or_else(|| {
                    WsRpcError::internal("the signed approval lost its credential")
                })?,
            )?,
            sig: approval.sig,
        })
    }
}
