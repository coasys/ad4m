//! `crate::identity` on wasm32: no `did:scid` key logs in the web executor; the agent is its
//! device `did:key`.
//!
//! Real: `types` and `verdict` (the native files by path), and the link checks
//! (`check_signed*`): the signature is verified for real, by `ad4m-identity-core` over the
//! bytes the proof names (`agent::signatures::signature_holds`), and judged by the native
//! [`verdict::judge`]. The tab holds no key map, so every signer's log is unknown
//! ([`verdict::SignerLog::Unknown`]): a bad signature is `invalid`, and one with an anchor
//! `cantCheck`. A good unanchored signature is `valid` only for a link this executor signs in
//! the write call ([`check_signed_own`], one of its own agents). From any other signer it is
//! `cantCheck`, as native import judges a signer whose log it does not hold: nothing here can
//! tell whether a log revokes that key.
//! Stubbed: `service()` is always the native "not started" answer, so an agent speaks for
//! no `did:scid` and its links carry no anchor ([`anchor_for`]); no log is fetched
//! ([`prepare_link_signers`], [`read_logs_of`]); `rekey::finish_moves_at_start` and
//! [`resume_pending_unlinks`] have nothing to do.
//!
//! Limit (a merge condition for the language work): revocation is not enforced here. A link
//! from another signer never counts (`cantCheck`), and a link this executor signs counts
//! without a revocation check. See `web/stubs/AGENTS.md`.

#[path = "../../identity/types.rs"]
pub mod types;
#[path = "../../identity/verdict.rs"]
pub mod verdict;

use crate::types::{Expression, LinkExpression};

use crate::api::ws_handler::WsRpcError;
use std::sync::Arc;

/// The identity module never starts on wasm32: the answer native gives before it starts,
/// naming the web executor.
pub fn service() -> Result<Arc<service::IdentityService>, WsRpcError> {
    Err(WsRpcError {
        data: None,
        code: 503,
        message: crate::web::stubs::NotAvailable("the identity module").to_string(),
    })
}

pub mod service {
    use crate::agent::AgentContext;
    use crate::api::ws_handler::WsRpcError;
    use serde_json::Value;

    /// Never built on wasm32 ([`super::service`] is always an error).
    pub struct IdentityService {
        _none: (),
    }

    impl IdentityService {
        pub async fn publish_person_profile(
            &self,
            _agent: &AgentContext,
            _profile: &Value,
        ) -> Result<Option<String>, WsRpcError> {
            Err(WsRpcError::not_implemented(
                crate::web::stubs::NotAvailable("the identity module").to_string(),
            ))
        }
    }

    /// No agent speaks for a `did:scid` in the web executor.
    pub async fn identity_of_agent(_agent_did: &str) -> Option<String> {
        None
    }
}

pub mod rekey {
    /// Nothing to move: the web executor never rekeys.
    pub fn finish_moves_at_start() {}
}

/// The judgement of a signed expression, as native `identity::resolver` names it.
pub mod resolver {
    use super::verdict::LinkVerdict;

    /// The verdict of a signed expression and the person it counts for. `person` is always
    /// `None` here: no log names a person in the web executor.
    #[derive(Clone, Debug, PartialEq, Eq)]
    pub struct CheckedLink {
        pub verdict: LinkVerdict,
        pub person: Option<String>,
    }

    /// What native's bulk import read about a file's signers. Empty here: the web executor
    /// reads no key log, so an import judges every signer as unknown.
    #[derive(Default)]
    pub struct ImportSigners(());

    /// Native's resolver. Never built in the web executor ([`super::current_resolver`] is
    /// `None`), so an import never reads signers.
    pub enum Resolver {}

    impl Resolver {
        pub async fn read_import_signers(
            &self,
            _signers: &[(String, Option<u64>)],
        ) -> ImportSigners {
            match *self {}
        }
    }
}

/// The key map of native `identity::cache`: only the hold [`prepare_link_signers`] returns.
pub mod cache {
    /// Holds nothing: no signer is ever pending in the web executor.
    #[must_use]
    pub struct PendingHold(());

    impl PendingHold {
        pub fn none() -> Self {
            PendingHold(())
        }
    }
}

/// The device inbox of native `identity::inbox`: there is none in the web executor.
pub mod inbox {
    /// Nothing to wake.
    pub fn wake() {}
}

/// The custody channel of native `identity::custody`: there is none in the web executor.
pub mod custody {
    use crate::agent::session::Session;
    use crate::api::ws_handler::WsRpcError;

    /// Refuses every call: the web executor has no custody channel.
    pub fn admit_call(method: &str, _session: &Session) -> Result<(), WsRpcError> {
        Err(WsRpcError::forbidden(format!(
            "{}: the custody credential may not call {method}",
            crate::web::stubs::NotAvailable("the custody channel")
        )))
    }
}

/// The one judgement behind the `check_signed*` calls: the signature for real, the signer's log
/// unknown. Whatever the caller knows of the order or the receipt cannot change a verdict
/// without a log, so it is passed on for the record only.
/// `own`: whether a good unanchored signature from `expr.author` counts. Without a log, only
/// a link this executor signs in the write call does; any other is `cantCheck`.
fn check<T: serde::Serialize>(
    expr: &Expression<T>,
    entered_after_revoke: Option<bool>,
    received_at: Option<u64>,
    own: bool,
) -> resolver::CheckedLink {
    let signer = expr.author.strip_prefix("did:key:").unwrap_or_default();
    let verdict = verdict::judge(&verdict::LinkFacts {
        signature_holds: crate::agent::signatures::signature_holds(expr),
        signer,
        anchor: expr.proof.anchor,
        log: verdict::SignerLog::Unknown,
        entered_after_revoke,
        received_at,
        // Unread while the log is `Unknown`; real so a later `Listed` log checks expiry.
        now: crate::rt::time::SystemTime::now()
            .duration_since(crate::rt::time::UNIX_EPOCH)
            .map(|d| d.as_secs())
            .unwrap_or(0),
    });
    let verdict = match verdict {
        verdict::LinkVerdict::Valid if !own => verdict::LinkVerdict::CantCheck,
        verdict => verdict,
    };
    resolver::CheckedLink {
        verdict,
        person: None,
    }
}

/// The verdict of a signed expression (native: from the key map, with no I/O).
pub fn check_signed<T: serde::Serialize>(expr: &Expression<T>) -> resolver::CheckedLink {
    check(expr, None, None, false)
}

/// [`check_signed`] with what the caller knows of the order.
pub fn check_signed_entered<T: serde::Serialize>(
    expr: &Expression<T>,
    entered_after_revoke: Option<bool>,
    received_at: Option<u64>,
) -> resolver::CheckedLink {
    check(expr, entered_after_revoke, received_at, false)
}

/// [`check_signed`] for the bulk import.
pub fn check_signed_import<T: serde::Serialize>(
    expr: &Expression<T>,
    _signers: &resolver::ImportSigners,
    received_at: Option<u64>,
) -> resolver::CheckedLink {
    check(expr, None, received_at, false)
}

/// [`check_signed`] for a link this executor signs during the call that writes it. A good
/// unanchored signature counts only when one of this executor's agents is the author.
pub fn check_signed_own<T: serde::Serialize>(
    expr: &Expression<T>,
    entered_after_revoke: Option<bool>,
    received_at: Option<u64>,
) -> resolver::CheckedLink {
    check(
        expr,
        entered_after_revoke,
        received_at,
        is_local_agent(&expr.author),
    )
}

/// Whether `did` is one of this executor's agents: the main agent, or a managed user's (native
/// `identity::is_local_agent`). `false` before the agent service or the database opens.
pub(crate) fn is_local_agent(did: &str) -> bool {
    let main = crate::agent::AgentService::global_instance()
        .lock()
        .ok()
        .and_then(|agent| agent.as_ref().and_then(|agent| agent.did.clone()));
    main.as_deref() == Some(did)
        || crate::db_backend::db_backend()
            .get_username_by_did(did)
            .ok()
            .flatten()
            .is_some()
}

/// No log to read back: there is no key map.
pub async fn read_logs_of(_people: &[&str]) -> Result<(), String> {
    Ok(())
}

/// No log to fetch: there is no key index.
pub async fn prepare_link_signers(_links: &[LinkExpression]) -> cache::PendingHold {
    cache::PendingHold::none()
}

/// No resolver runs in the web executor: an import reads no signers.
pub(crate) fn current_resolver() -> Option<std::sync::Arc<resolver::Resolver>> {
    None
}

/// No key log is read, so no signer needs preparing.
pub(crate) fn signers_to_prepare(_links: &[LinkExpression]) -> Vec<(String, Option<u64>)> {
    Vec::new()
}

/// No agent is bound to an identity, so a link carries no anchor.
pub fn anchor_for(_agent_did: &str) -> Option<u64> {
    None
}

/// No unlink can be pending.
pub fn resume_pending_unlinks() {}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::signatures::TestSigner;
    use crate::types::Link;
    use verdict::{InvalidReason, LinkVerdict};
    use wasm_bindgen_test::wasm_bindgen_test;

    fn link() -> Link {
        Link {
            source: "a".into(),
            predicate: Some("p".into()),
            target: "t".into(),
        }
    }

    #[wasm_bindgen_test]
    fn a_good_signature_from_another_signer_cant_be_checked_and_a_bad_one_is_invalid() {
        // No log in the tab: a link that is not this executor's own never counts.
        let signed = TestSigner::generate().sign(link());
        assert_eq!(check_signed(&signed).verdict, LinkVerdict::CantCheck);
        assert_eq!(
            check_signed_entered(&signed, None, None).verdict,
            LinkVerdict::CantCheck
        );
        assert_eq!(
            check_signed_import(&signed, Some(1)).verdict,
            LinkVerdict::CantCheck
        );
        // Not one of this executor's agents, so the own path does not count it either.
        assert_eq!(
            check_signed_own(&signed, None, None).verdict,
            LinkVerdict::CantCheck
        );

        let mut forged = TestSigner::generate().sign(link());
        forged.author = TestSigner::generate().did;
        assert_eq!(
            check_signed(&forged).verdict,
            LinkVerdict::Invalid(InvalidReason::BadSignature)
        );

        let mut unsigned = TestSigner::generate().sign(link());
        unsigned.proof.signature = String::new();
        assert_eq!(
            check_signed_own(&unsigned, None, None).verdict,
            LinkVerdict::Invalid(InvalidReason::BadSignature)
        );
    }
}
