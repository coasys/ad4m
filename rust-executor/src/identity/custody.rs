//! The custody channel: the path by which the desktop app's custody service reads a master key
//! sent to this computer. The custody service keeps the person's master key
//! (`ad4m-identity-client`); the executor never holds one, and its main agent's key is its
//! `main` wallet key, a device key. The log lists the custody service's own X25519 key as this
//! device key's `enc` (the custody service passes it with `identity.claimOffer` or
//! `identity.prepareDevice`), so a master key sent here is sealed to a key the executor does not
//! hold: it waits in the main agent's device inbox, and the custody service reads it still
//! sealed on this channel (`identity.inboxSealed`). It is no listener of its own: it is the
//! custody credential on a loopback listener of an executor started with `--custody-channel`.
//! The credential arrives as the first line of stdin
//! ([`read_custody_credential`](crate::config::read_custody_credential)), never in the
//! environment or on the command line, which the admin credential could read back as host files.
//!
//! The credential opens a session of its own principal ([`Principal::Custody`]), not the
//! operator's: on a listener the network reaches `Session::open` answers it as any wrong token,
//! and dispatch lets it call only [`CUSTODY_METHODS`] ([`admit_call`]), whatever the methods'
//! own guards say. The admin credential never opens the channel: an app's window may hold that one, and must not
//! take a master key. [`admit`] is the channel's own guard, for `identity.custodyStatus`,
//! `identity.inboxSealed`, `identity.signHolderFact` (only the service that keeps the master
//! key says whether this device holds it), a claim that keeps the master key
//! (`identity.claimOffer` with `canKeepMaster` and `enc`, `identity.prepareDevice` with
//! `enc`), the custody service's key in an incept (`identity.cosignIncept`) and, on a
//! `--custody-channel` executor, `identity.inboxAck`.
//!
//! [`Principal::Custody`]: crate::agent::session::Principal::Custody

use ad4m_identity_core::Multikey;

use crate::agent::session::Session;
use crate::agent::AgentContext;
use crate::api::ws_handler::WsRpcError;

use super::types::DeviceKeys;

/// What the channel answers a caller it does not admit.
pub const NO_CUSTODY_CHANNEL: &str = "no-custody-channel";

/// The host may keep only its owner's (main agent's) master key, never a tenant's.
pub const MANAGED_USER_CUSTODY_ERROR: &str =
    "no-custody-channel: a managed user's master key is never held in custody on a host";

/// Defense in depth for identity services too: a custody request never targets a tenant,
/// even when the host owner uses custody alongside multi-user mode.
pub fn require_main_agent(agent: &AgentContext) -> Result<(), WsRpcError> {
    if !agent.is_main_agent() {
        return Err(WsRpcError::forbidden(MANAGED_USER_CUSTODY_ERROR));
    }
    Ok(())
}

/// What a method outside [`CUSTODY_METHODS`] answers the custody credential.
pub const NOT_A_CUSTODY_CALL: &str = "not-a-custody-call";

/// Every method the custody credential may call: what the custody service needs to link this
/// computer to the person's identity, keep the master key and use it. Nothing that changes the
/// executor, its agent's keys or its users.
pub const CUSTODY_METHODS: &[&str] = &[
    "identity.status",
    "identity.log",
    // A restore from the 12 words finds the identity that lists their `m0`: a read.
    "identity.keyOwner",
    "identity.cosignIncept",
    "identity.publish",
    "identity.openOffer",
    "identity.offers",
    "identity.claimOffer",
    "identity.joinStatus",
    "identity.acceptJoin",
    "identity.cancelJoin",
    "identity.prepareDevice",
    "identity.endPrepared",
    "identity.inbox",
    "identity.inboxAck",
    "identity.inboxPut",
    "identity.inboxSealed",
    "identity.custodyStatus",
    "identity.record",
    "identity.recordPut",
    // The custody service decrypts the record it reads and writes with this device's entry.
    "identity.unwrapRecordKey",
    // And signs this device's holder fact for that entry.
    "identity.signHolderFact",
    "identity.requests",
    "identity.postRequest",
    "identity.deleteRequest",
    // The first run's email check reads the universe's identity services from it: a read.
    "runtime.info",
];

/// Dispatch's one check for a custody session (in place of the method's guard): the method is
/// one of [`CUSTODY_METHODS`], and the session is on a loopback listener.
pub fn admit_call(method: &str, session: &Session) -> Result<(), WsRpcError> {
    require_main_agent(&session.acts_as())?;
    if !session.is_custody() {
        return Err(WsRpcError::forbidden(format!(
            "{NO_CUSTODY_CHANNEL}: the custody credential works only on a loopback listener"
        )));
    }
    if !CUSTODY_METHODS.contains(&method) {
        return Err(WsRpcError::forbidden(format!(
            "{NOT_A_CUSTODY_CALL}: the custody credential may not call {method}"
        )));
    }
    Ok(())
}

/// Admits only the custody credential on a loopback listener, on an executor started with
/// `--custody-channel`. The admin credential, a tokenless operator and an operator from a key
/// login are refused: only the credential the supervisor handed to the custody service alone
/// opens the channel.
pub fn admit(session: &Session, channel_on: bool) -> Result<(), WsRpcError> {
    require_main_agent(&session.acts_as())?;
    if !channel_on {
        return Err(WsRpcError::forbidden(format!(
            "{NO_CUSTODY_CHANNEL}: this executor was not started with --custody-channel"
        )));
    }
    if !session.is_custody() {
        return Err(WsRpcError::forbidden(format!(
            "{NO_CUSTODY_CHANNEL}: only the custody credential on a loopback listener reaches \
             the custody channel"
        )));
    }
    Ok(())
}

/// The main agent's device keys: the `did:key` it signs with, and the X25519 key a sender seals
/// to (both derive from the one wallet key).
pub fn main_device_keys() -> Result<DeviceKeys, WsRpcError> {
    let (sign, key): (String, Multikey) = super::device::device_key(&AgentContext::main_agent())
        .map_err(|e| WsRpcError::conflict(format!("the main agent has no device key: {e}")))?;
    let enc = super::device::enc_key_of(&key).map_err(WsRpcError::internal)?;
    Ok(DeviceKeys { sign, enc })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::session::Principal;

    fn code(result: Result<(), WsRpcError>) -> Result<(), (u16, bool)> {
        result.map_err(|e| (e.code, e.message.starts_with(NO_CUSTODY_CHANNEL)))
    }

    /// Only the custody credential on a loopback listener, and only with the flag: the admin
    /// credential, which an app's window may hold, is refused.
    #[test]
    fn the_custody_channel_admits_only_the_custody_credential_on_loopback() {
        let custody = Session::for_test(Principal::Operator).as_custody();
        assert_eq!(code(admit(&custody, true)), Ok(()));
        assert_eq!(code(admit(&custody, false)), Err((403, true)), "no flag");

        let custody_on_network = Session::for_test(Principal::Operator)
            .as_custody()
            .on_network();
        assert_eq!(code(admit(&custody_on_network, true)), Err((403, true)));

        let admin = Session::for_test(Principal::Operator);
        assert_eq!(code(admit(&admin, true)), Err((403, true)), "admin");

        let on_network = Session::for_test(Principal::Operator).on_network();
        assert_eq!(code(admit(&on_network, true)), Err((403, true)));

        let key_login = Session::for_test(Principal::Operator).with_key_login();
        assert_eq!(code(admit(&key_login, true)), Err((403, true)));

        let tokenless = Session::for_test(Principal::Operator).without_credential();
        assert_eq!(code(admit(&tokenless, true)), Err((403, true)));

        let app = Session::for_test(Principal::Agent(AgentContext::main_agent()))
            .with_caps(vec![crate::agent::capabilities::ALL_CAPABILITY.clone()]);
        assert_eq!(code(admit(&app, true)), Err((403, true)));
    }

    /// A custody session reaches the listed calls only, and none off loopback.
    #[test]
    fn a_custody_session_reaches_only_the_custody_methods() {
        let custody = Session::for_test(Principal::Operator).as_custody();
        for method in CUSTODY_METHODS {
            assert!(admit_call(method, &custody).is_ok(), "{method}");
        }
        let refused = admit_call("runtime.setConfig", &custody).unwrap_err();
        assert_eq!(refused.code, 403);
        assert!(refused.message.starts_with(NOT_A_CUSTODY_CALL));
        // A restore from the 12 words finds the identity whose `m0` they derive through the
        // key index before it claims as a keeper (`ad4m-identity-client` `flows/restore.rs`).
        assert!(admit_call("identity.keyOwner", &custody).is_ok());
        // The first run's email check reads `universe.identityServices` (`ad4m-custody` `email_page.rs`).
        assert!(admit_call("runtime.info", &custody).is_ok());

        let remote = custody.on_network();
        let refused = admit_call("identity.inboxSealed", &remote).unwrap_err();
        assert_eq!(refused.code, 403);
        assert!(refused.message.starts_with(NO_CUSTODY_CHANNEL));
    }

    #[test]
    fn no_custody_method_admits_a_managed_user() {
        let tenant = Session::for_test(Principal::Agent(AgentContext::managed(
            "did:key:tenant".to_string(),
        )));
        assert_eq!(
            admit(&tenant, true).unwrap_err().message,
            MANAGED_USER_CUSTODY_ERROR
        );
        for method in CUSTODY_METHODS {
            assert_eq!(
                admit_call(method, &tenant).unwrap_err().message,
                MANAGED_USER_CUSTODY_ERROR
            );
        }
        assert!(require_main_agent(&AgentContext::main_agent()).is_ok());
    }

    /// Every name in the allowlist is a dispatched method, so a renamed method cannot leave a
    /// dead entry behind (and the custody service a call that silently stopped working).
    #[test]
    fn every_custody_method_is_registered() {
        let map = crate::api::ws_handler::build_handler_map();
        let registered: Vec<&str> = map.guards().into_iter().map(|(name, _)| name).collect();
        for method in CUSTODY_METHODS {
            assert!(registered.contains(method), "{method} is not registered");
        }
    }
}
