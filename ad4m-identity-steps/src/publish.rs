//! Publishing an identity this device made and could not see published: one at a time, and never
//! again once the store has said it never will.
//!
//! A make keeps its incept in the vault before it publishes, so a publish the store did not answer
//! is finished later, by a step the person starts; a read of the identity's state publishes nothing.
//! Two things must hold wherever a publish runs, and so they live here, once:
//!
//! - **One publish of an incept at a time.** Two steps can both find the incept pending; two
//!   publishes of it would make the store answer the second with a conflict. The caller that finds
//!   one running waits for it ([`PublishGate::finish`]), then finds nothing pending. Calls on the
//!   same [`PublishGate`] exclude each other; the gate belongs to the vault that holds the incept,
//!   so two vaults never wait on one another.
//! - **A refusal for good is not retried.** A publish a store refuses because the log can never be
//!   accepted (the key is in another log, the store holds a different one, the events are
//!   malformed) fails the same way each time. The gate remembers the refusal
//!   for the incept ([`Refused`]) and answers it without asking the executor, until the incept is
//!   discarded ([`PublishGate::forget`]). A refusal trying again may fix (the store did not
//!   answer, a rate limit) is never remembered.
//!
//! The memory is the gate's, so it lasts as long as the vault does in the process: a new process
//! tries once more, and remembers what it is told.

use std::collections::HashMap;
use std::sync::Mutex;

use ad4m_identity_client::flows::create::{resume, Created};
use ad4m_identity_client::{ClientError, ExecutorRpc, RpcError, Vault, ViaExecutor};
use ad4m_identity_core::{did_of, Event, Op};
use futures_util::lock::Mutex as AsyncMutex;

/// Why a store will never take a kept incept, in a sentence a person reads.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Refused {
    /// What the store said, and what it means for this identity.
    pub message: String,
    /// Whether this device's own key is the reason (it is already in a key log), in which case new
    /// words made with the same key would be refused the same way.
    pub key_taken: bool,
}

/// What a finish failed with.
#[derive(Debug)]
pub enum PublishError {
    /// The store refuses this incept for good. Trying again is pointless; discarding it is the
    /// way on.
    Refused(Refused),
    /// Anything else: trying again may work.
    Failed(ClientError),
}

impl PublishError {
    /// The refusal for good, when this is one.
    pub fn refused(&self) -> Option<&Refused> {
        match self {
            PublishError::Refused(refused) => Some(refused),
            PublishError::Failed(_) => None,
        }
    }
}

impl std::fmt::Display for PublishError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            PublishError::Refused(refused) => f.write_str(&refused.message),
            PublishError::Failed(e) => write!(f, "{e}"),
        }
    }
}

/// Whether the store refused a publish for want of a vouching token, or for one it did not take
/// (`400 invalid: vouch-required`, `403 forbidden: "vouch"`). A fresh email check for the same
/// pending DID gets a token the store takes: the vouching service answers the same note for the
/// same address and DID, also after it redeemed the first token.
pub fn needs_vouch(e: &ClientError) -> bool {
    matches!(e, ClientError::Rpc(e)
        if (e.code == 400 && e.message.starts_with("invalid: vouch-required"))
            || (e.code == 403 && e.message.starts_with("forbidden: \"vouch\"")))
}

/// How a refused publish of a kept incept stands: `None` when trying again may work (the store or
/// the executor did not answer, a rate limit, a head signed by a key this build does not trust, a
/// vouching token missing or not taken: [`needs_vouch`], a proof of work below bits the store
/// raised meanwhile); else why it never will, and whether
/// this device's key is the reason.
pub fn refused_for_good(e: &ClientError, did: &str) -> Option<Refused> {
    if needs_vouch(e) {
        return None;
    }
    match e {
        ClientError::Rpc(e) if e.code == 409 && e.message.starts_with("key-taken") => {
            Some(Refused {
                message: format!(
                    "The identity store refused {did}: this device's key is already in a key log, \
                     so publishing it again cannot work."
                ),
                key_taken: true,
            })
        }
        ClientError::Rpc(e) if e.code == 409 && e.message.starts_with("conflict") => {
            Some(Refused {
                message: format!(
                    "The identity store holds a different log for {did}, so publishing this one \
                     cannot work."
                ),
                key_taken: false,
            })
        }
        // A proof below the store's bits: the store raised them after the publish read them, and
        // the next publish reads them again.
        ClientError::Rpc(e) if e.code == 403 && e.message.starts_with("forbidden: \"pow\"") => None,
        // A store that admits a new log by proof of work only, at more bits than a device
        // solves: the append went without a proof, and the store's own words are no help.
        ClientError::Rpc(e) if e.code == 400 && e.message.starts_with("invalid: pow-required") => {
            Some(Refused {
                message: format!(
                    "The identity store admits a new identity only after a proof of work that costs \
                     more than this device does, so {did} cannot be published to it."
                ),
                key_taken: false,
            })
        }
        ClientError::Rpc(e) if e.code == 400 || e.code == 403 => Some(Refused {
            message: format!(
                "The identity store refused {did}. {}",
                crate::rpc::refusal_sentence(e)
            ),
            key_taken: false,
        }),
        ClientError::Fold(why) => Some(Refused {
            message: format!("The identity kept here for {did} does not check out ({why})."),
            key_taken: false,
        }),
        ClientError::Protocol(why) => Some(Refused {
            message: format!("{did} cannot be published: {why}"),
            key_taken: false,
        }),
        _ => None,
    }
}

/// The kept incept that lists `device_key`: an identity this device made and has not published.
/// The vault can be shared by other accounts on the device, and another's incept is theirs to
/// finish.
pub fn own_pending(vault: &dyn Vault, device_key: &str) -> Result<Option<Event>, ClientError> {
    Ok(vault.pending_incepts()?.into_iter().find(|incept| {
        matches!(&incept.op, Op::Incept { add, .. } if add.iter().any(|d| d.sign == device_key))
    }))
}

/// While it lives, no publish through its [`PublishGate`] runs but its own
/// ([`PublishGate::hold`], [`Held::finish`]).
pub struct Held<'a> {
    gate: &'a PublishGate,
    _one: futures_util::lock::MutexGuard<'a, ()>,
}

impl Held<'_> {
    /// [`PublishGate::finish`] for the holder, which keeps the gate for what follows the publish.
    pub async fn finish<R: ExecutorRpc>(
        &self,
        executor: &ViaExecutor<R>,
        vault: &dyn Vault,
        vouch_token: Option<&str>,
    ) -> Result<Option<Created>, PublishError> {
        self.gate.finish_locked(executor, vault, vouch_token).await
    }
}

/// One vault's publishes of its kept incepts: one at a time, with what the store refused for good
/// remembered. See the module's docs.
#[derive(Default)]
pub struct PublishGate {
    /// Held across a publish. Waits without a runtime: it runs under any executor.
    one_at_a_time: AsyncMutex<()>,
    /// The refusal for good the store gave each incept (by its identifier).
    refused: Mutex<HashMap<String, Refused>>,
    /// The last [`needs_vouch`] answer the store gave each incept: a publish with no token is
    /// answered with it, until a token is offered.
    vouching: Mutex<HashMap<String, RpcError>>,
}

impl PublishGate {
    pub fn new() -> Self {
        Self::default()
    }

    /// Publishes the kept incept of this executor's device key. `None` when there is none, or when
    /// one published while this call waited for it. Asks the executor nothing when nothing is kept.
    ///
    /// An incept this device can never publish, because its key already speaks for another
    /// identity, is forgotten. An incept the store has refused for good answers [`Refused`] at
    /// once, with no publish, until [`forget`](Self::forget).
    ///
    /// `vouch_token` goes with the incept ([`resume`]); a store that answers [`needs_vouch`] is
    /// not remembered as refusing, but a call with no token is then answered with that answer,
    /// with no publish, until a call offers a token (which always publishes).
    pub async fn finish<R: ExecutorRpc>(
        &self,
        executor: &ViaExecutor<R>,
        vault: &dyn Vault,
        vouch_token: Option<&str>,
    ) -> Result<Option<Created>, PublishError> {
        self.hold().await.finish(executor, vault, vouch_token).await
    }

    /// Waits for a publish that is running, then keeps the next one out until the guard is
    /// dropped: for a step that checks what this device is in and then publishes something no kept
    /// incept may be published beside. Never held while a person is waited for.
    pub async fn hold(&self) -> Held<'_> {
        Held {
            gate: self,
            _one: self.one_at_a_time.lock().await,
        }
    }

    /// Forgets what the store said about `scid`: the incept is discarded, or is to be tried afresh.
    pub fn forget(&self, scid: &str) {
        self.refused
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .remove(scid);
        self.vouching
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .remove(scid);
    }

    /// What the store last answered `scid` with when it wanted a vouching token ([`needs_vouch`]).
    fn vouch_asked(&self, scid: &str) -> Option<RpcError> {
        self.vouching
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .get(scid)
            .cloned()
    }

    /// Remembers (`Some`) or clears (`None`) the store's want of a token for `scid`.
    fn set_vouch_asked(&self, scid: &str, asked: Option<RpcError>) {
        let mut vouching = self
            .vouching
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        match asked {
            Some(asked) => vouching.insert(scid.to_string(), asked),
            None => vouching.remove(scid),
        };
    }

    /// The refusal for good remembered for `scid`.
    pub fn refusal_of(&self, scid: &str) -> Option<Refused> {
        self.refused
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .get(scid)
            .cloned()
    }

    fn remember(&self, scid: &str, refused: &Refused) {
        self.refused
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .insert(scid.to_string(), refused.clone());
    }

    async fn finish_locked<R: ExecutorRpc>(
        &self,
        executor: &ViaExecutor<R>,
        vault: &dyn Vault,
        vouch_token: Option<&str>,
    ) -> Result<Option<Created>, PublishError> {
        let kept = vault
            .pending_incepts()
            .map_err(|e| PublishError::Failed(e.into()))?;
        if kept.is_empty() {
            return Ok(None);
        }
        // Remembered for an incept this executor's key lists only: another's is not this call's.
        let status = executor
            .status()
            .await
            .map_err(|e| PublishError::Failed(e.into()))?;
        let own = own_pending(vault, &status.device_key).map_err(PublishError::Failed)?;
        // Unless the key now speaks for another identity: then the incept can never be published,
        // and `resume` below says so before it would publish anything.
        if let Some(incept) = &own {
            let elsewhere = (status.did.as_ref()).is_some_and(|held| *held != did_of(&incept.scid));
            if let Some(refused) = self.refusal_of(&incept.scid).filter(|_| !elsewhere) {
                return Err(PublishError::Refused(refused));
            }
            // A store that wants a token is not asked again with none.
            if vouch_token.is_none() && !elsewhere {
                if let Some(asked) = self.vouch_asked(&incept.scid) {
                    return Err(PublishError::Failed(ClientError::Rpc(asked)));
                }
            }
        }
        log::info!("publishing an identity whose publish was not confirmed");
        match resume(executor, vault, vouch_token).await {
            Err(ClientError::HasIdentity(held)) => {
                if let Some(incept) = own {
                    log::warn!(
                        "this device speaks for {held}; forgetting the incept of {} it can never \
                         publish",
                        did_of(&incept.scid)
                    );
                    vault
                        .incept_published(&incept.scid)
                        .map_err(|e| PublishError::Failed(e.into()))?;
                    self.forget(&incept.scid);
                }
                Ok(None)
            }
            Err(e) => {
                if let Some(incept) = &own {
                    self.set_vouch_asked(
                        &incept.scid,
                        match &e {
                            ClientError::Rpc(asked) if needs_vouch(&e) => Some(asked.clone()),
                            _ => None,
                        },
                    );
                    if let Some(refused) = refused_for_good(&e, &did_of(&incept.scid)) {
                        self.remember(&incept.scid, &refused);
                        return Err(PublishError::Refused(refused));
                    }
                }
                Err(PublishError::Failed(e))
            }
            Ok(created) => {
                if let Some(incept) = &own {
                    self.set_vouch_asked(&incept.scid, None);
                }
                Ok(created)
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use ad4m_identity_client::RpcError;

    #[test]
    fn a_vouch_refusal_is_not_for_good() {
        let did = "did:scid:coasys:1:x";
        for (code, message) in [
            (400, "invalid: vouch-required"),
            (403, "forbidden: \"vouch\""),
        ] {
            let e = ClientError::Rpc(RpcError {
                code,
                message: message.into(),
            });
            assert!(needs_vouch(&e), "{message}");
            assert!(refused_for_good(&e, did).is_none(), "{message}");
        }
        let other = ClientError::Rpc(RpcError {
            code: 403,
            message: "forbidden: \"claim\"".into(),
        });
        assert!(!needs_vouch(&other));
        assert!(refused_for_good(&other, did).is_some());
    }

    #[test]
    fn a_weak_proof_of_work_is_not_for_good() {
        let e = ClientError::Rpc(RpcError {
            code: 403,
            message: "forbidden: \"pow\"".into(),
        });
        assert!(!needs_vouch(&e));
        assert!(refused_for_good(&e, "did:scid:coasys:1:x").is_none());
    }

    #[test]
    fn a_400_refusal_is_for_good_and_does_not_say_try_again() {
        let e = ClientError::Rpc(RpcError {
            code: 400,
            message: "invalid: malformed".into(),
        });
        let refused = refused_for_good(&e, "did:scid:coasys:1:x").expect("a 400 is for good");
        assert!(
            !refused.message.to_lowercase().contains("try again")
                && !refused.message.contains("Discard"),
            "{}",
            refused.message
        );
    }

    #[test]
    fn a_proof_only_store_that_asks_too_much_is_refused_in_plain_words() {
        let e = ClientError::Rpc(RpcError {
            code: 400,
            message: "invalid: pow-required".into(),
        });
        assert!(!needs_vouch(&e));
        let refused = refused_for_good(&e, "did:scid:coasys:1:x").expect("for good");
        assert!(
            refused.message.contains("proof of work"),
            "{}",
            refused.message
        );
        assert!(
            !refused.message.contains("pow-required"),
            "{}",
            refused.message
        );
    }
}
