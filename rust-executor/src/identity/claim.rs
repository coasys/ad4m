//! `ClaimService`: the executor's side of a link. It answers an offer with one of
//! its wallet keys and that key's `enc` key (on a desktop app's computer, the custody service's
//! own X25519 key instead, with `canKeepMaster`), co-signs the claim, and follows the offer
//! until the holder's `add` lists the key.
//!
//! `claim` claims with the wallet key of the agent it is for. For the main agent it first runs
//! the first-link rule (`operator::first_link_check`): every path that claims calls it, the
//! `identity.claimOffer` handler and the pre-join ticket path of `identity.prepareDevice`
//! (`inbox`), so the rule never depends on an RPC guard. A managed agent has no operator
//! record, so its claim runs no such rule and needs no accept.
//!
//! On a desktop app's executor at its first run (`--custody-channel`, no operator record, the
//! main agent of no identity) a claim goes ahead and records nothing; it is held (`JoinAccept::Awaiting`, `needsAccept` in the answer
//! and the `link-ticket` event) until the person at this computer accepts it
//! (`identity.acceptJoin`, local only). While held, `join_status` binds nothing and answers
//! `awaiting-accept`, even once the offer is spent: whoever sees the device string and delivers
//! a ticket first does not take the desktop. Accepting one ends the pre-join read and cancels
//! the other held claims it made; one claim is accepted at a time (`another-accepted`).
//! Once accepted, the identity the main agent joins
//! (`join_status` binds it once the holder's add lists the key) becomes the operator
//! (`OperatorSetBy::FirstRun`). Until then the desktop may claim again, for any identity.
//! A claim that sets no operator record needs no accept. Any claim not yet bound may be
//! cancelled (`identity.cancelJoin`): it never binds, even if the holder confirms it later.
//! The decision holds on every path that binds: a repeated claim of the offer keeps it (a
//! cancelled claim is refused `cancelled`, the offer named for another identity
//! `offer-conflict`), and `identity.publish` of the holder's add binds the main agent only as
//! `join_status` would (`IdentityService::bind_agent_if_listed`).
//!
//! `claim_for_tenant` is the claim of a hosted tenant's device key (`crate::hosting`): the same,
//! for the tenant's managed agent, and the host checks the stored offer's kind and expiry in
//! the answer.

use ad4m_identity_core::build::Signer;
use ad4m_identity_core::did_of;
use ad4m_identity_core::link::{self, OfferString};

use super::device::{device_key, enc_key_of, WalletSigner};
use super::operator::{first_link_check, FirstLink};
use super::service::{
    backend_error, cache_error, db, error, first_link_error, now, store_base, Binding,
    IdentityService,
};
use super::types::{convert, ClaimOfferResult, JoinAccepted, JoinCancelled, JoinStatus};
use crate::agent::AgentContext;
use crate::api::ws_handler::WsRpcError;
use crate::db::{JoinAccept, JoinAdded, JoinCancel, JoinRow};

/// The claims of one executor.
pub struct ClaimService<'a> {
    identity: &'a IdentityService,
}

impl IdentityService {
    pub fn claims(&self) -> ClaimService<'_> {
        ClaimService { identity: self }
    }
}

#[cfg(test)]
impl ClaimService<'_> {
    /// [`ClaimService::claim`] for the main agent.
    pub(super) async fn claim_for_main(
        &self,
        offer: &OfferString,
        custody_enc: Option<&str>,
        hint: Option<String>,
    ) -> Result<ClaimOfferResult, WsRpcError> {
        let main = AgentContext::main_agent();
        self.claim(&main, offer, custody_enc, hint).await
    }
}

impl ClaimService<'_> {
    /// Whether `agent`'s key is valid in the log of the identity it speaks for, at the
    /// log's trusted seq (the accepted, store-signed head; after a refresh from the store).
    async fn is_linked(&self, agent: &AgentContext) -> Result<bool, WsRpcError> {
        let (agent_did, key) = device_key(agent).map_err(WsRpcError::internal)?;
        let Some(scid) = db(|db| db.agent_identity(&agent_did))? else {
            return Ok(false);
        };
        self.identity.refreshed_or_cached(&scid).await?;
        let trusted = self.identity.cache.trusted(&scid).await;
        Ok(trusted.map_err(cache_error)?.is_some_and(|(chain, seq)| {
            let state = chain.state();
            super::resolver::device_key_id(state, &key)
                .is_some_and(|id| state.key_valid_at(&id, seq))
        }))
    }

    /// Claims `offer` with the wallet key of `agent`, on every path that claims
    /// (`identity.claimOffer`, a pre-join ticket). For the main agent, refuses `no-operator`
    /// with no operator record and `first-link` while the main key is in no log and the offer is not of the
    /// recorded operator; for any agent, `already-linked` while its key speaks for an
    /// identity (a revoked key needs a new main key: `identity.rekey`). With no record on a
    /// `--custody-channel` executor whose main agent speaks for no identity (a desktop app's
    /// first run) the claim goes ahead, records nothing and is held for accept
    /// (`needs_accept`): the operator is recorded only when the main agent joins (`join_status`)
    /// after `identity.acceptJoin`. `custody_enc` is the custody service's own X25519 key: with
    /// it the claim the main key co-signs says `canKeepMaster` and carries that key, so a master
    /// key is sealed to the custody service; without it the claim says neither and carries the
    /// wallet's X25519 key.
    pub async fn claim(
        &self,
        agent: &AgentContext,
        offer: &OfferString,
        custody_enc: Option<&str>,
        hint: Option<String>,
    ) -> Result<ClaimOfferResult, WsRpcError> {
        self.claim_scanned(agent, offer, custody_enc, hint, None)
            .await
    }

    /// [`ClaimService::claim`] for a ticket of the device-string path: `scanned` is the device
    /// string's `r` and the `reveal` of its code chain for this offer. The claim carries the
    /// `reveal` and the match code covers both, so a ticket sender cannot search for an offer
    /// whose code equals the one the person's other device shows (1635-N1). `None` on the
    /// offer-string path, where the code covers the string's `s` instead.
    pub async fn claim_scanned(
        &self,
        agent: &AgentContext,
        offer: &OfferString,
        custody_enc: Option<&str>,
        hint: Option<String>,
        scanned: Option<link::Scanned<'_>>,
    ) -> Result<ClaimOfferResult, WsRpcError> {
        if custody_enc.is_some() {
            super::custody::require_main_agent(agent)?;
        }
        let (agent_did, key) = device_key(agent).map_err(WsRpcError::internal)?;
        if let Some(enc) = custody_enc {
            check_custody_enc(enc, &key)?;
        }
        self.identity.refuse_without_store_keys()?;
        let offer_did = did_of(&offer.scid);
        if self.is_linked(agent).await? {
            return Err(error(
                409,
                "already-linked: this agent's key speaks for an identity already",
            ));
        }
        let first_run = agent.is_main_agent() && {
            let record = db(|db| db.operator_record())?;
            let desktop_first_run = record.is_none()
                && crate::config::custody_channel_on()
                && db(|db| db.agent_identity(&agent_did))?.is_none();
            first_link_check(record.as_ref(), &offer_did, desktop_first_run)
                .map_err(first_link_error)?
                == FirstLink::FirstRun
        };
        if let Some(ours) = &self.identity.store_url {
            if store_base(ours) != store_base(&offer.store) {
                return Err(WsRpcError::bad_request(format!(
                    "offer-store: the offer names the store {}, this executor uses {ours}",
                    offer.store
                )));
            }
        }
        let secret = link::decode_secret(&offer.s)
            .ok_or_else(|| WsRpcError::bad_request("invalid: the offer's secret is malformed"))?;
        let enc = match custody_enc {
            Some(enc) => enc.to_string(),
            None => enc_key_of(&key).map_err(WsRpcError::internal)?,
        };
        let signer = WalletSigner::new(agent).map_err(WsRpcError::internal)?;
        let mut claim = link::make_claim(
            &offer.scid,
            &offer.offer_id,
            *secret,
            &signer,
            enc,
            custody_enc.is_some(),
            hint,
        )
        .map_err(|e| WsRpcError::bad_request(format!("invalid: {e}")))?;
        signer.check().map_err(WsRpcError::internal)?;
        claim.reveal = scanned.map(|scanned| scanned.reveal.to_string());
        let claim: ad4m_ldk::identity::Claim =
            convert(&claim).map_err(|e| WsRpcError::internal(e.to_string()))?;
        // The row goes in before the store call: when the store commits the claim and its
        // answer is lost, a retry gets `gone` once the add spent the offer, and only this row
        // lets `joinStatus` follow the offer and record the binding. A repeated claim of the
        // offer keeps the row the first one wrote: the decision taken here (accepted,
        // cancelled) stays, a cancelled claim is not sent again, and the row names one
        // identity and one agent only.
        let added = db(|db| {
            db.add_join(&JoinRow {
                offer_id: offer.offer_id.clone(),
                scid: offer.scid.clone(),
                claimed_at: now(),
                agent: agent.managed_did().map(String::from),
                accept: if first_run {
                    JoinAccept::Awaiting
                } else {
                    JoinAccept::NotNeeded
                },
            })
        })?;
        let needs_accept = match added {
            JoinAdded::Added => first_run,
            JoinAdded::Kept(join) => Self::held(&join)?,
            JoinAdded::Cancelled => return Err(error(
                409,
                "cancelled: this executor's claim of the offer is cancelled; it is not made again",
            )),
            JoinAdded::OtherAgent => {
                return Err(error(
                    409,
                    "offer-conflict: another agent of this executor claimed the offer",
                ))
            }
            JoinAdded::OtherIdentity(scid) => {
                return Err(error(
                    409,
                    format!(
                        "offer-conflict: this executor claimed the offer for {}, not {offer_did}",
                        did_of(&scid)
                    ),
                ))
            }
        };
        let receipt = self
            .identity
            .backend
            .claim_offer(&offer_did, &offer.offer_id, &claim)
            .await
            .map_err(backend_error)?;
        if needs_accept {
            log::info!("identity: this desktop executor claimed an offer of {offer_did}; it becomes the operator when the person here accepts (identity.acceptJoin), the holder confirms and the main agent joins");
        }
        Ok(ClaimOfferResult {
            did: offer_did,
            // On the offer-string path (`identity.claimOffer`, a bot's too) `scanned` is `None`
            // and the code covers the string's `s`, which the store never sees: the claim
            // carries the claim secret.
            match_code: link::match_code(
                &offer.scid,
                &offer.offer_id,
                signer.key().as_str(),
                scanned.map_or(
                    link::MatchPath::Offer { s: &offer.s },
                    link::MatchPath::Scanned,
                ),
            ),
            offer_id: offer.offer_id.clone(),
            kind: convert(&receipt.kind).map_err(|e| WsRpcError::internal(e.to_string()))?,
            expires: receipt.expires,
            needs_accept,
        })
    }

    /// Claims `offer` with the device key of the hosted tenant `device_did` (`host.join`, AR-05
    /// 4.5.3): [`ClaimService::claim`] for the tenant's managed agent, which needs no accept. The
    /// tenant's activation is the host's own poll of the key log. The answer carries the stored
    /// offer's `kind` and `expires`, which the host checks.
    pub async fn claim_for_tenant(
        &self,
        device_did: &str,
        offer: &OfferString,
    ) -> Result<ClaimOfferResult, WsRpcError> {
        let agent = AgentContext::managed(device_did.to_string());
        self.claim(&agent, offer, None, None).await
    }

    /// `identity.joinStatus`: the state of a claim of `agent`; on `spent`, takes the log and
    /// records that the agent speaks for the identity, and on a desktop's first link that the
    /// identity is the
    /// operator. A cancelled claim answers `cancelled` and never binds. A held first-run claim
    /// (not yet accepted) answers `awaiting-accept` while the offer is claimed or spent, and
    /// binds nothing.
    pub async fn join_status(
        &self,
        agent: &AgentContext,
        offer_id: &str,
    ) -> Result<JoinStatus, WsRpcError> {
        let join = self.join_of(agent, offer_id)?;
        let did = did_of(&join.scid);
        if join.accept == JoinAccept::Cancelled {
            return Ok(JoinStatus {
                state: "cancelled".into(),
                did: Some(did),
                key_id: None,
                seq: None,
            });
        }
        let held = Self::held(&join)?;
        let (_, key) = device_key(agent).map_err(WsRpcError::internal)?;
        let progress = self
            .identity
            .backend
            .offer_state(&did, offer_id, &key, 0)
            .await
            .map_err(backend_error)?;
        let mut status = JoinStatus {
            state: progress.state.clone(),
            did: Some(did.clone()),
            key_id: None,
            seq: progress.seq,
        };
        if held && matches!(progress.state.as_str(), "claimed" | "spent") {
            status.state = "awaiting-accept".into();
            return Ok(status);
        }
        if progress.state == "spent" {
            self.identity
                .cache
                .refresh(self.identity.backend.as_ref(), &join.scid)
                .await
                .map_err(cache_error)?;
            // The binding, and on a desktop's first link the operator record, in one write
            // that reads the claim's accept: a claim cancelled meanwhile binds nothing. A
            // first-run claim gets here only once accepted, and a claim alone records nothing,
            // so after a claim that never completes (the wrong code scanned, the holder said No,
            // the person here cancelled) the first-link rule still lets the desktop claim. Once
            // the holder confirmed, the store refuses a later claim with that key (`key-taken`).
            let binding = if join.accept == JoinAccept::Accepted {
                Binding::FirstRun(offer_id)
            } else {
                Binding::Claim(offer_id)
            };
            status.key_id = self
                .identity
                .bind_agent_if_listed(agent, &join.scid, binding)
                .await?;
        }
        Ok(status)
    }

    /// `agent`'s claim on `offer_id`; `not-found` for any other agent or offer.
    fn join_of(&self, agent: &AgentContext, offer_id: &str) -> Result<JoinRow, WsRpcError> {
        db(|db| db.join(offer_id))?
            .filter(|join| join.agent.as_deref() == agent.managed_did())
            .ok_or_else(|| WsRpcError::not_found("not-found: no claim of this agent"))
    }

    /// Whether `join` waits for `identity.acceptJoin`: a first-run claim not yet accepted. A
    /// row written before the accept column (`not-needed`) is held too while there is no
    /// operator record, as only a first-run claim of the main agent is made without one.
    pub(super) fn held(join: &JoinRow) -> Result<bool, WsRpcError> {
        Ok(match join.accept {
            JoinAccept::Awaiting => true,
            JoinAccept::NotNeeded => {
                join.agent.is_none() && db(|db| db.operator_record())?.is_none()
            }
            JoinAccept::Accepted | JoinAccept::Cancelled => false,
        })
    }

    /// Whether the offer of a claim ended at the store, so the claim can never bind. A store
    /// that cannot answer now ends nothing.
    pub(super) async fn offer_ended(&self, did: &str, offer_id: &str, key: &str) -> bool {
        match self
            .identity
            .backend
            .offer_state(did, offer_id, key, 0)
            .await
        {
            Ok(progress) => matches!(
                progress.state.as_str(),
                "expired" | "cancelled" | "superseded" | "contested"
            ),
            Err(e) => matches!(e, super::backend::IdentityError::NotFound),
        }
    }

    /// The offer of an accepted claim that may still bind. An accepted claim whose offer the
    /// store calls ended is cancelled here, so the store cannot revive it later (a hostile
    /// store could answer "gone" now and serve the offer as spent after another accept). One
    /// that bound while the store answered still counts.
    async fn accepted_that_may_bind(
        &self,
        agent: &AgentContext,
    ) -> Result<Option<String>, WsRpcError> {
        let (agent_did, key) = device_key(agent).map_err(WsRpcError::internal)?;
        for (offer_id, scid) in db(|db| db.accepted_joins())? {
            if !self.offer_ended(&did_of(&scid), &offer_id, &key).await
                || db(|db| db.cancel_join(&offer_id, &agent_did))? == JoinCancel::AlreadyJoined
            {
                return Ok(Some(offer_id));
            }
            log::info!("identity: the accepted claim of offer {offer_id} is cancelled: its offer ended at the store");
        }
        Ok(None)
    }

    /// `identity.acceptJoin`: the person at this computer accepts a held first-run claim, so
    /// the next `join_status` that reads `spent` binds the main agent and records the operator.
    /// Before or after the offer is spent; again once accepted changes nothing but finishes a
    /// cancel of the others that failed. `not-found` for no
    /// claim of the main agent, or one that needs no accept; `cancelled` once cancelled.
    /// Accepting ends the pre-join read and cancels the other held claims it made
    /// (`IdentityService::end_reads_for_accept`). Only one claim is accepted at a time:
    /// `another-accepted` while the join rows hold an accepted claim whose offer has not ended
    /// at the store (also when the store cannot answer). `identity.cancelJoin` of that claim
    /// frees the place.
    pub async fn accept_join(
        &self,
        agent: &AgentContext,
        offer_id: &str,
    ) -> Result<JoinAccepted, WsRpcError> {
        // Read, written and followed up in one turn, so no other accept comes between.
        let turn = self.identity.accept_turn().await;
        let join = self.join_of(agent, offer_id)?;
        if join.accept == JoinAccept::Accepted {
            // An earlier call may have failed to cancel one of the other claims.
            self.identity
                .end_reads_for_accept(offer_id, true, turn)
                .await?;
            return Ok(JoinAccepted { accepted: true });
        }
        if join.accept == JoinAccept::Cancelled {
            return Err(error(
                409,
                "cancelled: the claim of this offer is cancelled",
            ));
        }
        if !Self::held(&join)? {
            return Err(WsRpcError::not_found(
                "not-found: no claim of this offer awaits accept",
            ));
        }
        // Read from the join rows, so the rule holds when a cancel failed and after a restart.
        if let Some(other) = self.accepted_that_may_bind(agent).await? {
            return Err(error(
                409,
                format!(
                    "another-accepted: the claim of offer {other} is accepted; \
                     identity.cancelJoin it to accept this one"
                ),
            ));
        }
        // A cancel is final: when one lands between the read and this write, nothing changes.
        if !db(|db| db.set_join_accept(offer_id, JoinAccept::Accepted))? {
            return Err(error(
                409,
                "cancelled: the claim of this offer is cancelled",
            ));
        }
        log::info!("identity: the claim of offer {offer_id} is accepted; the main agent joins once the holder confirms");
        self.identity
            .end_reads_for_accept(offer_id, false, turn)
            .await?;
        Ok(JoinAccepted { accepted: true })
    }

    /// `identity.cancelJoin`: the claim never binds, even if the holder confirms it later
    /// (any claim, first-run or not). Again once cancelled is a no-op. `not-found` for no claim
    /// of the main agent; `already-joined` once the main agent speaks for the claim's identity
    /// (a claim cancelled before stays cancelled: the agent joined through another claim).
    /// The executor does not tell the store: the holder's add may still list the key in the
    /// log, but this executor never binds to it through this claim.
    pub fn cancel_join(
        &self,
        agent: &AgentContext,
        offer_id: &str,
    ) -> Result<JoinCancelled, WsRpcError> {
        self.join_of(agent, offer_id)?;
        let (agent_did, _) = device_key(agent).map_err(WsRpcError::internal)?;
        match db(|db| db.cancel_join(offer_id, &agent_did))? {
            JoinCancel::Cancelled => {
                log::info!("identity: the claim of offer {offer_id} is cancelled");
                Ok(JoinCancelled { cancelled: true })
            }
            JoinCancel::NoClaim => Err(WsRpcError::not_found("not-found: no claim of this agent")),
            JoinCancel::AlreadyJoined => Err(error(
                409,
                "already-joined: the main agent speaks for this claim's identity",
            )),
        }
    }
}

/// A custody service's enc key must be an X25519 key, and its own: the X25519 form of the
/// executor's device key `key` would point master-key transfers at a key the executor holds.
pub(crate) fn check_custody_enc(enc: &str, key: &str) -> Result<(), WsRpcError> {
    if !ad4m_identity_core::is_x25519_multikey(enc) {
        return Err(WsRpcError::bad_request(
            "invalid: enc is not an X25519 multikey",
        ));
    }
    if enc == enc_key_of(key).map_err(WsRpcError::internal)? {
        return Err(WsRpcError::bad_request(
            "wrong-enc: enc is the executor's own key, not the custody service's",
        ));
    }
    Ok(())
}
