//! Relationship credentials (VRC) on this executor: the exchange of one credential between two
//! people and its check against both key logs.
//!
//! The credential, its terms and its checks are `ad4m_identity_core::vrc`; the messages that
//! carry it are the relationship bodies of `ad4m_identity_core::inbox`. This module holds what
//! only an executor can: the device key (through the wallet) and the logs (through the cache).
//! It keeps no credential: the executor never opens the private record, where a credential
//! lives (`PrivateRecord::credentials`), so the app writes it there
//! (`ad4m_identity_client::flows::vouch`).
//!
//! The exchange, with `me` the person who shows the offer and `you` the one who scans it:
//! 1. `identity.vrcOffer` (me): the offer (QR code) names my identity, device key, its enc key,
//!    the head of my log and a single-use nonce. The executor remembers the offer.
//! 2. `identity.vrcPropose` (you): checks the offer against my log, fixes the terms (the lower DID
//!    is `a`), signs them and seals the proposal to my enc key. The sealed text travels out of
//!    band.
//! 3. `identity.vrcReceive` (me): opens the proposal, checks your end against your log, signs,
//!    answers the credential and a sealed accept for you.
//! 4. `identity.vrcReceive` (you): opens the accept, checks both ends and answers the same
//!    credential.
//!
//! The store's inbox takes a message only from the same identity, so the sealed texts do not pass
//! through it; they carry the same seal and address, so a store route can take over later.
//!
//! A log is read only up to the head its store signed (`KelCache::trusted`), so a signer names a
//! head inside that range. An executor in custody mode holds no enc key of its device (the
//! custody service does), so it refuses to make an offer.

use std::collections::HashMap;
use std::sync::Mutex;

use ad4m_identity_core::inbox::{
    check_vrc_payload, seal, sign_payload, InboxAddress, InboxBody, InboxPayload, VrcMessage,
};
use ad4m_identity_core::link::SignedBy as LogPosition;
use ad4m_identity_core::lookup::{ChainLookup, KeyListing, LogLookup};
use ad4m_identity_core::vrc::{
    accept, check_vrc, propose, sign_terms, End, Vrc as CoreVrc, VrcError, VrcTerms,
};
use ad4m_identity_core::KelChain;
use once_cell::sync::Lazy;

use super::cache::scid_from;
use super::device::{enc_key_of, WalletSigner};
use super::record::DevicePosition;
use super::service::{cache_error, error, now, IdentityService};
use super::types::{
    convert, Vrc, VrcCheckParams, VrcOffer, VrcProposeParams, VrcReceiveParams, VrcReceived,
    VrcSealed, VrcVerdict,
};
use crate::agent::{did_for_context, AgentContext};
use crate::api::ws_handler::WsRpcError;

/// How long an offer stays open, in seconds.
pub const OFFER_TTL_S: u64 = 300;
/// The most offers and proposals one executor keeps open at once.
const MAX_PENDING: usize = 64;

struct OpenOffer {
    agent: String,
    key_id: String,
    kel_hash: String,
    expires: u64,
}

struct OpenProposal {
    agent: String,
    terms: VrcTerms,
    expires: u64,
}

static OFFERS: Lazy<Mutex<HashMap<String, OpenOffer>>> = Lazy::new(Default::default);
static PROPOSALS: Lazy<Mutex<HashMap<String, OpenProposal>>> = Lazy::new(Default::default);

/// An internal error from anything that prints.
pub(super) fn internal(e: impl ToString) -> WsRpcError {
    WsRpcError::internal(e.to_string())
}

pub(super) fn lock<T>(m: &Mutex<T>) -> std::sync::MutexGuard<'_, T> {
    m.lock().unwrap_or_else(|e| e.into_inner())
}

pub(super) fn now_ms() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_millis() as u64)
        .unwrap_or(0)
}

/// The short name of a refusal, for `identity.vrcCheck`.
pub fn code_of(e: &VrcError) -> (&'static str, Option<End>) {
    match e {
        VrcError::Malformed(_) => ("malformed", None),
        VrcError::Order => ("order", None),
        VrcError::IdMismatch => ("id-mismatch", None),
        VrcError::FromTheFuture => ("from-the-future", None),
        VrcError::BadSignature { end } => ("bad-signature", Some(*end)),
        VrcError::KeyRevoked { end } => ("key-revoked", Some(*end)),
        VrcError::KeyUnlinked { end } => ("key-unlinked", Some(*end)),
        VrcError::KeyUnlisted { end } => ("key-unlisted", Some(*end)),
        VrcError::LogUnavailable { end } => ("log-unavailable", Some(*end)),
        VrcError::UnknownAnchor { end } => ("unknown-anchor", Some(*end)),
        VrcError::KeyRevokedSince { end, .. } => ("key-revoked-since", Some(*end)),
        VrcError::Domain(_) => ("malformed", None),
    }
}

fn vrc_error(e: VrcError) -> WsRpcError {
    let (code, _) = code_of(&e);
    error(409, format!("vrc-{code}: {e}"))
}

pub(super) fn to_core(v: &Vrc) -> Result<CoreVrc, WsRpcError> {
    convert(v).map_err(|e| WsRpcError::bad_request(format!("vrc: {e}")))
}

pub(super) fn from_core(v: &CoreVrc) -> Result<Vrc, WsRpcError> {
    convert(v).map_err(internal)
}

/// A log the check reads and the seq it is trusted up to.
pub(super) type Held = (KelChain, u64);

pub(super) fn lookup_of<'a>(held: &'a [Held]) -> ChainLookup<'a> {
    held.iter().fold(ChainLookup::new(), |l, (chain, seq)| {
        l.with_trusted(chain, *seq)
    })
}

/// The end `did` takes in `terms`, or a refusal.
fn end_in(terms: &VrcTerms, did: &str) -> Result<End, WsRpcError> {
    terms
        .end_of(did)
        .ok_or_else(|| WsRpcError::bad_request("vrc: the credential does not name this identity"))
}

impl IdentityService {
    /// The trusted log of `did` after a refresh that may fail: a store that does not answer
    /// leaves the cached log. `None` when the executor holds no trusted log of it.
    pub(super) async fn held_log(&self, did: &str) -> Result<Option<Held>, WsRpcError> {
        if let Err(e) = self.cache.refresh(self.backend.as_ref(), did).await {
            log::info!("identity: vrc: refresh of {did} failed ({e}); reading the cache");
        }
        self.cache
            .trusted(scid_from(did))
            .await
            .map_err(cache_error)
    }

    /// This agent's own end: where its device key stands, and its log up to the trusted seq.
    pub(super) async fn own_end(
        &self,
        agent: &AgentContext,
    ) -> Result<(DevicePosition, Held), WsRpcError> {
        let position = self.bound_position(agent).await?;
        let held = self
            .held_log(&position.did)
            .await?
            .ok_or_else(|| error(409, "no-identity: the log of this identity is not trusted"))?;
        Ok((position, held))
    }

    /// `identity.vrcOffer`: opens an offer for this device key.
    pub async fn vrc_offer(&self, agent: &AgentContext) -> Result<VrcOffer, WsRpcError> {
        let (position, (chain, _)) = self.own_end(agent).await?;
        let enc = enc_key_of(&position.key).map_err(internal)?;
        let listed = chain
            .state()
            .keys
            .get(&position.key_id)
            .and_then(|k| k.enc.clone());
        if listed.as_deref() != Some(enc.as_str()) {
            return Err(error(
                409,
                "no-enc-key: this executor does not hold the enc key of its device key, so it \
                 cannot open a relationship message",
            ));
        }
        let mut nonce = [0u8; ad4m_identity_core::vrc::NONCE_LEN];
        rand::RngCore::fill_bytes(&mut rand::rngs::OsRng, &mut nonce);
        let nonce = bs58::encode(nonce).into_string();
        let expires = now() + OFFER_TTL_S;
        let mut offers = lock(&OFFERS);
        offers.retain(|_, o| o.expires > now());
        if offers.len() >= MAX_PENDING {
            return Err(error(429, "too-many-offers: close an offer first"));
        }
        offers.insert(
            nonce.clone(),
            OpenOffer {
                agent: did_for_context(agent).map_err(internal)?,
                key_id: position.key_id.clone(),
                kel_hash: position.head.hash.clone(),
                expires,
            },
        );
        Ok(VrcOffer {
            did: position.did,
            key_id: position.key_id,
            enc,
            nonce,
            kel_hash: position.head.hash,
            expires,
        })
    }

    /// `identity.vrcPropose`: the proposal for `offer`, sealed to its device.
    pub async fn vrc_propose(
        &self,
        agent: &AgentContext,
        params: &VrcProposeParams,
    ) -> Result<VrcSealed, WsRpcError> {
        let offer = &params.offer;
        if offer.expires <= now() {
            return Err(WsRpcError::bad_request(
                "vrc-offer-expired: the offer is over",
            ));
        }
        let (position, own) = self.own_end(agent).await?;
        if offer.did == position.did {
            return Err(WsRpcError::bad_request(
                "vrc-self: a credential needs two identities",
            ));
        }
        let other = self.held_log(&offer.did).await?;
        let held: Vec<Held> = [Some(own), other].into_iter().flatten().collect();
        let lookup = lookup_of(&held);
        // The offer's key must be a standing device key of the other log at the head the offer
        // names, with the enc key the offer names: a swapped QR code fails here.
        let to = match lookup.key_listed(&offer.did, &offer.key_id, Some(&offer.kel_hash)) {
            Ok(KeyListing::Valid { sign, .. }) => sign,
            Err(_) => {
                return Err(error(
                    409,
                    "vrc-log-unavailable: no trusted log of the offer's identity",
                ))
            }
            Ok(_) => {
                return Err(error(
                    409,
                    "vrc-key-unlisted: the offer's key is not a standing device key",
                ))
            }
        };
        let enc_listed = held
            .iter()
            .find(|(c, _)| c.state().did == offer.did)
            .and_then(|(c, _)| c.state().keys.get(&offer.key_id))
            .and_then(|k| k.enc.clone());
        if enc_listed.as_deref() != Some(offer.enc.as_str()) {
            return Err(error(
                409,
                "vrc-enc-mismatch: the offer's enc key is not the one in the log",
            ));
        }

        let (a_is_me, nonce) = (position.did < offer.did, offer.nonce.clone());
        let me = |mine: String, theirs: String| {
            if a_is_me {
                (mine, theirs)
            } else {
                (theirs, mine)
            }
        };
        let (a, b) = me(position.did.clone(), offer.did.clone());
        let (key_a, key_b) = me(position.key_id.clone(), offer.key_id.clone());
        let (kel_a, kel_b) = me(position.head.hash.clone(), offer.kel_hash.clone());
        let terms = VrcTerms {
            a,
            b,
            context: params.context.clone(),
            issued_ms: now_ms(),
            nonce: nonce.clone(),
            key_a,
            key_b,
            kel_a,
            kel_b,
        };
        terms.check_shape(now_ms()).map_err(vrc_error)?;
        let end = if a_is_me { End::A } else { End::B };

        let signer = WalletSigner::new(agent).map_err(internal)?;
        let proposal = propose(terms.clone(), end, &signer).map_err(vrc_error)?;
        let payload = sign_payload(
            to,
            InboxBody::VrcProposal(Box::new(proposal)),
            now(),
            LogPosition {
                key_id: position.key_id.clone(),
                kel_seq: position.head.seq,
                kel_hash: position.head.hash.clone(),
            },
            &signer,
        )
        .map_err(|e| WsRpcError::internal(e.to_string()))?;
        signer.check().map_err(internal)?;
        let sealed = seal_to(&offer.enc, &offer.did, &offer.key_id, &payload)?;

        let mut open = lock(&PROPOSALS);
        open.retain(|_, p| p.expires > now());
        if open.len() >= MAX_PENDING {
            return Err(error(429, "too-many-proposals: wait for an answer first"));
        }
        open.insert(
            nonce,
            OpenProposal {
                agent: did_for_context(agent).map_err(internal)?,
                terms,
                expires: now() + OFFER_TTL_S,
            },
        );
        Ok(VrcSealed { sealed })
    }

    /// `identity.vrcReceive`: opens a sealed relationship message for this device key. A
    /// proposal for an open offer is checked, signed, stored and answered; an accept for an open
    /// proposal is checked and stored.
    pub async fn vrc_receive(
        &self,
        agent: &AgentContext,
        params: &VrcReceiveParams,
    ) -> Result<VrcReceived, WsRpcError> {
        let (position, own) = self.own_end(agent).await?;
        let payload = open_for(agent, &position, &params.sealed)?;
        let peer = match &payload.body {
            InboxBody::VrcProposal(p) => p.terms.did(p.end).to_string(),
            InboxBody::VrcAccept { vrc } => vrc
                .partner_of(&position.did)
                .ok_or_else(|| WsRpcError::bad_request("vrc: the credential is not ours"))?
                .to_string(),
            _ => {
                return Err(WsRpcError::bad_request(
                    "vrc: the message is not a relationship message",
                ))
            }
        };
        let other = self.held_log(&peer).await?;
        let held: Vec<Held> = [Some(own), other].into_iter().flatten().collect();
        let lookup = lookup_of(&held);
        let message = check_vrc_payload(&payload, &position.key, &position.did, &lookup, now())
            .map_err(|e| error(409, format!("vrc-message: {e}")))?;
        let agent_did = did_for_context(agent).map_err(internal)?;

        match message {
            VrcMessage::Proposal(p) => {
                let mine = end_in(&p.terms, &position.did)?;
                let nonce = p.terms.nonce.clone();
                {
                    let mut offers = lock(&OFFERS);
                    let offer = offers
                        .get(&nonce)
                        .filter(|o| o.agent == agent_did && o.expires > now())
                        .ok_or_else(|| error(409, "vrc-no-offer: no open offer has this nonce"))?;
                    if p.terms.key_id(mine) != offer.key_id || *p.terms.kel(mine) != offer.kel_hash
                    {
                        return Err(error(
                            409,
                            "vrc-offer-mismatch: the proposal names another key or head than the offer",
                        ));
                    }
                    offers.remove(&nonce);
                }
                let signer = WalletSigner::new(agent).map_err(internal)?;
                let sig = sign_terms(&p.terms, &signer).map_err(vrc_error)?;
                signer.check().map_err(internal)?;
                let vrc = accept(&p, sig).map_err(vrc_error)?;
                check_vrc(&vrc, &lookup, now_ms()).map_err(vrc_error)?;

                // The proposer's key and enc key come from its log.
                let theirs = p.terms.key_id(p.end);
                let (to, enc) = {
                    let chain = held
                        .iter()
                        .map(|(c, _)| c)
                        .find(|c| c.state().did == peer)
                        .ok_or_else(|| error(409, "vrc-log-unavailable: no log of the proposer"))?;
                    let record = chain
                        .state()
                        .keys
                        .get(theirs)
                        .ok_or_else(|| error(409, "vrc-key-unlisted: the proposer's key"))?;
                    let enc = record.enc.clone().ok_or_else(|| {
                        error(409, "vrc-no-enc-key: the proposer's key has no enc key")
                    })?;
                    (record.sign.clone(), enc)
                };
                let reply = sign_payload(
                    to,
                    InboxBody::VrcAccept {
                        vrc: Box::new(vrc.clone()),
                    },
                    now(),
                    LogPosition {
                        key_id: position.key_id.clone(),
                        kel_seq: position.head.seq,
                        kel_hash: position.head.hash.clone(),
                    },
                    &signer,
                )
                .map_err(|e| WsRpcError::internal(e.to_string()))?;
                signer.check().map_err(internal)?;
                let reply = seal_to(&enc, &peer, theirs, &reply)?;
                Ok(VrcReceived {
                    vrc: from_core(&vrc)?,
                    reply: Some(reply),
                })
            }
            VrcMessage::Accept(vrc) => {
                {
                    let mut open = lock(&PROPOSALS);
                    let proposal = open
                        .get(&vrc.nonce)
                        .filter(|p| p.agent == agent_did && p.expires > now())
                        .ok_or_else(|| {
                            error(409, "vrc-no-proposal: no open proposal has this nonce")
                        })?;
                    if proposal.terms != vrc.terms() {
                        return Err(error(
                            409,
                            "vrc-terms-changed: the accepted terms are not the proposed ones",
                        ));
                    }
                    open.remove(&vrc.nonce);
                }
                Ok(VrcReceived {
                    vrc: from_core(&vrc)?,
                    reply: None,
                })
            }
        }
    }

    /// `identity.vrcCheck`: `vrc` against the logs of both its identities.
    pub async fn vrc_check(&self, params: &VrcCheckParams) -> Result<VrcVerdict, WsRpcError> {
        let vrc = to_core(&params.vrc)?;
        let mut held = Vec::new();
        for did in [&vrc.a, &vrc.b] {
            if let Some(log) = self.held_log(did).await? {
                held.push(log);
            }
        }
        let lookup = lookup_of(&held);
        Ok(match check_vrc(&vrc, &lookup, now_ms()) {
            Ok(()) => VrcVerdict {
                valid: true,
                code: None,
                end: None,
                message: None,
            },
            Err(e) => {
                let (code, end) = code_of(&e);
                VrcVerdict {
                    valid: false,
                    code: Some(code.to_string()),
                    end: end.map(|e| e.to_string()),
                    message: Some(e.to_string()),
                }
            }
        })
    }
}

/// `payload` sealed to the enc key `enc` of device key `key_id` of identity `did`.
pub(super) fn seal_to(
    enc: &str,
    did: &str,
    key_id: &str,
    payload: &InboxPayload,
) -> Result<String, WsRpcError> {
    let address = InboxAddress::Joined {
        scid: scid_from(did).to_string(),
        key_id: key_id.to_string(),
    };
    seal(enc, &address, None, payload, &mut rand::rngs::OsRng)
        .map_err(|e| WsRpcError::bad_request(format!("vrc-seal: {e}")))
}

/// Opens `sealed` with the wallet key of `agent`.
pub(super) fn open_for(
    agent: &AgentContext,
    position: &DevicePosition,
    sealed: &str,
) -> Result<InboxPayload, WsRpcError> {
    let wallet = crate::wallet::wallet_backend();
    let name = agent.wallet_key_name().map_err(internal)?;
    let address = InboxAddress::Joined {
        scid: position.scid.clone(),
        key_id: position.key_id.clone(),
    };
    wallet
        .open_sealed(&name, &address, None, sealed)
        .map_err(|e| WsRpcError::bad_request(format!("vrc-open: {e}")))
}

#[cfg(test)]
pub(super) mod tests {
    use super::*;
    use crate::identity::cache::tests::accept_signed;
    use crate::identity::record::tests::Bound;
    use std::sync::atomic::Ordering;

    /// Two people and a third who checks, each with an executor of their own over a store that
    /// is down: every log an executor reads is the one in its cache, so the checks read the
    /// logs the test seeded. `alice` and `bob` know each other's log; `carol` knows both when
    /// `carol_knows_both`, else Alice's only.
    struct World {
        alice: Bound,
        bob: Bound,
        carol: Bound,
    }

    async fn world(seed: u8, carol_knows_both: bool) -> World {
        let (alice, bob, carol) = (
            Bound::new(seed).await,
            Bound::new(seed + 1).await,
            Bound::new(seed + 2).await,
        );
        for w in [&alice, &bob, &carol] {
            w.store.store_down.store(true, Ordering::SeqCst);
        }
        accept_signed(&alice.service.cache, &bob.log.events).await;
        accept_signed(&bob.service.cache, &alice.log.events).await;
        accept_signed(&carol.service.cache, &alice.log.events).await;
        if carol_knows_both {
            accept_signed(&carol.service.cache, &bob.log.events).await;
        }
        World { alice, bob, carol }
    }

    /// Alice offers, Bob proposes, Alice receives, Bob receives the accept: the credential.
    async fn exchange(w: &World, context: &str) -> Vrc {
        exchange_between(&w.alice, &w.bob, context).await
    }

    /// `offerer` offers, `proposer` proposes, `offerer` receives, `proposer` receives the accept:
    /// the credential both keep.
    pub(in crate::identity) async fn exchange_between(
        offerer: &Bound,
        proposer: &Bound,
        context: &str,
    ) -> Vrc {
        let offer = offerer.service.vrc_offer(&offerer.agent).await.unwrap();
        let proposal = proposer
            .service
            .vrc_propose(
                &proposer.agent,
                &VrcProposeParams {
                    offer,
                    context: context.into(),
                },
            )
            .await
            .unwrap();
        let answered = offerer
            .service
            .vrc_receive(
                &offerer.agent,
                &VrcReceiveParams {
                    sealed: proposal.sealed,
                },
            )
            .await
            .unwrap();
        let reply = answered.reply.clone().expect("the accept for the proposer");
        let completed = proposer
            .service
            .vrc_receive(&proposer.agent, &VrcReceiveParams { sealed: reply })
            .await
            .unwrap();
        assert_eq!(completed.reply, None);
        assert_eq!(completed.vrc, answered.vrc);
        answered.vrc
    }

    async fn verdict(w: &Bound, vrc: &Vrc) -> VrcVerdict {
        w.service
            .vrc_check(&VrcCheckParams { vrc: vrc.clone() })
            .await
            .unwrap()
    }

    /// Both ends make the same credential and keep it in no perspective, and a third executor
    /// that holds both logs accepts it.
    #[tokio::test]
    async fn two_executors_make_one_credential_and_a_third_checks_it_against_both_logs() {
        let w = world(11, true).await;
        let perspectives = crate::perspectives::all_perspectives().len();
        let vrc = exchange(&w, "neighbours").await;
        assert_eq!(
            crate::perspectives::all_perspectives().len(),
            perspectives,
            "an exchange makes no perspective: the credential is for the private record"
        );
        assert!(vrc.a < vrc.b);
        assert_eq!(vrc.context, "neighbours");
        for side in [&w.alice, &w.bob] {
            assert!(verdict(side, &vrc).await.valid);
        }
        assert_eq!(
            verdict(&w.carol, &vrc).await,
            VrcVerdict {
                valid: true,
                code: None,
                end: None,
                message: None
            }
        );
    }

    /// A third executor without the log of one end names the end, and does not pass the
    /// credential.
    #[tokio::test]
    async fn a_check_without_the_log_of_an_end_is_a_named_refusal() {
        let w = world(21, false).await;
        let vrc = exchange(&w, "colleagues").await;
        let got = verdict(&w.carol, &vrc).await;
        assert!(!got.valid);
        assert_eq!(got.code.as_deref(), Some("log-unavailable"));
        let missing = if vrc.a == w.alice.log.chain().state().did {
            "b"
        } else {
            "a"
        };
        assert_eq!(got.end.as_deref(), Some(missing));
    }

    /// A device key revoked from a time before the credential was issued ends it for a checker
    /// that learns of the revoke; a revoke from a later time leaves it standing.
    #[tokio::test]
    async fn a_revoked_key_ends_a_credential_issued_after_its_revoke_time() {
        use ad4m_identity_core::build::revoke;
        // A log takes one revoke of a key, so each case has a world of its own.
        for (seed, later, stands) in [(31, true, true), (61, false, false)] {
            let w = world(seed, true).await;
            let vrc = exchange(&w, "friends").await;
            assert!(verdict(&w.carol, &vrc).await.valid);

            let bob_did = w.bob.log.chain().state().did.clone();
            let bob_end = if vrc.b == bob_did { "b" } else { "a" };
            let bob_key = w
                .bob
                .service
                .bound_position(&w.bob.agent)
                .await
                .unwrap()
                .key_id;
            let since = if later {
                vrc.issued_ms + 3_600_000
            } else {
                vrc.issued_ms - 1_000
            };
            let mut events = w.bob.log.events.clone();
            let chain = ad4m_identity_core::fold(&events).unwrap();
            events.push(revoke(&chain, &w.bob.log.master, &[bob_key], Some(since)).unwrap());
            accept_signed(&w.carol.service.cache, &events).await;

            let got = verdict(&w.carol, &vrc).await;
            assert_eq!(got.valid, stands, "{got:?}");
            if !stands {
                assert_eq!(got.code.as_deref(), Some("key-revoked-since"));
                assert_eq!(got.end.as_deref(), Some(bob_end));
            }
        }
    }

    /// A proposal opens once: the offer is single use, and a text sealed for another device does
    /// not open there.
    #[tokio::test]
    async fn a_proposal_is_used_once_and_only_its_device_opens_it() {
        let w = world(41, true).await;
        let offer = w.alice.service.vrc_offer(&w.alice.agent).await.unwrap();
        let sealed = w
            .bob
            .service
            .vrc_propose(
                &w.bob.agent,
                &VrcProposeParams {
                    offer,
                    context: "once".into(),
                },
            )
            .await
            .unwrap()
            .sealed;
        let receive = |sealed: &str| VrcReceiveParams {
            sealed: sealed.to_string(),
        };
        let other = w
            .carol
            .service
            .vrc_receive(&w.carol.agent, &receive(&sealed))
            .await
            .unwrap_err();
        assert!(other.message.starts_with("vrc-open"), "{}", other.message);
        w.alice
            .service
            .vrc_receive(&w.alice.agent, &receive(&sealed))
            .await
            .unwrap();
        let again = w
            .alice
            .service
            .vrc_receive(&w.alice.agent, &receive(&sealed))
            .await
            .unwrap_err();
        assert!(
            again.message.starts_with("vrc-no-offer"),
            "{}",
            again.message
        );
    }

    /// An offer is for another person: a credential with oneself is no credential.
    #[tokio::test]
    async fn an_offer_of_the_same_identity_is_refused() {
        let w = world(51, true).await;
        let offer = w.alice.service.vrc_offer(&w.alice.agent).await.unwrap();
        let refused = w
            .alice
            .service
            .vrc_propose(
                &w.alice.agent,
                &VrcProposeParams {
                    offer,
                    context: "me".into(),
                },
            )
            .await
            .unwrap_err();
        assert!(
            refused.message.starts_with("vrc-self"),
            "{}",
            refused.message
        );
    }
}
