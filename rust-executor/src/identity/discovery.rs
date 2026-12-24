//! Discovery by trust on this executor: "who in context C do you know?", asked of a contact,
//! passed on hop by hop, answered with introductions sealed to the asker.
//!
//! The messages, their checks and the seals are `ad4m_identity_core::discovery`. This module
//! holds what only an executor can: the device key (through the wallet), the logs (through the
//! cache), the credentials (the perspective `vrc-relationships`) and the person's consent.
//!
//! **Transport.** Like the relationship messages, a discovery message is a sealed text. The
//! executor makes it and the app carries it to the contact's executor (`DiscoverySealed::to`
//! names the identity). No neighbourhood is shared between a person and a contact's contact, the
//! store's joined inbox takes writes only from the identity's own master key, and executors have
//! no address of each other. The seal and the address are those of the device inbox, so a store
//! route can carry the same texts.
//!
//! **The flow**, with A asking, B a contact of A, C a contact of B, all in context `X`:
//! 1. `discoveryAsk` (A): a fresh X25519 key for this ask, and a sealed ask for each contact of
//!    `X` (`hops_left` = the hops after the receiver). The executor keeps the key and the nonce
//!    until the ask ends: the only discovery state any executor keeps.
//! 2. `discoveryReceive` (B): checks the sender's key against the sender's log, and that B holds
//!    a valid credential with the sender in `X`. With the consent `relay` for `X` and
//!    `hops_left > 0`, B asks each of its other contacts of `X` with one hop less and a *route*:
//!    the sender and the earlier route, sealed to B's own device key and signed by it. B keeps
//!    nothing.
//! 3. `discoveryReceive` (C, `hops_left == 0`): the same checks. With the consent `introduce`
//!    for `X`, C opens a relationship offer (`vrcOffer`), seals it to the asker's key and
//!    answers B with it. Without consent C answers nothing, so a refusal and a person who is
//!    not there look the same.
//! 4. `discoveryReceive` (B, the answer): opens its route, checks that the sender holds a
//!    credential with it in `X`, replaces the hint and sends the answer on to A. B cannot read
//!    the offer and never hears whether A takes it.
//! 5. `discoveryReceive` (A, the answer): opens the offers with the ask's key. `vrcPropose` with
//!    the offer then makes a credential with C, who has already consented.
//!
//! Replaying an ask within its hour makes a hop answer again; each answer opens one offer, and
//! the open offers are capped.

use std::collections::HashMap;
use std::sync::Mutex;

use ad4m_identity_core::discovery::{
    check_discovery_payload, open_intro, seal_intro, via_hint, DiscoveryAnswer, DiscoveryAsk,
    DiscoveryMessage, DiscoveryRoute, IntroOffer, DISCOVERY_TTL_S, MAX_HOPS, MAX_OFFERS,
};
use ad4m_identity_core::inbox::{sign_payload, InboxBody};
use ad4m_identity_core::link::SignedBy as LogPosition;
use ad4m_identity_core::lookup::{ChainLookup, KeyListing, LogLookup, Revocation};
use ad4m_identity_core::vrc::{check_vrc, CONTEXT_MAX, NONCE_LEN};
use ad4m_identity_core::{x25519_multikey_of, X25519Secret};
use once_cell::sync::Lazy;
use serde::{Deserialize, Serialize};

use super::device::{enc_key_of, WalletSigner};
use super::record::DevicePosition;
use super::service::{error, now, IdentityService};
use super::types::{
    DiscoveryAskParams, DiscoveryAsked, DiscoveryConsent, DiscoveryIntro, DiscoveryOpenAsk,
    DiscoveryReceiveParams, DiscoveryReceived, DiscoverySealed, Vrc, VrcOffer,
};
use super::vrc::{
    internal, literal, lock, now_ms, open_for, seal_to, stored_vrcs, to_core, vrc_perspective, Held,
};
use crate::agent::{did_for_context, AgentContext};
use crate::api::ws_handler::WsRpcError;
use crate::types::{Link, LinkQuery, LinkStatus};

/// The source of the links that hold a person's consent, in the credentials perspective.
const CONSENT_SOURCE: &str = "discovery://consent";
/// A link of this predicate, with the context as its target, lets contacts' asks pass on.
const RELAY_PREDICATE: &str = "discovery://relay";
/// A link of this predicate, with the context as its target, lets the person be introduced.
const INTRODUCE_PREDICATE: &str = "discovery://introduce";
/// Asks one executor keeps open at once.
const MAX_OPEN_ASKS: usize = 32;

/// An ask this executor made and waits for answers to.
struct OpenAsk {
    agent: String,
    /// The ask's key; introductions are sealed to its public half.
    secret: [u8; 32],
    context: String,
    /// The contacts the ask went to: only their answers count.
    contacts: Vec<String>,
    expires: u64,
}

static ASKS: Lazy<Mutex<HashMap<String, OpenAsk>>> = Lazy::new(Default::default);

/// What an introduction holds before it is sealed.
#[derive(Serialize, Deserialize)]
struct IntroPlain {
    context: String,
    offer: VrcOffer,
}

/// A contact the executor can send to: its device key, that key's id and its enc key.
struct Reach {
    did: String,
    key_id: String,
    sign: String,
    enc: String,
}

fn bad(message: &str) -> WsRpcError {
    WsRpcError::bad_request(message.to_string())
}

fn lookup2<'a>(a: &'a Held, b: &'a Held) -> ChainLookup<'a> {
    ChainLookup::new()
        .with_trusted(&a.0, a.1)
        .with_trusted(&b.0, b.1)
}

fn position_of(position: &DevicePosition) -> LogPosition {
    LogPosition {
        key_id: position.key_id.clone(),
        kel_seq: position.head.seq,
        kel_hash: position.head.hash.clone(),
    }
}

/// The credentials of `me` in `context`, the newest for each other person.
fn contacts_in(vrcs: &[Vrc], me: &str, context: &str) -> Vec<Vrc> {
    let mut by_person: HashMap<String, Vrc> = HashMap::new();
    for vrc in vrcs.iter().filter(|v| v.context == context) {
        let other = if vrc.a == me {
            &vrc.b
        } else if vrc.b == me {
            &vrc.a
        } else {
            continue;
        };
        match by_person.get(other) {
            Some(held) if held.issued_ms >= vrc.issued_ms => {}
            _ => {
                by_person.insert(other.clone(), vrc.clone());
            }
        }
    }
    let mut out: Vec<Vrc> = by_person.into_values().collect();
    out.sort_by(|x, y| x.id.cmp(&y.id));
    out
}

/// The other person of `vrc`, seen from `me`, and the device key that person signed with.
fn partner(vrc: &Vrc, me: &str) -> (String, String) {
    if vrc.a == me {
        (vrc.b.clone(), vrc.sig_b.key_id.clone())
    } else {
        (vrc.a.clone(), vrc.sig_a.key_id.clone())
    }
}

impl IdentityService {
    /// `identity.discoveryConsent`: the contexts the person turned something on for.
    pub async fn discovery_consents(
        &self,
        agent: &AgentContext,
    ) -> Result<Vec<DiscoveryConsent>, WsRpcError> {
        let Some(perspective) = vrc_perspective(agent, false).await? else {
            return Ok(Vec::new());
        };
        let links = perspective
            .get_links(&LinkQuery {
                source: Some(CONSENT_SOURCE.to_string()),
                ..Default::default()
            })
            .await
            .map_err(internal)?;
        let mut by_context: HashMap<String, DiscoveryConsent> = HashMap::new();
        for link in links.iter().filter(|l| l.proof.valid == Some(true)) {
            let Some(context) = link
                .data
                .target
                .strip_prefix("literal:string:")
                .and_then(|t| urlencoding::decode(t).ok())
                .map(|t| t.into_owned())
            else {
                continue;
            };
            let entry = by_context
                .entry(context.clone())
                .or_insert_with(|| DiscoveryConsent {
                    context,
                    relay: false,
                    introduce: false,
                });
            match link.data.predicate.as_deref() {
                Some(RELAY_PREDICATE) => entry.relay = true,
                Some(INTRODUCE_PREDICATE) => entry.introduce = true,
                _ => {}
            }
        }
        let mut out: Vec<_> = by_context.into_values().collect();
        out.sort_by(|a, b| a.context.cmp(&b.context));
        Ok(out)
    }

    /// The consent of `agent` for `context`; off when none is set.
    async fn consent_of(
        &self,
        agent: &AgentContext,
        context: &str,
    ) -> Result<DiscoveryConsent, WsRpcError> {
        Ok(self
            .discovery_consents(agent)
            .await?
            .into_iter()
            .find(|c| c.context == context)
            .unwrap_or(DiscoveryConsent {
                context: context.to_string(),
                relay: false,
                introduce: false,
            }))
    }

    /// `identity.discoverySetConsent`: turns `relay` and `introduce` for one context on or off.
    pub async fn discovery_set_consent(
        &self,
        agent: &AgentContext,
        consent: &DiscoveryConsent,
    ) -> Result<DiscoveryConsent, WsRpcError> {
        if consent.context.is_empty() || consent.context.len() > CONTEXT_MAX {
            return Err(bad("discovery: a context is 1 to 128 bytes of text"));
        }
        let mut perspective = vrc_perspective(agent, true)
            .await?
            .ok_or_else(|| WsRpcError::internal("the credentials perspective is missing"))?;
        for (predicate, on) in [
            (RELAY_PREDICATE, consent.relay),
            (INTRODUCE_PREDICATE, consent.introduce),
        ] {
            let held = perspective
                .get_links(&LinkQuery {
                    source: Some(CONSENT_SOURCE.to_string()),
                    predicate: Some(predicate.to_string()),
                    target: Some(literal(&consent.context)),
                    ..Default::default()
                })
                .await
                .map_err(internal)?;
            match (on, held.is_empty()) {
                (true, true) => {
                    perspective
                        .add_link(
                            Link {
                                source: CONSENT_SOURCE.to_string(),
                                predicate: Some(predicate.to_string()),
                                target: literal(&consent.context),
                            },
                            LinkStatus::Local,
                            None,
                            agent,
                        )
                        .await
                        .map_err(|e| WsRpcError::internal(format!("storing the consent: {e}")))?;
                }
                (false, false) => {
                    for link in held {
                        perspective
                            .remove_link(link.into(), None)
                            .await
                            .map_err(|e| {
                                WsRpcError::internal(format!("removing the consent: {e}"))
                            })?;
                    }
                }
                _ => {}
            }
        }
        self.consent_of(agent, &consent.context).await
    }

    /// `identity.discoveryAsks`: the asks of `agent` that still wait for answers.
    pub fn discovery_asks(
        &self,
        agent: &AgentContext,
    ) -> Result<Vec<DiscoveryOpenAsk>, WsRpcError> {
        let me = did_for_context(agent).map_err(internal)?;
        let mut asks = lock(&ASKS);
        asks.retain(|_, a| a.expires > now());
        let mut out: Vec<_> = asks
            .iter()
            .filter(|(_, a)| a.agent == me)
            .map(|(nonce, a)| DiscoveryOpenAsk {
                nonce: nonce.clone(),
                context: a.context.clone(),
                expires: a.expires,
            })
            .collect();
        out.sort_by(|a, b| a.nonce.cmp(&b.nonce));
        Ok(out)
    }

    /// `identity.discoveryAsk`: asks each contact of the context.
    pub async fn discovery_ask(
        &self,
        agent: &AgentContext,
        params: &DiscoveryAskParams,
    ) -> Result<DiscoveryAsked, WsRpcError> {
        if params.hops == 0 || params.hops > MAX_HOPS {
            return Err(bad("discovery: an ask passes 1 to 3 hops"));
        }
        let agent_did = did_for_context(agent).map_err(internal)?;
        {
            let mut asks = lock(&ASKS);
            asks.retain(|_, a| a.expires > now());
            if asks.values().filter(|a| a.agent == agent_did).count() >= MAX_OPEN_ASKS {
                return Err(error(429, "too-many-asks: end an ask first"));
            }
        }
        let (position, own) = self.own_end(agent).await?;
        let vrcs = stored_vrcs(agent).await?;
        let mut nonce = [0u8; NONCE_LEN];
        rand::RngCore::fill_bytes(&mut rand::rngs::OsRng, &mut nonce);
        let nonce = bs58::encode(nonce).into_string();
        let mut seed = [0u8; 32];
        rand::RngCore::fill_bytes(&mut rand::rngs::OsRng, &mut seed);
        let ask = DiscoveryAsk {
            context: params.context.clone(),
            hops_left: params.hops,
            nonce: nonce.clone(),
            reply_to: x25519_multikey_of(&X25519Secret::from(seed)),
            ret: None,
        };
        ask.check_shape()
            .map_err(|e| bad(&format!("discovery: {e}")))?;
        let mut asks = Vec::new();
        let mut contacts = Vec::new();
        for vrc in contacts_in(&vrcs, &position.did, &params.context) {
            let Some((reach, _)) = self.reach(&own, &vrc, &position.did).await else {
                continue;
            };
            asks.push(message(
                agent,
                &position,
                &reach,
                InboxBody::DiscoveryAsk {
                    from: position.did.clone(),
                    ask: ask.clone(),
                },
            )?);
            contacts.push(reach.did);
        }
        let expires = now() + DISCOVERY_TTL_S;
        if contacts.is_empty() {
            // Nobody to wait for: the ask is not kept.
            return Ok(DiscoveryAsked {
                nonce,
                expires,
                asks,
            });
        }
        lock(&ASKS).insert(
            nonce.clone(),
            OpenAsk {
                agent: agent_did,
                secret: seed,
                context: params.context.clone(),
                contacts,
                expires,
            },
        );
        Ok(DiscoveryAsked {
            nonce,
            expires,
            asks,
        })
    }

    /// The device and enc key of the other person of `vrc`, when the credential still checks
    /// against both logs and the person's key is a standing key with an enc key.
    async fn reach(&self, own: &Held, vrc: &Vrc, me: &str) -> Option<(Reach, Held)> {
        let (did, key_id) = partner(vrc, me);
        let theirs = self.held_log(&did).await.ok().flatten()?;
        let lookup = lookup2(own, &theirs);
        let core = to_core(vrc).ok()?;
        check_vrc(&core, &lookup, now_ms()).ok()?;
        let KeyListing::Valid { sign } = lookup.key_listed(&did, &key_id, None).ok()? else {
            return None;
        };
        if lookup.revocation(&did, &key_id).ok()? != Revocation::None {
            return None;
        }
        let enc = theirs.0.state().keys.get(&key_id)?.enc.clone()?;
        Some((
            Reach {
                did,
                key_id,
                sign,
                enc,
            },
            theirs,
        ))
    }

    /// The credential `agent` holds with `who` in `context`, when it still checks: the contact's
    /// reach.
    async fn knows(
        &self,
        agent: &AgentContext,
        own: &Held,
        me: &str,
        who: &str,
        context: Option<&str>,
    ) -> Result<Option<Reach>, WsRpcError> {
        let vrcs = stored_vrcs(agent).await?;
        for vrc in vrcs
            .iter()
            .filter(|v| context.map_or(true, |c| v.context == c))
            .filter(|v| (v.a == me || v.b == me) && partner(v, me).0 == who)
        {
            if let Some((reach, _)) = self.reach(own, vrc, me).await {
                return Ok(Some(reach));
            }
        }
        Ok(None)
    }

    /// `identity.discoveryReceive`: opens a sealed discovery message and answers it as the
    /// person's consent allows.
    pub async fn discovery_receive(
        &self,
        agent: &AgentContext,
        params: &DiscoveryReceiveParams,
    ) -> Result<DiscoveryReceived, WsRpcError> {
        let (position, own) = self.own_end(agent).await?;
        let payload = open_for(agent, &position, &params.sealed)?;
        let from = match &payload.body {
            InboxBody::DiscoveryAsk { from, .. } | InboxBody::DiscoveryAnswer { from, .. } => {
                from.clone()
            }
            _ => return Err(bad("discovery: the message is not a discovery message")),
        };
        let theirs = self.held_log(&from).await?;
        let lookup = match &theirs {
            Some(t) => lookup2(&own, t),
            None => ChainLookup::new().with_trusted(&own.0, own.1),
        };
        let checked =
            check_discovery_payload(&payload, &position.key, &position.did, &lookup, now())
                .map_err(|e| error(409, format!("discovery-message: {e}")))?;
        match checked {
            DiscoveryMessage::Ask { from, ask } => {
                let out = self.on_ask(agent, &position, &own, &from, ask).await?;
                Ok(DiscoveryReceived {
                    out,
                    intros: vec![],
                })
            }
            DiscoveryMessage::Answer { from, answer } => match answer.ret.clone() {
                None => self.open_answer(agent, &position, &from, answer).await,
                Some(ret) => {
                    let out = self
                        .pass_answer(agent, &position, &own, &from, answer, &ret)
                        .await?;
                    Ok(DiscoveryReceived {
                        out,
                        intros: vec![],
                    })
                }
            },
            DiscoveryMessage::Route(_) => Err(bad("discovery: a route is not delivered")),
        }
    }

    async fn on_ask(
        &self,
        agent: &AgentContext,
        position: &DevicePosition,
        own: &Held,
        from: &str,
        ask: DiscoveryAsk,
    ) -> Result<Vec<DiscoverySealed>, WsRpcError> {
        // Only a contact of this context is answered: no credential, no answer.
        let Some(sender) = self
            .knows(agent, own, &position.did, from, Some(&ask.context))
            .await?
        else {
            return Ok(vec![]);
        };
        let consent = self.consent_of(agent, &ask.context).await?;
        if ask.hops_left == 0 {
            if !consent.introduce {
                return Ok(vec![]);
            }
            return self.introduce(agent, position, &sender, &ask).await;
        }
        if !consent.relay {
            return Ok(vec![]);
        }
        let vrcs = stored_vrcs(agent).await?;
        let route = self.seal_route(
            agent,
            position,
            DiscoveryRoute {
                upstream: from.to_string(),
                context: ask.context.clone(),
                nonce: ask.nonce.clone(),
                ret: ask.ret.clone(),
            },
        )?;
        let onward = DiscoveryAsk {
            hops_left: ask.hops_left - 1,
            ret: Some(route),
            ..ask.clone()
        };
        let mut out = Vec::new();
        for vrc in contacts_in(&vrcs, &position.did, &ask.context) {
            if partner(&vrc, &position.did).0 == from {
                continue;
            }
            let Some((reach, _)) = self.reach(own, &vrc, &position.did).await else {
                continue;
            };
            out.push(message(
                agent,
                position,
                &reach,
                InboxBody::DiscoveryAsk {
                    from: position.did.clone(),
                    ask: onward.clone(),
                },
            )?);
        }
        Ok(out)
    }

    /// The far end, consenting: an open offer, sealed to the asker's key, in an answer for the
    /// contact that passed the ask on.
    async fn introduce(
        &self,
        agent: &AgentContext,
        position: &DevicePosition,
        to: &Reach,
        ask: &DiscoveryAsk,
    ) -> Result<Vec<DiscoverySealed>, WsRpcError> {
        let offer = self.vrc_offer(agent).await?;
        let plain = serde_json::to_vec(&IntroPlain {
            context: ask.context.clone(),
            offer,
        })
        .map_err(internal)?;
        let sealed = seal_intro(&ask.reply_to, &ask.nonce, &plain, &mut rand::rngs::OsRng)
            .map_err(|e| bad(&format!("discovery: {e}")))?;
        let answer = DiscoveryAnswer {
            nonce: ask.nonce.clone(),
            offers: vec![IntroOffer {
                via_hint: via_hint(&ask.nonce, &position.did),
                sealed,
            }],
            ret: ask.ret.clone(),
        };
        Ok(vec![message(
            agent,
            position,
            to,
            InboxBody::DiscoveryAnswer {
                from: position.did.clone(),
                answer,
            },
        )?])
    }

    /// `route`, signed by this device key and sealed to its own enc key.
    fn seal_route(
        &self,
        agent: &AgentContext,
        position: &DevicePosition,
        route: DiscoveryRoute,
    ) -> Result<String, WsRpcError> {
        let signer = WalletSigner::new(agent).map_err(internal)?;
        let payload = sign_payload(
            position.key.clone(),
            InboxBody::DiscoveryRoute {
                from: position.did.clone(),
                route,
            },
            now(),
            position_of(position),
            &signer,
        )
        .map_err(|e| WsRpcError::internal(e.to_string()))?;
        signer.check().map_err(internal)?;
        let enc = enc_key_of(&position.key).map_err(internal)?;
        seal_to(&enc, &position.did, &position.key_id, &payload)
    }

    /// A hop gets an answer back: opens the route it sealed, checks the sender is a contact of
    /// the route's context and sends the offers on with its own hint. An answer with no offers
    /// goes no further.
    async fn pass_answer(
        &self,
        agent: &AgentContext,
        position: &DevicePosition,
        own: &Held,
        from: &str,
        answer: DiscoveryAnswer,
        ret: &str,
    ) -> Result<Vec<DiscoverySealed>, WsRpcError> {
        let payload = open_for(agent, position, ret)?;
        let lookup = ChainLookup::new().with_trusted(&own.0, own.1);
        let DiscoveryMessage::Route(route) =
            check_discovery_payload(&payload, &position.key, &position.did, &lookup, now())
                .map_err(|e| error(409, format!("discovery-route: {e}")))?
        else {
            return Err(error(409, "discovery-route: the text is no route"));
        };
        if route.nonce != answer.nonce {
            return Err(error(409, "discovery-route: the route is for another ask"));
        }
        if answer.offers.is_empty()
            || self
                .knows(agent, own, &position.did, from, Some(&route.context))
                .await?
                .is_none()
        {
            return Ok(vec![]);
        }
        let Some(upstream) = self
            .knows(
                agent,
                own,
                &position.did,
                &route.upstream,
                Some(&route.context),
            )
            .await?
        else {
            return Ok(vec![]);
        };
        let hint = via_hint(&answer.nonce, &position.did);
        let onward = DiscoveryAnswer {
            nonce: answer.nonce,
            offers: answer
                .offers
                .into_iter()
                .take(MAX_OFFERS)
                .map(|o| IntroOffer {
                    via_hint: hint.clone(),
                    sealed: o.sealed,
                })
                .collect(),
            ret: route.ret,
        };
        Ok(vec![message(
            agent,
            position,
            &upstream,
            InboxBody::DiscoveryAnswer {
                from: position.did.clone(),
                answer: onward,
            },
        )?])
    }

    /// The asker gets an answer: opens each offer with the ask's key.
    async fn open_answer(
        &self,
        agent: &AgentContext,
        position: &DevicePosition,
        from: &str,
        answer: DiscoveryAnswer,
    ) -> Result<DiscoveryReceived, WsRpcError> {
        let agent_did = did_for_context(agent).map_err(internal)?;
        let (secret, context) = {
            let asks = lock(&ASKS);
            let ask = asks
                .get(&answer.nonce)
                .filter(|a| a.agent == agent_did && a.expires > now())
                .ok_or_else(|| error(409, "discovery-no-ask: no open ask has this nonce"))?;
            if !ask.contacts.iter().any(|c| c == from) {
                return Err(error(
                    409,
                    "discovery-not-asked: the answer is from a contact the ask did not go to",
                ));
            }
            (X25519Secret::from(ask.secret), ask.context.clone())
        };
        let hint = via_hint(&answer.nonce, from);
        let vrcs = stored_vrcs(agent).await?;
        let known: Vec<String> = contacts_in(&vrcs, &position.did, &context)
            .iter()
            .map(|v| partner(v, &position.did).0)
            .collect();
        let mut intros = Vec::new();
        for offer in answer.offers.iter().filter(|o| o.via_hint == hint) {
            let Ok(plain) = open_intro(&secret, &answer.nonce, &offer.sealed) else {
                continue;
            };
            let Ok(plain) = serde_json::from_slice::<IntroPlain>(&plain) else {
                continue;
            };
            // Not this person, and not someone already known in this context.
            if plain.context != context
                || plain.offer.did == position.did
                || known.contains(&plain.offer.did)
            {
                continue;
            }
            intros.push(DiscoveryIntro {
                nonce: answer.nonce.clone(),
                via: from.to_string(),
                context: plain.context,
                offer: plain.offer,
            });
        }
        Ok(DiscoveryReceived {
            out: vec![],
            intros,
        })
    }
}

/// `body` signed by this agent's device key and sealed to `to`.
fn message(
    agent: &AgentContext,
    position: &DevicePosition,
    to: &Reach,
    body: InboxBody,
) -> Result<DiscoverySealed, WsRpcError> {
    let signer = WalletSigner::new(agent).map_err(internal)?;
    let payload = sign_payload(to.sign.clone(), body, now(), position_of(position), &signer)
        .map_err(|e| WsRpcError::internal(e.to_string()))?;
    signer.check().map_err(internal)?;
    Ok(DiscoverySealed {
        to: to.did.clone(),
        sealed: seal_to(&to.enc, &to.did, &to.key_id, &payload)?,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::identity::cache::tests::accept_signed;
    use crate::identity::record::tests::Bound;
    use crate::identity::types::{VrcProposeParams, VrcReceiveParams};
    use std::sync::atomic::Ordering;

    /// Three executors in a line, each over a store that is down, so every log an executor reads
    /// is the one in its cache: A knows the log of B; B those of A and C; C that of B.
    struct Line {
        a: Bound,
        b: Bound,
        c: Bound,
    }

    fn did(x: &Bound) -> String {
        x.log.chain().state().did.clone()
    }

    async fn line(seed: u8) -> Line {
        let (a, b, c) = (
            Bound::new(seed).await,
            Bound::new(seed + 1).await,
            Bound::new(seed + 2).await,
        );
        for x in [&a, &b, &c] {
            x.store.store_down.store(true, Ordering::SeqCst);
        }
        accept_signed(&a.service.cache, &b.log.events).await;
        accept_signed(&b.service.cache, &a.log.events).await;
        accept_signed(&b.service.cache, &c.log.events).await;
        accept_signed(&c.service.cache, &b.log.events).await;
        Line { a, b, c }
    }

    /// `x` offers, `y` proposes, both receive: the credential of `x` and `y` in `context`.
    async fn befriend(x: &Bound, y: &Bound, context: &str) -> Vrc {
        let offer = x.service.vrc_offer(&x.agent).await.unwrap();
        let proposal = y
            .service
            .vrc_propose(
                &y.agent,
                &VrcProposeParams {
                    offer,
                    context: context.into(),
                },
            )
            .await
            .unwrap();
        let answered = x
            .service
            .vrc_receive(
                &x.agent,
                &VrcReceiveParams {
                    sealed: proposal.sealed,
                },
            )
            .await
            .unwrap();
        y.service
            .vrc_receive(
                &y.agent,
                &VrcReceiveParams {
                    sealed: answered.reply.expect("the accept"),
                },
            )
            .await
            .unwrap();
        answered.vrc
    }

    async fn consent(x: &Bound, context: &str, relay: bool, introduce: bool) {
        x.service
            .discovery_set_consent(
                &x.agent,
                &DiscoveryConsent {
                    context: context.into(),
                    relay,
                    introduce,
                },
            )
            .await
            .unwrap();
    }

    /// What the delivery of a message did, for the asserts of a test.
    #[derive(Default)]
    struct Trace {
        intros: Vec<DiscoveryIntro>,
        /// (receiver, how many messages it sent on)
        sent: Vec<(String, usize)>,
    }

    /// Delivers each message to the executor it names, and what that executor sends on, until
    /// none is left: the app's job.
    async fn carry(nodes: &[&Bound], first: Vec<DiscoverySealed>) -> Trace {
        let mut queue: std::collections::VecDeque<_> = first.into();
        let mut trace = Trace::default();
        while let Some(m) = queue.pop_front() {
            let node = nodes
                .iter()
                .find(|n| did(n) == m.to)
                .expect("a message for an executor of the test");
            let got = node
                .service
                .discovery_receive(&node.agent, &DiscoveryReceiveParams { sealed: m.sealed })
                .await
                .unwrap();
            trace.sent.push((m.to, got.out.len()));
            trace.intros.extend(got.intros);
            queue.extend(got.out);
        }
        trace
    }

    async fn ask(x: &Bound, context: &str, hops: u8) -> DiscoveryAsked {
        x.service
            .discovery_ask(
                &x.agent,
                &DiscoveryAskParams {
                    context: context.into(),
                    hops,
                },
            )
            .await
            .unwrap()
    }

    /// The way to send to `x` by hand: its device key, its enc key.
    async fn reach_of(x: &Bound) -> Reach {
        let (position, _) = x.service.own_end(&x.agent).await.unwrap();
        Reach {
            did: position.did.clone(),
            key_id: position.key_id.clone(),
            sign: position.key.clone(),
            enc: enc_key_of(&position.key).unwrap(),
        }
    }

    async fn by_hand(from: &Bound, to: &Bound, body: InboxBody) -> DiscoverySealed {
        let (position, _) = from.service.own_end(&from.agent).await.unwrap();
        message(&from.agent, &position, &reach_of(to).await, body).unwrap()
    }

    /// A knows B, B knows C, each by a credential of two executors; B lets asks pass on and C
    /// lets itself be introduced. A asks for the contacts of its contacts and gets C, by B.
    #[tokio::test]
    async fn a_friend_of_a_friend_is_introduced_through_the_friend() {
        let w = line(111).await;
        befriend(&w.a, &w.b, "neighbours").await;
        befriend(&w.b, &w.c, "neighbours").await;
        consent(&w.b, "neighbours", true, false).await;
        consent(&w.c, "neighbours", false, true).await;

        let asked = ask(&w.a, "neighbours", 1).await;
        assert_eq!(asked.asks.len(), 1);
        assert_eq!(asked.asks[0].to, did(&w.b));
        let trace = carry(&[&w.a, &w.b, &w.c], asked.asks).await;

        // The ask went A to B to C; the answer went C to B to A.
        assert_eq!(
            trace.sent,
            [
                (did(&w.b), 1),
                (did(&w.c), 1),
                (did(&w.b), 1),
                (did(&w.a), 0)
            ]
        );
        assert_eq!(trace.intros.len(), 1);
        let intro = &trace.intros[0];
        assert_eq!(intro.offer.did, did(&w.c));
        assert_eq!(intro.via, did(&w.b));
        assert_eq!(intro.context, "neighbours");
        assert_eq!(intro.nonce, asked.nonce);

        // Only the asker keeps the ask; the middle and the far end keep none.
        assert_eq!(w.a.service.discovery_asks(&w.a.agent).unwrap().len(), 1);
        assert!(w.b.service.discovery_asks(&w.b.agent).unwrap().is_empty());
        assert!(w.c.service.discovery_asks(&w.c.agent).unwrap().is_empty());

        // A takes the offer: the normal exchange makes the credential with C, who agreed first.
        accept_signed(&w.a.service.cache, &w.c.log.events).await;
        accept_signed(&w.c.service.cache, &w.a.log.events).await;
        let proposal =
            w.a.service
                .vrc_propose(
                    &w.a.agent,
                    &VrcProposeParams {
                        offer: intro.offer.clone(),
                        context: intro.context.clone(),
                    },
                )
                .await
                .unwrap();
        let accepted =
            w.c.service
                .vrc_receive(
                    &w.c.agent,
                    &VrcReceiveParams {
                        sealed: proposal.sealed,
                    },
                )
                .await
                .unwrap();
        assert_eq!(accepted.vrc.context, "neighbours");
        assert_eq!(w.c.service.vrcs(&w.c.agent).await.unwrap().len(), 2);
    }

    #[tokio::test]
    async fn a_middle_hop_without_the_relay_consent_passes_nothing_on() {
        let w = line(121).await;
        befriend(&w.a, &w.b, "neighbours").await;
        befriend(&w.b, &w.c, "neighbours").await;
        consent(&w.b, "neighbours", false, true).await;
        consent(&w.c, "neighbours", true, true).await;
        let asked = ask(&w.a, "neighbours", 1).await;
        let trace = carry(&[&w.a, &w.b, &w.c], asked.asks).await;
        assert_eq!(trace.sent, [(did(&w.b), 0)]);
        assert!(trace.intros.is_empty());
    }

    #[tokio::test]
    async fn a_far_end_without_the_introduce_consent_answers_nothing() {
        let w = line(131).await;
        befriend(&w.a, &w.b, "neighbours").await;
        befriend(&w.b, &w.c, "neighbours").await;
        consent(&w.b, "neighbours", true, false).await;
        consent(&w.c, "neighbours", true, false).await;
        let asked = ask(&w.a, "neighbours", 1).await;
        let trace = carry(&[&w.a, &w.b, &w.c], asked.asks).await;
        // B asked C; C said nothing, as a person with no contacts would.
        assert_eq!(trace.sent, [(did(&w.b), 1), (did(&w.c), 0)]);
        assert!(trace.intros.is_empty());
    }

    /// A consent for one context lets nothing pass in another.
    #[tokio::test]
    async fn a_consent_holds_for_its_context_only() {
        let w = line(141).await;
        befriend(&w.a, &w.b, "work").await;
        befriend(&w.b, &w.c, "neighbours").await;
        consent(&w.b, "neighbours", true, true).await;
        consent(&w.c, "neighbours", true, true).await;
        // A has no contact in `neighbours`: the ask goes nowhere.
        assert!(ask(&w.a, "neighbours", 1).await.asks.is_empty());
        // The ask in `work` reaches B, who has no consent for it.
        let asked = ask(&w.a, "work", 1).await;
        let trace = carry(&[&w.a, &w.b, &w.c], asked.asks).await;
        assert_eq!(trace.sent, [(did(&w.b), 0)]);
    }

    /// C answers a person it holds no credential with in the context with nothing, a consent or
    /// not; A can reach C's device (it has C's log), and nobody has to pass the ask on.
    #[tokio::test]
    async fn a_direct_ask_without_a_credential_chain_gets_nothing() {
        let w = line(151).await;
        befriend(&w.b, &w.c, "neighbours").await;
        consent(&w.c, "neighbours", true, true).await;
        accept_signed(&w.c.service.cache, &w.a.log.events).await;
        accept_signed(&w.a.service.cache, &w.c.log.events).await;
        let body = |hops_left| InboxBody::DiscoveryAsk {
            from: did(&w.a),
            ask: DiscoveryAsk {
                context: "neighbours".into(),
                hops_left,
                nonce: bs58::encode([7u8; NONCE_LEN]).into_string(),
                reply_to: x25519_multikey_of(&X25519Secret::from([9u8; 32])),
                ret: None,
            },
        };
        for hops_left in [0, 1] {
            let sealed = by_hand(&w.a, &w.c, body(hops_left)).await;
            let got =
                w.c.service
                    .discovery_receive(
                        &w.c.agent,
                        &DiscoveryReceiveParams {
                            sealed: sealed.sealed,
                        },
                    )
                    .await
                    .unwrap();
            assert!(got.out.is_empty() && got.intros.is_empty());
        }
    }

    /// A hop that gets an answer whose route is not the one it sealed refuses it.
    #[tokio::test]
    async fn a_route_that_is_not_the_hops_own_is_refused() {
        let w = line(161).await;
        befriend(&w.a, &w.b, "neighbours").await;
        befriend(&w.b, &w.c, "neighbours").await;
        // A text sealed to B that is an ask from C: B opens it, and it is no route.
        let ask_text = by_hand(
            &w.c,
            &w.b,
            InboxBody::DiscoveryAsk {
                from: did(&w.c),
                ask: DiscoveryAsk {
                    context: "neighbours".into(),
                    hops_left: 0,
                    nonce: bs58::encode([5u8; NONCE_LEN]).into_string(),
                    reply_to: x25519_multikey_of(&X25519Secret::from([4u8; 32])),
                    ret: None,
                },
            },
        )
        .await;
        let answer = by_hand(
            &w.c,
            &w.b,
            InboxBody::DiscoveryAnswer {
                from: did(&w.c),
                answer: DiscoveryAnswer {
                    nonce: bs58::encode([5u8; NONCE_LEN]).into_string(),
                    offers: vec![],
                    ret: Some(ask_text.sealed),
                },
            },
        )
        .await;
        let refused =
            w.b.service
                .discovery_receive(
                    &w.b.agent,
                    &DiscoveryReceiveParams {
                        sealed: answer.sealed,
                    },
                )
                .await
                .unwrap_err();
        assert_eq!(refused.code, 409);
        assert!(
            refused.message.starts_with("discovery-route"),
            "{}",
            refused.message
        );
    }

    /// The asker opens an answer only from a contact it asked, and for an ask it made.
    #[tokio::test]
    async fn the_asker_takes_answers_only_from_the_contacts_it_asked() {
        let w = line(171).await;
        befriend(&w.a, &w.b, "neighbours").await;
        accept_signed(&w.a.service.cache, &w.c.log.events).await;
        accept_signed(&w.c.service.cache, &w.a.log.events).await;
        let asked = ask(&w.a, "neighbours", 1).await;
        let answer = |nonce: &str| InboxBody::DiscoveryAnswer {
            from: did(&w.c),
            answer: DiscoveryAnswer {
                nonce: nonce.to_string(),
                offers: vec![],
                ret: None,
            },
        };
        let from_c = by_hand(&w.c, &w.a, answer(&asked.nonce)).await;
        let refused =
            w.a.service
                .discovery_receive(
                    &w.a.agent,
                    &DiscoveryReceiveParams {
                        sealed: from_c.sealed,
                    },
                )
                .await
                .unwrap_err();
        assert!(
            refused.message.starts_with("discovery-not-asked"),
            "{}",
            refused.message
        );
        let unknown = by_hand(
            &w.c,
            &w.a,
            answer(&bs58::encode([6u8; NONCE_LEN]).into_string()),
        )
        .await;
        let refused =
            w.a.service
                .discovery_receive(
                    &w.a.agent,
                    &DiscoveryReceiveParams {
                        sealed: unknown.sealed,
                    },
                )
                .await
                .unwrap_err();
        assert!(
            refused.message.starts_with("discovery-no-ask"),
            "{}",
            refused.message
        );
    }

    /// An ask passes 1 to 3 hops; consent is off until set and turns off again.
    #[tokio::test]
    async fn the_hops_are_bounded_and_the_consent_is_off_until_set() {
        let w = line(181).await;
        for hops in [0, MAX_HOPS + 1] {
            let refused =
                w.a.service
                    .discovery_ask(
                        &w.a.agent,
                        &DiscoveryAskParams {
                            context: "x".into(),
                            hops,
                        },
                    )
                    .await
                    .unwrap_err();
            assert_eq!(refused.code, 400);
        }
        assert!(w
            .a
            .service
            .discovery_consents(&w.a.agent)
            .await
            .unwrap()
            .is_empty());
        consent(&w.a, "x", true, false).await;
        consent(&w.a, "y", false, true).await;
        assert_eq!(
            w.a.service.discovery_consents(&w.a.agent).await.unwrap(),
            [
                DiscoveryConsent {
                    context: "x".into(),
                    relay: true,
                    introduce: false
                },
                DiscoveryConsent {
                    context: "y".into(),
                    relay: false,
                    introduce: true
                },
            ]
        );
        consent(&w.a, "x", false, false).await;
        assert_eq!(
            w.a.service.discovery_consents(&w.a.agent).await.unwrap(),
            [DiscoveryConsent {
                context: "y".into(),
                relay: false,
                introduce: true
            }]
        );
        let refused =
            w.a.service
                .discovery_set_consent(
                    &w.a.agent,
                    &DiscoveryConsent {
                        context: String::new(),
                        relay: true,
                        introduce: true,
                    },
                )
                .await
                .unwrap_err();
        assert_eq!(refused.code, 400);
    }
}
