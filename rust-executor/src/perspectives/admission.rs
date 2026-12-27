//! Space admission by proof: who a neighbourhood counts as a member, and how a newcomer becomes
//! one. The design, with what it cannot stop, is `docs-src/identity/space-admission.md`.
//!
//! A neighbourhood's links carry the whole state of admission, so every member executor derives
//! the same answer from the same links:
//!
//! * the **rule** is a link `admission://rule -[admission://rule]-> literal:json:<AdmissionRule>`
//!   the neighbourhood's creator (the author of its expression) signed; the latest one wins;
//! * the **root member** is the person (`did:scid`) behind the creator's rule link;
//! * a **member** is the root, or a person named by an admission link
//!   `admission://members -[admission://admitted]-> <did:scid>` a member signed.
//!
//! Where a link language hands this executor a diff, [`PerspectiveInstance::retain_members`]
//! drops every addition whose person is not a member while the rule is `vouches`. A joiner can
//! still read the neighbourhood (it holds the URL); what it cannot do is make a member
//! executor keep its links.
//!
//! A newcomer asks a member with `neighbourhood.requestAdmission`. The request travels as a
//! signal of the link language, sealed to the member's `did:key`, so the credentials (VRCs) it
//! shows never enter a link store and the relay sees only ciphertext:
//!
//! ```text
//! newcomer                                 member (online)
//!   signal [admission://request: sealed{nonce, url, vrcs}] ──►
//!                                           count_vouches (identity/vouches.rs)
//!                                           admitted: link admission://admitted ─► the space
//!   ◄── signal [admission://reply: sealed{nonce, admitted, reason}]
//! ```

use std::collections::{HashMap, HashSet};
use std::sync::Mutex;
use std::time::Duration;

use once_cell::sync::Lazy;
use serde::{Deserialize, Serialize};
use tokio::sync::oneshot;
use ts_rs::TS;

use super::perspective_instance::PerspectiveInstance;
use crate::agent::sealed_box::{open_sealed_for_context, seal_to_did, SealedBox};
use crate::agent::{create_signed_expression, did_for_context, AgentContext};
use crate::api::ws_handler::WsRpcError;
use crate::identity::types::Vrc;
use crate::identity::verdict::LinkVerdict;
use crate::types::domain::Perspective as DomainPerspective;
use crate::types::{
    DecoratedLinkExpression, Link, LinkExpression, LinkQuery, LinkStatus, PerspectiveExpression,
};

pub const RULE_SOURCE: &str = "admission://rule";
pub const RULE_PREDICATE: &str = "admission://rule";
pub const MEMBERS_SOURCE: &str = "admission://members";
pub const ADMITTED_PREDICATE: &str = "admission://admitted";
pub const REQUEST_PREDICATE: &str = "admission://request";
pub const REPLY_PREDICATE: &str = "admission://reply";

/// How long a newcomer waits for one member's answer.
const REQUEST_WAIT: Duration = Duration::from_secs(30);

/// Who may join a neighbourhood.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(tag = "kind")]
#[ts(export)]
pub enum AdmissionRule {
    /// Every link counts; a member admits whoever asks.
    #[serde(rename = "open")]
    Open,
    /// A newcomer shows `minCount` relationship credentials (VRC) of `context` from that many
    /// distinct members. `membersOnly` is always `true`: only members' links count.
    #[serde(rename = "vouches")]
    Vouches {
        #[serde(rename = "minCount")]
        min_count: u32,
        context: String,
        #[serde(rename = "membersOnly")]
        members_only: bool,
    },
}

/// The answer of a member to `neighbourhood.requestAdmission`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct AdmissionOutcome {
    pub admitted: bool,
    /// Why, in words: `already-member`, `open`, `vouched`, or the refusal.
    pub reason: String,
}

/// A link as admission reads it: judged `valid`, with the person its signer speaks for.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Seen {
    pub author: String,
    pub person: Option<String>,
    pub timestamp: String,
    pub source: String,
    pub predicate: String,
    pub target: String,
}

impl Seen {
    fn of_stored(link: &DecoratedLinkExpression) -> Option<Seen> {
        link.counts().then(|| Seen {
            author: link.author.clone(),
            person: link.person.clone(),
            timestamp: link.timestamp.clone(),
            source: link.data.source.clone(),
            predicate: link.data.predicate.clone().unwrap_or_default(),
            target: link.data.target.clone(),
        })
    }

    /// Reads the verdict from the key map; the caller filled it
    /// (`crate::identity::prepare_link_signers`).
    fn of_incoming(link: &LinkExpression) -> Option<Seen> {
        let checked = link.check();
        matches!(checked.verdict, LinkVerdict::Valid).then(|| Seen {
            author: link.author.clone(),
            person: checked.person,
            timestamp: link.timestamp.clone(),
            source: link.data.source.clone(),
            predicate: link.data.predicate.clone().unwrap_or_default(),
            target: link.data.target.clone(),
        })
    }

    fn is_rule(&self) -> bool {
        self.source == RULE_SOURCE && self.predicate == RULE_PREDICATE
    }
}

fn json_literal<T: Serialize>(value: &T) -> Result<String, WsRpcError> {
    let json = serde_json::to_string(value).map_err(|e| WsRpcError::internal(e.to_string()))?;
    Ok(format!("literal:json:{}", urlencoding::encode(&json)))
}

fn from_json_literal<T: serde::de::DeserializeOwned>(target: &str) -> Option<T> {
    let encoded = target.strip_prefix("literal:json:")?;
    serde_json::from_str(&urlencoding::decode(encoded).ok()?).ok()
}

/// What the links of a space say: its rule and its members.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(crate) struct Standing {
    pub rule: Option<AdmissionRule>,
    pub members: HashSet<String>,
}

/// The standing of a space whose creator signs as `creator` (a `did:key`), from `seen`.
pub(crate) fn standing(creator: &str, seen: &[Seen]) -> Standing {
    let latest = seen
        .iter()
        .filter(|l| l.is_rule() && l.author == creator)
        .filter_map(|l| Some((l, from_json_literal::<AdmissionRule>(&l.target)?)))
        .max_by(|(a, _), (b, _)| a.timestamp.cmp(&b.timestamp));
    let Some((link, rule)) = latest else {
        return Standing::default();
    };
    let mut members: HashSet<String> = link.person.iter().cloned().collect();
    let admissions: Vec<&Seen> = seen
        .iter()
        .filter(|l| l.source == MEMBERS_SOURCE && l.predicate == ADMITTED_PREDICATE)
        .collect();
    loop {
        let before = members.len();
        for admission in &admissions {
            if admission
                .person
                .as_ref()
                .is_some_and(|p| members.contains(p))
            {
                members.insert(admission.target.clone());
            }
        }
        if members.len() == before {
            break;
        }
    }
    Standing {
        rule: Some(rule),
        members,
    }
}

/// For each of `incoming` (`None`: not judged `valid`), whether a member executor keeps it.
/// Everything stays while the rule is absent or `open`. Under `vouches` only a link of a member
/// stays, and the creator's rule links.
pub(crate) fn keep_flags(creator: &str, stored: &[Seen], incoming: &[Option<Seen>]) -> Vec<bool> {
    let mut all = stored.to_vec();
    all.extend(incoming.iter().flatten().cloned());
    let standing = standing(creator, &all);
    let enforced = matches!(
        standing.rule,
        Some(AdmissionRule::Vouches {
            members_only: true,
            ..
        })
    );
    incoming
        .iter()
        .map(|link| match link {
            _ if !enforced => true,
            None => false,
            Some(l) if l.is_rule() => l.author == creator,
            Some(l) => l
                .person
                .as_ref()
                .is_some_and(|p| standing.members.contains(p)),
        })
        .collect()
}

#[derive(Serialize, Deserialize)]
struct Request {
    v: u8,
    nonce: String,
    url: String,
    vrcs: Vec<Vrc>,
}

#[derive(Serialize, Deserialize)]
struct Reply {
    v: u8,
    nonce: String,
    admitted: bool,
    reason: String,
}

struct Pending {
    admitter: String,
    reply: oneshot::Sender<Reply>,
}

/// The requests this executor waits an answer for, by nonce.
static PENDING: Lazy<Mutex<HashMap<String, Pending>>> = Lazy::new(Default::default);

fn pending() -> std::sync::MutexGuard<'static, HashMap<String, Pending>> {
    PENDING.lock().unwrap_or_else(|e| e.into_inner())
}

/// A signal of one link the agent of `context` signed, and sealed to `to` (a `did:key`).
fn sealed_signal<T: Serialize>(
    predicate: &str,
    body: &T,
    to: &str,
    context: &AgentContext,
) -> Result<PerspectiveExpression, WsRpcError> {
    let plain = serde_json::to_vec(body).map_err(|e| WsRpcError::internal(e.to_string()))?;
    let sealed =
        seal_to_did(to, &plain).map_err(|e| WsRpcError::bad_request(format!("admission: {e}")))?;
    let link = Link {
        source: "admission://signal".to_string(),
        predicate: Some(predicate.to_string()),
        target: json_literal(&sealed)?,
    };
    let signed: LinkExpression = create_signed_expression(link.normalize(), context)
        .map_err(|e| WsRpcError::internal(e.to_string()))?
        .into();
    // No `status`: a link language carries a signal's links without one.
    let decorated = DecoratedLinkExpression {
        status: None,
        ..DecoratedLinkExpression::own(signed, LinkStatus::Shared)
    };
    PerspectiveExpression::signed(
        DomainPerspective {
            links: vec![decorated],
        },
        context,
    )
    .map_err(|e| WsRpcError::internal(e.to_string()))
}

/// Whether `signal` is a request or a reply of admission.
pub(crate) fn is_admission_signal(signal: &PerspectiveExpression) -> bool {
    matches!(signal.data.links.as_slice(), [link]
        if matches!(link.data.predicate.as_deref(), Some(REQUEST_PREDICATE | REPLY_PREDICATE)))
}

fn context_of(did: &str) -> AgentContext {
    match did_for_context(&AgentContext::main_agent()) {
        Ok(main) if main == did => AgentContext::main_agent(),
        _ => AgentContext::managed(did.to_string()),
    }
}

impl PerspectiveInstance {
    fn creator(&self) -> Option<String> {
        self.persisted
            .snapshot()
            .neighbourhood
            .map(|expression| expression.author)
    }

    /// The links of the rule and of the admissions this perspective holds, as admission reads
    /// them.
    async fn admission_seen(&self) -> Result<Vec<Seen>, WsRpcError> {
        let mut out = Vec::new();
        for source in [RULE_SOURCE, MEMBERS_SOURCE] {
            let links = self
                .get_links(&LinkQuery {
                    source: Some(source.to_string()),
                    ..Default::default()
                })
                .await
                .map_err(|e| WsRpcError::internal(e.to_string()))?;
            out.extend(links.iter().filter_map(Seen::of_stored));
        }
        Ok(out)
    }

    /// The rule and the members this executor derives from the links it holds.
    pub(crate) async fn admission_standing(&self) -> Result<Standing, WsRpcError> {
        let creator = self
            .creator()
            .ok_or_else(|| WsRpcError::bad_request("admission: not a neighbourhood"))?;
        Ok(standing(&creator, &self.admission_seen().await?))
    }

    /// Drops from `additions` every link a member executor refuses (see [`keep_flags`]). Reads
    /// two sources of the store, and nothing else, when the diff comes to a neighbourhood.
    pub(crate) async fn retain_members(&self, additions: &mut Vec<LinkExpression>) {
        let Some(creator) = self.creator() else {
            return;
        };
        let stored = match self.admission_seen().await {
            Ok(stored) => stored,
            Err(e) => {
                log::warn!(
                    "admission: reading the rule failed ({}); keeping the diff",
                    e.message
                );
                return;
            }
        };
        let incoming: Vec<Option<Seen>> = additions.iter().map(Seen::of_incoming).collect();
        let keep = keep_flags(&creator, &stored, &incoming);
        let mut flags = keep.iter();
        additions.retain(|link| {
            let kept = *flags.next().unwrap_or(&true);
            if !kept {
                log::info!(
                    "admission: dropping a link of {} that no member vouched for: {} -[{}]-> {}",
                    link.author,
                    link.data.source,
                    link.data.predicate.as_deref().unwrap_or(""),
                    link.data.target
                );
            }
            kept
        });
    }

    /// `neighbourhood.setAdmissionRule`: the creator's rule link. `vouches` needs the creator to
    /// have an identity (the root member is its person).
    pub async fn set_admission_rule(
        &self,
        rule: AdmissionRule,
        context: &AgentContext,
    ) -> Result<(), WsRpcError> {
        let creator = self
            .creator()
            .ok_or_else(|| WsRpcError::bad_request("admission: not a neighbourhood"))?;
        let me = did_for_context(context).map_err(|e| WsRpcError::internal(e.to_string()))?;
        if me != creator {
            return Err(WsRpcError::forbidden(
                "admission: only the creator of the neighbourhood sets its rule",
            ));
        }
        if let AdmissionRule::Vouches {
            min_count,
            context: vouch_context,
            members_only,
        } = &rule
        {
            if *min_count == 0 || vouch_context.is_empty() || !members_only {
                return Err(WsRpcError::bad_request(
                    "admission: vouches needs minCount of 1 or more, a context and membersOnly true",
                ));
            }
            crate::identity::service()?.bound_position(context).await?;
        }
        let link = Link {
            source: RULE_SOURCE.to_string(),
            predicate: Some(RULE_PREDICATE.to_string()),
            target: json_literal(&rule)?,
        };
        let mut this = self.clone();
        this.add_link(link, LinkStatus::Shared, None, context)
            .await
            .map_err(|e| WsRpcError::internal(e.to_string()))?;
        Ok(())
    }

    /// `neighbourhood.requestAdmission`: asks one member after another, the ones online first,
    /// until one answers. `credentials` are the newcomer's, as the app read them from the
    /// identity's private record; the executor keeps none. It sends those of the rule's context
    /// and each member checks every one of them itself.
    pub async fn request_admission(
        &self,
        context: &AgentContext,
        credentials: Vec<Vrc>,
    ) -> Result<AdmissionOutcome, WsRpcError> {
        let handle = self.persisted.snapshot();
        let url = handle
            .shared_url
            .clone()
            .ok_or_else(|| WsRpcError::bad_request("admission: not a neighbourhood"))?;
        let creator = self
            .creator()
            .ok_or_else(|| WsRpcError::bad_request("admission: not a neighbourhood"))?;
        let seen = self.admission_seen().await?;
        let Standing { rule, members } = standing(&creator, &seen);
        let rule = rule.ok_or_else(|| {
            WsRpcError::conflict("admission: no rule has reached this executor yet")
        })?;
        let me = crate::identity::service()?
            .bound_position(context)
            .await?
            .did;
        if members.contains(&me) {
            return Ok(AdmissionOutcome {
                admitted: true,
                reason: "already-member".into(),
            });
        }
        let my_key = did_for_context(context).map_err(|e| WsRpcError::internal(e.to_string()))?;
        let vrcs = match &rule {
            AdmissionRule::Open => Vec::new(),
            AdmissionRule::Vouches {
                context: wanted, ..
            } => credentials
                .into_iter()
                .filter(|v| &v.context == wanted)
                .collect(),
        };

        // The members this executor can reach: the signers of links whose person is a member.
        let stored = self
            .get_links(&LinkQuery::default())
            .await
            .map_err(|e| WsRpcError::internal(e.to_string()));
        let mut candidates: Vec<String> = Vec::new();
        for link in stored?.iter().filter(|l| l.counts()) {
            if link.person.as_ref().is_some_and(|p| members.contains(p))
                && link.author != my_key
                && !candidates.contains(&link.author)
            {
                candidates.push(link.author.clone());
            }
        }
        if candidates.is_empty() {
            return Err(WsRpcError::conflict(
                "admission: no link of a member has reached this executor yet",
            ));
        }
        let online = self.others().await.unwrap_or_default();
        candidates.sort_by_key(|c| !online.contains(c));

        let mut last = "no member answered".to_string();
        for admitter in candidates {
            let nonce = uuid::Uuid::new_v4().simple().to_string();
            let request = Request {
                v: 1,
                nonce: nonce.clone(),
                url: url.clone(),
                vrcs: vrcs.clone(),
            };
            let signal = sealed_signal(REQUEST_PREDICATE, &request, &admitter, context)?;
            let (reply, answer) = oneshot::channel();
            pending().insert(
                nonce.clone(),
                Pending {
                    admitter: admitter.clone(),
                    reply,
                },
            );
            let sent = self.send_signal(admitter.clone(), signal).await;
            let answered = match sent {
                Ok(()) => tokio::time::timeout(REQUEST_WAIT, answer).await,
                Err(e) => {
                    pending().remove(&nonce);
                    last = format!("{admitter} could not be reached: {e}");
                    continue;
                }
            };
            pending().remove(&nonce);
            match answered {
                Ok(Ok(reply)) => {
                    return Ok(AdmissionOutcome {
                        admitted: reply.admitted,
                        reason: reply.reason,
                    })
                }
                _ => last = format!("{admitter} did not answer in time"),
            }
        }
        Err(WsRpcError::conflict(format!("admission: {last}")))
    }

    /// A request or a reply of admission that arrived by signal: a request is answered, a reply
    /// ends the wait of the request it names. A signal that fails a check is dropped.
    pub(crate) async fn handle_admission_signal(&self, signal: PerspectiveExpression) {
        if let Err(why) = self.try_admission_signal(&signal).await {
            log::info!("admission: dropped a signal of {}: {why}", signal.author);
        }
    }

    async fn try_admission_signal(&self, signal: &PerspectiveExpression) -> Result<(), String> {
        // The signal may have been judged before its signer's key log was read, and then its
        // link has no person. Read the logs, then judge it again.
        let _hold = crate::identity::prepare_signers(&signal.signers_to_prepare()).await;
        let mut judged = signal.clone();
        judged.verify_signatures();
        let signal = &judged;
        let [link] = signal.data.links.as_slice() else {
            return Err("it does not hold one link".into());
        };
        if signal.proof.valid != Some(true) || !link.counts() || link.author != signal.author {
            return Err("its signature does not hold".into());
        }
        let sealed: SealedBox =
            from_json_literal(&link.data.target).ok_or("its body is not a sealed box")?;
        let handle = self.persisted.snapshot();
        // The box opens for one of the agents of this executor in the neighbourhood.
        let (context, plain) = super::event_recipients(&handle)
            .into_iter()
            .map(|did| context_of(&did))
            .find_map(|context| {
                open_sealed_for_context(&sealed, &context)
                    .ok()
                    .map(|plain| (context, plain))
            })
            .ok_or("it is not sealed to an agent here")?;
        match link.data.predicate.as_deref() {
            Some(REQUEST_PREDICATE) => {
                let request: Request =
                    serde_json::from_slice(&plain).map_err(|e| format!("bad request: {e}"))?;
                let sender = link.person.clone().ok_or("the sender has no identity")?;
                self.answer_request(request, &signal.author, &sender, &context)
                    .await
            }
            Some(REPLY_PREDICATE) => {
                let reply: Reply =
                    serde_json::from_slice(&plain).map_err(|e| format!("bad reply: {e}"))?;
                let waiting = pending()
                    .remove(&reply.nonce)
                    .ok_or("no request waits for it")?;
                if waiting.admitter != signal.author {
                    pending().insert(reply.nonce.clone(), waiting);
                    return Err("it is not from the member that was asked".into());
                }
                let _ = waiting.reply.send(reply);
                Ok(())
            }
            _ => Err("it is not an admission message".into()),
        }
    }

    /// A member's answer to the request of `sender` (its person), signed by `sender_key`.
    async fn answer_request(
        &self,
        request: Request,
        sender_key: &str,
        sender: &str,
        context: &AgentContext,
    ) -> Result<(), String> {
        let handle = self.persisted.snapshot();
        if handle.shared_url.as_deref() != Some(request.url.as_str()) {
            return Err("it names another neighbourhood".into());
        }
        let Standing { rule, members } = self.admission_standing().await.map_err(|e| e.message)?;
        let service = crate::identity::service().map_err(|e| e.message)?;
        let me = service
            .bound_position(context)
            .await
            .map_err(|e| e.message)?
            .did;
        if !members.contains(&me) {
            return Err("this agent is not a member".into());
        }
        let rule = rule.ok_or("the space has no rule")?;

        let (admitted, reason) = if members.contains(sender) {
            (true, "already-member".to_string())
        } else {
            match &rule {
                AdmissionRule::Open => (true, "open".to_string()),
                AdmissionRule::Vouches {
                    min_count,
                    context: wanted,
                    ..
                } => {
                    let vouches = service
                        .count_vouches(sender, wanted, &members, &request.vrcs)
                        .await
                        .map_err(|e| e.message)?;
                    if vouches.counted.len() >= *min_count as usize {
                        (true, "vouched".to_string())
                    } else {
                        let refused: Vec<String> = vouches
                            .refused
                            .iter()
                            .map(|r| format!("{}: {}", r.vrc, r.reason))
                            .collect();
                        (
                            false,
                            format!(
                                "{} of {} vouches counted ({})",
                                vouches.counted.len(),
                                min_count,
                                refused.join("; ")
                            ),
                        )
                    }
                }
            }
        };
        if admitted && !members.contains(sender) {
            let link = Link {
                source: MEMBERS_SOURCE.to_string(),
                predicate: Some(ADMITTED_PREDICATE.to_string()),
                target: sender.to_string(),
            };
            let mut this = self.clone();
            this.add_link(link, LinkStatus::Shared, None, context)
                .await
                .map_err(|e| e.to_string())?;
        }
        let reply = Reply {
            v: 1,
            nonce: request.nonce,
            admitted,
            reason,
        };
        let signal =
            sealed_signal(REPLY_PREDICATE, &reply, sender_key, context).map_err(|e| e.message)?;
        self.send_signal(sender_key.to_string(), signal)
            .await
            .map_err(|e| e.to_string())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const CREATOR: &str = "did:key:creator";
    const ROOT: &str = "did:scid:coasys:1:root";

    fn link(
        author: &str,
        person: Option<&str>,
        at: u32,
        source: &str,
        predicate: &str,
        target: &str,
    ) -> Seen {
        Seen {
            author: author.into(),
            person: person.map(Into::into),
            timestamp: format!("2026-01-01T00:00:{at:02}.000Z"),
            source: source.into(),
            predicate: predicate.into(),
            target: target.into(),
        }
    }

    fn rule_link(at: u32, rule: &AdmissionRule) -> Seen {
        link(
            CREATOR,
            Some(ROOT),
            at,
            RULE_SOURCE,
            RULE_PREDICATE,
            &json_literal(rule).unwrap(),
        )
    }

    fn admission(by_key: &str, by: &str, at: u32, newcomer: &str) -> Seen {
        link(
            by_key,
            Some(by),
            at,
            MEMBERS_SOURCE,
            ADMITTED_PREDICATE,
            newcomer,
        )
    }

    fn chat(by_key: &str, by: Option<&str>) -> Seen {
        link(
            by_key,
            by,
            30,
            "chat://room",
            "chat://says",
            "literal:string:hi",
        )
    }

    fn vouches() -> AdmissionRule {
        AdmissionRule::Vouches {
            min_count: 3,
            context: "space:one:member".into(),
            members_only: true,
        }
    }

    #[test]
    fn the_rule_wire_form_is_a_tagged_object() {
        assert_eq!(
            serde_json::to_value(vouches()).unwrap(),
            serde_json::json!({"kind":"vouches","minCount":3,"context":"space:one:member","membersOnly":true})
        );
        assert_eq!(
            serde_json::to_value(AdmissionRule::Open).unwrap(),
            serde_json::json!({"kind":"open"})
        );
    }

    #[test]
    fn members_are_the_root_and_the_people_a_member_admitted() {
        let seen = vec![
            rule_link(1, &vouches()),
            admission("did:key:a", ROOT, 2, "did:scid:coasys:1:b"),
            // b is a member now, so b's admission of c counts, in any order of the list.
            admission("did:key:b", "did:scid:coasys:1:b", 3, "did:scid:coasys:1:c"),
            // an outsider's admission does not, and nor does what it would open.
            admission("did:key:x", "did:scid:coasys:1:x", 4, "did:scid:coasys:1:y"),
        ];
        let got = standing(CREATOR, &seen);
        assert_eq!(got.rule, Some(vouches()));
        let expected: HashSet<String> = [ROOT, "did:scid:coasys:1:b", "did:scid:coasys:1:c"]
            .into_iter()
            .map(String::from)
            .collect();
        assert_eq!(got.members, expected);
        let mut reversed = seen.clone();
        reversed.reverse();
        assert_eq!(standing(CREATOR, &reversed), got);
    }

    #[test]
    fn only_the_creators_rule_counts_and_the_latest_wins() {
        let forged = link(
            "did:key:x",
            Some(ROOT),
            9,
            RULE_SOURCE,
            RULE_PREDICATE,
            &json_literal(&AdmissionRule::Open).unwrap(),
        );
        let seen = vec![
            rule_link(1, &AdmissionRule::Open),
            rule_link(2, &vouches()),
            forged,
        ];
        assert_eq!(standing(CREATOR, &seen).rule, Some(vouches()));
        assert_eq!(standing(CREATOR, &[]).rule, None);
    }

    #[test]
    fn nothing_is_refused_without_a_rule_or_under_an_open_rule() {
        let incoming = vec![Some(chat("did:key:x", Some("did:scid:coasys:1:x"))), None];
        assert_eq!(keep_flags(CREATOR, &[], &incoming), vec![true, true]);
        assert_eq!(
            keep_flags(CREATOR, &[rule_link(1, &AdmissionRule::Open)], &incoming),
            vec![true, true]
        );
    }

    #[test]
    fn under_vouches_only_a_members_links_stay() {
        let stored = vec![
            rule_link(1, &vouches()),
            admission("did:key:a", ROOT, 2, "did:scid:coasys:1:b"),
        ];
        let incoming = vec![
            Some(chat("did:key:r", Some(ROOT))),
            Some(chat("did:key:b", Some("did:scid:coasys:1:b"))),
            Some(chat("did:key:x", Some("did:scid:coasys:1:x"))),
            Some(chat("did:key:bot", None)),
            None,
        ];
        assert_eq!(
            keep_flags(CREATOR, &stored, &incoming),
            vec![true, true, false, false, false]
        );
    }

    #[test]
    fn a_member_and_the_link_that_admits_it_may_come_in_one_diff() {
        let stored = vec![rule_link(1, &vouches())];
        let incoming = vec![
            Some(chat("did:key:b", Some("did:scid:coasys:1:b"))),
            Some(admission("did:key:a", ROOT, 2, "did:scid:coasys:1:b")),
        ];
        assert_eq!(keep_flags(CREATOR, &stored, &incoming), vec![true, true]);
    }

    #[test]
    fn an_outsiders_admission_link_and_rule_link_are_refused() {
        let stored = vec![rule_link(1, &vouches())];
        let incoming = vec![
            Some(admission(
                "did:key:x",
                "did:scid:coasys:1:x",
                2,
                "did:scid:coasys:1:x",
            )),
            Some(link(
                "did:key:x",
                Some("did:scid:coasys:1:x"),
                3,
                RULE_SOURCE,
                RULE_PREDICATE,
                &json_literal(&AdmissionRule::Open).unwrap(),
            )),
        ];
        assert_eq!(keep_flags(CREATOR, &stored, &incoming), vec![false, false]);
    }
}
