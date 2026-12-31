use super::core::{
    AIPromptExamples, AITask, DecoratedExpressionProof, DecoratedLinkExpression, Expression, Link,
    ModelType,
};
use crate::agent::capabilities::{AuthInfo, Capability};
use crate::agent::signatures::{verify_or_false, verify_own_or_false};
use crate::secret::Secret;
use anyhow::anyhow;
use anyhow::Error as AnyError;
use serde::{Deserialize, Serialize};
use ts_rs::TS;

/// Who is calling, for one request: the caller's session and the request's cancel token.
/// The RPC socket builds one per connection; REST and the OpenAI-compatible API extract one
/// per request (`api::auth`).
#[derive(Clone)]
pub struct RequestContext {
    /// Per-request cancellation token, populated by the WS RPC dispatcher
    /// when the client may send `request.cancel`.  Handlers that want to
    /// support mid-flight cancellation can clone this and pass it to
    /// cancellation-aware APIs (e.g. `SparqlStore::query_*_cancellable`).
    ///
    /// `None` when the request was constructed outside the WS RPC
    /// dispatcher (e.g. in tests, in REST handlers, or by internal code)
    /// — handlers should treat the absence of a token as "no cancellation
    /// signalling available" and proceed normally.
    pub cancel_token: Option<tokio_util::sync::CancellationToken>,
    /// The caller's session. Handlers take their identity from it.
    pub session: std::sync::Arc<crate::agent::session::Session>,
    /// Id of the WS RPC connection the request arrived on, generated once
    /// per socket. Live queries belong to it and end when it closes. `None`
    /// outside the WS RPC socket (REST, `/api/v1/ws/events`, internal code).
    pub connection_id: Option<String>,
    /// The address the WS RPC connection comes from, as the listener saw it (a proxy's own
    /// address behind a reverse proxy). `None` outside the WS RPC socket, or on a server that
    /// keeps no connect info.
    pub peer: Option<std::net::IpAddr>,
    /// The client's address as the trusted-proxy rule resolves it (`AD4M_TRUSTED_PROXIES`): the
    /// socket peer, or the address a trusted proxy forwards. Rate limits key on it. `None` as
    /// for `peer`.
    pub client_ip: Option<String>,
    /// The connection's running-query slots: a query-running call acquires
    /// one before evaluating and holds it until the evaluation has actually
    /// ended. `None` outside the WS RPC dispatcher — those calls are not
    /// per-connection limited.
    pub query_slots: Option<std::sync::Arc<tokio::sync::Semaphore>>,
    /// The `Origin` header the WS RPC connection opened with, when it had one. `None` outside
    /// the WS RPC socket, and for a client that sends none (a native one).
    pub origin: Option<String>,
}

impl RequestContext {
    /// The context of a caller that presents `token` on a listener with this reach.
    ///
    /// Fails for a token that opens no session: invalid, expired, revoked, a user whose DID
    /// does not load, or any token while the wallet is locked. The caller refuses such a
    /// token where it arrives. An empty token opens a session (the operator or an anonymous
    /// caller).
    pub fn open(
        token: &str,
        admin_credential: &Option<crate::secret::Secret>,
        reach: crate::agent::capabilities::ListenerReach,
    ) -> Result<Self, crate::agent::session::AuthError> {
        let session = crate::agent::session::Session::open(token, admin_credential, reach)?;
        Ok(RequestContext {
            cancel_token: None,
            session: std::sync::Arc::new(session),
            connection_id: None,
            peer: None,
            client_ip: None,
            query_slots: None,
            origin: None,
        })
    }

    /// `Ok` if the session may do `expected`; otherwise the error a refused call reports
    /// (403 at every surface).
    pub fn require(&self, expected: &Capability) -> Result<(), String> {
        self.session.require(expected)
    }

    /// The agent a request acts as: a grant's agent, else the executor's main agent.
    pub fn acts_as(&self) -> crate::agent::AgentContext {
        self.session.acts_as()
    }

    /// The DID of the managed agent the session acts as, if it acts as one: the session of
    /// a user. `None` for the main agent, the operator and anonymous callers.
    pub fn user_did(&self) -> Option<&str> {
        self.session.managed_did()
    }

    /// Whether the caller is the executor's operator: the admin credential, or no token on a
    /// loopback listener of an executor without one. A grant never is, whatever its
    /// capabilities.
    pub fn is_operator(&self) -> bool {
        self.session.is_operator()
    }
}

#[cfg(test)]
impl RequestContext {
    /// A context for `session`, with no token.
    pub(crate) fn for_session(session: crate::agent::session::Session) -> RequestContext {
        RequestContext {
            cancel_token: None,
            session: std::sync::Arc::new(session),
            connection_id: None,
            peer: None,
            client_ip: None,
            query_slots: None,
            origin: None,
        }
    }

    /// A context for `principal` (see `Session::for_test`), with no token.
    pub(crate) fn for_test(principal: crate::agent::session::Principal) -> RequestContext {
        Self::for_session(crate::agent::session::Session::for_test(principal))
    }

    /// The operator's context.
    pub(crate) fn operator_for_test() -> RequestContext {
        Self::for_test(crate::agent::session::Principal::Operator)
    }

    /// A grant on the main agent, limited to `caps`.
    pub(crate) fn app_for_test(caps: Vec<Capability>) -> RequestContext {
        Self::for_session(
            crate::agent::session::Session::for_test(crate::agent::session::Principal::Agent(
                crate::agent::AgentContext::main_agent(),
            ))
            .with_caps(caps),
        )
    }

    /// A grant on the managed agent `did`, limited to `caps`.
    pub(crate) fn user_for_test(did: &str, caps: Vec<Capability>) -> RequestContext {
        Self::for_session(
            crate::agent::session::Session::for_test(crate::agent::session::Principal::Agent(
                crate::agent::AgentContext::managed(did.to_string()),
            ))
            .with_caps(caps)
            .with_did(did),
        )
    }

    /// The same context, arriving on the RPC connection `id`.
    pub(crate) fn on_connection(mut self, id: &str) -> RequestContext {
        self.connection_id = Some(id.to_string());
        self
    }
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct Agent {
    pub did: String,
    pub direct_message_language: Option<String>,
    pub perspective: Option<Perspective>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct AgentSignature {
    pub public_key: String,
    pub signature: String,
}

#[derive(Default, Debug, Serialize, Deserialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct AgentStatus {
    pub did: Option<String>,
    pub did_document: Option<serde_json::Value>,
    pub error: Option<String>,
    pub is_initialized: bool,
    pub is_unlocked: bool,
    /// The `did:scid` the agent's device key speaks for, or `null`. `did` stays the device
    /// `did:key`, so links and profiles keep the author they had.
    #[serde(default)]
    pub identity: Option<String>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct Apps {
    pub auth: AuthInfo,
    pub request_id: String,
    pub revoked: Option<bool>,
    /// Always empty: the executor does not keep app tokens, and an app receives its token
    /// once, from `agent.generateJwt`. The field stays for clients that require it.
    pub token: String,
}

#[derive(Default, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
#[ts(optional_fields)]
pub struct AuthInfoInput {
    pub app_desc: String,
    pub app_domain: String,
    pub app_icon_path: Option<String>,
    pub app_name: String,
    pub app_url: Option<String>,
    pub capabilities: Option<Vec<CapabilityInput>>,
    pub user_did: Option<String>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, PartialEq, Eq, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct CapabilityInput {
    pub can: Vec<String>,
    pub with: ResourceInput,
}

#[derive(Default, Debug, Serialize, Deserialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
// The javascript `Date` as string. pub struct represents date and time as the ISO Date string.
pub struct DateTime(chrono::DateTime<chrono::Utc>);

impl From<DateTime> for chrono::DateTime<chrono::Utc> {
    fn from(val: DateTime) -> Self {
        val.0
    }
}

impl From<chrono::DateTime<chrono::Utc>> for DateTime {
    fn from(date: chrono::DateTime<chrono::Utc>) -> Self {
        DateTime(date)
    }
}

#[derive(Default, Debug, Clone, Serialize, Deserialize, PartialEq, Eq, Hash, TS)]
#[serde(rename_all = "camelCase")]
pub struct EntanglementProof {
    pub device_key: String,
    pub device_key_signed_by_did: String,
    pub device_key_type: String,
    pub did: String,
    pub did_signed_by_device_key: Option<String>,
    pub did_signing_key_id: String,
}

#[derive(Default, Debug, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct EntanglementProofInput {
    pub device_key: String,
    pub device_key_signed_by_did: String,
    pub device_key_type: String,
    pub did: String,
    pub did_signed_by_device_key: String,
    pub did_signing_key_id: String,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct ExceptionInfo {
    pub addon: Option<String>,
    pub message: String,
    pub title: String,
    pub r#type: ExceptionType,
}

#[derive(Default, Debug, Clone, Copy, Serialize, Deserialize, TS)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
pub enum ExceptionType {
    #[serde(alias = "LANGUAGE_IS_NOT_LOADED")]
    LanguageIsNotLoaded = 0,
    #[serde(alias = "EXPRESSION_IS_NOT_VERIFIED")]
    ExpressionIsNotVerified = 1,
    #[serde(alias = "AGENT_IS_UNTRUSTED")]
    AgentIsUntrusted = 2,
    #[default]
    #[serde(alias = "CAPABILITY_REQUESTED")]
    CapabilityRequested = 3,
    #[serde(alias = "INSTALL_NOTIFICATION_REQUEST")]
    InstallNotificationRequest = 4,
}

#[cfg(test)]
mod tests {
    use super::ExceptionType;

    #[test]
    fn exception_type_serializes_in_screaming_snake_case() {
        assert_eq!(
            serde_json::to_string(&ExceptionType::CapabilityRequested).unwrap(),
            "\"CAPABILITY_REQUESTED\""
        );
    }
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
#[ts(optional_fields)]
pub struct ExpressionProofInput {
    pub invalid: Option<bool>,
    pub key: Option<String>,
    pub signature: Option<String>,
    pub valid: Option<bool>,
    /// The seq of the signer's log the link is anchored at (`ExpressionProof::anchor`).
    #[ts(type = "number", optional)]
    pub anchor: Option<u64>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct ExpressionRendered {
    pub author: String,
    pub data: String,
    pub icon: Icon,
    pub language: LanguageRef,
    pub proof: DecoratedExpressionProof,
    pub timestamp: String,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct Icon {
    pub code: Option<String>,
}

#[derive(Default, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct InteractionCall {
    pub name: String,
    pub parameters_stringified: String,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct InteractionMeta {
    pub label: String,
    pub name: String,
    pub parameters: Vec<InteractionParameter>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct InteractionParameter {
    pub name: String,
    pub type_: String,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct LanguageHandle {
    pub address: String,
    pub constructor_icon: Option<Icon>,
    pub icon: Option<Icon>,
    pub name: String,
    pub settings: Option<String>,
    pub settings_icon: Option<Icon>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase", default)]
pub struct LanguageMeta {
    pub address: String,
    #[serde(skip_serializing_if = "String::is_empty")]
    pub author: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    pub name: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub possible_template_params: Option<Vec<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub source_code_link: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub template_applied_params: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub template_source_language_address: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub templated: Option<bool>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
#[ts(optional_fields)]
pub struct LanguageMetaInput {
    pub description: String,
    pub name: String,
    pub possible_template_params: Option<Vec<String>>,
    pub source_code_link: Option<String>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct LanguageLanguageInput {
    pub bundle: String,
    pub meta: LanguageMeta,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct LanguageRef {
    pub address: String,
    pub name: String,
}

#[derive(Debug, Deserialize, Serialize, Clone, TS)]
pub struct Language {
    pub name: String,
}

#[derive(Debug, Default, Deserialize, Serialize, Clone, PartialEq, Eq, Hash, TS)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
#[ts(export)]
pub enum LinkStatus {
    #[default]
    #[serde(alias = "shared")]
    Shared,
    #[serde(alias = "local")]
    Local,
}

//Impl display for LinkStatus
impl std::fmt::Display for LinkStatus {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match *self {
            LinkStatus::Shared => write!(f, "SHARED"),
            LinkStatus::Local => write!(f, "LOCAL"),
        }
    }
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
#[ts(optional_fields)]
pub struct LinkExpressionInput {
    pub author: String,
    pub data: LinkInput,
    pub proof: ExpressionProofInput,
    pub timestamp: String,
    pub status: Option<LinkStatus>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct LinkExpressionUpdated {
    pub new_link: DecoratedLinkExpression,
    pub old_link: DecoratedLinkExpression,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
#[ts(optional_fields)]
pub struct LinkInput {
    pub predicate: Option<String>,
    pub source: String,
    pub target: String,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct LinkQuery {
    pub from_date: Option<DateTime>,
    pub limit: Option<i32>,
    pub predicate: Option<String>,
    pub source: Option<String>,
    pub target: Option<String>,
    pub until_date: Option<DateTime>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct LinkMutations {
    pub additions: Vec<LinkInput>,
    pub removals: Vec<LinkExpressionInput>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct DecoratedPerspectiveDiff {
    pub additions: Vec<DecoratedLinkExpression>,
    pub removals: Vec<DecoratedLinkExpression>,
}

impl DecoratedPerspectiveDiff {
    pub fn from_additions(additions: Vec<DecoratedLinkExpression>) -> DecoratedPerspectiveDiff {
        DecoratedPerspectiveDiff {
            additions,
            removals: vec![],
        }
    }

    pub fn from_removals(removals: Vec<DecoratedLinkExpression>) -> DecoratedPerspectiveDiff {
        DecoratedPerspectiveDiff {
            additions: vec![],
            removals,
        }
    }

    pub fn from(
        additions: Vec<DecoratedLinkExpression>,
        removals: Vec<DecoratedLinkExpression>,
    ) -> DecoratedPerspectiveDiff {
        DecoratedPerspectiveDiff {
            additions,
            removals,
        }
    }
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct Neighbourhood {
    pub link_language: String,
    pub meta: Perspective,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct DecoratedNeighbourhoodExpression {
    pub author: String,
    pub data: Neighbourhood,
    pub proof: DecoratedExpressionProof,
    pub timestamp: String,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct OnlineAgent {
    pub did: String,
    /// Empty when the agent has not set a status: the link language reports
    /// such an agent with a `null` status.
    #[serde(default, deserialize_with = "null_as_default")]
    pub status: PerspectiveExpression,
}

/// Read the list a link language's `telepresenceGetOnlineAgents` answers with.
///
/// p-diff-sync answers `null` for an active agent it cannot reach (`get_agents_status` answers
/// `None` on a network error), and the language puts that `null` into the list. One unreachable
/// peer must not hide every other agent: a `null` entry is dropped.
pub fn parse_online_agents(json: &str) -> Result<Vec<OnlineAgent>, serde_json::Error> {
    let entries: Vec<Option<OnlineAgent>> = serde_json::from_str(json)?;
    let total = entries.len();
    let agents: Vec<OnlineAgent> = entries.into_iter().flatten().collect();
    if agents.len() != total {
        log::debug!(
            "online agents: dropped {} null entries of {}",
            total - agents.len(),
            total
        );
    }
    Ok(agents)
}

fn null_as_default<'de, D, T>(deserializer: D) -> Result<T, D::Error>
where
    D: serde::Deserializer<'de>,
    T: Deserialize<'de> + Default,
{
    Ok(Option::<T>::deserialize(deserializer)?.unwrap_or_default())
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
#[ts(rename = "DecoratedPerspective")]
pub struct Perspective {
    pub links: Vec<DecoratedLinkExpression>,
}

impl Perspective {
    /// The links in their plain form, the wire form a link language keeps: signature, key and
    /// anchor in the proof, no verdict, person, bot flag or validity, and no `status` (p-diff-sync's
    /// zome type has none). A signal's own signature covers exactly this form, so it holds on
    /// whatever the link language carried the links as ([`PerspectiveExpression::signed`],
    /// [`PerspectiveExpression::signature_holds`]).
    pub fn plain(&self) -> crate::types::Perspective {
        crate::types::Perspective {
            links: self
                .links
                .iter()
                .cloned()
                .map(|link| crate::types::LinkExpression {
                    status: None,
                    ..link.into()
                })
                .collect(),
        }
    }

    pub fn verify_link_signatures(&mut self) {
        for link in &mut self.links {
            link.verify_signature();
        }
    }
}

impl From<PerspectiveInput> for Perspective {
    fn from(input: PerspectiveInput) -> Self {
        let links = input
            .links
            .into_iter()
            .map(|link: LinkExpressionInput| DecoratedLinkExpression::try_from(link))
            .filter_map(Result::ok)
            .collect();
        Perspective { links }
    }
}

impl TryFrom<LinkExpressionInput> for DecoratedLinkExpression {
    type Error = AnyError;
    fn try_from(input: LinkExpressionInput) -> Result<Self, Self::Error> {
        let data = Link {
            predicate: input.data.predicate,
            source: input.data.source,
            target: input.data.target,
        };
        Ok(DecoratedLinkExpression {
            author: input.author,
            timestamp: input.timestamp,
            data,
            proof: DecoratedExpressionProof {
                key: input.proof.key.ok_or(anyhow!("Key is required"))?,
                signature: input.proof.signature.ok_or(anyhow!("Key is required"))?,
                valid: input.proof.valid,
                invalid: input.proof.invalid,
                anchor: input.proof.anchor,
            },
            status: input.status,
            verdict: None,
            person: None,
            by_bot: None,
        })
    }
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct PerspectiveExpression {
    pub author: String,
    pub data: Perspective,
    pub proof: DecoratedExpressionProof,
    pub timestamp: String,
}

impl PerspectiveExpression {
    /// The one envelope a signal's signature covers: author, timestamp and the links in their
    /// plain form ([`Perspective::plain`]), whatever verdict or person this executor has put on
    /// them. The sender signs it ([`PerspectiveExpression::signed`]) and the receiver checks it
    /// ([`PerspectiveExpression::signature_holds`], [`PerspectiveExpression::verify_signatures`]).
    pub(crate) fn envelope(&self) -> Expression<crate::types::Perspective> {
        Expression {
            author: self.author.clone(),
            data: self.data.plain(),
            proof: self.proof.plain(),
            timestamp: self.timestamp.clone(),
        }
    }

    /// `data` signed by `context`: the signature covers the links in their plain form, and the
    /// signal keeps them decorated.
    pub fn signed(
        data: Perspective,
        context: &crate::agent::AgentContext,
    ) -> Result<Self, AnyError> {
        let envelope = crate::agent::create_signed_expression(data.plain(), context)?;
        Ok(PerspectiveExpression {
            author: envelope.author,
            data,
            proof: DecoratedExpressionProof {
                key: envelope.proof.key,
                signature: envelope.proof.signature,
                valid: None,
                invalid: None,
                anchor: envelope.proof.anchor,
            },
            timestamp: envelope.timestamp,
        })
    }

    /// Whether the signal's own signature (author and proof over its plain envelope, not the
    /// signatures of its links) holds under the author's `did:key`. Reads no key log, so it
    /// costs no I/O: a signal that fails it is `invalid` whatever any log says, and must not
    /// join the queue of the person it names ([`crate::perspectives::signal_queue`]). It does
    /// not depend on the decoration of the links: one link that holds is no pass.
    pub fn signature_holds(&self) -> bool {
        crate::agent::signatures::signature_holds(&self.envelope())
    }

    /// The `(did:key, anchor)` signers of the signal and of its links whose signature holds:
    /// the ones whose verdict only waits for a key log the key map may not hold yet
    /// ([`crate::identity::prepare_signers`]). A signature that fails is `invalid` whatever any
    /// log says, so it costs no lookup.
    pub fn signers_to_prepare(&self) -> Vec<(String, Option<u64>)> {
        let links: Vec<crate::types::LinkExpression> =
            self.data.links.iter().cloned().map(Into::into).collect();
        let mut signers = crate::identity::signers_to_prepare(&links);
        if self.signature_holds() {
            signers.push((self.author.clone(), self.proof.anchor));
        }
        signers
    }

    /// Whether [`PerspectiveExpression::verify_signatures`] left the signal or one of its
    /// links unverified although a signature holds: its signer's log may be one this executor
    /// has not read yet.
    pub fn awaits_signer_logs(&self) -> bool {
        let verified = self.proof.valid == Some(true)
            && self.data.links.iter().all(|l| l.proof.valid == Some(true));
        !verified && !self.signers_to_prepare().is_empty()
    }

    pub fn verify_signatures(&mut self) {
        self.verify_with(false);
    }

    /// [`PerspectiveExpression::verify_signatures`] for a signal this executor's own agent signed
    /// in the call that routes it to the agents here (`neighbourhood.sendSignal`, the loopback and
    /// local delivery of `neighbourhood.sendBroadcast`): it needs no head the store confirmed
    /// within the window ([`crate::identity::check_signed_own`]), as a link signed by a write
    /// does not. Never for a signal that arrived from a peer.
    pub fn verify_own_signatures(&mut self) {
        self.verify_with(true);
    }

    fn verify_with(&mut self, own: bool) {
        for link in &mut self.data.links {
            if own {
                link.verify_signature_own();
            } else {
                link.verify_signature();
            }
        }

        let perspective_expression = self.envelope();

        let context = "PerspectiveExpression::verify_signatures";
        let valid = if own {
            verify_own_or_false(&perspective_expression, context)
        } else {
            verify_or_false(&perspective_expression, context)
        };

        self.proof.valid = Some(valid);
        self.proof.invalid = Some(!valid);
    }
}

#[derive(Serialize, Deserialize, Debug, Default, Clone, PartialEq, TS)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
pub enum PerspectiveState {
    #[default]
    #[serde(alias = "Private")]
    Private,
    #[serde(alias = "NeighbourhoodCreationInitiated")]
    NeighbourhoodCreationInitiated,
    #[serde(alias = "NeighbourhoodJoinInitiated")]
    NeighbourhoodJoinInitiated,
    #[serde(alias = "LinkLanguageFailedToInstall")]
    LinkLanguageFailedToInstall,
    #[serde(alias = "LinkLanguageInstalledButNotSynced")]
    LinkLanguageInstalledButNotSynced,
    #[serde(alias = "Synced")]
    Synced,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct PerspectiveHandle {
    pub uuid: String,
    pub name: Option<String>,
    pub neighbourhood: Option<DecoratedNeighbourhoodExpression>,
    pub shared_url: Option<String>,
    pub state: PerspectiveState,
    pub owners: Option<Vec<String>>, // List of owner DIDs - supports both single and multi-user ownership
}

impl PerspectiveHandle {
    /// Add a user DID to the owners list
    pub fn add_owner(&mut self, user_did: &str) {
        if self.owners.is_none() {
            self.owners = Some(Vec::new());
        }

        let owners = self.owners.as_mut().unwrap();
        if !owners.contains(&user_did.to_string()) {
            owners.push(user_did.to_string());
        }
    }

    /// Check if a user DID is in the owners list
    pub fn is_owned_by(&self, user_did: &str) -> bool {
        self.owners
            .as_ref()
            .map(|owners| owners.contains(&user_did.to_string()))
            .unwrap_or(false)
    }

    /// Check if this perspective has no owners (unowned)
    pub fn is_unowned(&self) -> bool {
        self.owners
            .as_ref()
            .map(|owners| owners.is_empty())
            .unwrap_or(true)
    }

    /// Get the primary owner (first owner in the list) for backward compatibility
    pub fn get_primary_owner(&self) -> Option<String> {
        self.owners.as_ref()?.first().cloned()
    }

    /// Get all owners
    pub fn get_owners(&self) -> Vec<String> {
        self.owners.clone().unwrap_or_default()
    }

    /// Check if this is a neighbourhood (shared perspective)
    pub fn is_neighbourhood(&self) -> bool {
        self.shared_url.is_some()
    }

    pub fn new(
        uuid: String,
        name: Option<String>,
        neighbourhood: Option<DecoratedNeighbourhoodExpression>,
        shared_url: Option<String>,
        state: PerspectiveState,
    ) -> Self {
        PerspectiveHandle {
            name,
            uuid,
            neighbourhood,
            shared_url,
            state,
            owners: None,
        }
    }

    pub fn new_from_name(name: String) -> Self {
        PerspectiveHandle {
            uuid: uuid::Uuid::new_v4().to_string(),
            name: Some(name),
            neighbourhood: None,
            shared_url: None,
            state: PerspectiveState::Private,
            owners: None,
        }
    }

    pub fn new_with_owner(name: String, owner_did: String) -> Self {
        PerspectiveHandle {
            uuid: uuid::Uuid::new_v4().to_string(),
            name: Some(name),
            neighbourhood: None,
            shared_url: None,
            state: PerspectiveState::Private,
            owners: Some(vec![owner_did]), // Initialize with the owner
        }
    }
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct PerspectiveInput {
    pub links: Vec<LinkExpressionInput>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct PerspectiveUnsignedInput {
    pub links: Vec<LinkInput>,
}

/// A notification to store. Built from the RPC's `NotificationInput`; never serialised,
/// because it holds the webhook credential.
#[derive(Debug, Clone)]
pub struct NotificationInput {
    pub description: String,
    pub app_name: String,
    pub app_url: String,
    pub app_icon_path: String,
    pub trigger: String,
    pub perspective_ids: Vec<String>,
    pub webhook_url: String,
    pub webhook_auth: Secret,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct Resource {
    pub domain: String,
    pub pointers: Vec<String>,
}

#[derive(Default, Debug, Serialize, Deserialize, Clone, PartialEq, Eq, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct ResourceInput {
    pub domain: String,
    pub pointers: Vec<String>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct RuntimeInfo {
    pub ad4m_executor_version: String,
    /// The commit the executor was built from, or nothing when the build could not tell (no git
    /// checkout). Every build between two releases reports one version; this names the build.
    pub ad4m_executor_commit: Option<String>,
    pub is_initialized: bool,
    pub is_unlocked: bool,
    /// Optional executor features a client can test for, e.g. `hostingAutoPayout`
    /// (the `hosting.payout*` RPCs).
    pub features: Vec<String>,
    /// The public universe this executor runs on, with the URLs in use: `name`, `seedHash`,
    /// `holochainBootstrap`, `holochainRelay`, `hostingIndex`, `identityStore`, `linkServer`,
    /// `bootstrapStoreGateway`, `unytTrustedSigners` and, when the seed sets them, `identityServices`, `relayLogin`, `unytBootstrapUrl`,
    /// `unytRelayUrl`, `unytAuthUrl`.
    pub universe: UniverseDescriptor,
}

/// The universe a `runtime.info` answers for: its name, the hash of the bootstrap seed it runs
/// on (what clients key their persistent caches on), and the service URLs in use.
#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct UniverseDescriptor {
    /// `development`, `staging`, `production` or `local`.
    pub name: String,
    /// The canonical hash of the bootstrap seed (`sha256:` of its canonical JSON).
    pub seed_hash: String,
    /// The Holochain bootstrap service URL in use (a configured override included).
    pub holochain_bootstrap: String,
    /// The Holochain relay URL in use (a configured override included).
    pub holochain_relay: String,
    /// The hosting index URL (Unyt host accounts, membrane proofs).
    pub hosting_index: String,
    /// The identity store this executor uses, when the universe names one: its base URL and the
    /// store keys it trusts (`url` is `null` when a configured store names no URL).
    pub identity_store: Option<UniverseIdentityStore>,
    /// The link server URL neighbourhoods share links through.
    pub link_server: String,
    /// The gateway URL the bootstrap store (language bundles) is fetched through.
    pub bootstrap_store_gateway: String,
    /// The base URL (no path) of the universe's identity services, when it has them: the email
    /// check a new identity needs (the page `{identityServices}/email`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub identity_services: Option<String>,
    /// The base URL (no path) of the universe's relay-login service, when it has one: the TURN
    /// logins of vouched identities (`{relayLogin}/v1/login`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub relay_login: Option<String>,
    /// The Unyt signers this universe's `unytJoin` accepts.
    pub unyt_trusted_signers: Vec<String>,
    /// The seed's Unyt bootstrap URL for a non-MainNet signer, when the universe sets one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub unyt_bootstrap_url: Option<String>,
    /// The seed's Unyt relay URL for a non-MainNet signer, when the universe sets one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub unyt_relay_url: Option<String>,
    /// The seed's Unyt auth server URL for a non-MainNet signer, when the universe sets one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub unyt_auth_url: Option<String>,
}

/// A seed's or a setting's identity store: the store's base URL and the keys (bare Ed25519
/// multikeys) its signed heads must carry.
#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct UniverseIdentityStore {
    /// The store's base URL; `null` when no store is configured.
    pub url: Option<String>,
    /// The store keys (multikeys) a signed head must carry.
    pub keys: Vec<String>,
}

/// The values of [`RuntimeInfo::features`].
pub const RUNTIME_FEATURES: &[&str] = &["hostingAutoPayout"];

/// Readiness status returned by the `runtimeReadiness` query.
/// Each field indicates whether a subsystem has completed initialization.
/// Test harnesses should poll this instead of using `sleep()`.
#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct ReadinessStatus {
    /// REST server is accepting requests (always true if you can call this query)
    pub gql_ready: bool,
    /// Holochain conductor is running and connected
    pub holochain_ready: bool,
    /// Agent has been generated/unlocked
    pub agent_initialized: bool,
    /// Languages have been loaded into the language controller
    pub languages_loaded: bool,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct SentMessage {
    pub message: PerspectiveExpression,
    pub recipient: String,
}

// Public UserInfo struct for REST API - only contains non-sensitive fields
// Note: last_seen uses f64 for JSON compatibility
// f64 can safely represent integer timestamps up to 2^53 without precision loss
#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct UserInfo {
    pub email: Option<String>,
    pub did: String,
    pub last_seen: Option<f64>,
}

impl From<crate::types::User> for UserInfo {
    fn from(user: crate::types::User) -> Self {
        UserInfo {
            did: user.did,
            email: user.email,
            last_seen: user.last_seen.map(|ts| ts as f64),
        }
    }
}

impl From<crate::types::UserInfo> for UserInfo {
    fn from(user: crate::types::UserInfo) -> Self {
        UserInfo {
            did: user.did,
            email: user.email,
            last_seen: user.last_seen.map(|ts| ts as f64),
        }
    }
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct UserStatistics {
    /// `None` for an account that has no email.
    pub email: Option<String>,
    pub did: String,
    pub last_seen: Option<DateTime>,
    pub perspective_count: i32,
    pub remaining_credits: String,
    pub free_access: bool,
    pub hot_wallet_address: Option<String>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct HostingUserInfo {
    /// The managed agent that owns the account: the account's key.
    pub did: String,
    /// `None` for an account that has no email.
    pub email: Option<String>,
    pub remaining_credits: String,
    pub hot_wallet_address: Option<String>,
    pub free_access: bool,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct PaymentRequestResult {
    pub success: bool,
    pub message: String,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct ComputeLogEntry {
    pub id: i32,
    /// The agent the entry bills: the DID of a managed agent.
    pub agent_did: String,
    /// The email of the account that owns the agent, when it has one.
    pub email: Option<String>,
    pub timestamp: String,
    pub operation: String,
    pub summary: Option<String>,
    pub cost: f64,
    pub credits_after: f64,
}

#[derive(Default, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct NeighbourhoodSignalFilter {
    pub perspective_uuid: String,
    pub perspective: PerspectiveHandle,
    pub signal: PerspectiveExpression,
    pub recipient: Option<String>, // DID of the recipient agent for this signal
}

/// `link-added` / `link-removed`: one event to all of the perspective's owners.
#[derive(Default, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct PerspectiveLinkEvent {
    pub perspective_uuid: String,
    pub link: DecoratedLinkExpression,
}

/// `link-updated`: one event to all of the perspective's owners.
#[derive(Default, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct PerspectiveLinkUpdatedEvent {
    pub perspective_uuid: String,
    pub new_link: DecoratedLinkExpression,
    pub old_link: DecoratedLinkExpression,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct LinkUpdated {
    pub new_link: DecoratedLinkExpression,
    pub old_link: DecoratedLinkExpression,
}

#[derive(Default, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct PerspectiveStateFilter {
    pub perspective_uuid: String,
    pub state: PerspectiveState,
    pub perspective: PerspectiveHandle,
}

/// An endpoint to add, or the new settings of one (`ai.addEndpoint`, `ai.updateEndpoint`).
#[derive(Debug, Deserialize, Clone, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(rename = "AiEndpointInput", optional_fields)]
pub struct EndpointInput {
    pub name: String,
    pub kind: crate::types::EndpointKind,
    pub base_url: url::Url,
    /// The provider key. Left out on add: no key. Left out on update: the stored key stays,
    /// and the update is refused if `baseUrl` changes too, because a key goes only to the
    /// endpoint it was set for. Empty: no key. Never serialised back out.
    #[ts(as = "Option<String>")]
    pub api_key: Option<Secret>,
    /// Left out: probed from the models the endpoint lists.
    pub capabilities: Option<Vec<crate::types::AiCapability>>,
    pub max_num_ctx: Option<u32>,
    /// How long one `/v1` request to the endpoint may take, queueing included. Left out:
    /// the route's default.
    pub request_timeout_secs: Option<u32>,
    /// At most this many requests to the endpoint at once, at least 1. Left out: no limit.
    pub max_concurrent: Option<u32>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct AIPromptExamplesInput {
    pub input: String,
    pub output: String,
}

impl From<AIPromptExamplesInput> for AIPromptExamples {
    fn from(input: AIPromptExamplesInput) -> AIPromptExamples {
        AIPromptExamples {
            input: input.input,
            output: input.output,
        }
    }
}

impl From<AIPromptExamples> for AIPromptExamplesInput {
    fn from(input: AIPromptExamples) -> AIPromptExamplesInput {
        AIPromptExamplesInput {
            input: input.input,
            output: input.output,
        }
    }
}

/// A model to add, or the new settings of one (`ai.addModel`, `ai.updateModel`): an
/// upstream model on a registered endpoint.
#[derive(Debug, Deserialize, Serialize, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
#[ts(optional_fields)]
pub struct ModelInput {
    pub name: String,
    pub model_type: ModelType,
    pub endpoint_id: String,
    /// The id the endpoint knows the model by (`ai.discoverModels` lists them).
    pub remote_model: String,
    /// Whether prompts with tools send them as tool definitions. Left out: yes on
    /// Anthropic and Ollama endpoints, no on an OpenAI-shaped server.
    pub native_tools: Option<bool>,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
#[ts(optional_fields)]
pub struct AITaskInput {
    pub name: String,
    pub model_id: String,
    pub system_prompt: String,
    pub prompt_examples: Vec<AIPromptExamplesInput>,
    pub meta_data: Option<String>,
}

impl From<AITaskInput> for AITask {
    fn from(input: AITaskInput) -> AITask {
        let created_at = chrono::Utc::now().to_string();
        let updated_at = created_at.clone();

        AITask {
            name: input.name,
            task_id: String::new(),
            model_id: input.model_id,
            system_prompt: input.system_prompt,
            prompt_examples: input
                .prompt_examples
                .into_iter()
                .map(|p| p.into())
                .collect(),
            meta_data: input.meta_data,
            created_at,
            updated_at,
        }
    }
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct PromptOutput {
    pub result: String,
}

#[derive(Default, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct TranscriptionTextFilter {
    pub stream_id: String,
    pub text: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub user_did: Option<String>,
}

#[derive(Debug, Deserialize, Serialize)]
pub enum JsResultType<T>
where
    T: std::fmt::Debug + Serialize + 'static,
{
    Ok(T),
    Error(String),
}

impl<T> JsResultType<T>
where
    T: std::fmt::Debug + Serialize + 'static,
{
    pub fn into_result(self) -> Result<T, String> {
        match self {
            JsResultType::Ok(result) => Ok(result),
            JsResultType::Error(error) => Err(error.clone()),
        }
    }
}

/// `perspective-added` / `perspective-updated`: one event to all of the perspective's owners.
#[derive(Default, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct PerspectiveEvent {
    pub perspective_uuid: String,
    pub perspective: PerspectiveHandle,
}

/// `perspective-removed`: one event to all of the perspective's owners.
#[derive(Default, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct PerspectiveRemovedEvent {
    pub perspective_uuid: String,
    pub uuid: String,
}

#[derive(Debug, serde::Serialize, serde::Deserialize, TS)]
pub struct ImportStats {
    pub total: i32,
    pub imported: i32,
    pub failed: i32,
    pub omitted: i32,
    pub errors: Vec<String>,
}

#[derive(Debug, serde::Serialize, serde::Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct ImportResult {
    pub perspectives: ImportStats,
    pub links: ImportStats,
    pub expressions: ImportStats,
    pub perspective_diffs: ImportStats,
    pub notifications: ImportStats,
    pub ai_endpoints: ImportStats,
    pub models: ImportStats,
    pub default_models: ImportStats,
    pub tasks: ImportStats,
    pub friends: ImportStats,
    pub trusted_agents: ImportStats,
    pub known_link_languages: ImportStats,
    pub users: ImportStats,
}

impl Default for ImportStats {
    fn default() -> Self {
        Self::new()
    }
}

impl ImportStats {
    pub fn new() -> Self {
        Self {
            total: 0,
            imported: 0,
            failed: 0,
            omitted: 0,
            errors: Vec::new(),
        }
    }
}

impl Default for ImportResult {
    fn default() -> Self {
        Self::new()
    }
}

impl ImportResult {
    pub fn new() -> Self {
        Self {
            perspectives: ImportStats::new(),
            links: ImportStats::new(),
            expressions: ImportStats::new(),
            perspective_diffs: ImportStats::new(),
            notifications: ImportStats::new(),
            ai_endpoints: ImportStats::new(),
            models: ImportStats::new(),
            default_models: ImportStats::new(),
            tasks: ImportStats::new(),
            friends: ImportStats::new(),
            trusted_agents: ImportStats::new(),
            known_link_languages: ImportStats::new(),
            users: ImportStats::new(),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, TS)]
pub struct QuerySubscription {
    pub subscription_id: String,
    pub result: String,
}

/// `query-subscription-update`: one change to a live query, delivered only
/// to the connection that opened it, or [`QueryUpdatesLagged`].
#[derive(Debug, Deserialize, Serialize, Clone, PartialEq, TS)]
#[serde(untagged)]
pub enum QuerySubscriptionUpdateEvent {
    Update(Box<QuerySubscriptionUpdate>),
    Lagged(QueryUpdatesLagged),
}

/// The change from revision `revision - 1` to `revision` (see
/// `perspective_instance::subscriptions::result_delta`): model results
/// carry `ids`, `upsert` and `totalCount`; query results carry `added` and
/// `removed` rows; a result that could not be diffed comes whole as
/// `result`.
#[derive(Debug, Default, Deserialize, Serialize, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
pub struct QuerySubscriptionUpdate {
    pub perspective_uuid: String,
    pub uuid: String,
    pub subscription_id: String,
    #[ts(type = "number")]
    pub revision: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub ids: Option<Vec<String>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "Array<any>")]
    pub upsert: Option<Vec<serde_json::Value>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "number")]
    pub total_count: Option<serde_json::Value>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "Array<any>")]
    pub added: Option<Vec<serde_json::Value>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "Array<any>")]
    pub removed: Option<Vec<serde_json::Value>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "any")]
    pub result: Option<serde_json::Value>,
}

/// The socket dropped updates, maybe for any of its live queries: every
/// live query on it must resync.
#[derive(Debug, Deserialize, Serialize, Clone, PartialEq, TS)]
pub struct QueryUpdatesLagged {
    #[ts(type = "true")]
    pub lagged: bool,
}

#[cfg(test)]
mod signal_tests {
    use super::*;
    use crate::identity::cache::tests::{store_key, FakeStore, TestLog};
    use crate::identity::cache::KelCache;
    use crate::identity::resolver::Resolver;
    use ad4m_identity_core::build::Signer;
    use std::sync::Arc;

    /// A telepresence signal signed by a device key of a person whose log this executor has not
    /// read (a tenant of another executor) is unverified by the sync check. It verifies once the
    /// signer's log is read: `prepare_signers` reads it first.
    #[tokio::test]
    async fn a_signal_by_a_device_of_an_unread_log_verifies_after_the_log_is_read() {
        let log = TestLog::new(171);
        let dir = tempfile::tempdir().unwrap();
        let cache = Arc::new(
            KelCache::open(
                dir.path().join("ad4m_db.sqlite"),
                vec![store_key().multikey()],
            )
            .unwrap(),
        );
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let resolver = Arc::new(Resolver::new(cache, store, None, false));

        let key = log.device.key();
        let timestamp = chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
        let data = Perspective { links: vec![] };
        let bytes = crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, 0).unwrap();
        let mut signal = PerspectiveExpression {
            author: format!("did:key:{key}"),
            data,
            proof: DecoratedExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature: hex::encode(log.device.sign(&bytes)),
                valid: None,
                invalid: None,
                anchor: Some(0),
            },
            timestamp,
        };

        signal.verify_signatures();
        assert_eq!(signal.proof.valid, Some(false), "the log is not read yet");
        assert!(signal.awaits_signer_logs());

        crate::identity::with_test_resolver(resolver, async {
            let _hold = crate::identity::prepare_signers(&signal.signers_to_prepare()).await;
            signal.verify_signatures();
        })
        .await;
        assert_eq!(signal.proof.valid, Some(true), "the log is read");
        assert!(!signal.awaits_signer_logs());
    }

    /// A bad signature costs no log read and is not awaited.
    #[test]
    fn a_signal_with_a_bad_signature_awaits_nothing() {
        let log = TestLog::new(172);
        let key = log.device.key();
        let mut signal = PerspectiveExpression {
            author: format!("did:key:{key}"),
            data: Perspective { links: vec![] },
            proof: DecoratedExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature: hex::encode([0u8; 64]),
                valid: None,
                invalid: None,
                anchor: Some(0),
            },
            timestamp: chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true),
        };
        signal.verify_signatures();
        assert_eq!(signal.proof.valid, Some(false));
        assert!(!signal.awaits_signer_logs());
    }
}

#[cfg(test)]
mod online_agent_list_tests {
    use super::parse_online_agents;

    #[test]
    fn a_null_entry_in_the_list_does_not_hide_the_other_agents() {
        let json = r#"[null, {"did": "did:key:zA", "status": null}, null]"#;
        let agents = parse_online_agents(json).expect("a null entry is skipped, not an error");
        assert_eq!(agents.len(), 1);
        assert_eq!(agents[0].did, "did:key:zA");
    }

    #[test]
    fn a_list_of_only_nulls_is_an_empty_list_not_an_error() {
        assert!(parse_online_agents("[null]").unwrap().is_empty());
        assert!(parse_online_agents("[]").unwrap().is_empty());
    }

    #[test]
    fn an_agent_with_a_null_status_is_kept() {
        let agents = parse_online_agents(r#"[{"did": "did:key:zA", "status": null}]"#).unwrap();
        assert_eq!(agents.len(), 1);
    }
}
