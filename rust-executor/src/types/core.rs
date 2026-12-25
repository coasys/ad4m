use anyhow::{anyhow, Error as AnyError};
use serde::{Deserialize, Deserializer, Serialize};
use std::fmt::Display;
use std::str::FromStr;
use ts_rs::TS;
use url::Url;

use super::domain::{LinkExpressionInput, LinkInput, LinkStatus, PerspectiveInput};
use crate::agent::signatures::verify_or_false;
use crate::secret::Secret;
use regex::Regex;

#[derive(Default, Debug, Deserialize, Serialize, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
pub struct Expression<T> {
    pub author: String,
    pub timestamp: String,
    pub data: T,
    pub proof: ExpressionProof,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, PartialEq, TS)]
#[ts(export)]
pub struct ExpressionProof {
    pub key: String,
    pub signature: String,
    /// One seq of the log that lists the signer's key: the head seq the signer knew. With it,
    /// the signature covers `coasys:link` `{data, timestamp, anchor}`; without it, the old
    /// signed bytes (a device-only key, or a link made before key logs).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(type = "number", optional)]
    pub anchor: Option<u64>,
}

#[derive(Debug, Deserialize, Serialize, Clone, PartialEq, TS)]
pub struct VerifiedExpression<T> {
    pub author: String,
    pub timestamp: String,
    pub data: T,
    pub proof: DecoratedExpressionProof,
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, PartialEq, TS)]
#[ts(export)]
pub struct DecoratedExpressionProof {
    pub key: String,
    pub signature: String,
    /// `true` only when the link counts for logic reads (its verdict is `valid`).
    pub valid: Option<bool>,
    pub invalid: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(type = "number", optional)]
    pub anchor: Option<u64>,
}

impl ExpressionProof {
    /// This proof with the verdict `valid` (`true`: the expression counts).
    pub fn decorated(&self, valid: bool) -> DecoratedExpressionProof {
        DecoratedExpressionProof {
            key: self.key.clone(),
            signature: self.signature.clone(),
            valid: Some(valid),
            invalid: Some(!valid),
            anchor: self.anchor,
        }
    }
}

impl DecoratedExpressionProof {
    /// The signed part of this proof, without the verdict.
    pub fn plain(&self) -> ExpressionProof {
        ExpressionProof {
            key: self.key.clone(),
            signature: self.signature.clone(),
            anchor: self.anchor,
        }
    }
}

impl<T: Serialize> From<Expression<T>> for VerifiedExpression<T> {
    fn from(expr: Expression<T>) -> Self {
        let valid = verify_or_false(&expr, "VerifiedExpression::from");
        VerifiedExpression {
            proof: expr.proof.decorated(valid),
            author: expr.author,
            timestamp: expr.timestamp,
            data: expr.data,
        }
    }
}

/// Deserializes a JSON null or missing value as an empty string.
/// This is needed because link languages (e.g. p-diff-sync) may store null
/// for empty source/target fields, but the Rust type expects String.
fn null_as_empty_string<'de, D>(deserializer: D) -> Result<String, D::Error>
where
    D: Deserializer<'de>,
{
    let opt = Option::<String>::deserialize(deserializer)?;
    Ok(opt.unwrap_or_default())
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct Link {
    pub predicate: Option<String>,
    #[serde(default, deserialize_with = "null_as_empty_string")]
    pub source: String,
    #[serde(default, deserialize_with = "null_as_empty_string")]
    pub target: String,
}

impl From<LinkInput> for Link {
    fn from(input: LinkInput) -> Self {
        Link {
            predicate: input.predicate,
            source: input.source,
            target: input.target,
        }
    }
}

impl Link {
    pub fn normalize(&self) -> Link {
        let predicate = match self.predicate.as_deref() {
            Some("") => None,
            _ => self.predicate.clone(),
        };

        Link {
            predicate,
            source: self.source.clone(),
            target: self.target.clone(),
        }
    }

    /// Validates that source and target are non-empty URIs (RFC 3986 scheme present),
    /// and that predicate, if present, is also a valid URI.
    ///
    /// A valid URI must begin with a scheme: `[a-zA-Z][a-zA-Z0-9+\-._]*:`
    /// (underscore is included as a pragmatic extension for schemes like `smart_literal://`)
    /// Examples: `did:key:alice`, `expression://Qm...`, `smart_literal://content`
    /// Validates that link fields are not empty.
    ///
    /// Note: URI scheme validation was removed to match the original
    /// behavior which accepted bare strings like `"root"` for source/target.
    /// Existing apps (including Flux) rely on this permissive behavior.
    pub fn validate(&self) -> Result<(), AnyError> {
        let link_desc = format!(
            "source='{}', target='{}', predicate='{:?}'",
            self.source, self.target, self.predicate
        );

        if self.source.is_empty() {
            return Err(anyhow!(
                "Link source must not be empty. Link: {}",
                link_desc
            ));
        }
        if self.target.is_empty() {
            return Err(anyhow!(
                "Link target must not be empty. Link: {}",
                link_desc
            ));
        }

        Ok(())
    }
}

#[derive(Debug, Deserialize, Serialize, Clone, PartialEq, TS)]
#[ts(export)]
pub struct LinkExpression {
    pub author: String,
    pub timestamp: String,
    pub data: Link,
    pub proof: ExpressionProof,
    pub status: Option<LinkStatus>,
}

impl TryFrom<LinkExpressionInput> for LinkExpression {
    type Error = AnyError;
    fn try_from(input: LinkExpressionInput) -> Result<Self, Self::Error> {
        let data = Link {
            predicate: input.data.predicate,
            source: input.data.source,
            target: input.data.target,
        }
        .normalize();
        Ok(LinkExpression {
            author: input.author,
            timestamp: input.timestamp,
            data,
            proof: ExpressionProof {
                key: input.proof.key.ok_or(anyhow!("Key is required"))?,
                signature: input.proof.signature.ok_or(anyhow!("Key is required"))?,
                anchor: input.proof.anchor,
            },
            status: input.status,
        })
    }
}

impl LinkExpression {
    pub fn from_input_without_proof(input: LinkExpressionInput) -> Self {
        let data = Link {
            predicate: input.data.predicate,
            source: input.data.source,
            target: input.data.target,
        }
        .normalize();
        LinkExpression {
            author: input.author,
            timestamp: input.timestamp,
            data,
            proof: ExpressionProof::default(),
            status: input.status,
        }
    }

    /// Derive the verdict for this link (`true` only when it authorizes) — the same recipe as
    /// [`DecoratedLinkExpression::compute_proof_valid`], for the plain form whose proof
    /// carries no verdict field at all. Code that hands links across a trust boundary carries
    /// `LinkExpression` precisely so a verdict cannot travel with them; the receiving side
    /// calls this instead of believing anyone.
    pub fn compute_proof_valid(&self) -> bool {
        self.check().verdict.authorizes()
    }

    /// Whether this link's signature holds under its author's `did:key`, over its normalized
    /// form and the bytes its proof names ([`crate::agent::signatures::signature_holds`]).
    /// Reads no log: unlike [`Self::compute_proof_valid`], no revocation, freshness or expiry
    /// enters it.
    pub fn signature_holds(&self) -> bool {
        crate::agent::signatures::signature_holds(&Expression::<Link> {
            author: self.author.clone(),
            timestamp: self.timestamp.clone(),
            data: self.data.normalize(),
            proof: self.proof.clone(),
        })
    }

    /// The verdict of this link and its person ([`crate::identity::check_signed`]).
    /// Normalizing `data` first is not optional: the signature was produced over the
    /// normalized link.
    pub fn check(&self) -> crate::identity::resolver::CheckedLink {
        self.check_entered(None, None)
    }

    /// [`LinkExpression::check`] with what the caller knows of where the link entered the
    /// space against its key's revocation ([`crate::identity::check_signed_entered`]).
    pub fn check_entered(
        &self,
        entered_after_revoke: Option<bool>,
        received_at: Option<u64>,
    ) -> crate::identity::resolver::CheckedLink {
        let link_expr = Expression::<Link> {
            author: self.author.clone(),
            timestamp: self.timestamp.clone(),
            data: self.data.normalize(),
            proof: self.proof.clone(),
        };
        crate::identity::check_signed_entered(&link_expr, entered_after_revoke, received_at)
    }

    /// [`LinkExpression::check_entered`] for the bulk import, judged by what it read about the
    /// file's `signers` ([`crate::identity::check_signed_import`]): an unanchored link from a
    /// signer nothing is known about is `cantCheck`, not `valid`.
    pub fn check_imported(
        &self,
        signers: &crate::identity::resolver::ImportSigners,
        received_at: Option<u64>,
    ) -> crate::identity::resolver::CheckedLink {
        let link_expr = Expression::<Link> {
            author: self.author.clone(),
            timestamp: self.timestamp.clone(),
            data: self.data.normalize(),
            proof: self.proof.clone(),
        };
        crate::identity::check_signed_import(&link_expr, signers, received_at)
    }

    /// [`LinkExpression::check_entered`] for a link this executor signed during the call that
    /// writes it ([`crate::identity::check_signed_own`]): the local write path only, never a
    /// link that arrives already signed.
    pub fn check_own_entered(
        &self,
        entered_after_revoke: Option<bool>,
        received_at: Option<u64>,
    ) -> crate::identity::resolver::CheckedLink {
        let link_expr = Expression::<Link> {
            author: self.author.clone(),
            timestamp: self.timestamp.clone(),
            data: self.data.normalize(),
            proof: self.proof.clone(),
        };
        crate::identity::check_signed_own(&link_expr, entered_after_revoke, received_at)
    }
}

impl From<LinkExpression> for Expression<Link> {
    fn from(expr: LinkExpression) -> Self {
        Expression {
            author: expr.author,
            timestamp: expr.timestamp,
            data: expr.data,
            proof: expr.proof,
        }
    }
}

impl From<Expression<Link>> for LinkExpression {
    fn from(expr: Expression<Link>) -> Self {
        LinkExpression {
            author: expr.author,
            timestamp: expr.timestamp,
            data: expr.data.normalize(),
            proof: expr.proof,
            status: None,
        }
    }
}

#[derive(Default, Debug, Deserialize, Serialize, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct DecoratedLinkExpression {
    pub author: String,
    pub timestamp: String,
    pub data: Link,
    pub proof: DecoratedExpressionProof,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub status: Option<LinkStatus>,
    /// The link's verdict, as this executor judged it. Logic reads count only `valid`;
    /// display reads show `cantCheck` and `flagged` with it, and show `invalid` only with
    /// `includeUnverified: true`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub verdict: Option<crate::identity::verdict::LinkVerdict>,
    /// The `did:scid` the signer's key speaks for (a bot key: its owner), derived from the
    /// signer and the anchor; only on a `valid` link whose signer a log lists. The link itself
    /// never carries it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub person: Option<String>,
    /// `true` when the signer's key is a bot key of `person`'s log (the bot mark): the link
    /// counts for the person, and their bot wrote it. Only beside `person`; derived like it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub by_bot: Option<bool>,
}

impl DecoratedLinkExpression {
    /// Whether this link counts: its stored verdict is `valid`
    /// (`proof.valid == Some(true)` — the same `proofValid` a model query
    /// requires on the reifier). `invalid`, `cantCheck` and `flagged` do not
    /// count. This is the one cut every logic read of stored links makes —
    /// schema discovery, property metadata, action lookup — so no reader
    /// invents a second notion of "counts".
    pub fn counts(&self) -> bool {
        self.proof.valid == Some(true)
    }

    /// Whether this link may decide an authority question — which SDNA action a write runs,
    /// which shape defines a class's actions: it counts and its stored verdict, when it has
    /// one, is `valid` ([`LinkVerdict::authorizes`](crate::identity::verdict::LinkVerdict::authorizes)).
    /// A link no one verified must not grant, revoke or define anything.
    pub fn authorizes(&self) -> bool {
        self.counts() && self.verdict.as_ref().is_none_or(|v| v.authorizes())
    }

    /// Derive the verdict for this link, without touching `self.proof.valid`: `true` only
    /// when it authorizes ([`DecoratedLinkExpression::check`]).
    ///
    /// `proof.valid` is a *read view* over the signature and the signer's log, not a stored
    /// fact, so every place that needs the verdict recomputes it from here rather than
    /// trusting a value someone handed along.
    pub fn compute_proof_valid(&self) -> bool {
        self.check().verdict.authorizes()
    }

    /// The verdict of this link and its person, from the signature and the executor's key map
    /// ([`crate::identity::check_signed`]). Normalizing `data` first is not optional: the
    /// signature was produced over the normalized link, so verifying the raw form reports a
    /// valid link as invalid.
    pub fn check(&self) -> crate::identity::resolver::CheckedLink {
        self.check_with(crate::identity::check_signed)
    }

    fn check_with(
        &self,
        check: impl FnOnce(&Expression<Link>) -> crate::identity::resolver::CheckedLink,
    ) -> crate::identity::resolver::CheckedLink {
        let link_expr = Expression::<Link> {
            author: self.author.clone(),
            timestamp: self.timestamp.clone(),
            data: self.data.normalize(),
            proof: self.proof.plain(),
        };
        check(&link_expr)
    }

    /// Sets `proof.valid`, the verdict, the person and the bot mark from [`DecoratedLinkExpression::check`].
    pub fn verify_signature(&mut self) {
        let checked = self.check();
        self.set_judgement(checked);
    }

    /// [`DecoratedLinkExpression::verify_signature`] for a link this executor's own agent signs
    /// in the call that carries it ([`crate::identity::check_signed_own`]): a signal the
    /// executor signs and routes to its own agents. Never for a link that arrives signed.
    pub fn verify_signature_own(&mut self) {
        let checked = self.check_with(|expr| crate::identity::check_signed_own(expr, None, None));
        self.set_judgement(checked);
    }

    fn set_judgement(&mut self, checked: crate::identity::resolver::CheckedLink) {
        let valid = checked.verdict.counts();
        self.proof.valid = Some(valid);
        self.proof.invalid = Some(!valid);
        self.verdict = Some(checked.verdict);
        self.by_bot = checked.by_bot.then_some(true);
        self.person = checked.person;
    }
}

impl DecoratedLinkExpression {
    /// A link this executor's own agent signs in the call that carries it, judged as
    /// [`DecoratedLinkExpression::verify_signature_own`] judges it: the verdict a signal made of
    /// it later verifies to, whatever the age of its log's last confirmation.
    pub fn own(expr: LinkExpression, status: LinkStatus) -> Self {
        Self::judged(expr, status, |expr| {
            crate::identity::check_signed_own(expr, None, None)
        })
    }

    fn judged(
        expr: LinkExpression,
        status: LinkStatus,
        check: impl FnOnce(&Expression<Link>) -> crate::identity::resolver::CheckedLink,
    ) -> Self {
        let mut expr: Expression<Link> = expr.into();
        expr.data = expr.data.normalize();
        let checked = check(&expr);
        DecoratedLinkExpression {
            proof: expr.proof.decorated(checked.verdict.counts()),
            author: expr.author,
            timestamp: expr.timestamp,
            data: expr.data,
            status: Some(status),
            verdict: Some(checked.verdict),
            by_bot: checked.by_bot.then_some(true),
            person: checked.person,
        }
    }
}

impl From<(LinkExpression, LinkStatus)> for DecoratedLinkExpression {
    fn from((expr, status): (LinkExpression, LinkStatus)) -> Self {
        Self::judged(expr, status, crate::identity::check_signed)
    }
}

impl From<DecoratedLinkExpression> for LinkExpression {
    fn from(decorated: DecoratedLinkExpression) -> Self {
        LinkExpression {
            author: decorated.author,
            timestamp: decorated.timestamp,
            data: decorated.data.normalize(),
            proof: decorated.proof.plain(),
            status: decorated.status,
        }
    }
}

/// A stored link, as a removal for `link_mutations`.
impl From<DecoratedLinkExpression> for LinkExpressionInput {
    fn from(link: DecoratedLinkExpression) -> Self {
        LinkExpressionInput {
            author: link.author,
            timestamp: link.timestamp,
            data: link.data.into(),
            proof: super::domain::ExpressionProofInput {
                key: Some(link.proof.key),
                signature: Some(link.proof.signature),
                valid: link.proof.valid,
                invalid: link.proof.invalid,
                anchor: link.proof.anchor,
            },
            status: link.status,
        }
    }
}

impl From<Link> for LinkInput {
    fn from(link: Link) -> Self {
        LinkInput {
            predicate: link.predicate,
            source: link.source,
            target: link.target,
        }
    }
}

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Default, TS)]
#[ts(export)]
pub struct Perspective {
    pub links: Vec<LinkExpression>,
}

impl From<PerspectiveInput> for Perspective {
    fn from(input: PerspectiveInput) -> Self {
        let links = input
            .links
            .into_iter()
            .map(LinkExpression::try_from)
            .filter_map(Result::ok)
            .collect();
        Perspective { links }
    }
}

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
pub struct Neighbourhood {
    pub link_language: String,
    pub meta: Perspective,
}

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
pub struct NeighbourhoodExpression {
    pub author: String,
    pub data: Neighbourhood,
    pub proof: ExpressionProof,
    pub timestamp: String,
}

pub type Address = String;

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
pub struct LanguageRef {
    pub address: Address,
    pub name: String,
}

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
pub struct ExpressionRef {
    pub language: LanguageRef,
    pub expression: Address,
}

impl TryFrom<String> for ExpressionRef {
    type Error = AnyError;

    fn try_from(value: String) -> Result<Self, Self::Error> {
        // Handle both legacy literal:// and new literal: prefix
        let literal_content = value
            .strip_prefix("literal://")
            .or_else(|| value.strip_prefix("literal:"));
        if let Some(content) = literal_content {
            let language_ref = LanguageRef {
                address: "literal".to_string(),
                name: "literal".to_string(),
            };
            return Ok(ExpressionRef {
                language: language_ref,
                expression: content.to_string(),
            });
        }

        let uri_regexp = Regex::new(r"^([^:^\s]+):\/\/([\s\S]+)$").unwrap();
        if let Some(uri_captures) = uri_regexp.captures(&value) {
            if uri_captures.len() == 3 {
                let language = uri_captures.get(1).unwrap().as_str().to_string();
                let expression = uri_captures.get(2).unwrap().as_str().to_string();

                let language_ref = LanguageRef {
                    address: language,
                    name: "".to_string(), // Assuming name is not provided in the URI
                };

                return Ok(ExpressionRef {
                    language: language_ref,
                    expression,
                });
            }
        }

        let did_regexp = Regex::new(r"^did:([^\s]+)$").unwrap();
        if let Some(did_captures) = did_regexp.captures(&value) {
            if did_captures.len() == 2 {
                let language_ref = LanguageRef {
                    address: "did".to_string(),
                    name: "".to_string(), // Assuming name is not provided in the DID
                };

                return Ok(ExpressionRef {
                    language: language_ref,
                    expression: value,
                });
            }
        }

        Err(anyhow!(
            "Couldn't parse string as expression URL or DID: {}",
            value
        ))
    }
}

impl Display for ExpressionRef {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if self.language.address == "did" {
            write!(f, "{}", self.expression)
        } else {
            write!(f, "{}://{}", self.language.address, self.expression)
        }
    }
}

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
pub struct PerspectiveDiff {
    pub additions: Vec<LinkExpression>,
    pub removals: Vec<LinkExpression>,
}

impl PerspectiveDiff {
    pub fn from_additions(additions: Vec<LinkExpression>) -> PerspectiveDiff {
        PerspectiveDiff {
            additions,
            removals: vec![],
        }
    }

    pub fn from_removals(removals: Vec<LinkExpression>) -> PerspectiveDiff {
        PerspectiveDiff {
            additions: vec![],
            removals,
        }
    }

    pub fn from(additions: Vec<LinkExpression>, removals: Vec<LinkExpression>) -> PerspectiveDiff {
        PerspectiveDiff {
            additions,
            removals,
        }
    }

    pub fn empty() -> PerspectiveDiff {
        PerspectiveDiff {
            additions: vec![],
            removals: vec![],
        }
    }
}

/// A notification as the executor stores and fires it. Not serialisable: its webhook
/// credential goes only to the webhook. Results and events carry [`NotificationView`].
#[derive(Debug, Clone)]
pub struct Notification {
    pub id: String,
    pub granted: bool,
    pub description: String,
    pub app_name: String,
    pub app_url: String,
    pub app_icon_path: String,
    pub trigger: String,
    pub perspective_ids: Vec<String>,
    pub webhook_url: String,
    pub webhook_auth: Secret,
    /// The owner's DID: a managed user's, or the main agent's.
    pub owner_did: String,
}

impl Notification {
    /// The notification as its owner and the operator see it.
    pub fn view(&self) -> NotificationView {
        NotificationView {
            id: self.id.clone(),
            granted: self.granted,
            description: self.description.clone(),
            app_name: self.app_name.clone(),
            app_url: self.app_url.clone(),
            app_icon_path: self.app_icon_path.clone(),
            trigger: self.trigger.clone(),
            perspective_ids: self.perspective_ids.clone(),
            webhook_url: self.webhook_url.clone(),
            has_webhook_auth: !self.webhook_auth.is_empty(),
            owner_did: self.owner_did.clone(),
        }
    }

    /// The webhook credential after an update that moves the notification to `webhook_url`
    /// and sends `sent`: a sent value (`""` clears it) replaces the stored one; without one
    /// the stored credential stays, unless it is set and the URL changes.
    pub fn webhook_auth_after_update(
        &self,
        webhook_url: &str,
        sent: Option<Secret>,
    ) -> Result<Secret, WebhookAuthNotResent> {
        match sent {
            Some(sent) => Ok(sent),
            None if self.webhook_auth.is_empty()
                || same_endpoint(&self.webhook_url, webhook_url) =>
            {
                Ok(self.webhook_auth.clone())
            }
            None => Err(WebhookAuthNotResent),
        }
    }

    /// Every field, the credential included, for equality and ordering: the fire path
    /// keys its trigger matches by notification, and an edited credential is another
    /// notification there, as it was before the credential became a [`Secret`]. The
    /// value is read in place and leaves nothing.
    #[allow(clippy::type_complexity)]
    fn ordering_key(
        &self,
    ) -> (
        (&str, bool, &str, &str),
        (&str, &str, &str),
        (&[String], &str),
        (&str, &str),
    ) {
        (
            (&self.id, self.granted, &self.description, &self.app_name),
            (&self.app_url, &self.app_icon_path, &self.trigger),
            (&self.perspective_ids, &self.webhook_url),
            (self.webhook_auth.expose(), &self.owner_did),
        )
    }
}

impl PartialEq for Notification {
    fn eq(&self, other: &Self) -> bool {
        self.cmp(other) == std::cmp::Ordering::Equal
    }
}

impl Eq for Notification {}

impl PartialOrd for Notification {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Notification {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.ordering_key().cmp(&other.ordering_key())
    }
}

/// `runtime.updateNotification` was asked to keep a stored webhook credential while moving
/// the notification to another webhook URL. The credential goes only to the webhook it was
/// set for, so the caller sends it again (or an empty one) with the new URL. A caller's
/// mistake: a bad request.
#[derive(Debug)]
pub struct WebhookAuthNotResent;

impl std::fmt::Display for WebhookAuthNotResent {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(
            "The notification has a stored webhook credential and the webhook URL changed: \
             send webhookAuth again (an empty string for none) to move the notification to \
             another webhook",
        )
    }
}

impl std::error::Error for WebhookAuthNotResent {}

/// Whether `sent` names the same endpoint as `stored`: equal as parsed URLs, or as strings
/// when either does not parse.
pub(crate) fn same_endpoint(stored: &str, sent: &str) -> bool {
    match (Url::parse(stored), Url::parse(sent)) {
        (Ok(stored), Ok(sent)) => stored == sent,
        _ => stored == sent,
    }
}

/// A notification as RPC results and events show it: whether a webhook credential is
/// set, never the credential.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
#[ts(rename = "Notification")]
pub struct NotificationView {
    pub id: String,
    pub granted: bool,
    pub description: String,
    pub app_name: String,
    pub app_url: String,
    pub app_icon_path: String,
    pub trigger: String,
    pub perspective_ids: Vec<String>,
    pub webhook_url: String,
    pub has_webhook_auth: bool,
    /// The owner's DID: a managed user's, or the main agent's.
    pub owner_did: String,
}

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Eq, PartialOrd, Ord, TS)]
#[serde(rename_all = "camelCase")]
pub struct AIPromptExamples {
    pub input: String,
    pub output: String,
}

#[derive(Serialize, Deserialize, Debug, Default, Clone, PartialEq, Eq, PartialOrd, Ord, TS)]
#[serde(rename_all = "camelCase")]
pub struct AITask {
    pub name: String,
    pub task_id: String,
    pub model_id: String,
    pub system_prompt: String,
    pub prompt_examples: Vec<AIPromptExamples>,
    pub meta_data: Option<String>,
    pub created_at: String,
    pub updated_at: String,
}

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
pub struct TriggeredNotification {
    pub notification: NotificationView,
    pub perspective_id: String,
    pub trigger_match: String,
}

/// The `notification-triggered` event: the triggered notification plus the
/// perspective it fired in.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
pub struct NotificationTriggeredEvent {
    pub perspective_uuid: String,
    pub notification: TriggeredNotification,
}

#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
pub enum ModelApiType {
    OpenAi,
    Anthropic,
    Ollama,
}

impl FromStr for ModelApiType {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let s = s.trim_matches('"');
        match s {
            "openai" => Ok(ModelApiType::OpenAi),
            "openAi" => Ok(ModelApiType::OpenAi),
            "OpenAi" => Ok(ModelApiType::OpenAi),
            "OPEN_AI" => Ok(ModelApiType::OpenAi),
            "anthropic" => Ok(ModelApiType::Anthropic),
            "Anthropic" => Ok(ModelApiType::Anthropic),
            "ANTHROPIC" => Ok(ModelApiType::Anthropic),
            "ollama" => Ok(ModelApiType::Ollama),
            "Ollama" => Ok(ModelApiType::Ollama),
            "OLLAMA" => Ok(ModelApiType::Ollama),
            _ => Err(format!("Unknown ModelApiType: {}", s)),
        }
    }
}

#[allow(clippy::to_string_trait_impl)]
impl ToString for ModelApiType {
    fn to_string(&self) -> String {
        match self {
            ModelApiType::OpenAi => "OPEN_AI".to_string(),
            ModelApiType::Anthropic => "ANTHROPIC".to_string(),
            ModelApiType::Ollama => "OLLAMA".to_string(),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Default, TS)]
#[serde(rename_all = "UPPERCASE")]
#[ts(export)]
pub enum ModelType {
    #[default]
    #[serde(alias = "llm", alias = "Llm")]
    Llm,
    #[serde(alias = "embedding", alias = "Embedding")]
    Embedding,
    #[serde(alias = "transcription", alias = "Transcription")]
    Transcription,
    /// Text to speech (`/v1/audio/speech`), served by an endpoint with the speech capability.
    #[serde(alias = "speech", alias = "Speech")]
    Speech,
}

impl Display for ModelType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ModelType::Llm => write!(f, "LLM"),
            ModelType::Embedding => write!(f, "EMBEDDING"),
            ModelType::Transcription => write!(f, "TRANSCRIPTION"),
            ModelType::Speech => write!(f, "SPEECH"),
        }
    }
}

/// A model: one upstream model on one endpoint. The endpoint owns the URL, the key and the
/// protocol; the model names the endpoint, the id the endpoint knows the model by, and what
/// the executor uses it for. Its `name` is what `/v1` clients send and the host-rate key.
#[derive(Debug, Clone, PartialEq)]
pub struct Model {
    pub id: String,
    pub name: String,
    pub model_type: ModelType,
    pub endpoint_id: String,
    pub remote_model: String,
    /// See [`ModelView::native_tools`].
    pub native_tools: Option<bool>,
}

impl Model {
    /// Whether a prompt with tools reaches this model as tool definitions. Otherwise the
    /// caller renders the tools into the prompt and reads the calls back from the text.
    ///
    /// Anthropic and Ollama take tools by default. An OpenAI-shaped server takes them only
    /// when the model says so: llama-server, vLLM and the hosted clones differ per model
    /// and per server flag, and a server that ignores `tools` answers in prose.
    pub fn uses_native_tools(&self, endpoint: &Endpoint) -> bool {
        let protocol = endpoint.kind.protocol();
        crate::ai_service::providers::api_type_supports_native_tools(&protocol)
            && self
                .native_tools
                .unwrap_or(protocol != ModelApiType::OpenAi)
    }

    /// The model as RPC results show it, with where it stands on `endpoint` (`None`: the
    /// endpoint is gone).
    pub fn view(&self, endpoint: Option<&Endpoint>) -> ModelView {
        ModelView {
            id: self.id.clone(),
            name: self.name.clone(),
            model_type: self.model_type.clone(),
            endpoint_id: self.endpoint_id.clone(),
            remote_model: self.remote_model.clone(),
            native_tools: self.native_tools,
            status: match endpoint {
                Some(endpoint) => endpoint.model_status(&self.remote_model),
                None => ModelStatus {
                    state: ModelState::EndpointDown,
                    progress: None,
                    detail: Some("The model's endpoint is gone".to_string()),
                },
            },
        }
    }
}

/// A model as RPC results show it.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
#[ts(rename = "Model")]
pub struct ModelView {
    pub id: String,
    pub name: String,
    pub model_type: ModelType,
    pub endpoint_id: String,
    /// The id the endpoint knows the model by.
    pub remote_model: String,
    /// Whether prompts with tools send them as tool definitions. Unset: yes on Anthropic
    /// and Ollama endpoints, no on an OpenAI-shaped server (see [`Model::uses_native_tools`]).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub native_tools: Option<bool>,
    /// Where the model stands by its endpoint's last health check.
    pub status: ModelStatus,
}

/// What an endpoint is, for discovery and health. The chat wire protocol is
/// [`EndpointKind::protocol`]: llama-server, vLLM, speaches and OpenAI speak the same one
/// and differ only in how they list models.
#[derive(Serialize, Deserialize, Debug, Clone, Copy, PartialEq, Eq, TS)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
pub enum EndpointKind {
    /// `/api/tags`, `/api/show`, `/api/pull`, `/api/delete`, native `/api/chat`.
    Ollama,
    /// `/v1/models`, `/props`.
    LlamaServer,
    /// `/v1/models`.
    Vllm,
    /// api.openai.com and its clones (Groq, OpenRouter, Gemini compat).
    OpenAi,
    Anthropic,
    /// speaches, a Parakeet wrapper, whisper.cpp with `--inference-path`.
    OpenAiAudio,
    /// Anything else that answers `/v1/models`.
    OpenAiCompatible,
}

impl EndpointKind {
    /// The chat wire protocol. Only Ollama and Anthropic are not OpenAI-shaped.
    pub fn protocol(&self) -> ModelApiType {
        match self {
            EndpointKind::Ollama => ModelApiType::Ollama,
            EndpointKind::Anthropic => ModelApiType::Anthropic,
            EndpointKind::LlamaServer
            | EndpointKind::Vllm
            | EndpointKind::OpenAi
            | EndpointKind::OpenAiAudio
            | EndpointKind::OpenAiCompatible => ModelApiType::OpenAi,
        }
    }

    /// What an endpoint of this kind serves when its models say nothing more (plan §3.3).
    pub fn default_capabilities(&self) -> Vec<AiCapability> {
        use AiCapability::*;
        match self {
            EndpointKind::OpenAi => vec![Chat, Embeddings, Transcription, Speech],
            EndpointKind::Ollama => vec![Chat, Embeddings],
            EndpointKind::OpenAiAudio => vec![Transcription],
            EndpointKind::Anthropic
            | EndpointKind::LlamaServer
            | EndpointKind::Vllm
            | EndpointKind::OpenAiCompatible => vec![Chat],
        }
    }
}

/// What an endpoint or one of its models can do.
#[derive(Serialize, Deserialize, Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, TS)]
#[serde(rename_all = "camelCase")]
pub enum AiCapability {
    Chat,
    Embeddings,
    Transcription,
    Speech,
}

impl From<&ModelType> for AiCapability {
    fn from(model_type: &ModelType) -> Self {
        match model_type {
            ModelType::Llm => AiCapability::Chat,
            ModelType::Embedding => AiCapability::Embeddings,
            ModelType::Transcription => AiCapability::Transcription,
            ModelType::Speech => AiCapability::Speech,
        }
    }
}

/// An upstream model server, as the executor stores and uses it. Not serialisable: it
/// holds the key. RPC results and events carry [`EndpointView`].
#[derive(Debug, Clone)]
pub struct Endpoint {
    pub id: String,
    pub name: String,
    pub kind: EndpointKind,
    pub base_url: Url,
    /// Empty: no key.
    pub api_key: Secret,
    /// Probed when added without any, else the operator's. A health check adds what the
    /// models it lists do; it removes nothing.
    pub capabilities: Vec<AiCapability>,
    /// Ceiling for Ollama's `num_ctx` on every model it serves.
    pub max_num_ctx: Option<u32>,
    /// See [`EndpointView::request_timeout_secs`].
    pub request_timeout_secs: Option<u32>,
    /// See [`EndpointView::max_concurrent`].
    pub max_concurrent: Option<u32>,
    /// See [`EndpointView::managed`].
    pub managed: bool,
    pub health: EndpointHealth,
}

impl Endpoint {
    /// Where `remote_model` stands on this endpoint by its last health check: down when
    /// the endpoint is, missing when it answered and did not list the model (Ollama lists
    /// `m` as `m:latest`), unknown before a check. Carries no detail of the endpoint's:
    /// managed users read model statuses, and the endpoint's health names its URL
    /// (`ai.endpoints`, the operator's, has it).
    pub fn model_status(&self, remote_model: &str) -> ModelStatus {
        let served = || {
            self.health.served_models.iter().any(|served| {
                served == remote_model || served.strip_suffix(":latest") == Some(remote_model)
            })
        };
        let state = match self.health.state {
            EndpointState::Unknown => ModelState::Unknown,
            EndpointState::Unreachable | EndpointState::Unauthorized => ModelState::EndpointDown,
            EndpointState::Reachable if served() => ModelState::Ready,
            EndpointState::Reachable => ModelState::Missing,
        };
        ModelStatus {
            state,
            progress: None,
            detail: None,
        }
    }

    /// The endpoint as a client sees it: whether a key is set, never the key.
    pub fn view(&self) -> EndpointView {
        EndpointView {
            id: self.id.clone(),
            name: self.name.clone(),
            kind: self.kind,
            base_url: self.base_url.clone(),
            has_api_key: !self.api_key.is_empty(),
            capabilities: self.capabilities.clone(),
            max_num_ctx: self.max_num_ctx,
            request_timeout_secs: self.request_timeout_secs,
            max_concurrent: self.max_concurrent,
            managed: self.managed,
            health: self.health.clone(),
        }
    }
}

#[cfg(test)]
impl Endpoint {
    /// An endpoint of `kind` at `base_url`, never checked, serving what its kind serves.
    pub fn for_test(name: &str, kind: EndpointKind, base_url: &str, api_key: &str) -> Endpoint {
        Endpoint {
            id: uuid::Uuid::new_v4().to_string(),
            name: name.to_string(),
            kind,
            base_url: Url::parse(base_url).expect("a test endpoint URL parses"),
            api_key: Secret::new(api_key),
            capabilities: kind.default_capabilities(),
            max_num_ctx: None,
            request_timeout_secs: None,
            max_concurrent: None,
            managed: false,
            health: EndpointHealth::default(),
        }
    }
}

/// An endpoint as RPC results show it.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
#[ts(rename = "AiEndpoint")]
pub struct EndpointView {
    pub id: String,
    pub name: String,
    pub kind: EndpointKind,
    pub base_url: Url,
    pub has_api_key: bool,
    pub capabilities: Vec<AiCapability>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub max_num_ctx: Option<u32>,
    /// How long a request to this endpoint may take, queueing included. Unset: 300 s for
    /// chat `/v1` forwards, 600 s for chat the executor answers, 60 s for embeddings, 120 s
    /// for speech. An OpenAI-protocol chat client uses this value for a stream too. A value
    /// above 600 s is kept. A stream has no second timer in `within_endpoint_limits`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub request_timeout_secs: Option<u32>,
    /// At most this many requests to this endpoint at once; the rest queue. Unset: no limit.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub max_concurrent: Option<u32>,
    /// The executor's own local AI runs this server (`ai.localInstall`): its URL, key and
    /// models follow the supervisor, `ai.updateEndpoint` and `ai.removeEndpoint` refuse it,
    /// and its health is the supervisor's liveness check. `ai.localRemove` removes it.
    #[serde(default)]
    pub managed: bool,
    pub health: EndpointHealth,
}

/// The last health check of an endpoint.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, Default, TS)]
#[serde(rename_all = "camelCase")]
pub struct EndpointHealth {
    pub state: EndpointState,
    /// Unix milliseconds.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(type = "number")]
    pub checked_at: Option<i64>,
    /// The upstream's reason, with the endpoint's key scrubbed out.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub detail: Option<String>,
    /// The model ids the last check listed.
    pub served_models: Vec<String>,
}

#[derive(Serialize, Deserialize, Debug, Clone, Copy, PartialEq, Eq, Default, TS)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
pub enum EndpointState {
    #[default]
    Unknown,
    Reachable,
    Unauthorized,
    Unreachable,
}

/// A server found on a loopback port by `ai.detectEndpoints`. Nothing is saved.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
pub struct DetectedEndpoint {
    pub kind: EndpointKind,
    pub base_url: Url,
    pub capabilities: Vec<AiCapability>,
    pub served_models: Vec<String>,
}

/// What `ai.detectEndpoints` found: the model servers, and what every probe of one
/// `host:port` saw — so an operator looking at an empty list sees a refused or a
/// CORS-blocked port instead of nothing.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
pub struct EndpointScan {
    /// The model servers that answered, one per port and kind. Nothing is saved.
    pub endpoints: Vec<DetectedEndpoint>,
    /// What each probed `host:port` answered at the transport level, in probe order.
    pub probes: Vec<EndpointProbe>,
}

/// What one probe of a loopback `host:port` saw.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
pub struct EndpointProbe {
    /// The probed base URL (`http://host:port`).
    pub base_url: Url,
    pub state: EndpointProbeState,
}

/// What came back on one probed port.
#[derive(Serialize, Deserialize, Debug, Clone, Copy, PartialEq, Eq, TS)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
pub enum EndpointProbeState {
    /// An HTTP answer came back. A model server's probe is also in `endpoints`; any
    /// other service's is not.
    Answered,
    /// The connection was refused: nothing listens on the port.
    Refused,
    /// Something listens but the caller may not read the answer: the web executor's
    /// probe that a server CORS-refuses (told from a dead port by a `no-cors` probe's
    /// opaque answer). A native executor never produces it — outside a browser there
    /// is no CORS.
    Blocked,
    /// The port took the connection but answered nothing inside the probe timeout.
    Silent,
}

/// One model an endpoint lists.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
pub struct DiscoveredModel {
    pub id: String,
    /// What the endpoint says the model does, or a guess from its id where it says nothing.
    pub capabilities: Vec<AiCapability>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub context_length: Option<u32>,
}

/// Where an upstream model stands.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
pub struct ModelStatus {
    pub state: ModelState,
    /// 0..100, only while `PULLING`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub progress: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub detail: Option<String>,
}

#[derive(Serialize, Deserialize, Debug, Clone, Copy, PartialEq, Eq, TS)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
pub enum ModelState {
    /// The endpoint has not been checked yet.
    Unknown,
    Ready,
    Missing,
    Pulling,
    EndpointDown,
}

/// The `model-status` event: an upstream model on one endpoint, e.g. while `ai.pullModel`
/// downloads it. A model names it by its `endpointId` and `remoteModel`.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
pub struct ModelStatusEvent {
    pub endpoint_id: String,
    pub remote_model: String,
    pub status: ModelStatus,
}

/// The `ai-endpoint-status` event: an endpoint's health or capabilities changed.
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
pub struct AiEndpointStatusEvent {
    pub endpoint_id: String,
    pub health: EndpointHealth,
    pub capabilities: Vec<AiCapability>,
}

// Internal User struct - NOT exposed via REST API
// Contains sensitive data like password_hash that should never be returned to clients
#[derive(Default, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct User {
    /// The managed agent that owns the account: the account's key.
    pub did: String,
    /// The login name; `None` for an account that signs in with a key.
    pub email: Option<String>,
    #[serde(skip_serializing)]
    pub password_hash: Option<String>, // Argon2id hash - never serialize or expose
    pub last_seen: Option<i64>,
}

// Custom Debug implementation that redacts password_hash
impl std::fmt::Debug for User {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("User")
            .field("did", &self.did)
            .field("email", &self.email)
            .field("password_hash", &"***redacted***")
            .field("last_seen", &self.last_seen)
            .finish()
    }
}

// Public UserInfo struct - safe to return from public APIs
// Does NOT contain password_hash
#[derive(Default, Debug, Deserialize, Serialize, Clone, TS)]
#[serde(rename_all = "camelCase")]
pub struct UserInfo {
    pub did: String,
    pub email: Option<String>,
    pub last_seen: Option<i64>,
}

#[cfg(test)]
mod notification_tests {
    use super::*;

    fn notification(webhook_auth: &str) -> Notification {
        Notification {
            id: "n".into(),
            granted: true,
            description: String::new(),
            app_name: String::new(),
            app_url: String::new(),
            app_icon_path: String::new(),
            trigger: String::new(),
            perspective_ids: vec![],
            webhook_url: "https://hook.test".into(),
            webhook_auth: webhook_auth.into(),
            owner_did: "did:x".into(),
        }
    }

    // The fire path keys trigger matches by notification, so equality and order still
    // include the credential, as the derived impls did.
    #[test]
    fn equality_and_order_include_the_credential() {
        assert_eq!(notification("a"), notification("a"));
        assert_ne!(notification("a"), notification("b"));
        assert!(notification("a") < notification("b"));
    }

    #[test]
    fn the_view_and_debug_never_carry_the_credential() {
        let n = notification("wh-cred");
        let json = serde_json::to_string(&n.view()).unwrap();
        assert!(!json.contains("wh-cred"), "{json}");
        assert!(json.contains(r#""hasWebhookAuth":true"#), "{json}");
        assert!(!format!("{n:?}").contains("wh-cred"));
        assert!(!notification("").view().has_webhook_auth);
    }
}
