//! The message link a direct-message inbox carries, and the messages read back out of one.
//!
//! A message is one link from the recipient, `<recipient DID> ad4m://message
//! literal:json:<PerspectiveExpression>`, whose target is the message as its sender signed it.
//! The sender signs the link too, so the link's author is the message's author. The inbox
//! language seals the link to the recipient; this side builds it and reads it back.

use deno_core::anyhow::{anyhow, bail};
use deno_core::error::AnyError;
use serde_json::Value;

use crate::agent::signatures::verify_or_false;
use crate::agent::{create_signed_expression, AgentContext};
use crate::languages::literal::{literal_decode, literal_encode};
use crate::types::domain::Perspective as DomainPerspective;
use crate::types::{Expression, Link, LinkExpression, PerspectiveExpression, PerspectiveInput};

/// The predicate of a message link (`docs-src/ad4m-social-conventions.md`).
pub const MESSAGE_PREDICATE: &str = "ad4m://message";

/// `perspective` signed by `agent`: the message or status it sends.
pub fn signed_perspective(
    perspective: PerspectiveInput,
    agent: &AgentContext,
) -> Result<PerspectiveExpression, AnyError> {
    let perspective = DomainPerspective::from(perspective);
    Ok(PerspectiveExpression::from(create_signed_expression(
        perspective,
        agent,
    )?))
}

/// The link that carries `message` to `recipient`, signed by `agent`, the message's author.
pub fn message_link(
    recipient: &str,
    message: &PerspectiveExpression,
    agent: &AgentContext,
) -> Result<LinkExpression, AnyError> {
    let target = format!(
        "literal:{}",
        literal_encode(&serde_json::to_value(message)?)
    );
    let link = Link {
        source: recipient.to_string(),
        predicate: Some(MESSAGE_PREDICATE.to_string()),
        target,
    };
    let mut link = LinkExpression::from(create_signed_expression(link, agent)?);
    // A link language carries no status; the signature covers the link alone.
    link.status = None;
    Ok(link)
}

/// The message `link` carries to `recipient`, or why it carries none.
pub fn message_of(link: &Value, recipient: &str) -> Result<PerspectiveExpression, AnyError> {
    let data = link
        .get("data")
        .ok_or_else(|| anyhow!("a message is a link"))?;
    if data.get("source").and_then(Value::as_str) != Some(recipient) {
        bail!("a message link starts at its recipient {recipient}");
    }
    if data.get("predicate").and_then(Value::as_str) != Some(MESSAGE_PREDICATE) {
        bail!("a message link has the predicate {MESSAGE_PREDICATE}");
    }
    let target = data
        .get("target")
        .and_then(Value::as_str)
        .and_then(|target| target.strip_prefix("literal:"))
        .ok_or_else(|| anyhow!("a message link targets a literal"))?;
    let message: PerspectiveExpression = serde_json::from_value(literal_decode(target)?)
        .map_err(|e| anyhow!("a message is a PerspectiveExpression: {e}"))?;
    if link.get("author").and_then(Value::as_str) != Some(message.author.as_str()) {
        bail!("a message link is signed by the message's author");
    }
    Ok(message)
}

/// The messages of `links` to `recipient` whose signature holds, each once, oldest first. A
/// message reaches an inbox twice when it is signalled and also left there; a link that
/// carries no message, or a message whose signature fails, is logged and left out: an inbox
/// takes boxes from anyone, so a forged author must not read as the agent it names.
pub fn messages_of(links: &[Value], recipient: &str) -> Vec<PerspectiveExpression> {
    let mut seen = std::collections::HashSet::new();
    let mut messages: Vec<PerspectiveExpression> = links
        .iter()
        .filter_map(|link| match verified_message_of(link, recipient) {
            Ok(message) => Some(message),
            Err(e) => {
                log::warn!("Direct messages: left out an inbox link: {e}");
                None
            }
        })
        .filter(|message| seen.insert(message.proof.signature.clone()))
        .collect();
    messages.sort_by(|a, b| a.timestamp.cmp(&b.timestamp));
    messages
}

/// [`message_of`], once the message's signature holds.
pub fn verified_message_of(
    link: &Value,
    recipient: &str,
) -> Result<PerspectiveExpression, AnyError> {
    let mut message = message_of(link, recipient)?;
    verify(&mut message)?;
    Ok(message)
}

/// Checks the signature of `message`, then marks it and each of its links; `Err` when the
/// message's own signature fails.
///
/// The signature covers the links as the sender signed them, proofs and all, so it is
/// checked before the links are marked. (`PerspectiveExpression::verify_signatures` marks the
/// links first: a link whose own proof fails, such as one the sender passed on unsigned,
/// would then fail the whole message.)
pub fn verify(message: &mut PerspectiveExpression) -> Result<(), AnyError> {
    let signed = Expression::<DomainPerspective> {
        author: message.author.clone(),
        data: message.data.clone(),
        proof: message.proof.plain(),
        timestamp: message.timestamp.clone(),
    };
    let valid = verify_or_false(&signed, "direct message");
    message.data.verify_link_signatures();
    message.proof.valid = Some(valid);
    message.proof.invalid = Some(!valid);
    if !valid {
        bail!(
            "the signature of a message from {} does not hold",
            message.author
        );
    }
    Ok(())
}
