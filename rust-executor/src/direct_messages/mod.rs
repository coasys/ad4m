//! Direct messages between agents, through each recipient's inbox language.
//!
//! The seed's `directMessageLanguage` is a template on `recipient_did`. Templated on an
//! agent's DID it is that agent's inbox: the same address on every executor, so a sender
//! templates the recipient's inbox itself and needs nothing from the recipient first. Every
//! call into an inbox runs as the agent that makes it (a managed user's calls reach the
//! language as that user, on a Holochain cell of its own), and the language lets only the
//! recipient read its inbox or set its status.
//!
//! - [`send`]: leaves the message in the recipient's inbox, then signals it too if the
//!   recipient is online. The recipient keeps both copies; [`inbox`] reads each message once.
//! - [`inbox`], [`set_status`]: the caller's own inbox ([`own_inbox`]), which names it in the
//!   caller's profile.
//! - [`friend_status`]: the status the recipient set, signed by the recipient.
//! - [`befriend`]: readies a new friend's inbox (`runtime.addFriends`).
//! - [`received`]: a message signalled to a local recipient, announced on `direct-message`.

pub mod message;

#[cfg(test)]
mod tests;

use std::collections::HashMap;
use std::sync::{LazyLock, RwLock};

use deno_core::anyhow::anyhow;
use deno_core::error::AnyError;
use serde_json::Value;
use tokio::sync::Mutex;

use crate::agent::{did_for_context, AgentContext, AgentService};
use crate::events::{Audience, Event, Topic};
use crate::languages::LanguageController;
use crate::pubsub::get_global_pubsub_sync;
use crate::runtime_service::RuntimeService;
use crate::types::{
    DirectMessageEvent, LinkExpression, OnlineAgent, PerspectiveDiff, PerspectiveExpression,
    PerspectiveInput,
};

/// The inbox language of each DID this executor has templated: the recipient's DID → the
/// address. The lock is held while an inbox is templated, so a DID is templated once.
static INBOXES: LazyLock<Mutex<HashMap<String, String>>> =
    LazyLock::new(|| Mutex::new(HashMap::new()));

/// The inboxes of this executor's own agents: the address → the recipient's DID. Filled by
/// [`own_inbox`] and, after a restart, from the recipient's profile ([`inbox_owner`]).
static OWN_INBOXES: LazyLock<RwLock<HashMap<String, String>>> =
    LazyLock::new(|| RwLock::new(HashMap::new()));

/// The seed's direct-message template.
fn template() -> Result<String, AnyError> {
    let instance = RuntimeService::global_instance();
    let seed = instance
        .lock()
        .map_err(|_| anyhow!("runtime service poisoned"))?
        .as_ref()
        .map(|rt| rt.get_direct_message_language());
    seed_template(seed)
}

/// The template a seed names: an error when there is no seed or it names none.
fn seed_template(seed: Option<String>) -> Result<String, AnyError> {
    seed.filter(|template| !template.is_empty())
        .ok_or_else(|| anyhow!("This executor's bootstrap seed names no direct-message language"))
}

/// The address of `did`'s inbox language, loaded. Templated from the seed's template the
/// first time, then kept.
pub async fn inbox_language(did: &str) -> Result<String, AnyError> {
    let controller = LanguageController::global_instance();
    let mut inboxes = INBOXES.lock().await;
    let address = match inboxes.get(did) {
        Some(address) => address.clone(),
        None => {
            let mut data = serde_json::Map::new();
            data.insert("recipient_did".into(), Value::String(did.to_string()));
            let input = controller
                .language_apply_template_on_source(&template()?, data)
                .await?;
            let address = input.meta.address.clone();
            if !controller.is_language_loaded(&address).await {
                controller.save_language_bundle(&address, &input.bundle, None)?;
                controller
                    .set_language_name(&address, &input.meta.name)
                    .await;
            }
            inboxes.insert(did.to_string(), address.clone());
            address
        }
    };
    drop(inboxes);
    if !controller.is_language_loaded(&address).await {
        LanguageController::install_language(address.clone()).await?;
    }
    Ok(address)
}

/// The caller's own inbox: its DID and the address of its inbox language. Names the inbox in
/// the caller's profile, and publishes the profile, when the profile names another.
pub async fn own_inbox(agent: &AgentContext) -> Result<(String, String), AnyError> {
    let did = did_for_context(agent)?;
    let address = inbox_language(&did).await?;
    OWN_INBOXES
        .write()
        .map_err(|_| anyhow!("inbox registry poisoned"))?
        .insert(address.clone(), did.clone());
    if profile_inbox(agent)?.as_deref() != Some(address.as_str()) {
        name_in_profile(agent, &address)?;
        let agent = agent.clone();
        crate::rt::spawn(async move {
            if let Err(e) = AgentService::publish_agent_to_language(&agent).await {
                log::warn!("Direct messages: could not publish the profile naming the inbox: {e}");
            }
        });
    }
    Ok((did, address))
}

/// The direct-message language `agent`'s stored profile names.
fn profile_inbox(agent: &AgentContext) -> Result<Option<String>, AnyError> {
    match agent.managed_did() {
        None => Ok(AgentService::with_global_instance(|service| {
            service
                .agent
                .as_ref()
                .and_then(|agent| agent.direct_message_language.clone())
        })),
        Some(did) => Ok(AgentService::load_managed_agent_profile(did)?
            .and_then(|profile| profile.direct_message_language)),
    }
}

fn name_in_profile(agent: &AgentContext, address: &str) -> Result<(), AnyError> {
    match agent.managed_did() {
        None => {
            AgentService::with_mutable_global_instance(|service| {
                if let Some(ref mut agent) = service.agent {
                    agent.direct_message_language = Some(address.to_string());
                }
                if let Some(passphrase) = service.passphrase.clone() {
                    service.save(passphrase);
                }
            });
            Ok(())
        }
        Some(did) => {
            let mut profile = AgentService::load_managed_agent_profile(did)?.unwrap_or_default();
            profile.did = did.to_string();
            profile.direct_message_language = Some(address.to_string());
            AgentService::store_managed_agent_profile(did, &profile)
        }
    }
}

/// Runs `script` on the inbox language `address` as `agent` and parses its JSON answer.
async fn call(address: &str, script: &str, agent: &AgentContext) -> Result<Value, AnyError> {
    let answer = LanguageController::global_instance()
        .execute_on_language_with_context(address, script, agent)
        .await
        .map_err(|e| anyhow!(e.to_string()))?;
    Ok(serde_json::from_str(&answer).unwrap_or(Value::Null))
}

/// The recipient's status as the inbox reports it to `agent`: `None` when the recipient is
/// not online or set none.
async fn online_status(
    address: &str,
    recipient: &str,
    agent: &AgentContext,
) -> Result<Option<PerspectiveExpression>, AnyError> {
    let online = call(
        address,
        "JSON.stringify((await language.telepresenceGetOnlineAgents()) ?? [])",
        agent,
    )
    .await?;
    let online: Vec<OnlineAgent> = serde_json::from_value(online).unwrap_or_default();
    Ok(online
        .into_iter()
        .find(|online| online.did == recipient && !online.status.author.is_empty())
        .map(|online| online.status))
}

/// Sends `message`, signed by `agent`, to `recipient`. Returns the signed message once it is
/// in the recipient's inbox. A recipient hosted on this executor is told on `direct-message`
/// at once; another online recipient gets it signalled, in the background.
pub async fn send(
    agent: &AgentContext,
    recipient: &str,
    message: PerspectiveInput,
) -> Result<PerspectiveExpression, AnyError> {
    let message = message::signed_perspective(message, agent)?;
    let link = message::message_link(recipient, &message, agent)?;
    let address = inbox_language(recipient).await?;

    let diff = PerspectiveDiff::from_additions(vec![link.clone()]);
    let script = format!(
        "JSON.stringify((await language.perspectiveCommit({})) ?? null)",
        serde_json::to_string(&diff)?
    );
    call(&address, &script, agent).await?;

    if let Some(event) = local_delivery(&address, recipient, &serde_json::to_value(&link)?) {
        get_global_pubsub_sync().publish_event(event);
        return Ok(message);
    }

    // Asking for the status reaches the recipient's agents, which takes as long as their
    // timeout when they are offline: the caller does not wait for it.
    let (agent, recipient) = (agent.clone(), recipient.to_string());
    crate::rt::spawn(async move {
        if let Err(e) = signal(&address, &recipient, link, &agent).await {
            log::debug!("Direct messages: no signal to {recipient}: {e}");
        }
    });
    Ok(message)
}

/// Signals `link` to `recipient` if it is online.
async fn signal(
    address: &str,
    recipient: &str,
    link: LinkExpression,
    agent: &AgentContext,
) -> Result<(), AnyError> {
    if online_status(address, recipient, agent).await?.is_none() {
        return Ok(());
    }
    let payload = serde_json::json!({ "data": { "links": [link] } });
    let script = format!(
        "JSON.stringify((await language.telepresenceSendSignal({}, {})) ?? null)",
        serde_json::to_string(recipient)?,
        payload
    );
    call(address, &script, agent).await?;
    Ok(())
}

/// The messages in `agent`'s own inbox whose signature holds, each once, oldest first.
pub async fn inbox(agent: &AgentContext) -> Result<Vec<PerspectiveExpression>, AnyError> {
    let (did, address) = own_inbox(agent).await?;
    call(
        &address,
        "JSON.stringify((await language.perspectiveSyncSync()) ?? null)",
        agent,
    )
    .await?;
    let rendered = call(
        &address,
        "JSON.stringify((await language.perspectiveSyncRender()) ?? null)",
        agent,
    )
    .await?;
    let links = rendered
        .get("links")
        .and_then(Value::as_array)
        .cloned()
        .unwrap_or_default();
    Ok(message::messages_of(&links, &did))
}

/// Sets `agent`'s status, signed by it, in its own inbox, where senders read it.
pub async fn set_status(
    agent: &AgentContext,
    status: PerspectiveInput,
) -> Result<PerspectiveExpression, AnyError> {
    let status = message::signed_perspective(status, agent)?;
    let (_, address) = own_inbox(agent).await?;
    let script = format!(
        "JSON.stringify((await language.telepresenceSetOnlineStatus({})) ?? null)",
        serde_json::to_string(&status)?
    );
    call(&address, &script, agent).await?;
    Ok(status)
}

/// The status `recipient` set, as `agent` reads it: `None` when the recipient is offline or
/// set none, or when its signature is not the recipient's.
pub async fn friend_status(
    agent: &AgentContext,
    recipient: &str,
) -> Result<Option<PerspectiveExpression>, AnyError> {
    let address = inbox_language(recipient).await?;
    let Some(mut status) = online_status(&address, recipient, agent).await? else {
        return Ok(None);
    };
    if status.author != recipient || message::verify(&mut status).is_err() {
        log::warn!("Direct messages: the status in {recipient}'s inbox is not signed by it");
        return Ok(None);
    }
    Ok(Some(status))
}

/// Readies each friend's inbox for `agent`, in the background: templates and loads the
/// friend's inbox language, then reads the friend's status as `agent`, which gives a managed
/// user its own cell in that language. A friendship is one-sided: nothing is asked of the
/// friend. A failure is logged; the first message or status read tries again.
pub fn befriend(agent: AgentContext, friends: Vec<String>) {
    crate::rt::spawn(async move {
        for friend in friends {
            if let Err(e) = friend_status(&agent, &friend).await {
                log::warn!("Direct messages: could not ready {friend}'s inbox: {e}");
            }
        }
    });
}

/// The local recipient `language` is the inbox of, when it is `recipient`'s: from
/// [`own_inbox`], else from the recipient's stored profile.
fn inbox_owner(language: &str, recipient: &str) -> bool {
    if let Ok(own) = OWN_INBOXES.read() {
        if let Some(owner) = own.get(language) {
            return owner == recipient;
        }
    }
    let agent = if crate::agent::did_for_context(&AgentContext::main_agent())
        .ok()
        .as_deref()
        == Some(recipient)
    {
        AgentContext::main_agent()
    } else if AgentService::wallet_key_for_did(recipient).is_ok() {
        AgentContext::managed(recipient.to_string())
    } else {
        return false;
    };
    let named = profile_inbox(&agent).ok().flatten().as_deref() == Some(language);
    if named {
        if let Ok(mut own) = OWN_INBOXES.write() {
            own.insert(language.to_string(), recipient.to_string());
        }
    }
    named
}

/// A signal from `language` to `recipient`: when `language` is that local recipient's inbox,
/// announces the message on `direct-message` to the recipient alone and returns `true`; else
/// `false`, and the signal is not a direct message. A message whose signature fails is
/// dropped.
pub fn received(message: &PerspectiveExpression, language: &str, recipient: Option<&str>) -> bool {
    let Some(recipient) = recipient else {
        return false;
    };
    if !inbox_owner(language, recipient) {
        return false;
    }
    let mut message = message.clone();
    if let Err(e) = message::verify(&mut message) {
        log::warn!("Direct messages: dropped a message signalled to {recipient}: {e}");
        return true;
    }
    get_global_pubsub_sync().publish_event(direct_message_event(recipient, message));
    true
}

/// The `direct-message` event for the message `link` carries, just committed to `language`,
/// when `language` is the inbox of `recipient` and `recipient` is hosted on this executor. Such
/// a recipient needs no status read and no signal routed through the network: it is told
/// directly, with the message as its inbox will read it. `None` for any other recipient, or for
/// a link whose message does not hold.
fn local_delivery(language: &str, recipient: &str, link: &Value) -> Option<Event> {
    if !inbox_owner(language, recipient) {
        return None;
    }
    let message = message::verified_message_of(link, recipient).ok()?;
    Some(direct_message_event(recipient, message))
}

/// The `direct-message` event that announces `message` to `recipient`.
pub(crate) fn direct_message_event(recipient: &str, message: PerspectiveExpression) -> Event {
    Event::new(
        Topic::DirectMessage,
        Audience::Dids(vec![recipient.to_string()]),
        DirectMessageEvent {
            recipient: recipient.to_string(),
            message,
        },
    )
}
