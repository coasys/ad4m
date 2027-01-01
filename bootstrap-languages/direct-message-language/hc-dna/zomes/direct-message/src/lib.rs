//! Zome functions of one agent's direct-message network.
//!
//! Senders call `send_p2p` (a remote signal to the recipient's registered agents, for a
//! recipient that is online) or `send_inbox` (a public entry linked from the recipient's
//! anchor, which waits for the recipient). Both carry a box the sender's language sealed to
//! the recipient's DID. The recipient's agent registers itself (`register_recipient_agent`),
//! moves its inbox onto its private chain (`fetch_inbox`), reads it (`inbox`) and sets its
//! status (`set_status`); anyone reads that status (`get_status`), which a non-recipient asks
//! of the recipient's agents. The DNA never sees a message in the clear.

use direct_message_integrity::{
    recipient_agent_payload, recipient_anchor, EntryTypes, InboxMessage, LinkTypes, RecipientAgent,
    SealedBox, StatusUpdate, StoredMessage, UnitEntryTypes,
};
use hdk::prelude::*;
use std::collections::HashSet;

fn err(message: impl Into<String>) -> WasmError {
    wasm_error!(WasmErrorInner::Guest(message.into()))
}

#[hdk_extern]
fn init(_: ()) -> ExternResult<InitCallbackResult> {
    let mut functions = HashSet::new();
    functions.insert((zome_info()?.name, "recv_remote_signal".into()));
    functions.insert((zome_info()?.name, "get_status".into()));
    // Any agent may signal a message to the recipient and ask for its status.
    create_cap_grant(CapGrantEntry::new_zome_call_grant(
        "".into(),
        ().into(),
        GrantedFunctions::Listed(functions),
    ))?;
    Ok(InitCallbackResult::Pass)
}

fn my_agent() -> ExternResult<AgentPubKey> {
    Ok(agent_info()?.agent_initial_pubkey)
}

/// The agents the recipient registered, each validated as signed by the recipient's DID.
fn recipient_agents() -> ExternResult<Vec<AgentPubKey>> {
    let query = LinkQuery::try_new(recipient_anchor()?, LinkTypes::RecipientAgent)?;
    let mut agents = Vec::new();
    for link in get_links(query, GetStrategy::Local)? {
        // Validation lets an agent link only its own registration.
        if !agents.contains(&link.author) {
            agents.push(link.author);
        }
    }
    Ok(agents)
}

fn is_recipient_agent() -> ExternResult<bool> {
    Ok(recipient_agents()?.contains(&my_agent()?))
}

fn require_recipient_agent() -> ExternResult<()> {
    if is_recipient_agent()? {
        Ok(())
    } else {
        Err(err(
            "only the recipient's registered agent may do this: register it first",
        ))
    }
}

fn check_box(sealed: &SealedBox) -> ExternResult<()> {
    match sealed.malformed() {
        Some(reason) => Err(err(reason)),
        None => Ok(()),
    }
}

//---------------------------------------------------------
//----Recipient agent--------------------------------------
//---------------------------------------------------------

/// The bytes the recipient's DID key signs to register this agent.
#[hdk_extern]
pub fn recipient_agent_registration_payload(_: ()) -> ExternResult<Vec<u8>> {
    Ok(recipient_agent_payload(&my_agent()?))
}

/// Registers this agent as one of the recipient's, with the recipient DID's signature over
/// `recipient_agent_registration_payload`. Does nothing when this agent is registered
/// already. Validation refuses a signature by any other key.
#[hdk_extern]
pub fn register_recipient_agent(signature: Vec<u8>) -> ExternResult<()> {
    if is_recipient_agent()? {
        return Ok(());
    }
    let registration = EntryTypes::RecipientAgent(RecipientAgent {
        agent: my_agent()?,
        signature,
    });
    let hash = hash_entry(&registration)?;
    create_entry(&registration)?;
    create_link(
        recipient_anchor()?,
        hash,
        LinkTypes::RecipientAgent,
        LinkTag::new("agent"),
    )?;
    Ok(())
}

/// Whether this agent is registered as the recipient's.
#[hdk_extern]
pub fn is_registered(_: ()) -> ExternResult<bool> {
    is_recipient_agent()
}

//---------------------------------------------------------
//----Status-----------------------------------------------
//---------------------------------------------------------

#[hdk_extern]
pub fn set_status(status: String) -> ExternResult<()> {
    require_recipient_agent()?;
    create_entry(EntryTypes::StatusUpdate(StatusUpdate(status)))?;
    Ok(())
}

fn own_status() -> ExternResult<Option<String>> {
    let filter = ChainQueryFilter::new()
        .entry_type(UnitEntryTypes::StatusUpdate.try_into()?)
        .include_entries(true);
    match query(filter)?.pop() {
        Some(record) => Ok(Some(StatusUpdate::try_from(record)?.0)),
        None => Ok(None),
    }
}

/// The recipient's latest status. On a recipient agent, its own; elsewhere, the first answer
/// of a registered recipient agent that is reachable. `None` when none answers: offline.
#[hdk_extern]
pub fn get_status(_: ()) -> ExternResult<Option<String>> {
    let me = my_agent()?;
    let agents = recipient_agents()?;
    if agents.contains(&me) {
        return own_status();
    }
    let zome = zome_info()?.name;
    for agent in agents {
        match call_remote(agent, zome.clone(), "get_status".into(), None, ())? {
            ZomeCallResponse::Ok(io) => {
                let status: Option<String> = io.decode().map_err(|e| err(e.to_string()))?;
                if status.is_some() {
                    return Ok(status);
                }
            }
            other => debug!("get_status: a recipient agent did not answer: {:?}", other),
        }
    }
    Ok(None)
}

//---------------------------------------------------------
//----Messages---------------------------------------------
//---------------------------------------------------------

/// What this zome signals its own language when a message arrives live.
#[derive(Serialize, Deserialize, Debug)]
pub struct MessageSignal {
    pub direct_message: SealedBox,
}

/// A message signalled by a sender: kept on the private chain and handed to the language.
#[hdk_extern]
fn recv_remote_signal(sealed: SealedBox) -> ExternResult<()> {
    check_box(&sealed)?;
    if !is_recipient_agent()? {
        return Err(err("this agent is not the recipient's"));
    }
    create_entry(EntryTypes::StoredMessage(StoredMessage {
        sealed: sealed.clone(),
        origin: None,
    }))?;
    emit_signal(MessageSignal {
        direct_message: sealed,
    })?;
    Ok(())
}

/// Signals `sealed` to every registered recipient agent. Fails when the recipient has none;
/// a signal is not acknowledged, so success does not mean it arrived.
#[hdk_extern]
pub fn send_p2p(sealed: SealedBox) -> ExternResult<()> {
    check_box(&sealed)?;
    let agents = recipient_agents()?;
    if agents.is_empty() {
        return Err(err("the recipient has registered no agent"));
    }
    send_remote_signal(sealed, agents)
}

/// Leaves `sealed` in the recipient's inbox on the network.
#[hdk_extern]
pub fn send_inbox(sealed: SealedBox) -> ExternResult<()> {
    check_box(&sealed)?;
    let entry = EntryTypes::InboxMessage(InboxMessage(sealed));
    let hash = hash_entry(&entry)?;
    create_entry(&entry)?;
    create_link(
        recipient_anchor()?,
        hash,
        LinkTypes::Message,
        LinkTag::new("message"),
    )?;
    Ok(())
}

fn stored_messages() -> ExternResult<Vec<StoredMessage>> {
    let filter = ChainQueryFilter::new()
        .entry_type(UnitEntryTypes::StoredMessage.try_into()?)
        .include_entries(true);
    query(filter)?
        .into_iter()
        .map(|record| StoredMessage::try_from(record).map_err(|e| err(e.to_string())))
        .collect()
}

/// Copies the inbox messages this agent has not copied yet onto its private chain and
/// returns them. Recipient agents only. Links stay: no agent may delete them.
#[hdk_extern]
pub fn fetch_inbox(_: ()) -> ExternResult<Vec<SealedBox>> {
    require_recipient_agent()?;
    let fetched: HashSet<ActionHash> = stored_messages()?
        .into_iter()
        .filter_map(|stored| stored.origin)
        .collect();
    let query = LinkQuery::try_new(recipient_anchor()?, LinkTypes::Message)?;
    let mut new_messages = Vec::new();
    for link in get_links(query, GetStrategy::Local)? {
        if fetched.contains(&link.create_link_hash) {
            continue;
        }
        let Some(target) = link.target.into_entry_hash() else {
            continue;
        };
        let Some(record) = get(target, GetOptions::network())? else {
            error!("fetch_inbox: a linked message is not retrievable yet");
            continue;
        };
        let InboxMessage(sealed) = InboxMessage::try_from(record)?;
        create_entry(EntryTypes::StoredMessage(StoredMessage {
            sealed: sealed.clone(),
            origin: Some(link.create_link_hash),
        }))?;
        new_messages.push(sealed);
    }
    Ok(new_messages)
}

/// Every message on this agent's private chain, oldest first, still sealed.
#[hdk_extern]
pub fn inbox(_: ()) -> ExternResult<Vec<SealedBox>> {
    require_recipient_agent()?;
    Ok(stored_messages()?
        .into_iter()
        .map(|stored| stored.sealed)
        .collect())
}
