#[macro_use]
extern crate lazy_static;

use hdk::prelude::*;
use inputs::{ConfirmRevisionInput, PullArguments, PullOutput};
use lazy_static::lazy_static;

use perspective_diff_sync_integrity::{
    CommitInput, HashBroadcast, HashReference, OnlineAgent, OnlineAgentAndAction, Perspective,
    PerspectiveDiff, PerspectiveDiffEntryReference, PerspectiveExpression, PullResult,
    RoutedSignalPayload,
};

mod errors;
mod inputs;
mod link_adapter;
mod retriever;
mod telepresence;
mod utils;

#[macro_use]
extern crate maplit;

pub type Hash = HoloHash<holo_hash::hash_type::Action>;

#[hdk_extern]
fn init(_: ()) -> ExternResult<InitCallbackResult> {
    let mut functions = HashSet::new();
    functions.insert((zome_info()?.name, "get_online_status".into()));
    //TODO; is this next function needed?
    functions.insert((zome_info()?.name, "recv_remote_signal".into()));

    let functions: GrantedFunctions = GrantedFunctions::Listed(functions);

    // HC 0.7.1 restructured grants into { tag, constraint, capability }.
    // Same grant as before: unrestricted zome-call access to these functions.
    create_cap_grant(CapGrantEntry::new_zome_call_grant(
        "".into(),
        // empty constraint converts to unrestricted
        ().into(),
        functions,
    ))?;
    link_adapter::commit::add_active_agent_link::<retriever::HolochainRetreiver>()
        .map_err(|error| utils::err(&format!("{}", error)))?;
    Ok(InitCallbackResult::Pass)
}

/// LinkLanguage implementation

#[hdk_extern]
pub fn commit(input: CommitInput) -> ExternResult<Hash> {
    debug!("commit");
    let commit_result =
        link_adapter::commit::commit::<retriever::HolochainRetreiver>(input.diff, input.my_did)
            .map_err(|error| utils::err(&format!("{}", error)));
    debug!("commit_result: {:?}", commit_result);
    commit_result
}

#[hdk_extern]
pub fn current_revision(_: ()) -> ExternResult<Option<Hash>> {
    link_adapter::revisions::current_revision::<retriever::HolochainRetreiver>()
        .map_err(|error| utils::err(&format!("{}", error)))
        .map(|val| val.map(|val| val.hash))
}

#[hdk_extern]
pub fn latest_revision(_: ()) -> ExternResult<Option<HashReference>> {
    use retriever::PerspectiveDiffRetreiver;
    retriever::HolochainRetreiver::latest_revision()
        .map_err(|error| utils::err(&format!("{}", error)))
}

#[hdk_extern]
pub fn sync(my_did: String) -> ExternResult<Option<Hash>> {
    //info!("sync");
    let broadcast_result =
        link_adapter::commit::broadcast_current::<retriever::HolochainRetreiver>(&my_did)
            .map_err(|error| utils::err(&format!("{}", error)));
    //info!("broadcast_result: {:?}", broadcast_result);
    broadcast_result
}

#[hdk_extern]
pub fn pull(args: PullArguments) -> ExternResult<PullOutput> {
    debug!("pull");
    let base_revision =
        link_adapter::revisions::current_revision::<retriever::HolochainRetreiver>()
            .map_err(|error| utils::err(&format!("{}", error)))?
            .map(|val| val.hash);
    let PullResult {
        diff,
        current_revision,
    } = link_adapter::pull::pull::<retriever::HolochainRetreiver>(false, args.hash, args.is_scribe)
        .map_err(|error| utils::err(&format!("{}", error)))?;
    Ok(PullOutput {
        diff,
        current_revision,
        base_revision,
    })
}

/// Moves `current_revision` after the caller has stored a pull's links
/// (`link_adapter::pull::confirm_revision`).
#[hdk_extern]
pub fn confirm_revision(input: ConfirmRevisionInput) -> ExternResult<bool> {
    link_adapter::pull::confirm_revision::<retriever::HolochainRetreiver>(
        input.base,
        input.revision,
    )
    .map_err(|error| utils::err(&format!("{}", error)))
}

#[hdk_extern]
pub fn render(_: ()) -> ExternResult<Perspective> {
    link_adapter::render::render::<retriever::HolochainRetreiver>()
        .map_err(|error| utils::err(&format!("{}", error)))
}

#[hdk_extern]
pub fn update_current_revision(_hash: Hash) -> ExternResult<()> {
    #[cfg(feature = "test")]
    {
        link_adapter::revisions::update_current_revision::<retriever::HolochainRetreiver>(
            _hash,
            utils::get_now().unwrap(),
        )
        .map_err(|err| utils::err(&format!("{}", err)))?;
    }
    Ok(())
}

/// Signal handling

#[hdk_extern]
fn recv_remote_signal(signal: SerializedBytes) -> ExternResult<()> {
    debug!(
        "recv_remote_signal called, signal size: {} bytes",
        signal.bytes().len()
    );

    // Check if it's a RoutedSignalPayload (multi-user routing)
    if let Ok(routed) = RoutedSignalPayload::try_from(signal.clone()) {
        debug!(
            "recv_remote_signal: Emitting RoutedSignalPayload for recipient: {}",
            routed.recipient_did
        );
        emit_signal(routed)?;
        return Ok(());
    }

    // Check if it's a HashBroadcast (link sync)
    if let Ok(broadcast) = HashBroadcast::try_from(signal.clone()) {
        debug!("recv_remote_signal: Handling HashBroadcast");
        link_adapter::pull::handle_broadcast::<retriever::HolochainRetreiver>(broadcast)
            .map_err(|err| utils::err(&format!("{}", err)))?;
        return Ok(());
    }

    // Check if it's a regular PerspectiveExpression (broadcast telepresence)
    if let Ok(sig) = PerspectiveExpression::try_from(signal.clone()) {
        debug!(
            "recv_remote_signal: Emitting broadcast PerspectiveExpression from {}",
            sig.author
        );
        emit_signal(sig)?;
        return Ok(());
    }

    debug!("recv_remote_signal: Signal not recognized");
    Err(utils::err("Signal not recognized"))
}

// Telepresence implementation

#[hdk_extern]
pub fn set_online_status(status: PerspectiveExpression) -> ExternResult<()> {
    telepresence::status::set_online_status(status)
        .map_err(|error| utils::err(&format!("{}", error)))?;
    Ok(())
}

#[hdk_extern]
pub fn create_did_pub_key_link(did: String) -> ExternResult<()> {
    telepresence::status::create_did_pub_key_link(did)
        .map_err(|error| utils::err(&format!("{}", error)))?;
    Ok(())
}

#[hdk_extern]
pub fn get_online_agents(_: ()) -> ExternResult<Vec<OnlineAgent>> {
    let res = telepresence::status::get_online_agents()
        .map_err(|error| utils::err(&format!("{}", error)))?;
    Ok(res)
}

#[hdk_extern]
pub fn get_online_status(_: ()) -> ExternResult<OnlineAgentAndAction> {
    let res = telepresence::status::get_online_status()
        .map_err(|error| utils::err(&format!("{}", error)))?;
    Ok(res)
}

#[hdk_extern]
pub fn get_agents_status(agent: AgentPubKey) -> ExternResult<Option<OnlineAgent>> {
    let res = telepresence::status::get_agents_status(agent);
    Ok(res)
}

#[hdk_extern]
pub fn send_signal(signal_data: inputs::SignalData) -> ExternResult<PerspectiveExpression> {
    let res = telepresence::signal::send_signal(signal_data)
        .map_err(|error| utils::err(&format!("{}", error)))?;
    Ok(res)
}

#[hdk_extern]
pub fn send_broadcast(data: PerspectiveExpression) -> ExternResult<PerspectiveExpression> {
    let res = telepresence::signal::send_broadcast(data)
        .map_err(|error| utils::err(&format!("{}", error)))?;
    Ok(res)
}

#[hdk_extern]
pub fn get_active_agents(_: ()) -> ExternResult<Vec<AgentPubKey>> {
    let res = retriever::holochain::get_active_agents()
        .map_err(|error| utils::err(&format!("{}", error)))?;
    Ok(res)
}

#[hdk_extern]
pub fn get_others(_: ()) -> ExternResult<Vec<String>> {
    info!("get_others");
    let res =
        telepresence::status::get_others().map_err(|error| utils::err(&format!("{}", error)))?;
    info!("get_others res: {:?}", res);
    Ok(res)
}

/// Helper function for testing - get a PerspectiveDiffEntryReference by hash
#[hdk_extern]
pub fn get_diff_entry_reference(hash: Hash) -> ExternResult<PerspectiveDiffEntryReference> {
    use retriever::PerspectiveDiffRetreiver;
    retriever::HolochainRetreiver::get::<PerspectiveDiffEntryReference>(hash)
        .map_err(|error| utils::err(&format!("{}", error)))
}

//not loading from DNA properies since dna zome properties is always null for some reason
lazy_static! {
    pub static ref ACTIVE_AGENT_DURATION: chrono::Duration = chrono::Duration::seconds(3600);
    pub static ref ENABLE_SIGNALS: bool = true;
    pub static ref SNAPSHOT_INTERVAL: usize = 100;
    pub static ref CHUNK_SIZE: u16 = 1000;
}
