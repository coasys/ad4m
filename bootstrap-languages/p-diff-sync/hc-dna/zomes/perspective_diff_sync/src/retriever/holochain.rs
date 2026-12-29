use std::str::FromStr;

use chrono::{DateTime, Utc};
use hdk::prelude::*;
use perspective_diff_sync_integrity::{
    Anchor, EntryTypes, HashReference, LinkTypes, LocalHashReference,
};

use super::PerspectiveDiffRetreiver;
use crate::errors::{SocialContextError, SocialContextResult};
use crate::utils::dedup;
use crate::Hash;

pub struct HolochainRetreiver;

impl PerspectiveDiffRetreiver for HolochainRetreiver {
    fn get<T>(hash: Hash) -> SocialContextResult<T>
    where
        T: TryFrom<SerializedBytes, Error = SerializedBytesError>,
    {
        get(hash, GetOptions::network())?
            .ok_or(SocialContextError::InternalError(
                "HolochainRetreiver: Could not find entry",
            ))?
            .entry()
            .to_app_option::<T>()?
            .ok_or(SocialContextError::InternalError(
                "Expected element to contain app entry data",
            ))
    }

    fn is_valid_on_dht(hash: &Hash) -> bool {
        must_get_valid_record(hash.clone()).is_ok()
    }

    fn create_entry<I, E: std::fmt::Debug, E2>(entry: I) -> SocialContextResult<Hash>
    where
        ScopedEntryDefIndex: for<'a> TryFrom<&'a I, Error = E2>,
        EntryVisibility: for<'a> From<&'a I>,
        Entry: TryFrom<I, Error = E>,
        WasmError: From<E>,
        WasmError: From<E2>,
    {
        create_entry::<I, E, E2>(entry).map_err(|e| SocialContextError::Wasm(e))
    }

    fn current_revision() -> SocialContextResult<Option<LocalHashReference>> {
        let query = newest_private_record(3);

        let revision = match query {
            Ok(None) => None,
            Ok(Some(record)) => {
                let entry = record
                    .entry
                    .to_app_option::<LocalHashReference>()
                    .unwrap()
                    .unwrap();
                Some(entry)
            }
            Err(e) => {
                debug!("PerspectiveDiffSync.current_revision(): Error when getting current revision: {:?}", e);
                None
            }
        };
        Ok(revision)
    }

    fn latest_revision() -> SocialContextResult<Option<HashReference>> {
        let latest_root_entry = get_latest_revision_anchor();
        let latest_root_entry_hash = hash_entry(latest_root_entry.clone())?;
        let query = LinkQuery::try_new(latest_root_entry_hash, LinkTypes::Index)?;
        let mut latest_revision_links = get_links(query, GetStrategy::Network)?;

        latest_revision_links.sort_by(|link_a, link_b| {
            let link_a_str = std::str::from_utf8(&link_a.tag.0).unwrap();
            let link_b_str = std::str::from_utf8(&link_b.tag.0).unwrap();
            let link_a = DateTime::<Utc>::from_str(link_a_str).unwrap();
            let link_b = DateTime::<Utc>::from_str(link_b_str).unwrap();
            link_a.cmp(&link_b)
        });

        let mut latest_hash_revisions = latest_revision_links
            .into_iter()
            .map(|link| {
                let hash =
                    link.target
                        .into_action_hash()
                        .ok_or(SocialContextError::InternalError(
                            "Could not convert link target to hash",
                        ))?;
                let timestamp = std::str::from_utf8(&link.tag.0)
                    .map_err(|_| SocialContextError::InternalError("Could not tag to string"))?;

                let timestamp = DateTime::<Utc>::from_str(timestamp).map_err(|_| {
                    SocialContextError::InternalError("Could not convert string to timestamp")
                })?;
                Ok(HashReference { hash, timestamp })
            })
            .collect::<SocialContextResult<Vec<HashReference>>>()?;

        Ok(latest_hash_revisions.pop())
    }

    fn update_current_revision_with_pending(
        hash: Hash,
        pending: Vec<Hash>,
        timestamp: DateTime<Utc>,
    ) -> SocialContextResult<()> {
        // Carry the status pointer. Before the first head exists the chain is short, so one
        // scan finds a status set before it.
        let status = match Self::current_revision()? {
            Some(previous) => previous.status,
            None => newest_private_record(6)?.map(|record| record.action_address().to_owned()),
        };
        let hash_ref = LocalHashReference {
            hash,
            timestamp,
            pending,
            status,
        };
        create_entry(EntryTypes::LocalHashReference(hash_ref.clone()))?;
        Ok(())
    }
}

/// First window of `read_back`, in chain actions.
const NEWEST_RECORD_WINDOW: u32 = 64;

/// The newest private record of the app entry type `entry_index` of this zome on the source
/// chain, or `None` when there is none. It returns the record a full descending query would
/// put first. Call it before the call writes a record of this type: Holochain puts the records
/// of the current call after the flushed ones, so after such a write a full query and this
/// function can disagree. It reads back from the head (`read_back`) until a window holds a
/// record, so the cost follows the distance to the newest record and not the length of the
/// chain, and a chain without the record costs one full scan, as before.
pub fn newest_private_record(entry_index: u8) -> ExternResult<Option<Record>> {
    let mut newest = None;
    read_back(entry_index, EntryVisibility::Private, |records| {
        newest = records.into_iter().next();
        Ok(newest.is_some())
    })?;
    Ok(newest)
}

/// Reads the records of the app entry type `entry_index` of this zome on the source chain,
/// newest first, in windows of sequence numbers back from the chain head. The window doubles
/// each round until `stop` returns true for a window's records or the window reaches the chain
/// start. Holochain's `query` filters the entry type only in memory: the sequence range is what
/// bounds the read. Each round reads only the part older than the round before, so no action
/// is read twice.
fn read_back(
    entry_index: u8,
    visibility: EntryVisibility,
    mut stop: impl FnMut(Vec<Record>) -> ExternResult<bool>,
) -> ExternResult<()> {
    let head_seq = agent_info()?.chain_head.1;
    let mut window = NEWEST_RECORD_WINDOW;
    // The first end bound stays open: it keeps records of this call that the head may not count.
    let mut end = u32::MAX;
    loop {
        let start = head_seq.saturating_sub(window);
        let records = query(
            QueryFilter::new()
                .entry_type(EntryType::App(AppEntryDef {
                    entry_index: entry_index.into(),
                    zome_index: 0.into(),
                    visibility,
                }))
                .sequence_range(ChainQueryFilterRange::ActionSeqRange(start, end))
                .include_entries(true)
                .descending(),
        )?;
        if stop(records)? || start == 0 {
            return Ok(());
        }
        end = start - 1;
        window = window.saturating_mul(2);
    }
}

fn get_latest_revision_anchor() -> Anchor {
    Anchor("latest_revision".to_string())
}

pub fn get_active_agent_anchor() -> Anchor {
    Anchor("active_agent".to_string())
}

pub fn get_active_agents() -> SocialContextResult<Vec<AgentPubKey>> {
    let query = LinkQuery::try_new(hash_entry(get_active_agent_anchor())?, LinkTypes::Index)?
        .tag_prefix(LinkTag::new("active_agent"));
    let recent_agents = get_links(query, GetStrategy::Local)?;

    let recent_agents = recent_agents
        .into_iter()
        .map(|val| {
            let entry: EntryHash = val.target.try_into().unwrap();
            AgentPubKey::from(entry)
        })
        .collect();

    debug!("get_active_agents(): recent_agents: {:?}", recent_agents);

    //Dedup the agents
    let mut recent_agents = dedup(&recent_agents);
    //Remove ourself from the agents
    // TODO: should be agent_latest_pubkey, but that was made unstable behind dpki feature flag
    let me = agent_info()?.agent_initial_pubkey;
    let index = recent_agents.iter().position(|x| *x == me);
    if let Some(index) = index {
        recent_agents.remove(index);
    };

    Ok(recent_agents)
}

/// The entry index of `PerspectiveDiffEntryReference` in `EntryTypes`.
const DIFF_ENTRY_INDEX: u8 = 2;

/// The `PerspectiveDiffEntryReference` entries of this agent's source chain
/// written at or after `cutoff` (none: all of them), newest first. It reads back
/// from the head (`read_back`) until a window holds an entry written before
/// `cutoff`, so the cost follows the age of `cutoff`, not the length of the
/// chain. The result may hold entries a little older than `cutoff`: a window is
/// kept whole.
pub fn own_diff_entries_since(
    cutoff: Option<DateTime<Utc>>,
) -> ExternResult<Vec<perspective_diff_sync_integrity::PerspectiveDiffEntryReference>> {
    use perspective_diff_sync_integrity::PerspectiveDiffEntryReference;
    let cutoff_micros = cutoff.map(|c| c.timestamp_micros());
    let mut entries = Vec::new();
    read_back(DIFF_ENTRY_INDEX, EntryVisibility::Public, |records| {
        let mut reached = false;
        for record in records {
            reached |= cutoff_micros
                .is_some_and(|cutoff| record.action().timestamp().as_micros() < cutoff);
            if let Some(entry) = record
                .entry
                .to_app_option::<PerspectiveDiffEntryReference>()
                .map_err(|e| wasm_error!(WasmErrorInner::Guest(format!("{:?}", e))))?
            {
                entries.push(entry);
            }
        }
        Ok(reached)
    })?;
    Ok(entries)
}
