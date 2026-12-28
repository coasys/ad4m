use crate::errors::SocialContextResult;
use crate::Hash;
use chrono::{DateTime, Utc};
use hdk::prelude::*;

pub mod holochain;
pub mod mock;

pub use holochain::HolochainRetreiver;
pub use mock::*;
use perspective_diff_sync_integrity::{HashReference, LocalHashReference};

pub trait PerspectiveDiffRetreiver {
    fn get<T>(hash: Hash) -> SocialContextResult<T>
    where
        T: TryFrom<SerializedBytes, Error = SerializedBytesError>;

    fn create_entry<I, E: std::fmt::Debug, E2>(entry: I) -> SocialContextResult<Hash>
    where
        ScopedEntryDefIndex: for<'a> TryFrom<&'a I, Error = E2>,
        EntryVisibility: for<'a> From<&'a I>,
        Entry: TryFrom<I, Error = E>,
        WasmError: From<E>,
        WasmError: From<E2>;
    /// Whether the revision `hash` is valid on the DHT as this agent sees it. An entry that
    /// names a revision as its parent fails to commit (`DepMissingFromDht`) until the revision
    /// is.
    fn is_valid_on_dht(hash: &Hash) -> bool;
    fn current_revision() -> SocialContextResult<Option<LocalHashReference>>;
    fn latest_revision() -> SocialContextResult<Option<HashReference>>;
    /// Moves the head to `hash` and clears the pending revisions.
    fn update_current_revision(hash: Hash, timestamp: DateTime<Utc>) -> SocialContextResult<()> {
        Self::update_current_revision_with_pending(hash, Vec::new(), timestamp)
    }
    /// Moves the head to `hash` and sets the revisions it still has to take as parents.
    fn update_current_revision_with_pending(
        hash: Hash,
        pending: Vec<Hash>,
        timestamp: DateTime<Utc>,
    ) -> SocialContextResult<()>;
}
