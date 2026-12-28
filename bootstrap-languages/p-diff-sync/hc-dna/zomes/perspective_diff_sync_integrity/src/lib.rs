use chrono::{DateTime, Utc};
use hdi::prelude::*;

/// A link's proof. `anchor` is the key-log position an anchored link was signed at; an entry
/// written before anchors existed reads with `None`, and `None` is not written, so such an
/// entry re-encodes to the same bytes.
#[derive(
    Serialize, Deserialize, Clone, SerializedBytes, Debug, PartialEq, Eq, Hash, Ord, PartialOrd,
)]
pub struct ExpressionProof {
    pub signature: String,
    pub key: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub anchor: Option<u64>,
}

#[derive(
    Serialize, Deserialize, Clone, SerializedBytes, Debug, PartialEq, Eq, Hash, Ord, PartialOrd,
)]
pub struct Triple {
    pub source: Option<String>,
    pub target: Option<String>,
    pub predicate: Option<String>,
}

#[derive(Clone, Deserialize, Serialize, Debug, PartialEq, Eq, Hash, Ord, PartialOrd)]
pub struct LinkExpression {
    pub author: String,
    pub data: Triple,
    pub timestamp: String,
    pub proof: ExpressionProof,
}

#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes, Default, PartialEq, Eq, Hash, Ord, PartialOrd)]
pub struct PerspectiveDiff {
    pub additions: Vec<LinkExpression>,
    pub removals: Vec<LinkExpression>,
}

#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct CommitInput {
    pub diff: PerspectiveDiff,
    pub my_did: String,
}

///The reference that is sent to other agents, denotes the position in the DAG as well as the data at that position
#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct HashBroadcast {
    pub reference_hash: HoloHash<holo_hash::hash_type::Action>,
    pub reference: PerspectiveDiffEntryReference,
    pub broadcast_author: String,
}

impl PerspectiveDiff {
    pub fn new() -> Self {
        Self {
            additions: Vec::new(),
            removals: Vec::new(),
        }
    }
    pub fn total_diff_number(&self) -> usize {
        self.additions.len() + self.removals.len()
    }
    
    pub fn get_sb(self) -> ExternResult<SerializedBytes> {
        self.try_into()
            .map_err(|error| wasm_error!(WasmErrorInner::Host(String::from(error))))
    }
}

#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
/// The links of the entries that the snapshots in `previous` do not hold, in chunk entries. The
/// links of a perspective are the chunks of the snapshot and of every snapshot below it.
pub struct Snapshot {
    pub diff_chunks: Vec<HoloHash<holo_hash::hash_type::Action>>,
    /// The revisions that carry the snapshots this one builds on: none for the first snapshot.
    pub previous: Vec<HoloHash<holo_hash::hash_type::Action>>,
}

app_entry!(Snapshot);

#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes, PartialEq, Eq, Hash)]
pub struct PerspectiveDiffEntryReference {
    pub diff: PerspectiveDiff,
    pub parents: Option<Vec<HoloHash<holo_hash::hash_type::Action>>>,
    pub diffs_since_snapshot: usize,
    /// The length of the longest path from this entry down to an entry without parents: 0 for
    /// an entry without parents, else 1 + the highest generation of its parents. A parent has a
    /// lower generation than its child, so a walk that takes the highest generation first sees
    /// every child of an entry before the entry (`expected_generation`, checked in `validate`).
    pub generation: u64,
    /// Optional hashes of chunked diff entries for large diffs.
    /// When this is Some and non-empty, the `diff` field should be empty/default
    /// and the actual diff data is stored in separate chunk entries.
    #[serde(default)]
    pub diff_chunks: Option<Vec<HoloHash<holo_hash::hash_type::Action>>>,
}

app_entry!(PerspectiveDiffEntryReference);

#[derive(Clone, Serialize, Deserialize, Debug)]
pub struct Perspective {
    pub links: Vec<LinkExpression>,
}

//TODO: this can likely be removed and instead just reference the PerspectiveDiffEntry/MergeEntry directly?
#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct HashReference {
    pub hash: HoloHash<holo_hash::hash_type::Action>,
    pub timestamp: DateTime<Utc>,
}

app_entry!(HashReference);

#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct LocalHashReference {
    pub hash: HoloHash<holo_hash::hash_type::Action>,
    pub timestamp: DateTime<Utc>,
    /// Revisions of other agents that this agent has pulled and applied to its perspective
    /// but that its head does not descend from yet. Only the scribe may merge, so any other
    /// agent keeps them here and its next commit takes them as extra parents. Entries
    /// written before this field existed read as empty.
    #[serde(default)]
    pub pending: Vec<HoloHash<holo_hash::hash_type::Action>>,
    /// The action of the newest `PrivateOnlineStatus` of this agent. Every write of the head
    /// carries it forward, so the status is one read away however many actions the chain has
    /// gained since `set_online_status`. `None` when the agent set no status.
    #[serde(default)]
    pub status: Option<HoloHash<holo_hash::hash_type::Action>>,
}

app_entry!(LocalHashReference);

#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct LocalTimestampReference {
    pub timestamp_reference: DateTime<Utc>,
}

app_entry!(LocalTimestampReference);

#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct Anchor(pub String);

app_entry!(Anchor);

#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct PerspectiveExpression {
    pub author: String,
    pub data: Perspective,
    pub timestamp: String,
    pub proof: ExpressionProof,
}

app_entry!(PerspectiveExpression);

/// Signal payload that includes recipient DID for multi-user routing
/// Flattened structure to avoid Holochain extracting nested PerspectiveExpression
#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct RoutedSignalPayload {
    pub recipient_did: String,
    pub author: String,
    pub data: Perspective,
    pub timestamp: String,
    pub proof: ExpressionProof,
}

#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct OnlineAgent {
    pub did: String,
    pub status: Option<PerspectiveExpression>,
}

#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct OnlineAgentAndAction {
    pub did: String,
    pub status: Option<PerspectiveExpression>,
    pub status_action: Option<ActionHash>,
}

#[derive(Debug, Serialize, Deserialize, SerializedBytes)]
pub struct PullResult {
    pub diff: PerspectiveDiff,
    pub current_revision: Option<HoloHash<holo_hash::hash_type::Action>>,
}

#[hdk_entry_types]
#[unit_enum(UnitEntryTypes)]
pub enum EntryTypes {
    #[entry_type(visibility = "public")]
    Snapshot(Snapshot),
    #[entry_type(visibility = "public")]
    HashReference(HashReference),
    #[entry_type(visibility = "public")]
    PerspectiveDiffEntryReference(PerspectiveDiffEntryReference),
    #[entry_type(visibility = "private")]
    LocalHashReference(LocalHashReference),
    #[entry_type(visibility = "private")]
    LocalTimestampReference(LocalTimestampReference),
    #[entry_type(visibility = "public")]
    Anchor(Anchor),
    #[entry_type(visibility = "private")]
    PrivateOnlineStatus(PerspectiveExpression),
}

#[hdk_link_types]
pub enum LinkTypes {
    Snapshot,
    ActiveAgent,
    HashRef,
    TimePath,
    Index,
    DidLink,
}

impl Anchor {
    pub fn get_sb(self) -> ExternResult<SerializedBytes> {
        self.try_into()
            .map_err(|error| wasm_error!(WasmErrorInner::Host(String::from(error))))
    }
}

impl PerspectiveExpression {
    pub fn get_sb(self) -> ExternResult<SerializedBytes> {
        self.try_into()
            .map_err(|error| wasm_error!(WasmErrorInner::Host(String::from(error))))
    }
}

impl RoutedSignalPayload {
    pub fn get_sb(self) -> ExternResult<SerializedBytes> {
        self.try_into()
            .map_err(|error| wasm_error!(WasmErrorInner::Host(String::from(error))))
    }
}

impl HashBroadcast {
    pub fn get_sb(self) -> ExternResult<SerializedBytes> {
        self.try_into()
            .map_err(|error| wasm_error!(WasmErrorInner::Host(String::from(error))))
    }
}

impl PerspectiveDiffEntryReference {
    pub fn new(
        diff: PerspectiveDiff,
        parents: Option<Vec<HoloHash<holo_hash::hash_type::Action>>>,
        generation: u64,
    ) -> Self {
        Self {
            diff: diff,
            parents: parents,
            diffs_since_snapshot: 0,
            generation,
            diff_chunks: None,
        }
    }

    /// Create a new entry reference with chunked diffs
    pub fn new_chunked(
        diff_chunks: Vec<HoloHash<holo_hash::hash_type::Action>>,
        parents: Option<Vec<HoloHash<holo_hash::hash_type::Action>>>,
        diffs_since_snapshot: usize,
        generation: u64,
    ) -> Self {
        Self {
            diff: PerspectiveDiff::new(), // Empty diff when using chunks
            parents: parents,
            diffs_since_snapshot: diffs_since_snapshot,
            generation,
            diff_chunks: Some(diff_chunks),
        }
    }

    /// Check if this entry uses chunked storage
    pub fn is_chunked(&self) -> bool {
        self.diff_chunks.as_ref().map_or(false, |chunks| !chunks.is_empty())
    }

    /// Backward compatibility method to extract the diff data
    pub fn to_perspective_diff(&self) -> PerspectiveDiff {
        self.diff.clone()
    }

    /// Helper method to get the comparison key for ordering
    // Compare using tuple ordering: entries with parents come first,
    // then by parent hashes, then by diffs_since_snapshot,
    // then by total diff count, then by diff contents
    fn comparison_key(&self) -> (bool, &Option<Vec<HoloHash<holo_hash::hash_type::Action>>>, usize, usize, &PerspectiveDiff) {
        let has_parents = self.parents.is_some();
        (!has_parents, &self.parents, self.diffs_since_snapshot, self.diff.total_diff_number(), &self.diff)
    }
}

/// The generation an entry must carry, given the generations of its parents (none: no parents).
pub fn expected_generation(parent_generations: impl IntoIterator<Item = u64>) -> u64 {
    parent_generations
        .into_iter()
        .max()
        .map_or(0, |highest| highest + 1)
}

impl PartialOrd for PerspectiveDiffEntryReference {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for PerspectiveDiffEntryReference {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.comparison_key().cmp(&other.comparison_key())
    }
}

impl OnlineAgent {
    pub fn get_sb(self) -> ExternResult<SerializedBytes> {
        self.try_into()
            .map_err(|error| wasm_error!(WasmErrorInner::Host(String::from(error))))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use holochain_serialized_bytes::{decode, encode};

    /// A link as the executor sends it, with the proof's `anchor`.
    #[derive(Serialize, Deserialize, Debug)]
    struct WireLink {
        author: String,
        data: Triple,
        timestamp: String,
        proof: WireProof,
    }

    #[derive(Serialize, Deserialize, Debug)]
    struct WireProof {
        signature: String,
        key: String,
        #[serde(default)]
        anchor: Option<u64>,
    }

    /// The proof as the DNA before anchors wrote it.
    #[derive(Serialize, Deserialize, Debug)]
    struct OldLink {
        author: String,
        data: Triple,
        timestamp: String,
        proof: OldProof,
    }

    #[derive(Serialize, Deserialize, Debug)]
    struct OldProof {
        signature: String,
        key: String,
    }

    /// The head as the DNA before `pending` wrote it.
    #[derive(Serialize, Deserialize, Debug)]
    struct OldHead {
        hash: HoloHash<holo_hash::hash_type::Action>,
        timestamp: DateTime<Utc>,
    }

    #[test]
    fn a_head_written_before_pending_reads_without_pending() {
        let old = OldHead {
            hash: ActionHash::from_raw_36(vec![7; 36]),
            timestamp: Utc::now(),
        };
        let read: LocalHashReference = decode(&encode(&old).unwrap()).unwrap();
        assert_eq!(read.hash, old.hash);
        assert!(read.pending.is_empty());
        assert!(read.status.is_none());
    }

    #[test]
    fn the_generation_of_an_entry_is_one_above_its_highest_parent() {
        assert_eq!(expected_generation([]), 0);
        assert_eq!(expected_generation([0]), 1);
        assert_eq!(expected_generation([3, 7, 5]), 8);
    }

    fn triple() -> Triple {
        Triple {
            source: Some("ad4m://self".into()),
            predicate: Some("ad4m://has".into()),
            target: Some("literal://string:x".into()),
        }
    }

    #[test]
    fn an_anchored_link_keeps_its_anchor_through_an_entry() {
        let sent = encode(&WireLink {
            author: "did:test:alice".into(),
            data: triple(),
            timestamp: "2026-10-30T00:00:00.000Z".into(),
            proof: WireProof { signature: "sig".into(), key: "key".into(), anchor: Some(7) },
        })
        .unwrap();
        let link: LinkExpression = decode(&sent).unwrap();
        let entry = encode(&PerspectiveDiffEntryReference::new(
            PerspectiveDiff { additions: vec![link], removals: vec![] },
            None,
            0,
        ))
        .unwrap();
        let stored: PerspectiveDiffEntryReference = decode(&entry).unwrap();
        let back: WireLink = decode(&encode(&stored.diff.additions[0]).unwrap()).unwrap();
        assert_eq!(back.proof.anchor, Some(7));
    }

    #[test]
    fn a_link_from_the_old_dna_reads_without_an_anchor_and_writes_the_same_bytes() {
        let old = encode(&OldLink {
            author: "did:test:alice".into(),
            data: triple(),
            timestamp: "2026-10-30T00:00:00.000Z".into(),
            proof: OldProof { signature: "sig".into(), key: "key".into() },
        })
        .unwrap();
        let link: LinkExpression = decode(&old).unwrap();
        let back: WireLink = decode(&encode(&link).unwrap()).unwrap();
        assert_eq!(back.proof.anchor, None);
        assert_eq!(encode(&link).unwrap(), old);
    }
}

#[hdk_extern]
pub fn validate(op: Op) -> ExternResult<ValidateCallbackResult> {
    match op {
        // HC 0.7 renamed Op::StoreRecord -> Op::CreateRecord (see holochain_integrity_types::op).
        Op::CreateRecord(CreateRecord { record }) => {
            // Only care about our PerspectiveDiffEntryReference entries
            let maybe_entry = record
                .entry()
                .to_app_option::<PerspectiveDiffEntryReference>();

            if let Ok(Some(pdiff_ref)) = maybe_entry {
                let mut missing: Vec<AnyDhtHash> = Vec::new();
                let mut parent_generations: Vec<u64> = Vec::new();

                // Validate parent dependencies
                if let Some(parents) = pdiff_ref.parents {
                    for parent_action_hash in parents {
                        // Ensure each declared parent exists and is valid in the source chain/DHT
                        match must_get_valid_record(parent_action_hash.clone()) {
                            Err(_) => missing.push(parent_action_hash.into()),
                            Ok(parent) => {
                                // The record is at hand: its generation costs no further get.
                                match parent.entry().to_app_option::<PerspectiveDiffEntryReference>() {
                                    Ok(Some(parent_entry)) => {
                                        parent_generations.push(parent_entry.generation)
                                    }
                                    _ => {
                                        return Ok(ValidateCallbackResult::Invalid(
                                            "A parent is not a perspective diff entry reference"
                                                .to_string(),
                                        ))
                                    }
                                }
                            }
                        }
                    }
                }

                // Validate chunk dependencies
                // Chunks must be available before the parent entry can be validated.
                // The commit flow ensures chunks are created and validated BEFORE the parent.
                if let Some(diff_chunks) = pdiff_ref.diff_chunks {
                    for chunk_action_hash in diff_chunks {
                        // Ensure each chunk entry exists and is valid
                        if must_get_valid_record(chunk_action_hash.clone()).is_err() {
                            missing.push(chunk_action_hash.into());
                        }
                    }
                }

                if !missing.is_empty() {
                    return Ok(ValidateCallbackResult::UnresolvedDependencies(UnresolvedDependencies::Hashes(missing)));
                }

                // The walk of `pull` relies on the generation to stop early.
                let expected = expected_generation(parent_generations);
                if pdiff_ref.generation != expected {
                    return Ok(ValidateCallbackResult::Invalid(format!(
                        "Generation {} does not match its parents: expected {}",
                        pdiff_ref.generation, expected
                    )));
                }
            }

            Ok(ValidateCallbackResult::Valid)
        }
        // For all other ops in this zome we accept by default
        _ => Ok(ValidateCallbackResult::Valid),
    }
}
