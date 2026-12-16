//! What counts as a proposal, and who counts as having signed it.
//!
//! Nothing here decides anything about a flow's state — this module only
//! answers "is this pile of links a proposal, and whose words are in it?".
//! The answer is a [`TransitionAtom`]: a proposal every one of whose fields
//! was read **only from links the proposer themselves signed**. A reader who
//! trusts that sentence never has to open this file; [`fold`](super::fold)
//! is where the decisions live.
//!
//! **A [`TransitionAtom`] carries no eligibility verdict.** It records every
//! vote that carries a valid self-signature — it does not know, and does not
//! ask, whether those voters were eligible to vote under the rule's `fromRole`
//! gate. That check happens in [`super::roles::resolve_role_grants`], called
//! from [`super::FlowInstance::read_set`], and the result lands in
//! [`super::ReadSet::role_grants`]. [`Vote`] is the struct that carries a
//! timestamp; it is not an eligibility claim.  Reviewers who expect to find
//! the role gate inside `TransitionAtom` or `from_links` will not find it —
//! and that is by design: keeping the two concerns separate is what lets the
//! fold be pure.
//!
//! Three rules do all the work:
//!
//! - **Identity is a signature check.** [`signed_by`] is the only place in
//!   the flow engine that compares authors, and it requires the stored
//!   signature verdict to be valid as well. A synced link may *claim* any
//!   author; the executor records `proof.valid = Some(false)` when the bytes
//!   do not verify, and such a link counts for nobody.
//! - **No last-write-wins.** [`unique_field`] reads a field only from the
//!   proposer's own links and rejects the atom outright when the proposer
//!   published two different values. Anyone else's link on that predicate is
//!   invisible, so a peer cannot re-point someone else's proposal by
//!   appending a later value — the trick model hydration would fall for.
//! - **The URI is the fields.** A vote signs nothing but the proposal URI,
//!   so the URI is the content address of every field above
//!   ([`proposal_uri`], recomputed in [`TransitionAtom::from_links`],
//!   #1108). Without it the *proposer* could do what the second rule stops
//!   a peer from doing: retract and re-sign `outputs_hash` or the seal
//!   under the voted URI after the co-signs landed.

pub mod outputs;
pub mod uri;

pub use outputs::{
    check_outputs_commitment, normalised_outputs, outputs_hash, OutputRef, OutputsRefusal,
};
pub use uri::proposal_uri;

use super::time::parse_link_timestamp;
use crate::perspectives::flow_classes::{
    FLOW_TRANSITION_PROPOSAL_CLASS, FLOW_TRANSITION_PROPOSAL_SDNA,
};
use crate::perspectives::model_query::{links_rows, utils::parse_literal_value};
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::perspectives::shacl_parser::SHACLShape;
use crate::types::DecoratedLinkExpression;
use outputs::named_outputs;
use serde::{Deserialize, Serialize};
use std::{collections::BTreeMap, sync::LazyLock};

// ---------------------------------------------------------------------------
// The link vocabulary of a flow proposal. Votes and role revocations are
// defined in `monotonic`, whose table names them and which depends on nothing
// in the flow engine, and re-exported here.
// ---------------------------------------------------------------------------

pub use crate::perspectives::monotonic::{ACCEPTED_BY_PREDICATE, ROLE_GRANT_REVOKED_PREDICATE};

/// Proposal → the `FlowInstance` URI it proposes a transition for.
pub const FLOW_INSTANCE_PREDICATE: &str = "ad4m://flow/instance";
/// Proposal → the state the transition leaves. `literal:string:`-encoded.
pub const FROM_STATE_PREDICATE: &str = "ad4m://flow/from_state";
/// Proposal → the state the transition enters. `literal:string:`-encoded.
pub const TO_STATE_PREDICATE: &str = "ad4m://flow/to_state";
/// Proposal → the proposer's DID. Raw (DIDs are URIs, not literals).
pub const PROPOSER_PREDICATE: &str = "ad4m://flow/proposer";
/// Proposal → the evidence seal computed at mint. `literal:string:`-encoded.
pub const EVIDENCE_HASHES_PREDICATE: &str = "ad4m://flow/evidence_hashes";
/// Proposal → [`outputs_hash`] over the **content** of the instances the
/// proposer names as the run's outputs. Written only on a proposal **into a
/// terminal state**, next to the evidence seal. `literal:string:`-encoded.
/// Every voter loads each named instance on its own replica and recomputes it
/// before co-signing (`super::accept`), and a receipt's output preimages must
/// hash to it (`super::verify`, #1104).
pub const OUTPUTS_HASH_PREDICATE: &str = "ad4m://flow/outputs_hash";
/// Proposal → one instance the proposer names as an output of the run, as an
/// [`OutputRef`]. One link per output. The target is a `literal:string:` whose
/// text is the canonical JSON `{"className":"…","id":"…"}`
/// ([`OutputRef::encode`]); a pair, not a bare id, because an output is an
/// instance **of a class** and its content is read through that class's
/// shape. Only the proposer's own signed links count, like every other field
/// of an atom, and one that does not parse rejects the atom
/// ([`AtomRejection::MalformedOutput`]).
pub const OUTPUT_PREDICATE: &str = "ad4m://flow/output";
/// Domain tag of [`outputs_hash`]. Versioned: v1 hashed ids only (#1108 v2),
/// v2 hashes instance content.
pub const OUTPUTS_HASH_TAG: &str = "ad4m-flow-outputs/v2";
/// Proposal → the proposer's uniqueness salt for this proposal's
/// content-addressed URI. `literal:string:`-encoded. Any string the proposer
/// can defend as unique (the engine writes a UUID); it exists so one
/// proposer can open two proposals whose other fields agree (a re-propose
/// after a retraction, a deliberate twin). Signed by the proposer like every
/// other field, and part of the [`proposal_uri`] preimage.
pub const PROPOSAL_NONCE_PREDICATE: &str = "ad4m://flow/nonce";
/// Domain tag of a proposal's content-addressed URI ([`proposal_uri`]).
pub const PROPOSAL_URI_TAG: &str = "ad4m-flow-proposal-uri/v1";
/// Proposal → `true`, signed by the proposer: the proposer withholds its own
/// vote. A proposal the engine mints from a conversation (a pass's own
/// `{Flow}_propose_transition` call into a state without a `requires` guard)
/// carries it, so the mint does not count as a vote and the edge waits for a
/// person to accept. Only the proposer's own link counts. `literal:string:`-encoded.
pub const PROPOSER_ABSTAINS_PREDICATE: &str = "ad4m://flow/proposer_abstains";
/// Proposal → `"fired"`: the engine's fired mark as it was written before
/// #1424, as a `Local` link. Nothing writes or reads it any more — marks live
/// in [`replica_state`](super::replica_state) — and old links under it are dead
/// data. Kept only so a perspective whose registered `FlowTransitionProposal`
/// shape still declares it can be told to re-register
/// (`flow_classes::ensure_flow_model_classes`).
pub const LEGACY_RESOLVED_AS_PREDICATE: &str = "ad4m://flow/resolved_as";

// ---------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------

/// One signed vote: who cast it, and the timestamp of the link they signed.
///
/// The timestamp is inside the signature, so an agent can back-date their
/// own vote and nobody else's — the same power a proposer already has over
/// their own proposal.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Vote {
    pub did: String,
    pub at: String,
    /// Who the vote counts as when quorum is pooled: the person the signer's stored verdict
    /// names, when it names one — never a bot's owner; a bot counts as its own DID.
    /// `None`: the DID itself. Absent in read-sets written before it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub voter: Option<String>,
}

impl Vote {
    /// The participant this vote counts as: its person, else its DID.
    pub fn voter(&self) -> &str {
        self.voter.as_deref().unwrap_or(&self.did)
    }
}

/// One identity-checked, sealed proposal together with its valid votes.
///
/// Every field came from a link the proposer signed, so a third party cannot
/// change what an atom says without forging the proposer's key.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TransitionAtom {
    pub uri: String,
    pub from_state: String,
    pub to_state: String,
    pub proposer: String,
    /// Earliest timestamp among the **proposer's own** signed links on this
    /// proposal. Third-party links are excluded so a peer cannot re-order
    /// someone else's atom by back-dating a link onto it.
    pub proposed_at: String,
    /// Non-empty by construction ([`AtomRejection::EmptySeal`] otherwise).
    /// The fold never re-runs the guard behind it; every voter checked the
    /// seal on their own replica before signing (`super::accept`).
    pub evidence_hash: String,
    /// The proposer's [`OUTPUTS_HASH_PREDICATE`] value. `None` when the
    /// proposer signed none, which is correct for a proposal into a
    /// non-terminal state and a refusal reason for one into a terminal state
    /// ([`check_outputs_commitment`]).
    pub outputs_hash: Option<String>,
    /// The instances the proposer named with [`OUTPUT_PREDICATE`], sorted and
    /// deduplicated. What a voter loads, re-hashes and checks against
    /// `outputs_hash`; not read by the fold or by `verify_receipt`.
    pub outputs: Vec<OutputRef>,
    /// The proposer's own vote (unless it signed [`PROPOSER_ABSTAINS_PREDICATE`])
    /// plus every self-authored `acceptedBy`, one per DID, earliest first.
    pub votes: Vec<Vote>,
}

/// Why a proposal is not an atom. Logged and tested; never acted on by
/// deleting — this engine deletes nothing.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AtomRejection {
    /// No `proposer → d` link signed by `d` itself.
    NoValidProposerLink,
    /// Two DIDs each self-claim to be the proposer.
    AmbiguousProposer,
    /// The proposer signed no link on this predicate.
    MissingField(&'static str),
    /// The proposer signed two distinct values for this predicate.
    AmbiguousField(&'static str),
    /// The proposer's `flow/instance` link names a different instance.
    WrongInstance,
    /// The proposer sealed the proposal with an empty evidence hash, which
    /// no verifier can reproduce.
    EmptySeal,
    /// None of the proposer's own signed links carries an RFC 3339-parseable
    /// timestamp, so the proposal cannot be placed in time (#1000). Fail
    /// closed: a proposal that cannot be dated must not sort anywhere.
    NoParseableTimestamp,
    /// One of the proposer's own [`OUTPUT_PREDICATE`] links is not an
    /// encoded [`OutputRef`]. Rejecting the atom, rather than skipping the
    /// link, keeps a voter from co-signing outputs it could not read.
    MalformedOutput(String),
    /// The proposal's URI is not the content address of its own
    /// proposer-signed fields ([`proposal_uri`]). Either a field was re-signed
    /// after the URI was fixed — the post-co-sign swap this check exists to
    /// refuse — or the proposal predates content-addressed URIs (a pre-#1108
    /// UUID URI), which is rejected the same way: a vote on such a URI covers
    /// nothing.
    UriMismatch {
        /// [`proposal_uri`] over the fields as the proposer currently signs
        /// them.
        expected: String,
    },
}

impl std::fmt::Display for AtomRejection {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::NoValidProposerLink => write!(
                f,
                "no `{PROPOSER_PREDICATE}` link signed by the DID it names"
            ),
            Self::AmbiguousProposer => write!(f, "two DIDs each self-claim to be the proposer"),
            Self::MissingField(p) => write!(f, "the proposer signed no `{p}` link"),
            Self::AmbiguousField(p) => write!(f, "the proposer signed two distinct `{p}` values"),
            Self::WrongInstance => write!(
                f,
                "the proposer's `{FLOW_INSTANCE_PREDICATE}` link names a different flow instance"
            ),
            Self::EmptySeal => write!(f, "the evidence seal is empty"),
            Self::NoParseableTimestamp => write!(
                f,
                "none of the proposer's own links carries an RFC 3339-parseable timestamp"
            ),
            Self::MalformedOutput(text) => write!(
                f,
                "the proposer's `{OUTPUT_PREDICATE}` value `{text}` is not a \
                 {{\"className\", \"id\"}} pair"
            ),
            Self::UriMismatch { expected } => write!(
                f,
                "its URI is not the content address of its proposer-signed fields \
                 (they address `{expected}`), so a vote on it covers nothing"
            ),
        }
    }
}

// ---------------------------------------------------------------------------
// Identity primitives (pure)
// ---------------------------------------------------------------------------

/// The person a link's signer speaks for in a flow's authority checks: the
/// stored person resolution — except on a bot's link. A bot never acts as its
/// owner in a flow: its own `did:key` stays the actor, so the `person` its
/// verdict names (its owner) answers nothing here.
fn flow_person(link: &DecoratedLinkExpression) -> Option<&str> {
    if link.by_bot == Some(true) {
        None
    } else {
        link.person.as_deref()
    }
}

/// The one identity check in the flow engine: the link counts (its stored verdict is
/// valid) **and** `did` names who signed it: the signer's device key (a `did:key`, one
/// device) or the person that key speaks for (a `did:scid`, any of the person's devices).
/// A bot's link names the bot only: `person` on it is its owner, and a bot never acts
/// as its owner in a flow.
pub fn signed_by(link: &DecoratedLinkExpression, did: &str) -> bool {
    link.proof.valid == Some(true) && (link.author == did || flow_person(link) == Some(did))
}

/// The value a link carries, `literal:string:` decoded. URI targets (DIDs,
/// instance URIs) pass through unchanged.
fn field_value(target: &str) -> String {
    match parse_literal_value(target) {
        serde_json::Value::String(s) => s,
        other => other.to_string(),
    }
}

fn links_on<'l>(
    links: &'l [DecoratedLinkExpression],
    predicate: &'l str,
) -> impl Iterator<Item = &'l DecoratedLinkExpression> + 'l {
    links
        .iter()
        .filter(move |l| l.data.predicate.as_deref() == Some(predicate))
}

/// The unique DID `d` carrying a `proposer → d` link signed by `d` itself.
///
/// Self-authorship is the whole point: a proposal that merely *claims* a
/// proposer is a proposal anyone could have written in that DID's name.
pub fn self_authored_proposer(links: &[DecoratedLinkExpression]) -> Result<String, AtomRejection> {
    let mut dids: Vec<String> = links_on(links, PROPOSER_PREDICATE)
        .filter(|l| signed_by(l, &l.data.target))
        .map(|l| l.data.target.clone())
        .collect();
    dids.sort();
    dids.dedup();
    match dids.len() {
        0 => Err(AtomRejection::NoValidProposerLink),
        1 => Ok(dids.remove(0)),
        _ => Err(AtomRejection::AmbiguousProposer),
    }
}

/// The single value `author` published on `predicate`.
///
/// Links by anyone else are invisible here — that is what makes an atom's
/// content unforgeable by a third party. Two distinct proposer-signed values
/// are a rejection, never "pick the latest".
pub fn unique_field(
    links: &[DecoratedLinkExpression],
    predicate: &'static str,
    author: &str,
) -> Result<String, AtomRejection> {
    let mut values: Vec<String> = links_on(links, predicate)
        .filter(|l| signed_by(l, author))
        .map(|l| field_value(&l.data.target))
        .collect();
    values.sort();
    values.dedup();
    match values.len() {
        0 => Err(AtomRejection::MissingField(predicate)),
        1 => Ok(values.remove(0)),
        _ => Err(AtomRejection::AmbiguousField(predicate)),
    }
}

/// Every vote on this proposal: the proposer's own, cast at `proposed_at`
/// (none when `proposer_votes` is false), plus each `acceptedBy → a` link signed by `a`. One vote per DID, the
/// earliest kept, ordered by parsed instant (`did`, then the original
/// string, break the remaining ties).
///
/// Ordering compares **parsed instants**, never timestamp strings: the
/// timestamp is client-asserted and clients disagree on RFC 3339 flavour,
/// so string order is client-library order inside a sub-second collision
/// (#1000, and [`super::time`]). A vote whose timestamp does not parse is
/// dropped loudly — it cannot be placed in time, and it must not become
/// "earliest" by being garbage.
///
/// A vote is an authorship claim, not a data claim — otherwise one agent
/// could write `acceptedBy → did:key:X` links for DIDs it does not control
/// and clear any `{n}` quorum alone.
pub fn valid_votes(
    links: &[DecoratedLinkExpression],
    proposer: &str,
    proposed_at: &str,
    proposer_votes: bool,
) -> Vec<Vote> {
    // Who a vote counts as when quorum is pooled: the person its signer's verdict names (the
    // stored `person`), else the DID the vote names — and a bot's own DID always, since a bot
    // never counts as its owner (`flow_person`). The atom keeps one vote per DID, since
    // role grants are per DID and the fold filters by them first; the pool then counts one
    // voter per person (`Vote::voter`), so a person's two devices are one voter there.
    let voter_of = |l: &DecoratedLinkExpression| flow_person(l).map(str::to_string);
    let proposer_voter = links_on(links, PROPOSER_PREDICATE)
        .find(|l| signed_by(l, &l.data.target))
        .and_then(voter_of);
    let mut votes: Vec<(chrono::DateTime<chrono::Utc>, Vote)> = proposer_votes
        .then(|| Vote {
            did: proposer.to_string(),
            at: proposed_at.to_string(),
            voter: proposer_voter,
        })
        .into_iter()
        .chain(
        links_on(links, ACCEPTED_BY_PREDICATE)
            .filter(|l| signed_by(l, &l.data.target))
            .map(|l| Vote {
                did: l.data.target.clone(),
                at: l.timestamp.clone(),
                voter: voter_of(l),
            }),
    )
    .filter_map(|v| match parse_link_timestamp(&v.at) {
        Some(instant) => Some((instant, v)),
        None => {
            log::warn!(
                "flow: dropping vote by `{}` — timestamp `{}` is not RFC 3339, so it cannot be ordered",
                v.did,
                v.at
            );
            None
        }
    })
    .collect();
    // Keep one vote per signer, the earliest — grouping by signer first,
    // because `dedup_by` only ever drops neighbours.
    votes.sort_by(|(a_at, a), (b_at, b)| (&a.did, a_at, &a.at).cmp(&(&b.did, b_at, &b.at)));
    votes.dedup_by(|(_, later), (_, kept)| later.did == kept.did);
    votes.sort_by(|(a_at, a), (b_at, b)| (a_at, &a.did, &a.at).cmp(&(b_at, &b.did, &b.at)));
    votes.into_iter().map(|(_, v)| v).collect()
}

impl TransitionAtom {
    /// Build an atom from one proposal's links, or say why it is not one.
    /// `links` are its links from every author, each with its own author and
    /// verdict, never a hydrated instance: the filtering is the point here.
    pub fn from_links(
        instance_uri: &str,
        uri: &str,
        links: &[DecoratedLinkExpression],
    ) -> Result<TransitionAtom, AtomRejection> {
        let proposer = self_authored_proposer(links)?;
        if unique_field(links, FLOW_INSTANCE_PREDICATE, &proposer)? != instance_uri {
            return Err(AtomRejection::WrongInstance);
        }
        let evidence_hash = unique_field(links, EVIDENCE_HASHES_PREDICATE, &proposer)?;
        if evidence_hash.is_empty() {
            return Err(AtomRejection::EmptySeal);
        }
        // Optional, because only a proposal into a terminal state carries
        // one. Two distinct proposer values are still a rejection: "pick one"
        // would let the proposer show different voters different outputs.
        let outputs_hash = match unique_field(links, OUTPUTS_HASH_PREDICATE, &proposer) {
            Ok(hash) => Some(hash),
            Err(AtomRejection::MissingField(_)) => None,
            Err(other) => return Err(other),
        };
        let from_state = unique_field(links, FROM_STATE_PREDICATE, &proposer)?;
        let to_state = unique_field(links, TO_STATE_PREDICATE, &proposer)?;
        // The vote-covers-fields invariant (#1108). A vote is
        // `uri --acceptedBy--> did` and signs nothing but the URI, so the
        // URI must be the content address of every field read above — or
        // the proposer could re-sign `outputs_hash` (or the seal) under the
        // voted URI after the co-signs landed, and the swapped value would
        // read as quorum-agreed. Recomputed here, on every read, from the
        // proposer's own signed fields; a mismatch — including every
        // pre-#1108 random-UUID proposal — is not an atom, so no vote on it
        // is ever counted.
        let nonce = unique_field(links, PROPOSAL_NONCE_PREDICATE, &proposer)?;
        let expected = proposal_uri(
            instance_uri,
            &from_state,
            &to_state,
            &evidence_hash,
            outputs_hash.as_deref(),
            &proposer,
            &nonce,
        );
        if uri != expected {
            return Err(AtomRejection::UriMismatch { expected });
        }
        // Optional like the outputs commitment. It is not in the URI preimage:
        // dropping it can only give the proposer the vote it could cast with
        // an `acceptedBy` anyway.
        let proposer_abstains = match unique_field(links, PROPOSER_ABSTAINS_PREDICATE, &proposer) {
            Ok(_) => true,
            Err(AtomRejection::MissingField(_)) => false,
            Err(other) => return Err(other),
        };
        let proposed_at = earliest_proposer_timestamp(links, &proposer)
            .ok_or(AtomRejection::NoParseableTimestamp)?;
        Ok(TransitionAtom {
            uri: uri.to_string(),
            from_state,
            to_state,
            votes: valid_votes(links, &proposer, &proposed_at, !proposer_abstains),
            outputs: named_outputs(links, &proposer)?,
            outputs_hash,
            proposed_at,
            proposer,
            evidence_hash,
        })
    }
}

/// Earliest timestamp among the proposer's own signed links, by parsed
/// instant — string `min()` would pick by client format inside a sub-second
/// collision (#1000). Links whose timestamp does not parse are skipped;
/// `None` means no proposer link could be placed in time at all, which
/// [`TransitionAtom::from_links`] turns into
/// [`AtomRejection::NoParseableTimestamp`].
fn earliest_proposer_timestamp(
    links: &[DecoratedLinkExpression],
    proposer: &str,
) -> Option<String> {
    links
        .iter()
        .filter(|l| signed_by(l, proposer))
        .filter_map(|l| parse_link_timestamp(&l.timestamp).map(|dt| (dt, l.timestamp.clone())))
        .min()
        .map(|(_, ts)| ts)
}

/// Every predicate a proposal's links are read on, once each: each
/// `properties[].path` of the `FlowTransitionProposal` SDNA, plus the votes.
/// The class declares the votes as well (`acceptedBy`); they are added only
/// when it does not, since a predicate listed twice would read each of its
/// links twice. A property the class gains is read. The legacy fired mark
/// ([`LEGACY_RESOLVED_AS_PREDICATE`]) is not: since #1424 a mark is no link.
static PROPOSAL_LINK_PREDICATES: LazyLock<Vec<String>> =
    LazyLock::new(|| link_predicates_of(FLOW_TRANSITION_PROPOSAL_SDNA));

fn link_predicates_of(sdna: &str) -> Vec<String> {
    let shape: SHACLShape = serde_json::from_str(sdna).expect("the class SDNA parses");
    let mut predicates: Vec<String> = Vec::new();
    let paths = shape.properties.into_iter().map(|p| p.path);
    for predicate in paths.chain([ACCEPTED_BY_PREDICATE].map(String::from)) {
        if !predicates.contains(&predicate) {
            predicates.push(predicate);
        }
    }
    predicates
}

/// Enumerate one instance's proposals and read each one's links, in one
/// `model_query`: the `FlowTransitionProposal` instances whose `flowInstance`
/// is `instance_uri`, with their `__links` rows on [`PROPOSAL_LINK_PREDICATES`].
///
/// **Rows, never the hydrated instance.** Hydration makes a scalar
/// last-write-wins across authors, so a later third-party `to_state` would read
/// as the proposer's word (#1046 §1). A row is one [`DecoratedLinkExpression`]
/// with its own author, `status` and signature verdict, which [`signed_by`]
/// needs. A link whose signature does not verify is in no row and selects no
/// proposal (the `model_query` default, #1113, #1120).
///
/// **Executor scope.** `model_query` reads as the executor, not as a viewer,
/// like the `get_links` it replaced: the engine sees every owner's `Local`
/// links.
pub async fn load_proposal_links(
    perspective: &PerspectiveInstance,
    instance_uri: &str,
) -> anyhow::Result<Vec<(String, Vec<DecoratedLinkExpression>)>> {
    if instance_uri.is_empty() {
        return Err(anyhow::anyhow!(
            "load_proposal_links: instance_uri must not be empty"
        ));
    }
    let query_json = serde_json::json!({
        "where": { "flowInstance": instance_uri },
        "links": *PROPOSAL_LINK_PREDICATES,
    })
    .to_string();
    let raw = perspective
        .model_query(FLOW_TRANSITION_PROPOSAL_CLASS, &query_json)
        .await
        .map_err(|e| anyhow::anyhow!("load_proposal_links: model_query failed: {e:#}"))?;
    let result: serde_json::Value = serde_json::from_str(&raw).map_err(|e| {
        anyhow::anyhow!("load_proposal_links: model_query returned invalid JSON: {e:#}")
    })?;
    let instances = result
        .get("instances")
        .and_then(serde_json::Value::as_array)
        .ok_or_else(|| {
            anyhow::anyhow!("load_proposal_links: model_query returned no `instances` array")
        })?;
    let mut out = BTreeMap::new();
    for instance in instances {
        let Some(uri) = instance.get("id").and_then(serde_json::Value::as_str) else {
            continue;
        };
        let links = proposal_links_of(instance)
            .map_err(|e| anyhow::anyhow!("load_proposal_links: {uri}: {e:#}"))?;
        out.insert(uri.to_string(), links);
    }
    Ok(out.into_iter().collect())
}

/// One instance's links on every [`PROPOSAL_LINK_PREDICATES`] key, as one list.
fn proposal_links_of(instance: &serde_json::Value) -> anyhow::Result<Vec<DecoratedLinkExpression>> {
    let rows = PROPOSAL_LINK_PREDICATES
        .iter()
        .map(|p| links_rows(instance, p));
    Ok(rows.collect::<anyhow::Result<Vec<Vec<_>>>>()?.concat())
}

#[cfg(test)]
mod tests {
    use super::super::test_support::*;
    use super::*;
    /// The read follows the class SDNA: every `properties[].path`, and the
    /// votes, each once. Red if a property the SDNA gains is not read, as with
    /// a hand-kept copy of the paths, and red if a predicate the SDNA declares
    /// and the read adds anyway is listed twice: its links would then be read
    /// twice.
    #[test]
    fn proposal_link_predicates_follow_the_class_sdna() {
        let read = link_predicates_of(FLOW_TRANSITION_PROPOSAL_SDNA);
        assert_eq!(*PROPOSAL_LINK_PREDICATES, read);
        assert!(read.iter().any(|p| p == "ad4m://flow/rationale"));
        assert!(
            !read.iter().any(|p| p == LEGACY_RESOLVED_AS_PREDICATE),
            "the legacy fired mark (#1424) is not read: {read:?}"
        );
        let mut once = read.clone();
        once.sort();
        once.dedup();
        assert_eq!(once.len(), read.len(), "each predicate once: {read:?}");
        let mut sdna: serde_json::Value =
            serde_json::from_str(FLOW_TRANSITION_PROPOSAL_SDNA).expect("the class SDNA parses");
        let properties = sdna["properties"].as_array_mut().expect("properties");
        properties.push(serde_json::json!({ "name": "later", "path": "ad4m://flow/later" }));
        let mut expected: Vec<String> = properties
            .iter()
            .map(|p| p["path"].as_str().expect("path"))
            .chain([ACCEPTED_BY_PREDICATE])
            .map(String::from)
            .collect();
        expected.sort();
        expected.dedup();
        let mut read = link_predicates_of(&sdna.to_string());
        read.sort();
        assert_eq!(read, expected);
    }

    fn instance(links: serde_json::Value) -> serde_json::Value {
        serde_json::json!({ "id": "proposal://p1", "__links": links })
    }

    fn all_keys_empty() -> serde_json::Map<String, serde_json::Value> {
        PROPOSAL_LINK_PREDICATES
            .iter()
            .map(|p| (p.to_string(), serde_json::json!([])))
            .collect()
    }

    /// A requested key missing from `__links` is an error, not "no links":
    /// no `acceptedBy` rows read as none would drop every vote. A row that is
    /// not a link is an error too. The rows of every key are one list.
    #[test]
    fn proposal_rows_missing_or_malformed_are_errors_not_no_links() {
        let mut missing = all_keys_empty();
        missing.remove(ACCEPTED_BY_PREDICATE);
        let err =
            proposal_links_of(&instance(missing.into())).expect_err("a missing key is an error");
        assert!(
            err.to_string().contains(ACCEPTED_BY_PREDICATE),
            "names the key: {err}"
        );

        let mut malformed = all_keys_empty();
        malformed.insert(
            TO_STATE_PREDICATE.to_string(),
            serde_json::json!([{ "author": ALICE }]),
        );
        let err = proposal_links_of(&instance(malformed.into()))
            .expect_err("a row that is not a link is an error");
        assert!(err.to_string().contains("not a link"), "{err}");

        let honest = honest_proposal(ALICE, "review", "approved", "h1", T1);
        let mut rows = all_keys_empty();
        for l in &honest {
            rows[l.data.predicate.as_deref().unwrap()]
                .as_array_mut()
                .unwrap()
                .push(serde_json::to_value(l).unwrap());
        }
        let read = proposal_links_of(&instance(rows.into())).expect("rows parse");
        assert_eq!(read.len(), honest.len());
        assert_eq!(
            atom_of(&read),
            atom_of(&honest),
            "the rows read back as the same atom"
        );
    }

    #[test]
    fn an_engine_minted_proposal_is_an_atom_and_its_proposer_is_its_first_voter() {
        let atom = atom_of(&honest_proposal(ALICE, "review", "approved", "h1", T1))
            .expect("engine-minted proposal must be an atom");
        assert_eq!(atom.proposer, ALICE);
        assert_eq!(atom.from_state, "review");
        assert_eq!(atom.to_state, "approved");
        assert_eq!(atom.evidence_hash, "h1");
        assert_eq!(atom.proposed_at, T1);
        assert_eq!(
            atom.votes,
            vec![Vote {
                did: ALICE.into(),
                at: T1.into(),
                voter: None,
            }],
            "minting is voting: the proposer votes at the moment they propose"
        );
    }

    /// A proposer that signs the abstention does not vote by minting; only
    /// its own signed link counts, and a person's `acceptedBy` is still the
    /// first vote.
    #[test]
    fn a_proposer_that_abstains_casts_no_vote_by_minting() {
        let mut links = honest_proposal(ALICE, "review", "approved", "h1", T1);
        links.push(link(
            PROPOSER_ABSTAINS_PREDICATE,
            "literal:string:true",
            ALICE,
            true,
            T1,
        ));
        let atom = atom_of(&links).expect("an abstaining proposal is still an atom");
        assert!(atom.votes.is_empty(), "{:?}", atom.votes);

        links.push(link(ACCEPTED_BY_PREDICATE, BOB, BOB, true, T2));
        let atom = atom_of(&links).expect("atom");
        assert_eq!(
            atom.votes
                .iter()
                .map(|v| v.did.as_str())
                .collect::<Vec<_>>(),
            vec![BOB]
        );

        // Someone else's abstention link is not the proposer's.
        let mut forged = honest_proposal(ALICE, "review", "approved", "h1", T1);
        forged.push(link(
            PROPOSER_ABSTAINS_PREDICATE,
            "literal:string:true",
            BOB,
            true,
            T2,
        ));
        assert_eq!(atom_of(&forged).expect("atom").votes.len(), 1);
    }

    /// Test 1. The `"test-signature"` shape: a link that claims a DID over
    /// bytes that do not verify. Identity is a signature check, so such a
    /// link is neither a proposer claim nor a vote — an `author ==`
    /// comparison would accept both.
    #[test]
    fn an_invalid_signature_is_not_a_vote_or_a_proposer() {
        let mut unsigned_proposer = honest_proposal(ALICE, "review", "approved", "h1", T1);
        unsigned_proposer[0] = link(PROPOSER_PREDICATE, ALICE, ALICE, false, T1);
        assert_eq!(
            atom_of(&unsigned_proposer),
            Err(AtomRejection::NoValidProposerLink),
            "a proposer link whose signature does not verify is not that DID's proposal"
        );

        let mut forged_votes = honest_proposal(ALICE, "review", "approved", "h1", T1);
        // (a) self-named, signature invalid — the synced-garbage shape.
        forged_votes.push(link(ACCEPTED_BY_PREDICATE, BOB, BOB, false, T2));
        // (b) validly signed, but by someone other than the DID it names.
        forged_votes.push(link(
            ACCEPTED_BY_PREDICATE,
            "did:key:carol",
            MALLORY,
            true,
            T2,
        ));
        assert_eq!(
            atom_of(&forged_votes).expect("atom").votes,
            vec![Vote {
                did: ALICE.into(),
                at: T1.into(),
                voter: None,
            }],
            "neither shape may add a voter"
        );
    }

    /// A flow that names a person (a `did:scid`) matches a counted link by any of that
    /// person's devices; a flow that names a device (a `did:key`) matches that device only.
    #[test]
    fn signed_by_reads_the_signer_or_its_person() {
        let person = "did:scid:coasys:1:zPerson";
        let mut by_device = link(PROPOSER_PREDICATE, ALICE, ALICE, true, T1);
        by_device.person = Some(person.into());
        assert!(signed_by(&by_device, ALICE), "the device");
        assert!(signed_by(&by_device, person), "the person");
        assert!(!signed_by(&by_device, "did:scid:coasys:1:zOther"));
        assert!(!signed_by(&by_device, BOB));

        let mut not_counted = link(PROPOSER_PREDICATE, ALICE, ALICE, false, T1);
        not_counted.person = Some(person.into());
        assert!(
            !signed_by(&not_counted, person),
            "a link that does not count speaks for no one"
        );
    }

    /// A bot never acts as its owner in a flow: its `did:key` stays the actor, so a
    /// link it signs speaks as the bot even though its stored `person` names the
    /// owner (what apps display as "on behalf of"). A proposer or `acceptedBy`
    /// link the bot signs naming the owner is nobody's word; one naming the bot
    /// counts as the bot.
    #[test]
    fn a_bot_acts_as_itself_never_its_owner() {
        let person = "did:scid:coasys:1:zPerson";
        const BOT: &str = "did:key:bot";
        let bot_link = |predicate, target, at| {
            let mut l = link(predicate, target, BOT, true, at);
            l.person = Some(person.into());
            l.by_bot = Some(true);
            l
        };
        let as_owner = bot_link(PROPOSER_PREDICATE, person, T1);
        assert!(signed_by(&as_owner, BOT), "the bot's own key is its author");
        assert!(!signed_by(&as_owner, person), "never its owner");
        assert_eq!(
            self_authored_proposer(&[as_owner]),
            Err(AtomRejection::NoValidProposerLink),
            "a bot cannot propose in its owner's name"
        );

        let mut links = honest_proposal(ALICE, "review", "approved", "h1", T1);
        links.push(bot_link(ACCEPTED_BY_PREDICATE, person, T2));
        links.push(bot_link(ACCEPTED_BY_PREDICATE, BOT, T3));
        assert_eq!(
            valid_votes(&links, ALICE, T1, true)
                .iter()
                .map(|v| (v.did.as_str(), v.voter()))
                .collect::<Vec<_>>(),
            vec![(ALICE, ALICE), (BOT, BOT)],
            "a vote naming the owner is dropped; the bot's own counts as the bot"
        );
    }

    /// One person signing `acceptedBy` from two of its devices: the atom keeps one vote per
    /// DID (role grants are per DID), each counting as the person (`Vote::voter`), so the
    /// pool counts them once; a voter the key map does not resolve counts as its DID.
    #[test]
    fn two_devices_of_one_person_are_one_voter() {
        let person = "did:scid:coasys:1:zPerson";
        let mut links = honest_proposal(ALICE, "review", "approved", "h1", T1);
        for (target, author, at) in [("did:key:d1", "did:key:d1", T2), (person, "did:key:d2", T3)] {
            let mut vote = link(ACCEPTED_BY_PREDICATE, target, author, true, at);
            vote.person = Some(person.to_string());
            links.push(vote);
        }
        links.push(link(ACCEPTED_BY_PREDICATE, BOB, BOB, true, T3));
        let votes = valid_votes(&links, ALICE, T1, true);
        assert_eq!(
            votes
                .iter()
                .map(|v| (v.did.as_str(), v.voter()))
                .collect::<Vec<_>>(),
            vec![
                (ALICE, ALICE),
                ("did:key:d1", person),
                (BOB, BOB),
                (person, person)
            ],
            "one vote per DID, the person's two counting as the person"
        );
    }

    /// Test 2. Mallory appends a LATER `to_state` to Alice's proposal: model
    /// hydration is last-timestamp-wins across authors, so a hydrating
    /// engine would read Mallory's value while still attributing the
    /// proposal to Alice. Only Alice's own links are visible here — and when
    /// *Alice* publishes two values, the atom is rejected rather than
    /// resolved, because "pick the latest" is the rule this module removes.
    #[test]
    fn a_foreign_later_link_cannot_repoint_a_proposal() {
        let mut foreign = honest_proposal(ALICE, "review", "approved", "h1", T1);
        foreign.push(link(
            TO_STATE_PREDICATE,
            &literal("rejected"),
            MALLORY,
            true,
            T3,
        ));
        assert_eq!(
            atom_of(&foreign)
                .expect("a foreign link must not invalidate the atom")
                .to_state,
            "approved",
            "only the proposer's own value may be read"
        );

        let mut ambiguous = honest_proposal(ALICE, "review", "approved", "h1", T1);
        ambiguous.push(link(
            TO_STATE_PREDICATE,
            &literal("rejected"),
            ALICE,
            true,
            T3,
        ));
        assert_eq!(
            atom_of(&ambiguous),
            Err(AtomRejection::AmbiguousField(TO_STATE_PREDICATE)),
            "two proposer values is a rejection, never last-write-wins"
        );
    }

    /// Test 3. `proposed_at` is the fold's tie-break key and a vote's default
    /// timestamp, so a third party must not be able to move it: Mallory adds
    /// an earlier-stamped link to Alice's proposal and it changes nothing.
    #[test]
    fn a_foreign_backdated_link_cannot_reorder_a_proposal() {
        let mut links = honest_proposal(ALICE, "review", "approved", "h1", T2);
        links.push(link(
            ACCEPTED_BY_PREDICATE,
            MALLORY,
            MALLORY,
            true,
            "2020-01-01T00:00:00.000Z",
        ));
        let atom = atom_of(&links).expect("atom");
        assert_eq!(
            atom.proposed_at, T2,
            "only the proposer's links date an atom"
        );
        assert_eq!(
            atom.votes,
            vec![
                Vote {
                    did: MALLORY.into(),
                    at: "2020-01-01T00:00:00.000Z".into(),
                    voter: None,
                },
                Vote {
                    did: ALICE.into(),
                    at: T2.into(),
                    voter: None,
                },
            ],
            "Mallory may back-date their OWN vote, and only their own"
        );
    }

    /// One DID votes once, however many `acceptedBy` links they sign; the
    /// earliest is the one that counts, so a re-vote cannot move a settle
    /// time later.
    #[test]
    fn one_did_votes_once_and_the_earliest_vote_is_the_one_kept() {
        let mut links = honest_proposal(ALICE, "review", "approved", "h1", T1);
        links.push(link(ACCEPTED_BY_PREDICATE, BOB, BOB, true, T3));
        links.push(link(ACCEPTED_BY_PREDICATE, BOB, BOB, true, T2));
        // Alice re-votes explicitly, later than her own mint.
        links.push(link(ACCEPTED_BY_PREDICATE, ALICE, ALICE, true, T3));
        assert_eq!(
            atom_of(&links).expect("atom").votes,
            vec![
                Vote {
                    did: ALICE.into(),
                    at: T1.into(),
                    voter: None,
                },
                Vote {
                    did: BOB.into(),
                    at: T2.into(),
                    voter: None,
                },
            ]
        );
    }

    /// The rejections that keep unverifiable proposals out of the fold. An
    /// empty seal is the sharpest: it would otherwise count toward quorum
    /// with no evidence at all.
    #[test]
    fn a_proposal_missing_its_own_words_is_rejected_by_name() {
        let mut without_to_state = honest_proposal(ALICE, "review", "approved", "h1", T1);
        without_to_state.retain(|l| l.data.predicate.as_deref() != Some(TO_STATE_PREDICATE));
        assert_eq!(
            atom_of(&without_to_state),
            Err(AtomRejection::MissingField(TO_STATE_PREDICATE))
        );

        assert_eq!(
            atom_of(&honest_proposal(ALICE, "review", "approved", "", T1)),
            Err(AtomRejection::EmptySeal)
        );

        let mut wrong_instance = honest_proposal(ALICE, "review", "approved", "h1", T1);
        wrong_instance[1] = link(
            FLOW_INSTANCE_PREDICATE,
            "ad4m://flow/instance/other",
            ALICE,
            true,
            T1,
        );
        assert_eq!(atom_of(&wrong_instance), Err(AtomRejection::WrongInstance));

        let mut two_proposers = honest_proposal(ALICE, "review", "approved", "h1", T1);
        two_proposers.push(link(PROPOSER_PREDICATE, MALLORY, MALLORY, true, T3));
        assert_eq!(
            atom_of(&two_proposers),
            Err(AtomRejection::AmbiguousProposer)
        );
    }

    /// A proposal none of whose proposer links can be placed in time must
    /// not enter the fold at all — an undatable atom would otherwise sort
    /// arbitrarily against every dated one (#1000).
    #[test]
    fn a_proposal_with_no_parseable_timestamp_is_rejected_by_name() {
        let links = honest_proposal(ALICE, "review", "approved", "h1", "not-a-timestamp");
        assert_eq!(
            atom_of(&links),
            Err(AtomRejection::NoParseableTimestamp),
            "an undatable proposal is refused, not sorted"
        );
    }
}
