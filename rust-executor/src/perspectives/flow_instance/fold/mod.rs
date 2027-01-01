//! **The engine's entire belief system.** Everything else in this directory
//! exists to hand [`fold`] honest inputs.
//!
//! The state of a flow is not stored anywhere. It is computed, every time,
//! from the signed links that exist on the graph right now: walk from the
//! flow definition's first state and take, out of each state, whichever
//! declared edge reached quorum earliest; where no edge out of a state has
//! settled, the walk stops and that state is the answer. It also stops without
//! choosing when the earliest edge would foreclose another that is equally
//! settled — see *Ordering and time*.
//!
//! Three properties follow, and they are the reason this file is pure:
//!
//! - **Deterministic.** Two replicas holding the same links derive the same
//!   state, whatever order their stores returned them in — every choice here
//!   is by an explicit sort key.
//! - **Re-verifiable off-perspective.** [`fold`] takes plain data and does no
//!   I/O, so a verifier outside the neighbourhood can re-run it over a
//!   serialised [`ReadSet`](super::ReadSet) and reach the same verdict. Both
//!   halves are worth the same now: the proposals and votes are signed links
//!   the verifier re-checks itself, and so is the `fromRole` history — the
//!   read-set carries the grant links and revocation tombstones themselves,
//!   and [`RoleGrantEvidence::resolve`](super::roles::RoleGrantEvidence::resolve)
//!   recomputes each [`RoleGrantWindow`](super::roles::RoleGrantWindow) from
//!   them, so no grant time or revocation is anyone's assertion. What stays
//!   asserted is named on [`ReadSet`](super::ReadSet).
//! - **A function of the links present now.** Delete a settled vote and the
//!   fold recomputes without it, so the flow stands where it stood before
//!   that vote. The graph is the truth and the state follows it.
//!
//! Quorum belongs to an **edge**, not to a proposal. Twin proposals for one
//! edge arrive whenever two replicas mint concurrently — each dedupes only
//! against the proposals it has seen — and asking "is *this proposal*
//! settled?" would strand such a flow at genesis forever, while asking "did
//! the *edge* collect `n` distinct voters?" resolves it. On a **terminal**
//! edge the unit is one notch finer — the edge's *outputs commitment* — so
//! that the votes an edge settles on always agreed to one set of outputs;
//! see [`settle_edge`] for why anything coarser lets one early uncommitted
//! proposal make the run unreceiptable forever (#1108/#1118).
//!
//! What that is *not*, as of #987: the deliberate two-bot path. The mint pass
//! dedupes on `(instance, to_state, evidence_hash)` with no proposer
//! dimension, so a bot that already sees a peer's proposal for the edge
//! declines to mint a twin and must vote instead — and voting is
//! [`super::accept`], whose WS-RPC / MCP / TS callers this PR (#988, which
//! replaced the closed #968) adds.
//!
//! ## Ordering and time
//!
//! Each of these properties is a direct consequence of the code; reviewers who
//! want to verify them should start at [`settle_edge`].
//!
//! **An agent can only back-date their own vote's timestamp.** [`Vote::at`] for
//! the proposer comes from the earliest timestamp among the proposer's own
//! signed links ([`super::atom::earliest_proposer_timestamp`]). For subsequent
//! voters, it is the `timestamp` field of the `acceptedBy` link they
//! themselves signed ([`super::atom::valid_votes`]). A link only contributes a
//! timestamp to the DID that signed it.
//!
//! **Settlement time is the n-th distinct eligible voter's timestamp.** Votes
//! are sorted `(parsed at, did, uri)` ascending — parsed instants, because the
//! timestamp string is client-formatted ([`super::time`]) — and counted until the n-th distinct
//! DID; that voter's `at` becomes `nth_at`. A single colluding voter can shift
//! `nth_at` earlier by back-dating their own vote far enough to change their
//! position in the sort — moving to an earlier slot makes a different (later)
//! voter land at position n, pulling `nth_at` down. The floor below is
//! `after` (see next property).
//!
//! **`settled_at = nth_at.max(after)` floors every edge *after the first* at
//! the moment the walk arrived at its `from_state`.** `after` is the
//! `settled_at` of the most recently taken edge. Once that is a real
//! timestamp, a vote back-dated to 1970 settles the edge at the walk's
//! arrival, not at 1970 — the earliest any such edge can settle is when the
//! walk came to its starting state.
//!
//! **The floor is vacuous at genesis, and that is a hole.** `after` is `""`
//! on the first edge, and `""` is a sort sentinel, not an arrival time: every
//! non-empty string wins the `max`. A genesis vote back-dated to 1970 settles
//! at 1970. Nothing bounds the first edge backward, which is what makes the
//! residual below unbounded rather than merely narrow.
//!
//! **Back-dating cannot manufacture a quorum.** Quorum is a count of distinct
//! eligible DIDs, determined by deduplication in [`settle_edge`]. Timestamps
//! affect `settled_at` only; the question "did n distinct eligible voters
//! sign?" is timestamp-independent. **A `ratio` rule is the exception.** Its
//! threshold is the size of the role at a proposer-claimed time, so an early
//! holder can date a first-edge proposal back to when the role was smaller and
//! need fewer votes. A later edge measures the role no earlier than the walk's
//! arrival (`after`), which is as honest as the votes of the edge before it.
//! A fixed `n` is not affected.
//!
//! **An irreversible race is refused, not won.** Back-dating cannot *undercut*
//! the floor — `max` forbids `settled_at < after` — but it can *meet* it, and
//! at genesis, where the floor is vacuous, meeting it means "any timestamp at
//! all". So a colluding quorum, or a lone proposer under an `{n:1}` rule, could
//! beat every honest wall-clock vote out of the starting state. Rather than
//! trust the clock there, [`settle`] stops the walk and reports [`Contention`].
//!
//! It does so **only when the earliest edge forecloses the others** — when a
//! losing target is no longer reachable from the winner's target in the
//! declared transition graph. Where the loser stays reachable, as in any cycle,
//! the timestamp decided *order* and not *outcome*: the losing edge fires on a
//! later visit exactly as it always did, so there is nothing to refuse. A
//! branch into two terminal states contends; `review ⇄ changes_requested` with
//! a later `approved` does not.
//!
//! **RESIDUAL — a stall is still an outcome an attacker can choose.** On a
//! genuinely irreversible branch, an agent eligible under the rule can hold the
//! flow there by making a second edge quorate; under `{n:1}` one agent
//! suffices. Denial is a weaker win than steering — it is inert until someone
//! resolves it, and the [`Contention`] names the atoms and voters that caused
//! it — but it is not nothing, and no part of the engine prevents it.
//!
//! **Flows can avoid the branch problem by construction**, which is cheaper
//! than anything the engine can do: never branch at the genesis state (one
//! non-branching step gives every later branch a real floor); prefer branches
//! gated on data over branches decided by competing votes; and where competing
//! votes are the point, draw both edges from the same role with `n` over half
//! its members, so any two quorums intersect and a contested branch is provable
//! equivocation rather than a race.
//!
//! **DEFERRED — a causal floor would bound collusion without clocks.** If a
//! proposal were required to cite the settled-edge atoms it observed at mint
//! time, back-dating past a known-later event would be self-contradicting
//! (Lamport-style: "I saw atom A, but I voted before A existed"). With
//! contention refused this no longer guards the choice of edge, but it would
//! narrow the stall above by making a back-dated second proposal detectable.

pub mod reachability;
pub mod rule;
#[cfg(test)]
mod test_support;

pub use rule::{electorate_at, quorum, rule_for, ResolvedRule};

use super::atom::{TransitionAtom, Vote};
use super::roles::RoleGrant;
use super::time::parse_link_timestamp;
use crate::perspectives::shacl_parser::{ConsensusRule, SHACLFlow};
use chrono::{DateTime, Utc};
use reachability::feasibly_reachable;
use std::collections::{BTreeSet, HashMap};

/// An atom whose votes have already been filtered by its rule's `fromRole`,
/// each as of its own timestamp ([`super::roles::eligible_votes`]). Role
/// resolution is the one step that needs the store, so the loader does it
/// first and the fold stays pure.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct VouchedAtom {
    pub atom: TransitionAtom,
    pub eligible_votes: Vec<Vote>,
}

/// One consensus event the fold accepted: a declared edge, the moment it
/// reached quorum, and the atoms whose voters made up that quorum.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SettledEdge {
    pub from_state: String,
    pub to_state: String,
    /// When the n-th distinct eligible voter signed — or, for an edge that
    /// was already quorate when the walk arrived, the moment of arrival.
    pub settled_at: String,
    /// The proposals that contributed the counted votes, sorted.
    pub atom_uris: Vec<String>,
    /// The distinct DIDs that made up the quorum, sorted.
    pub voters: Vec<String>,
}

/// Why a walk stopped without taking an edge it could have taken.
///
/// More than one declared edge out of the same state reached quorum. Which of
/// them "happened first" is decided by [`SettledEdge::settled_at`], and that is
/// a self-asserted timestamp — see the residual under *Ordering and time*. So
/// the one case where the clock decides an outcome is the one case where the
/// engine declines to use it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Contention {
    /// The state the walk stopped in. Equal to [`DerivedState::state`].
    pub from_state: String,
    /// Every settled edge out of `from_state`, ranked as the earliest-wins rule
    /// would have ranked them: `candidates[0]` is the edge that would have been
    /// taken, so a human resolving this by hand sees both the choice that was
    /// declined and what it beat.
    pub candidates: Vec<SettledEdge>,
}

/// The authoritative state of a flow instance, and the chain that produced it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DerivedState {
    pub state: String,
    pub settled: Vec<SettledEdge>,
    /// Set when the walk stopped because `state` had more than one settled edge
    /// out of it; `None` when it stopped for the ordinary reason — no edge out
    /// of `state` has reached quorum yet.
    ///
    /// A caller that reads a stalled flow as "waiting for votes" has to check
    /// this. A contested flow is not waiting for anything: more votes cannot
    /// move it, because the obstacle is that two edges already carry a quorum.
    /// Anything that pays out on a completed flow must refuse a derivation with
    /// `contested.is_some()`.
    pub contested: Option<Contention>,
}

/// What one visit to a state found.
enum Settlement {
    /// No edge out of this state has reached quorum. The walk ends normally.
    None,
    /// Exactly one edge has settled. The walk takes it.
    One(Box<SettledEdge>),
    /// More than one has settled. The walk stops without choosing.
    Contested(Contention),
}

/// The state of a flow: walk from `genesis`, taking the one settled declared
/// edge out of each state, until no edge out of it has settled — or until a
/// state has more than one, which stops the walk without choosing.
///
/// Terminates because every settled edge consumes at least one atom (a
/// quorum needs at least one voter, and a voter needs an atom to vote on)
/// and `atoms` is finite.
pub fn fold(
    genesis: &str,
    flow: &SHACLFlow,
    atoms: &[VouchedAtom],
    populations: &HashMap<String, Vec<RoleGrant>>,
) -> DerivedState {
    let mut state = genesis.to_string();
    let mut settled_at = String::new(); // "" parses as no instant: no floor at genesis
    let mut settled: Vec<SettledEdge> = Vec::new();
    let mut contested = None;
    loop {
        match settle(&state, &settled_at, flow, atoms, &settled, populations) {
            Settlement::None => break,
            Settlement::One(edge) => {
                state = edge.to_state.clone();
                settled_at = edge.settled_at.clone();
                settled.push(*edge);
            }
            Settlement::Contested(contention) => {
                contested = Some(contention);
                break;
            }
        }
    }
    DerivedState {
        state,
        settled,
        contested,
    }
}

/// The one declared edge out of `state` that has settled — or the fact that
/// several have.
///
/// Votes are not filtered by `after`: an edge that was already quorate when
/// the walk arrived is settled, and `after` only floors the moment it counts
/// as having settled (see [`settle_edge`]). Candidates are ranked earliest
/// first, ties broken by target state and then by first atom URI, so two
/// replicas agree on both the ranking and on whether the state is contested.
///
/// **Several settled edges stop the walk only when the choice is
/// irreversible.** The earliest-wins rule reads `settled_at`, which an agent
/// asserts about its own vote, so under a branch a colluding quorum could
/// back-date its way past an honest one. But refusing on *any* second quorate
/// edge would break ordinary flows: in `review ⇄ changes_requested` with a
/// third edge to `approved`, a request and an approval are both quorate at the
/// first visit, and the walk is supposed to take the request now and the
/// approval after the cycle returns.
///
/// The distinction is whether taking the earliest edge **forecloses** the
/// others. If every losing target is still reachable from the winner's target
/// in the declared transition graph, the loser is not denied — it fires on a
/// later visit, exactly as before, and the timestamp decided order rather than
/// outcome. If a losing target is *not* reachable, the clock is picking a
/// branch nothing can undo, and that is the case this engine refuses.
///
/// So `{approved, rejected}` out of one state contends, while a cycle that
/// comes back around does not. The residual is that an attacker can still
/// force a stall on a genuinely irreversible branch — see *Ordering and time*.
fn settle(
    state: &str,
    after: &str,
    flow: &SHACLFlow,
    atoms: &[VouchedAtom],
    consumed: &[SettledEdge],
    populations: &HashMap<String, Vec<RoleGrant>>,
) -> Settlement {
    let mut candidates: Vec<SettledEdge> = flow
        .transitions
        .iter()
        .filter(|t| t.from_state == state)
        .filter_map(|t| {
            settle_edge(
                state,
                &t.to_state,
                after,
                flow,
                atoms,
                consumed,
                populations,
            )
        })
        .collect();
    // Rank by parsed instant, never by timestamp string (#1000). Every
    // `settled_at` here came out of `settle_edge`, which only emits parsed
    // vote timestamps — the `MAX_UTC` fallback is defence in depth so a
    // timestamp that somehow cannot be placed in time can never rank
    // earliest. The original string stays in the key so two edges settling
    // at the same instant under different formats still rank identically on
    // every replica.
    candidates.sort_by_key(|e| {
        (
            parse_link_timestamp(&e.settled_at).unwrap_or(DateTime::<Utc>::MAX_UTC),
            e.settled_at.clone(),
            e.to_state.clone(),
            e.atom_uris.first().cloned().unwrap_or_default(),
        )
    });
    if candidates.is_empty() {
        return Settlement::None;
    }
    let winner_target = candidates[0].to_state.clone();
    let forecloses = candidates[1..]
        .iter()
        .any(|loser| !feasibly_reachable(flow, &winner_target, &loser.to_state, atoms));
    if forecloses {
        Settlement::Contested(Contention {
            from_state: state.to_string(),
            candidates,
        })
    } else {
        Settlement::One(Box::new(candidates.remove(0)))
    }
}

/// One edge: pool the eligible votes of the not-yet-consumed atoms on
/// `from → to`, and if the rule's `{n}` distinct voters is met, report the
/// edge as settled at the moment the n-th of them signed.
///
/// **On a terminal edge, votes pool per outputs commitment** — the fold half
/// of #1118 option 2 (#1108 re-review, @lal-bot-coasys). A vote into a
/// terminal state is agreement to *those outputs*: `accept` refuses to
/// co-sign an atom whose commitment it cannot recompute, and a receipt can
/// only speak for one commitment ([`super::receipt::final_edge_commitment`]).
/// Pooling across commitments therefore counted votes that agreed to
/// nothing in common: one eligible early proposal with no `outputs_hash`
/// (or a rival one) landed in the settled edge's `atom_uris`, the
/// commitment read back `Uncommitted`/`Conflicting`, and the run settled
/// terminally with a receipt nobody could ever mint — permanently, since
/// there is no proposing past a settled edge. So: atoms are grouped by
/// their commitment, an atom with none contributes nothing, quorum must be
/// reached **within one group**, and among quorate groups the
/// earliest-settled wins (hash order breaks a tie, deterministically). The
/// settled edge's atoms all share one commitment by construction.
///
/// A non-terminal edge keeps pooling across every atom: no run ends there,
/// `accept` ignores outputs off the final edge, and splitting its quorum by
/// an irrelevant field would re-open the twin-proposal wedge pooling exists
/// to close.
///
/// An edge that was already quorate when the walk arrived settles at the
/// moment of arrival (`max(nth, after)`), so a proposal that lost an earlier
/// race still fires on the next visit rather than wedging a cyclic flow.
///
/// Evidence is not re-checked here: every atom carries a seal each of its
/// voters verified on their own replica before signing (`super::accept`).
fn settle_edge(
    from: &str,
    to: &str,
    after: &str,
    flow: &SHACLFlow,
    atoms: &[VouchedAtom],
    consumed: &[SettledEdge],
    populations: &HashMap<String, Vec<RoleGrant>>,
) -> Option<SettledEdge> {
    // A rule that could not be read admits no edge: return before any vote is
    // counted, so there is no path on which an unreadable gate settles (#1078).
    let ResolvedRule::Rule(rule) = rule_for(flow, to) else {
        log::warn!(
            "flow `{}`: refusing edge `{from}` → `{to}` — the `consensusRule` governing `{to}` \
             did not parse, so the threshold it declared is unknown",
            flow.flow_uri()
        );
        return None;
    };
    let candidates: Vec<&VouchedAtom> = atoms
        .iter()
        .filter(|v| v.atom.from_state == from && v.atom.to_state == to)
        .filter(|v| !consumed.iter().any(|e| e.atom_uris.contains(&v.atom.uri)))
        .collect();

    let population = populations.get(to).map(Vec::as_slice);
    if !super::receipt::is_terminal_state(flow, to) {
        return settle_pool(from, to, after, &rule, &candidates, population);
    }

    // Terminal edge: group by commitment. BTreeMap so a tie between two
    // quorate groups breaks by hash order on every replica alike.
    let mut groups: std::collections::BTreeMap<&str, Vec<&VouchedAtom>> =
        std::collections::BTreeMap::new();
    for v in candidates {
        match v.atom.outputs_hash.as_deref() {
            Some(hash) => groups.entry(hash).or_default().push(v),
            None => log::debug!(
                "flow: atom {} on terminal edge `{from}` → `{to}` carries no outputs \
                 commitment; its votes bind no outputs and are not pooled",
                v.atom.uri
            ),
        }
    }
    groups
        .into_values()
        .filter_map(|group| settle_pool(from, to, after, &rule, &group, population))
        .min_by(|a, b| {
            (
                parse_link_timestamp(&a.settled_at),
                &a.settled_at,
                &a.atom_uris,
            )
                .cmp(&(
                    parse_link_timestamp(&b.settled_at),
                    &b.settled_at,
                    &b.atom_uris,
                ))
        })
}

/// The pooling half of [`settle_edge`], over one already-chosen set of
/// atoms: sort every eligible vote by parsed instant, count distinct voters
/// ([`Vote::voter`]: the person, else the DID), and settle at the n-th —
/// floored by `after`.
///
/// A `ratio` rule's threshold is a fraction of the electorate: the DIDs that
/// held the `fromRole` when the proposal was written, but no earlier than
/// `after` ([`electorate_at`]). Only votes from the electorate count, so an
/// "every" rule needs everybody it counted, and a holder the role gained since
/// cannot stand in for one of them. Over several proposals the electorate of
/// the latest one counts, among the proposals of the votes read so far: a
/// twin dated back to a smaller role cannot reuse the votes on an honest one,
/// and a new proposal after a revocation is not held to the old role. Votes
/// after the settling one are not read: a role that changes later must not undo
/// a settled edge. `population` is the resolved grants of the role; without it
/// no ratio threshold is reached.
fn settle_pool(
    from: &str,
    to: &str,
    after: &str,
    rule: &ConsensusRule,
    atoms: &[&VouchedAtom],
    population: Option<&[RoleGrant]>,
) -> Option<SettledEdge> {
    let proposed_at: HashMap<&str, &str> = atoms
        .iter()
        .map(|v| (v.atom.uri.as_str(), v.atom.proposed_at.as_str()))
        .collect();
    // Pool with each vote's parsed instant and sort by it — string order is
    // client-library order inside a sub-second collision (#1000). Atom
    // construction already dropped unparseable timestamps, so the
    // `filter_map` is defence in depth for fold inputs built by other
    // callers; a vote that cannot be placed in time cannot count, and above
    // all cannot be the n-th.
    let mut pooled: Vec<(DateTime<Utc>, &Vote, &str)> = atoms
        .iter()
        .flat_map(|v| {
            v.eligible_votes
                .iter()
                .map(|vote| (vote, v.atom.uri.as_str()))
        })
        .filter_map(|(vote, uri)| {
            let Some(instant) = parse_link_timestamp(&vote.at) else {
                log::warn!(
                    "flow: ignoring vote by `{}` on `{uri}` — timestamp `{}` is not RFC 3339",
                    vote.did,
                    vote.at
                );
                return None;
            };
            Some((instant, vote, uri))
        })
        .collect();
    pooled.sort_by(|(a_at, a, a_uri), (b_at, b, b_uri)| {
        (a_at, a.voter(), &a.did, a_uri, &a.at).cmp(&(b_at, b.voter(), &b.did, b_uri, &b.at))
    });

    // One voter per participant (`Vote::voter`): the person the reader resolved the signer
    // to, else the DID — and a bot's link resolves to the bot's own DID, never its owner.
    // Two devices of one person across two atoms are one voter here, as
    // they are inside one atom; role eligibility was decided per DID before this.
    let mut voters: BTreeSet<&str> = BTreeSet::new();
    let mut atom_uris: BTreeSet<&str> = BTreeSet::new();
    let mut nth = None;
    let is_ratio = rule.ratio.is_some();
    let floor = parse_link_timestamp(after);
    let mut measured: Option<(DateTime<Utc>, BTreeSet<&str>)> = None;
    let mut read: Vec<(&Vote, &str)> = Vec::new();
    for (instant, vote, uri) in pooled {
        read.push((vote, uri));
        let mut uncounted = read.len() - 1;
        if let Some(at) = parse_link_timestamp(proposed_at[uri])
            .map(|at| floor.map_or(at, |floor| floor.max(at)))
            .filter(|at| is_ratio && measured.as_ref().is_none_or(|(latest, _)| at > latest))
        {
            measured = electorate_at(rule, population, &at.to_rfc3339()).map(|e| (at, e));
            // Another electorate: count the votes read so far again.
            voters.clear();
            atom_uris.clear();
            uncounted = 0;
        }
        let electorate = measured.as_ref().map(|(_, electorate)| electorate);
        for (vote, uri) in &read[uncounted..] {
            let counts = !is_ratio || electorate.is_some_and(|e| e.contains(vote.did.as_str()));
            if counts && voters.insert(vote.voter()) {
                atom_uris.insert(uri);
            }
        }
        if quorum(rule, voters.len(), electorate.map(BTreeSet::len)) {
            nth = Some((instant, vote.at.clone()));
            break;
        }
    }
    let (nth_instant, nth_at) = nth?;

    // The floor (`max(nth, after)`) compares instants too: `after` is either
    // the previous edge's settled_at (a parsed vote timestamp) or the ""
    // genesis sentinel, which parses as no instant and floors nothing.
    let settled_at = match parse_link_timestamp(after) {
        Some(after_instant) if after_instant > nth_instant => after.to_string(),
        _ => nth_at,
    };
    Some(SettledEdge {
        from_state: from.to_string(),
        to_state: to.to_string(),
        settled_at,
        atom_uris: atom_uris.into_iter().map(str::to_string).collect(),
        voters: voters.into_iter().map(str::to_string).collect(),
    })
}

#[cfg(test)]
mod tests {
    use super::test_support::*;
    use super::*;
    /// Lal's terminal-edge scenario at the fold layer (#1108 re-review):
    /// under `{n: 2}` into terminal `approved`, Mallory's early atom with no
    /// commitment (or a rival one) must not pool with Alice's and Bob's
    /// votes on the committed atom. Quorum is reached inside the committed
    /// group: the settled edge names only Alice's atom, and settles at
    /// Bob's vote — not at the Mallory+Alice pair the old pooling counted.
    ///
    /// Killing test for the mutation that pools terminal edges across
    /// commitments again.
    #[test]
    fn a_terminal_edge_pools_votes_per_outputs_commitment() {
        const MALLORY: &str = "did:key:mallory";
        let flow = review_flow(Some(2));
        for rival_commitment in [None, Some("hash-y")] {
            let atoms = [
                vouched_committing(
                    "p-mallory",
                    "review",
                    "approved",
                    rival_commitment,
                    &[(MALLORY, T1)],
                ),
                vouched_committing(
                    "p-alice",
                    "review",
                    "approved",
                    Some("hash-x"),
                    &[(ALICE, T2), (BOB, T3)],
                ),
            ];
            let derived = fold("review", &flow, &atoms, &Default::default());
            assert_eq!(derived.state, "approved", "rival: {rival_commitment:?}");
            assert_eq!(
                derived.settled[0].atom_uris,
                vec!["p-alice"],
                "only the quorate group's atoms settle, so every counted atom \
                 shares one commitment (rival: {rival_commitment:?})"
            );
            assert_eq!(
                derived.settled[0].settled_at, T3,
                "quorum is the 2nd voter INSIDE the group — Bob at T3, not \
                 Mallory+Alice at T2 (rival: {rival_commitment:?})"
            );
            assert_eq!(derived.settled[0].voters, vec![ALICE, BOB]);
        }
    }

    /// One person, two devices, two proposals on the same edge under `{n: 2}`: each atom's
    /// vote is by a different DID, but both count as the same person, so the pool has one
    /// voter and the edge does not settle. A third voter settles it, and the receipt names
    /// the participants, the person once.
    #[test]
    fn one_person_on_two_devices_is_one_voter_across_atoms() {
        const PERSON: &str = "did:scid:coasys:1:zPerson";
        let flow = review_flow(Some(2));
        let two_devices = [
            vouched_as(
                "p-laptop",
                "review",
                "approved",
                &[("did:key:laptop", PERSON, T1)],
            ),
            vouched_as(
                "p-desktop",
                "review",
                "approved",
                &[("did:key:desktop", PERSON, T2)],
            ),
        ];
        let derived = fold("review", &flow, &two_devices, &Default::default());
        assert_eq!(
            derived.state, "review",
            "two devices of one person are one voter: no quorum of two"
        );

        let with_bob = [
            two_devices[0].clone(),
            two_devices[1].clone(),
            vouched_as("p-bob", "review", "approved", &[(BOB, BOB, T3)]),
        ];
        let derived = fold("review", &flow, &with_bob, &Default::default());
        assert_eq!(derived.state, "approved");
        assert_eq!(derived.settled[0].settled_at, T3, "Bob is the second voter");
        // The receipt lists voters sorted, the person once.
        assert_eq!(derived.settled[0].voters, vec![BOB, PERSON]);
    }

    #[test]
    fn with_no_votes_the_state_is_genesis() {
        let derived = fold("review", &review_flow(None), &[], &Default::default());
        assert_eq!(derived.state, "review");
        assert!(derived.settled.is_empty());
    }

    /// Test 4. Quorum is a property of the EDGE. Two bots each mint their own
    /// proposal for `review → approved` under `{n: 2}`; neither proposal has
    /// two votes, but the edge has two distinct voters. A fold that asked "is
    /// this proposal settled?" would leave such a flow at genesis forever.
    #[test]
    fn quorum_is_counted_across_twin_proposals_on_one_edge() {
        let flow = review_flow(Some(2));
        let alone = fold(
            "review",
            &flow,
            &[vouched("p1", "review", "approved", &[(ALICE, T1)])],
            &Default::default(),
        );
        assert_eq!(alone.state, "review", "1 < n = 2 must not advance");

        let together = fold(
            "review",
            &flow,
            &[
                vouched("p1", "review", "approved", &[(ALICE, T1)]),
                vouched("p2", "review", "approved", &[(BOB, T2)]),
            ],
            &Default::default(),
        );
        assert_eq!(together.state, "approved");
        assert_eq!(together.settled.len(), 1, "one consensus event, two atoms");
        assert_eq!(together.settled[0].atom_uris, vec!["p1", "p2"]);
        assert_eq!(together.settled[0].voters, vec![ALICE, BOB]);
        assert_eq!(
            together.settled[0].settled_at, T2,
            "the edge settled when the SECOND voter signed"
        );
    }

    /// Test 5. The same DID twice is one voter — otherwise one agent clears
    /// any `{n}` by minting `n` proposals, or by voting on its own twice.
    #[test]
    fn one_did_cannot_reach_quorum_alone() {
        let flow = review_flow(Some(2));
        for (name, atoms) in [
            (
                "one DID, two proposals",
                vec![
                    vouched("p1", "review", "approved", &[(ALICE, T1)]),
                    vouched("p2", "review", "approved", &[(ALICE, T2)]),
                ],
            ),
            (
                "one DID, two votes on one proposal",
                vec![vouched(
                    "p1",
                    "review",
                    "approved",
                    &[(ALICE, T1), (ALICE, T2)],
                )],
            ),
        ] {
            assert_eq!(
                fold("review", &flow, &atoms, &Default::default()).state,
                "review",
                "{name}"
            );
        }
    }

    /// Test 6. One walk, four properties: the earliest-settled edge wins the
    /// race out of `review`; the atom that fired an edge is consumed and
    /// cannot fire it again on a revisit; and an edge that was already
    /// quorate when the walk came back settles at the moment of ARRIVAL, so
    /// the loser of the first race fires on the next visit instead of
    /// wedging the cycle.
    #[test]
    fn the_earliest_settled_edge_wins_and_a_cycle_consumes_each_atom_once() {
        let derived = fold(
            "review",
            &review_flow(None),
            &[
                vouched("p1", "review", "changes_requested", &[(ALICE, T1)]),
                vouched("p3", "review", "approved", &[(ALICE, T2)]),
                vouched("p2", "changes_requested", "review", &[(ALICE, T3)]),
            ],
            &Default::default(),
        );
        assert_eq!(
            walked(&derived),
            vec![
                ("review", "changes_requested"),
                ("changes_requested", "review"),
                ("review", "approved"),
            ]
        );
        assert_eq!(derived.state, "approved");
        assert_eq!(
            derived.settled[0].atom_uris,
            vec!["p1"],
            "T1 beat T2 out of `review`"
        );
        assert_eq!(
            derived.settled[2].atom_uris,
            vec!["p3"],
            "the revisit consumed the loser, not the already-consumed winner"
        );
        assert_eq!(
            derived.settled[2].settled_at, T3,
            "a stale-but-valid edge settles when the walk arrives, not when it was quorate"
        );
    }

    /// Test 7. Two replicas hold the same links in whatever order their
    /// stores return them, and must derive the same state.
    #[test]
    fn fold_is_deterministic_under_input_order() {
        let flow = review_flow(Some(2));
        let atoms = vec![
            vouched("p1", "review", "changes_requested", &[(ALICE, T1)]),
            vouched("p2", "changes_requested", "review", &[(BOB, T2)]),
            vouched("p3", "review", "approved", &[(ALICE, T3)]),
            vouched("p4", "review", "approved", &[(BOB, T3)]),
        ];
        let expected = fold("review", &flow, &atoms, &Default::default());
        assert_eq!(expected.state, "approved");
        for rotation in 1..atoms.len() {
            let mut shuffled = atoms.clone();
            shuffled.rotate_left(rotation);
            assert_eq!(
                fold("review", &flow, &shuffled, &Default::default()),
                expected,
                "rotation {rotation} derived a different state"
            );
        }
    }

    /// Test 8. Fail-closed on the definition's shape: a proposal is only ever
    /// as good as the edge it names. None of these may move the flow, however
    /// many valid signatures they carry.
    #[test]
    fn undeclared_edge_wrong_from_state_and_zero_threshold_never_settle() {
        for (name, flow, atom) in [
            (
                "the definition declares no `review → review` edge",
                review_flow(None),
                vouched("p1", "review", "review", &[(ALICE, T1), (BOB, T2)]),
            ),
            (
                "leaves a state the flow is not standing in",
                review_flow(None),
                vouched("p2", "approved", "review", &[(ALICE, T1), (BOB, T2)]),
            ),
            (
                "`{n: 0}` is a misconfigured threshold, not an open door",
                review_flow(Some(0)),
                vouched("p3", "review", "approved", &[(ALICE, T1), (BOB, T2)]),
            ),
            (
                "every voter failed the fromRole gate",
                review_flow(None),
                vouched("p4", "review", "approved", &[]),
            ),
        ] {
            let derived = fold("review", &flow, &[atom], &Default::default());
            assert_eq!(derived.state, "review", "{name}");
            assert!(derived.settled.is_empty(), "{name}");
        }
    }
}
