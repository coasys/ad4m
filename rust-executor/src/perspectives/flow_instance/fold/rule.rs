//! Which `consensusRule` governs entry into a state, and what quorum means
//! under it.

use super::super::roles::RoleGrant;
use crate::perspectives::shacl_parser::{
    ConsensusRule, ConsensusRuleSlot, ConsensusThreshold, SHACLFlow,
};
use std::collections::BTreeSet;

/// What governs entry INTO a state, once the scopes have been resolved.
#[derive(Debug, Clone)]
pub enum ResolvedRule {
    /// Apply this rule. Either one the author wrote, or — when no scope
    /// wrote one — the `{ n: 1 }` default.
    Rule(Box<ConsensusRule>),
    /// The governing scope wrote a `consensusRule` that did not parse. The
    /// transition is refused: no number of votes admits the edge, and no
    /// voter is eligible for it.
    Refused,
}

/// The rule governing entry INTO `to_state`: the target state's own
/// `consensusRule`, else the flow-level one, else `{ n: 1 }`.
///
/// # Why a malformed rule refuses instead of defaulting
///
/// `{ n: 1, from_role: None }` means *"one signature, from anybody"* — the
/// most permissive rule the engine can express. That is the right answer for
/// a flow that declares no rule at all: like-button-shaped actions (§4.1.1)
/// are the common case and must stay frictionless.
///
/// It is the wrong answer for a rule that failed to parse. There the author
/// did write a gate, and all that is known is that it could not be read.
/// Defaulting turns *"5 of N, and only from `Reviewer`"* into *"1 vote from
/// any agent"* with no error and no observable difference at configuration
/// time — and the substitution always runs toward less consensus, never more
/// (#1078). So the two cases get separate answers:
///
/// - **absent** → `{ n: 1 }`, exactly as before this was split;
/// - **malformed** → [`ResolvedRule::Refused`].
///
/// Refusing wedges the flow at that state, which is loud, local, and fixed by
/// correcting the literal. Defaulting fails silently and is discoverable only
/// by auditing what already advanced. This is the policy
/// [`resolve_role_grants`](super::roles::resolve_role_grants) already applies
/// when it cannot date a grant, and the one #1064 settled for `proof.valid`:
/// a value meaning *"could not be determined"* must never be read as a
/// verdict.
///
/// Scope precedence is unchanged, and a malformed scope does NOT fall through
/// to the next one out: falling back would let an unreadable state-level gate
/// be silently replaced by a weaker flow-level one, which is the very
/// substitution this function exists to prevent.
pub fn rule_for(flow: &SHACLFlow, to_state: &str) -> ResolvedRule {
    let state_slot = flow
        .states
        .iter()
        .find(|s| s.name == to_state)
        .map(|s| s.consensus_rule_slot())
        .unwrap_or(ConsensusRuleSlot::Absent);

    // First scope that says anything wins — including when what it says is
    // "unreadable".
    let governing = match state_slot {
        ConsensusRuleSlot::Absent => flow.consensus_rule_slot(),
        decided => decided,
    };

    match governing {
        ConsensusRuleSlot::Rule(rule) => ResolvedRule::Rule(Box::new(rule.clone())),
        ConsensusRuleSlot::Malformed => ResolvedRule::Refused,
        ConsensusRuleSlot::Absent => ResolvedRule::Rule(Box::new(ConsensusRule {
            n: Some(1),
            ratio: None,
            from_role: None,
        })),
    }
}

/// Whether enough distinct eligible voters signed. `{n: 0}` is a
/// misconfigured rule and never satisfies quorum: "nobody set a threshold"
/// must not read as "everybody passes". A `ratio` rule asks for a fraction
/// of `role_size`, the size of [`electorate_at`], so a size of 0, or one the
/// evidence could not determine, never satisfies quorum either. A malformed rule (both of `n`
/// and `ratio` set, or neither) has no threshold and never passes.
pub fn quorum(rule: &ConsensusRule, distinct_voters: usize, role_size: Option<usize>) -> bool {
    match rule.threshold() {
        Some(ConsensusThreshold::Fixed(n)) => n > 0 && distinct_voters as u32 >= n,
        Some(ConsensusThreshold::Ratio(ratio)) => role_size
            .and_then(|size| ratio.required(size))
            .is_some_and(|required| distinct_voters as u64 >= required),
        None => false,
    }
}

/// The electorate of a `ratio` rule: the distinct DIDs whose grants on the
/// rule's `fromRole` were open at `at`, the time [`super::settle_pool`] chose,
/// under the same dating and revocation rules as
/// [`super::super::roles::resolve_role_grants`]. `None` for a fixed `n` rule,
/// which consults no population, and for a `ratio` whose population the
/// read-set did not carry: a size that cannot be determined never passes.
pub fn electorate_at<'a>(
    rule: &ConsensusRule,
    population: Option<&'a [RoleGrant]>,
    at: &str,
) -> Option<BTreeSet<&'a str>> {
    if !matches!(rule.threshold(), Some(ConsensusThreshold::Ratio(_))) {
        return None;
    }
    let count = rule.from_role.as_ref()?.count.as_ref();
    Some(
        population?
            .iter()
            .filter(|g| g.eligible_at(at, count))
            .map(|g| g.did.as_str())
            .collect(),
    )
}

#[cfg(test)]
mod tests {
    use super::super::test_support::*;
    use super::super::*;
    /// The threshold `rule_for` resolved, for the cases that expect a rule
    /// at all. Panics on [`ResolvedRule::Refused`] so a test asserting `n`
    /// can never pass by way of a refusal.
    fn n_of(flow: &SHACLFlow, to_state: &str) -> u32 {
        match rule_for(flow, to_state) {
            ResolvedRule::Rule(r) => r.n.expect("a ratio rule has no `n`"),
            ResolvedRule::Refused => panic!("expected a rule for `{to_state}`, got Refused"),
        }
    }

    /// The rule that governs an edge is the one on the state it ENTERS: the
    /// target's own override first, then the flow-level default.
    #[test]
    fn the_target_states_rule_overrides_the_flows() {
        let mut flow = review_flow(Some(2));
        flow.consensus_rule = Some(ConsensusRule {
            n: Some(1),
            ratio: None,
            from_role: None,
        });
        assert_eq!(n_of(&flow, "approved"), 2, "the state's own rule wins");
        assert_eq!(
            n_of(&flow, "changes_requested"),
            1,
            "a state without one inherits the flow's"
        );
    }

    /// `review_flow(None)` with `approved`'s `consensusRule` marked
    /// unreadable — what the parser records for a literal that did not
    /// decode (`shacl_parser::a_state_consensus_rule_that_does_not_parse_is_recorded_as_malformed`).
    fn review_flow_with_unreadable_approved_rule() -> SHACLFlow {
        let mut flow = review_flow(None);
        let approved = flow
            .states
            .iter_mut()
            .find(|s| s.name == "approved")
            .expect("fixture has an `approved` state");
        approved.consensus_rule_malformed = true;
        flow
    }

    /// **The defect in #1078, as behaviour.** A single unqualified vote must
    /// not carry a flow into a state whose consensus rule could not be read.
    /// Before the fix the unreadable rule became `{n: 1, from_role: None}`
    /// and this exact vote settled the edge.
    ///
    /// Paired with `an_absent_rule_still_advances_on_one_vote`, which is the
    /// same flow and the same vote with the rule merely absent. The pair is
    /// the assertion: one fixture field differs, and the outcome flips. A
    /// fold that refused everything, or one that advanced on everything,
    /// fails one of the two.
    ///
    /// Killing mutation: in `settle_edge`, replace the `ResolvedRule::Rule`
    /// let-else with `let rule = match rule_for(flow, to) { Rule(r) => r,
    /// Refused => ConsensusRule { n: 1, from_role: None } }` — i.e. restore
    /// the old default at the point of use.
    #[test]
    fn a_malformed_rule_does_not_advance_on_one_vote() {
        let flow = review_flow_with_unreadable_approved_rule();
        assert!(
            matches!(rule_for(&flow, "approved"), ResolvedRule::Refused),
            "premise: the unreadable rule must resolve to Refused"
        );

        let derived = fold(
            "review",
            &flow,
            &[vouched("p1", "review", "approved", &[(ALICE, T1)])],
            &Default::default(),
        );

        assert_eq!(
            derived.state, "review",
            "an unreadable rule must not be answered with `one vote from anybody`"
        );
        assert!(
            derived.settled.is_empty(),
            "no edge may settle under a rule that could not be read"
        );
        assert!(
            derived.contested.is_none(),
            "a refused edge is not a contested one — refusal is not a race"
        );
    }

    /// The positive control. Identical flow and identical vote, except that
    /// no `consensusRule` was ever written: the `{n: 1}` default still
    /// applies and the flow still advances.
    ///
    /// Killing mutation: make `rule_for` return `ResolvedRule::Refused` for
    /// `ConsensusRuleSlot::Absent` — the fail-closed-everywhere overshoot,
    /// which every other test in this group would still pass.
    #[test]
    fn an_absent_rule_still_advances_on_one_vote() {
        let flow = review_flow(None);
        assert_eq!(
            n_of(&flow, "approved"),
            1,
            "premise: an absent rule still resolves to the {{n: 1}} default"
        );

        let derived = fold(
            "review",
            &flow,
            &[vouched("p1", "review", "approved", &[(ALICE, T1)])],
            &Default::default(),
        );

        assert_eq!(derived.state, "approved");
        assert_eq!(walked(&derived), vec![("review", "approved")]);
    }

    /// An unreadable rule at state scope does not fall through to a
    /// readable flow-level one. The flow-level rule here is `{n: 1}` —
    /// strictly weaker than whatever the author wrote on `approved` — so
    /// falling back would perform the same silent downgrade the fix exists
    /// to stop, just one scope further out.
    ///
    /// Killing mutation: in `rule_for`, change the scope match to
    /// `ConsensusRuleSlot::Rule(r) => …, _ => flow.consensus_rule_slot()`,
    /// i.e. treat `Malformed` at state scope as "nothing said here".
    #[test]
    fn a_malformed_state_rule_does_not_fall_back_to_the_flow_rule() {
        let mut flow = review_flow_with_unreadable_approved_rule();
        flow.consensus_rule = Some(ConsensusRule {
            n: Some(1),
            ratio: None,
            from_role: None,
        });
        assert_eq!(
            n_of(&flow, "changes_requested"),
            1,
            "premise: the flow-level rule is readable and would admit one vote"
        );

        assert!(
            matches!(rule_for(&flow, "approved"), ResolvedRule::Refused),
            "the unreadable state rule decides; the flow-level one is not consulted"
        );

        let derived = fold(
            "review",
            &flow,
            &[vouched("p1", "review", "approved", &[(ALICE, T1)])],
            &Default::default(),
        );
        assert_eq!(derived.state, "review");
    }

    /// The refusal is scoped to the state whose rule is unreadable, not to
    /// the flow. `changes_requested` is governed by its own (absent) scope
    /// and still fires — so a single bad literal wedges one edge rather
    /// than bricking every flow that shares the definition.
    ///
    /// Killing mutation: in `settle_edge`, `return None` whenever ANY state
    /// of the flow is malformed rather than the target state.
    #[test]
    fn a_malformed_rule_on_one_state_leaves_the_others_alone() {
        let flow = review_flow_with_unreadable_approved_rule();

        let derived = fold(
            "review",
            &flow,
            &[vouched("p1", "review", "changes_requested", &[(ALICE, T1)])],
            &Default::default(),
        );

        assert_eq!(derived.state, "changes_requested");
        assert_eq!(walked(&derived), vec![("review", "changes_requested")]);
    }

    // --------------------- ratio thresholds ---------------------

    use crate::perspectives::flow_evaluator::RoleRevocation;
    use crate::perspectives::flow_instance::roles::{RoleGrant, RoleGrantWindow};
    use crate::perspectives::shacl_parser::{ConsensusRatio, ModelQuery};
    use std::collections::HashMap;

    const CAROL: &str = "did:key:carol";
    const DAVE: &str = "did:key:dave";

    fn reviewer_role() -> ModelQuery {
        serde_json::from_value(serde_json::json!({
            "className": "ns://Reviewer",
            "didProperty": "agent"
        }))
        .unwrap()
    }

    /// The `approved` state gated by a `ratio` rule over the Reviewer role.
    fn ratio_flow(num: u32, den: u32, strict: bool) -> SHACLFlow {
        let mut flow = review_flow(None);
        flow.states
            .iter_mut()
            .find(|s| s.name == "approved")
            .expect("fixture has approved")
            .consensus_rule = Some(ConsensusRule {
            n: None,
            ratio: Some(ConsensusRatio { num, den, strict }),
            from_role: Some(reviewer_role()),
        });
        flow
    }

    /// One electorate member's grant view: one role instance granted at
    /// `granted_at`, optionally ended by a tombstone at `revoked_at`.
    fn member(did: &str, granted_at: &str, revoked_at: Option<(&str, &str)>) -> RoleGrant {
        let instance = format!("ns://reviewer/{did}");
        RoleGrant {
            to_state: "approved".to_string(),
            role_class: "ns://Reviewer".to_string(),
            did: did.to_string(),
            instances: vec![instance.clone()],
            windows: vec![RoleGrantWindow {
                instance_id: instance,
                granted_at: granted_at.to_string(),
                revocations: revoked_at
                    .map(|(by, at)| {
                        vec![RoleRevocation {
                            by: by.to_string(),
                            at: at.to_string(),
                        }]
                    })
                    .unwrap_or_default(),
            }],
        }
    }

    fn electorate(members: Vec<RoleGrant>) -> HashMap<String, Vec<RoleGrant>> {
        HashMap::from([("approved".to_string(), members)])
    }

    /// A rule whose population is zero cannot be reached by any number of
    /// votes: `required(0)` is `None`, and "0 of 0" must not read as
    /// satisfied.
    #[test]
    fn a_ratio_threshold_with_no_holders_never_passes() {
        let flow = ratio_flow(1, 1, false);
        let derived = fold(
            "review",
            &flow,
            &[
                vouched("p1", "review", "approved", &[(ALICE, T1)]),
                vouched("p2", "review", "approved", &[(BOB, T2)]),
            ],
            &electorate(Vec::new()),
        );
        assert_eq!(derived.state, "review");
        assert!(derived.settled.is_empty());
    }

    /// A population the read-set did not carry is a size that cannot be
    /// determined — never passes, not "zero holders" and not "everybody".
    #[test]
    fn a_ratio_threshold_without_carried_population_never_passes() {
        let flow = ratio_flow(1, 2, true);
        let derived = fold(
            "review",
            &flow,
            &[vouched("p1", "review", "approved", &[(ALICE, T1)])],
            &Default::default(),
        );
        assert_eq!(derived.state, "review");
        assert!(derived.settled.is_empty());
    }

    /// One holder: a strict majority of one is one — the holder's own vote
    /// settles it.
    #[test]
    fn a_ratio_threshold_with_one_holder() {
        let flow = ratio_flow(1, 2, true);
        let population = electorate(vec![member(ALICE, T1, None)]);
        let derived = fold(
            "review",
            &flow,
            &[vouched("p1", "review", "approved", &[(ALICE, T2)])],
            &population,
        );
        assert_eq!(derived.state, "approved");
    }

    /// `every` is `1/1` — all three holders must vote, and distinct voters
    /// still count once each.
    #[test]
    fn every_member_of_the_role_must_sign() {
        let flow = ratio_flow(1, 1, false);
        let population = electorate(vec![
            member(ALICE, T1, None),
            member(BOB, T1, None),
            member(CAROL, T1, None),
        ]);
        let two_of_three = fold(
            "review",
            &flow,
            &[
                vouched("p1", "review", "approved", &[(ALICE, T2)]),
                vouched("p2", "review", "approved", &[(BOB, T3)]),
            ],
            &population,
        );
        assert_eq!(two_of_three.state, "review", "2 of 3 < every");

        let all_three = fold(
            "review",
            &flow,
            &[
                vouched("p1", "review", "approved", &[(ALICE, T2)]),
                vouched("p2", "review", "approved", &[(BOB, T3)]),
                vouched("p3", "review", "approved", &[(CAROL, T3)]),
            ],
            &population,
        );
        assert_eq!(all_three.state, "approved");
    }

    /// A strict majority: `floor(size/2) + 1` — 3 of 4, and 3 of 5. The
    /// non-strict form of the same fraction is `ceil` — 2 of 4.
    #[test]
    fn a_strict_majority_on_even_and_odd_populations() {
        for (size, needed, below) in [(4usize, 3usize, 2usize), (5, 3, 2)] {
            let flow = ratio_flow(1, 2, true);
            let dids = [ALICE, BOB, CAROL, DAVE, "did:key:erin"];
            let population = electorate(
                dids.iter()
                    .take(size)
                    .map(|d| member(d, T1, None))
                    .collect(),
            );
            let atoms: Vec<VouchedAtom> = (0..size)
                .map(|i| vouched(&format!("p{i}"), "review", "approved", &[(dids[i], T2)]))
                .collect();
            let derived = fold("review", &flow, &atoms[..below], &population);
            assert_eq!(
                derived.state, "review",
                "{below} of {size} is short of a strict majority"
            );
            let derived = fold("review", &flow, &atoms[..needed], &population);
            assert_eq!(
                derived.state, "approved",
                "{needed} of {size} is a strict majority"
            );
        }
    }

    /// A member whose grant ended before the proposal was written is not a
    /// holder as of it: 3 grants minus 1 revoked = an electorate of 2, whose
    /// strict majority is 2.
    #[test]
    fn a_holder_revoked_before_the_proposal_is_not_counted() {
        let flow = ratio_flow(1, 2, true);
        // Bob's grant was tombstoned at T1 — before the proposal's T2.
        let population = electorate(vec![
            member(ALICE, T1, None),
            member(BOB, T1, Some(("ns://admin", T1))),
            member(CAROL, T1, None),
        ]);
        let derived = fold(
            "review",
            &flow,
            &[
                vouched("p1", "review", "approved", &[(ALICE, T2)]),
                vouched("p2", "review", "approved", &[(CAROL, T3)]),
            ],
            &population,
        );
        assert_eq!(
            derived.state, "approved",
            "population is 2 (Bob revoked), so 2 votes is a strict majority; \
             counting Bob would make it 3 of 3+ and refuse"
        );
    }

    /// A twin proposal dated back to when the role was smaller must not
    /// lower the threshold for a vote cast on an honest proposal.
    #[test]
    fn a_back_dated_twin_does_not_lower_the_threshold_for_honest_votes() {
        let flow = ratio_flow(1, 2, true);
        let population = electorate(vec![
            member(ALICE, T1, None),
            member(BOB, T1, None),
            member(CAROL, T2, None),
            member(DAVE, T2, None),
        ]);
        // Alice votes on a proposal from T3 (4 holders). Bob dates his twin
        // back to T1 (2 holders) and his vote to T3.
        let mut twin = vouched("p2", "review", "approved", &[(BOB, T3)]);
        twin.atom.proposed_at = T1.to_string();
        let honest = vouched("p1", "review", "approved", &[(ALICE, T3)]);
        let derived = fold("review", &flow, &[honest, twin], &population);
        assert_eq!(derived.state, "review", "2 of 4 is not a majority");
    }

    /// A second vote by the same voter still brings its proposal's role size.
    #[test]
    fn a_duplicate_vote_still_raises_the_role_size() {
        let flow = ratio_flow(1, 2, true);
        let population = electorate(vec![
            member(ALICE, T1, None),
            member(BOB, T1, None),
            member(CAROL, T2, None),
            member(DAVE, T2, None),
        ]);
        // The old proposal (2 holders) has Alice's first vote and Bob's; the
        // newer one (4 holders) has only Alice's second vote.
        let old = vouched("p1", "review", "approved", &[(ALICE, T1), (BOB, T3)]);
        let newer = vouched("p2", "review", "approved", &[(ALICE, T2)]);
        let derived = fold("review", &flow, &[old, newer], &population);
        assert_eq!(derived.state, "review", "2 of 4 is not a majority");
    }

    /// `every` needs the holders it counted. Carol, granted after the proposal,
    /// may vote, but her vote cannot stand in for Bob's.
    #[test]
    fn a_later_holder_cannot_vote_in_place_of_one_the_rule_counted() {
        let flow = ratio_flow(1, 1, false);
        let population = electorate(vec![
            member(ALICE, T1, None),
            member(BOB, T1, None),
            member(CAROL, T2, None),
        ]);
        let with = |second: &'static str| {
            let mut atom = vouched("p1", "review", "approved", &[(ALICE, T1), (second, T3)]);
            atom.atom.proposed_at = T1.to_string();
            fold("review", &flow, &[atom], &population)
        };
        assert_eq!(with(CAROL).state, "review", "Bob did not sign");
        let settled = with(BOB);
        assert_eq!(settled.state, "approved");
        assert_eq!(settled.settled[0].voters, [ALICE, BOB]);
    }

    /// A holder revoked before voting blocks `every` on that proposal only: a
    /// new proposal is measured on the role as it is then.
    #[test]
    fn a_new_proposal_after_a_revocation_is_measured_anew() {
        let flow = ratio_flow(1, 1, false);
        let population = electorate(vec![
            member(ALICE, T1, None),
            member(BOB, T1, None),
            member(CAROL, T1, Some(("ns://admin", T2))),
        ]);
        let old = vouched("p1", "review", "approved", &[(ALICE, T1), (BOB, T1)]);
        assert_eq!(
            fold("review", &flow, &[old.clone()], &population).state,
            "review",
            "Carol held the role at T1 and did not sign"
        );
        let new = vouched("p2", "review", "approved", &[(ALICE, T3)]);
        let derived = fold("review", &flow, &[old, new], &population);
        assert_eq!(
            derived.state, "approved",
            "Alice and Bob are every holder at T3"
        );
    }

    /// A later edge measures the role no earlier than the walk's arrival.
    #[test]
    fn a_later_edge_measures_the_role_from_the_walks_arrival() {
        let edge = |after: &str| {
            let rule = ConsensusRule {
                n: None,
                ratio: Some(ConsensusRatio {
                    num: 1,
                    den: 2,
                    strict: true,
                }),
                from_role: Some(reviewer_role()),
            };
            let atom = vouched("p1", "review", "approved", &[(ALICE, T1)]);
            let population = [
                member(ALICE, T1, None),
                member(BOB, T2, None),
                member(CAROL, T2, None),
            ];
            super::super::settle_pool(
                "review",
                "approved",
                after,
                &rule,
                &[&atom],
                Some(&population),
            )
        };
        assert!(edge(T2).is_none(), "3 holders on arrival: 1 vote is short");
        // KNOWN RESIDUAL, pinned: nothing bounds the first edge, so a lone
        // early holder passes a back-dated first-edge proposal.
        assert!(edge("").is_some());
    }

    /// Symmetric with revocation: a holder granted after the proposal's
    /// time is not a holder as of it. The proposal was written when only
    /// Alice and Carol held the role — Dave's grant at T3 postdates it, so
    /// two votes of the two holders is a strict majority.
    #[test]
    fn a_holder_granted_after_the_proposal_is_not_counted() {
        let flow = ratio_flow(1, 2, true);
        let population = electorate(vec![
            member(ALICE, T1, None),
            member(CAROL, T1, None),
            member(DAVE, T3, None),
        ]);
        // The proposal is dated T2 — before Dave's T3 grant.
        let derived = fold(
            "review",
            &flow,
            &[
                vouched("p1", "review", "approved", &[(ALICE, T2)]),
                vouched("p2", "review", "approved", &[(CAROL, T2)]),
            ],
            &population,
        );
        assert_eq!(derived.state, "approved", "electorate is 2 at T2");

        // A proposal written when Dave already held the role counts three
        // holders — whose strict majority is still 2.
        let derived = fold(
            "review",
            &flow,
            &[
                vouched("p1", "review", "approved", &[(ALICE, T3)]),
                vouched("p2", "review", "approved", &[(CAROL, T3)]),
            ],
            &electorate(vec![
                member(ALICE, T1, None),
                member(CAROL, T1, None),
                member(DAVE, T3, None),
            ]),
        );
        assert_eq!(
            derived.state, "approved",
            "3 holders, strict majority = 2: still passes"
        );
    }

    /// `required` in integer math, on every peer alike.
    #[test]
    fn ratio_required_computes_the_threshold() {
        let cases: &[((u32, u32, bool), usize, Option<u64>)] = &[
            ((1, 1, false), 3, Some(3)),
            ((1, 2, false), 4, Some(2)),
            ((1, 2, true), 4, Some(3)),
            ((1, 2, true), 5, Some(3)),
            ((2, 3, false), 5, Some(4)),
            ((2, 3, false), 3, Some(2)),
            ((1, 3, false), 7, Some(3)),
            // Malformed or undeterminable: no threshold.
            ((1, 1, false), 0, None),
            ((0, 1, false), 4, None),
            ((1, 0, false), 4, None),
            ((4, 3, false), 4, None),
        ];
        for &((num, den, strict), size, expected) in cases {
            assert_eq!(
                ConsensusRatio { num, den, strict }.required(size),
                expected,
                "{num}/{den} strict={strict} of {size}"
            );
        }
    }

    /// `{ n: 0 }` still never passes — "nobody set a threshold" is not
    /// "everybody passes". A rule that sets both `n` and `ratio`, or
    /// neither, has no threshold either: the malformed shape
    /// `decode_consensus_rule` refuses upstream, answered here for a rule
    /// built in code.
    #[test]
    fn a_rule_with_no_threshold_never_passes() {
        let zero = ConsensusRule {
            n: Some(0),
            ratio: None,
            from_role: None,
        };
        assert!(!quorum(&zero, 5, None), "n: 0 is a misconfiguration");
        let both = ConsensusRule {
            n: Some(1),
            ratio: Some(ConsensusRatio {
                num: 1,
                den: 1,
                strict: false,
            }),
            from_role: None,
        };
        let neither = ConsensusRule {
            n: None,
            ratio: None,
            from_role: None,
        };
        for rule in [both, neither] {
            assert!(
                !quorum(&rule, 5, Some(5)),
                "a rule that sets both or neither has no threshold"
            );
        }
    }
}
