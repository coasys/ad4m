//! Who may vote: resolving a rule's `fromRole` gate, **as of each vote's own
//! timestamp** (#1027).
//!
//! This is the only step of a state read that touches the store, which is
//! why it happens in the loader and not in [`fold`](super::fold). It fails
//! closed in every direction: a store error aborts the read rather than
//! mis-counting a vote; a role query that cannot tell one DID from another
//! is an error rather than "everybody passes"; a role instance no qualifying
//! link can date grants nothing rather than "granted since forever".
//!
//! ## What a grant is, and what a revocation is
//!
//! A grant is a role instance — whatever class the flow author chose — that the
//! rule's query matches for a DID. A revocation is a signed tombstone link
//! on that instance, [`ROLE_GRANT_REVOKED_PREDICATE`](super::atom::ROLE_GRANT_REVOKED_PREDICATE)
//! naming the revoked DID,
//! **never a deletion**. Role instances stay in the graph for good; the tombstone
//! ends the instance's validity for that DID from the tombstone's own timestamp.
//! Both are Shared links on the same trust substrate as the votes.
//!
//! This puts one convention on social DNA authors: **role instances are add-only,
//! and membership ends only through tombstones.** The role query runs against
//! the *current* graph — only the instance's existence is windowed in time — so a
//! query keyed on a mutable property (`where: { active: true }`) reopens the
//! deletion problem through the side door: flipping the property makes the
//! instance vanish from historical verdicts too, un-settling edges its votes once
//! settled. State that changes belongs in new instances, not in edited ones.
//!
//! **A role class must be concrete.** Rule 2 below reads the grantee's own
//! links on the predicates of the class `fromRole` names (`get_shape`). For
//! an abstract class (#1435) those are the abstract shape's predicates, but a
//! conforming concrete class can keep a property on another predicate or
//! under an alias. Its rows then carry no grantee link the rule can read, so
//! under `author: "$did"` the role fails closed and grants nobody: a `warn!`,
//! or an `Err` when a row has no `links` key that the query asked for.
//!
//! ## As-of gating
//!
//! Every vote is gated against the graph *as it stood at the vote's
//! timestamp*: an instance counts toward the rule's `count` for a vote at `t` iff
//! it was granted at or before `t` and no authorised revocation of it
//! existed at or before `t` — `granted_at <= t < revoked_at`. Both bounds
//! are deliberate: a grant written in the same instant as the vote counts,
//! and a revocation written in the same instant as the vote already gates
//! it ([`RoleGrantWindow::open_at`]). Eligibility is therefore a function of
//! graph *content* alone. A newcomer replica deriving from scratch reaches
//! the state everyone else holds, an edge settled by a then-eligible voter
//! stays settled after the voter is revoked, and a revocation that syncs in
//! late heals exactly like a late vote — the fold re-runs and re-derives.
//!
//! ## Where the timestamps come from
//!
//! - `granted_at`, for every role query without `producedByFlow`, comes from
//!   one rule ([`dating`]), applied where the evidence is collected and again
//!   in [`RoleGrantEvidence::resolve`]:
//!
//!   1. **DID fields.** A `where` field whose translated condition is the
//!      candidate's DID is a DID field: `didProperty` is one, `member: "$did"`
//!      another. A grant link is a link on a DID field that names the DID,
//!      whose signature verifies, and whose author [`granter_authorised`](evidence::granter_authorised)
//!      accepts, the same function that decides who may revoke. The grant
//!      counts from the earliest grant link.
//!   2. **`author: "$did"`** (and `didProperty: "author"`, which says the
//!      same), in a rule with no DID field. The grant is the instance
//!      itself, written by the grantee. It counts from the earliest link on
//!      the instance, on a predicate the class declares, whose signature
//!      verifies and whose author is the candidate. The author condition
//!      must be `$did` itself: `author: { in: ["$did", admin] }` is not.
//!   3. A rule with a DID field is dated by rule 1 alone, even where it also
//!      says `author: "$did"`. Rule 1 already accepts the grantee's own link
//!      on the field when the author condition admits `$did`, and it must
//!      also accept a link from any other granter the condition admits
//!      (`author: { in: ["$did", admin] }`, or `or` arms `author: "$did"` /
//!      `author: admin`, which the translator collapses into that list). So
//!      in a rule whose `or` arms mix a DID field with a separate
//!      `author: "$did"` arm, a candidate who matches only that arm is not
//!      granted.
//!   4. A rule with neither, or an instance with no qualifying link, grants
//!      nothing: the instance contributes no window. Nothing else dates a
//!      grant, not the instance's own timestamp, not a link from anyone the
//!      rule does not accept.
//!
//!   Before #1063 the grant counted from the earliest link naming the DID
//!   from any author, signed or not, and a rule with no `didProperty` fell
//!   back to the instance's earliest link, so anyone could back-date a grant.
//! - `granted_at` is **the granting run's quorum time** when the role query
//!   declares `producedByFlow`, and then nothing else may date it — not the
//!   assignment link, not the instance timestamp, not even as a fallback. See
//!   [`grant`](super::grant).
//! - `revoked_at` is the tombstone's link timestamp, for both kinds.
//!
//! Timestamps are compared as **parsed instants** ([`super::time`]), never
//! as strings: they are client-asserted RFC 3339 and clients disagree on
//! flavour (`+00:00` vs `Z`, fractional digits, non-UTC offsets), so string
//! order diverges from instant order inside a second (#1000). Anything that
//! cannot be placed in time fails closed — see [`RoleGrantWindow::open_at`]
//! and [`fold`](super::fold) § *Ordering and time*.
//!
//! ## Authority
//!
//! A grant link and a tombstone each count only when the signature verifies
//! **and** the author is one the grant's own rule accepts as a granter: the
//! role query's `author` condition (top level, and any `or` branch) is
//! applied to the link's author through `model_query`'s own condition
//! evaluator ([`granter_authorised`](evidence::granter_authorised)). The translator nests that condition under
//! every `where` field the rule filters on, `{ forTask: { eq: T, author: A },
//! agent: { eq: did, author: A } }`, and under the fields of every `or` arm
//! that names no author of its own, so a grant counts only when A wrote the
//! `agent` link and every other `where` link the rule matches on (#1114), and
//! a revocation only when A wrote the tombstone. The `linkedTo` link is not
//! one of them: it is matched from any author until `model_query` can scope
//! the parent link (#1139). The condition is read from the *translated*
//! query — `$did` is already substituted to the candidate whose membership
//! is being tested, and never stands for anyone's author — so
//! `where: { author: "did:…admin" }` makes grants *and* revocations
//! admin-only, while `author: "$did"` requires the author to be that
//! candidate: a role that can only be self-granted is therefore also only
//! self-revoked, and dated only by the grantee's own links. A rule with no
//! author condition lets anyone grant — and, symmetrically, anyone revoke —
//! which is exactly the authority that social DNA already declares.
//!
//! ## Accepted caveat: author-asserted timestamps
//!
//! A tombstone's timestamp is asserted by its author, so an admin could
//! back-date a revocation and retroactively un-settle an edge; the same holds
//! for a grant link an admin back-dates. That is an escalation of *timing*
//! only, within an authority the social DNA already grants: the admin
//! controls membership, and a back-dated grant or revocation achieves nothing
//! a genuinely earlier one would not have. Nobody else can move either edge:
//! their links do not count. Documented, not
//! engineered around, in v1 (#1027).
//!
//! The half of this that *is* engineered around is the **grant** side, for
//! roles granted as flow outputs: a `producedByFlow` grant is dated from
//! [`SettledEdge::settled_at`](super::fold::SettledEdge) — the moment the
//! n-th distinct eligible voter signed — which no single party picks and
//! nobody can back-date without producing a different quorum. The replica
//! that collects the evidence checks that against the receipt in its own
//! graph; a reader of a serialised read-set trusts the carried date (see
//! [`grant`](super::grant) § *What a receipt of a gated flow proves*).
//!
//! ## History
//!
//! Before #1027 roles were re-derived live against the current graph and
//! revocation meant deleting the instance, so revoking someone later un-settled
//! an edge their vote had settled and replicas disagreed depending on when
//! they first derived. Windows fixed that; they were then *asserted* by the
//! replica that read them. Now the read-set carries the
//! [`RoleGrantEvidence`] — the grant links and tombstones themselves — and
//! [`RoleGrantEvidence::resolve`] recomputes the [`RoleGrantWindow`]s from
//! them, so a minted token's backing states no chronology of its own: it
//! hands over the signed material and lets the reader do the arithmetic.
//!
//! ## Same filter at collection and at read
//!
//! Whatever decides that a link counts toward a DID's membership must run
//! identically at the store boundary (when evidence is collected) and in
//! [`RoleGrantEvidence::resolve`] (when it is read) — otherwise the minter
//! and the verifier disagree, which either mints receipts that fail their own
//! verification or lets material the minter dropped widen a window. Hence one
//! predicate per link kind, called from both sites:
//! [`GrantDating`](dating::GrantDating) for the links that date a grant and
//! [`revocation_link_counts_for_did`](crate::perspectives::flow_evaluator::revocation_link_counts_for_did)
//! for tombstones. Collection filters the dating links before it caps them,
//! so links that do not count cannot evict one that does.

pub mod dating;
pub mod evidence;
#[cfg(test)]
mod test_support;
pub mod window;

use super::atom::{TransitionAtom, Vote};
use crate::perspectives::flow_context::FlowInstanceRecord;
pub use crate::perspectives::flow_evaluator::RoleRevocation;
use crate::perspectives::flow_evaluator::{
    cardinality_satisfied, population_query_input, requires_query_input, run_query,
    RequiresQueryable, RoleGrantLinks,
};
use crate::perspectives::model_query::{links_rows, utils::parse_literal_value};
use crate::perspectives::shacl_parser::{role_names_member_field, ConsensusRule, ModelQuery};
use crate::types::LinkExpression;
use dating::{names_a_fixed_did, GrantDating};
pub use evidence::{RoleGrantEvidence, RoleInstanceHistory};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};
pub use window::{RoleGrant, RoleGrantWindow};

/// Ask a `fromRole` gate about each candidate and collect the links behind
/// each matched instance's history, so the fold can gate every vote as of its
/// own timestamp — and so a reader can re-derive that gating from the links
/// rather than from our summary of them.
///
/// Both role-query shapes collapse into one per-candidate membership check,
/// because the fold only ever intersects the role set with the DIDs that
/// actually voted:
///
/// - a `$did`-templated query substitutes the candidate's DID directly;
/// - a `didProperty` query becomes `where.<prop> = candidate`, the
///   membership form of "extract the DIDs from the role instances".
///
/// A query that references the DID in neither way cannot discriminate
/// between candidates, and "I cannot determine membership" must never
/// degrade to "everyone is a member" — so it is an `Err`, as is any store or
/// translation failure. Timing is **not** decided here: an instance no link
/// can date grants nothing in [`RoleGrantEvidence::resolve`], on both sides
/// of the wire.
///
/// The dating links and the signed tombstones come back with the matches:
/// the role query asks `model_query` for [`RoleGrantLinks::query_keys`] and
/// [`RoleGrantLinks::from_instance`] reads each match's history off the
/// result, so the fan-out is one `model_query` per candidate, plus one
/// [`RequiresQueryable::class_predicates`] per role under `author: "$did"`.
/// The dating links are filtered by [`GrantDating`] there and again by the
/// reader; the tombstones travel without the authority filter and the reader
/// applies [`granter_authorised`](evidence::granter_authorised) itself, so a
/// minter cannot silently mis-apply the rule. Nothing here is queried again
/// by the fold.
pub async fn resolve_role_grants<Q: RequiresQueryable + ?Sized>(
    perspective: &Q,
    to_state: &str,
    role: &ModelQuery,
    record: &FlowInstanceRecord,
    candidates: &[String],
) -> anyhow::Result<Vec<RoleGrantEvidence>> {
    // `unwrap_or(false)` routes a serde failure into the same `Err` below —
    // "couldn't even inspect the rule" is the purest can't-determine case.
    let did_dependent = role.did_property.is_some()
        || serde_json::to_string(role)
            .map(|s| s.contains("$did"))
            .unwrap_or(false);
    if !did_dependent {
        anyhow::bail!(
            "resolve_role_grants: fromRole query on `{}` references neither `didProperty` nor `$did` — it cannot discriminate between DIDs, so membership is undeterminable; refusing to gate (fail-closed)",
            role.class_name
        );
    }

    // A `producedByFlow` gate is decided here, against this replica's own
    // graph, once for the whole role: every receipt fully verified, bound to
    // `(role.class_name, id)`. A flow this replica does not hold is an ERROR
    // that propagates — see `grant`. Every other role pays nothing.
    let produced = match &role.produced_by_flow {
        Some(spec) => {
            Some(super::grant::produced_at_by_instance(perspective, &role.class_name, spec).await?)
        }
        None => None,
    };

    // Under `author: "$did"` with no DID field any link the grantee wrote on
    // the instance can date the grant, so the role query asks for every predicate the class
    // declares. Asked once per role; unused otherwise.
    let mut own_link_keys: Option<Vec<String>> = None;

    let mut evidence = Vec::with_capacity(candidates.len());
    for did in candidates {
        // `links` is added to this read only. The translated query `resolve`
        // reads the authority rule from is rebuilt by the reader without it.
        let mut input = requires_query_input(role, record, did)?;
        let dating = GrantDating::new(role, &input, did)?;
        if dating.by_grantee && own_link_keys.is_none() {
            own_link_keys = Some(perspective.class_predicates(&role.class_name).await?);
        }
        let own_keys = own_link_keys.as_deref().unwrap_or_default();
        input["links"] = Value::from(RoleGrantLinks::query_keys(&dating, own_keys));
        let matched = run_query(perspective, &role.class_name, &input).await?;

        let mut instances = Vec::with_capacity(matched.len());
        for item in &matched {
            let content: Value = serde_json::from_str(&item.content)?;
            let links = RoleGrantLinks::from_instance(&content, &dating, own_keys)?;
            instances.push(RoleInstanceHistory {
                instance_id: item.id.clone(),
                grant_links: links.grant_links,
                grantees_own_links: links.grantees_own_links,
                revocation_links: links.revocation_links,
                produced_at: produced
                    .as_ref()
                    .and_then(|by_id| by_id.get(&item.id).cloned()),
            });
        }
        // Stable by instance URI: the read-set must not depend on the order a
        // store happens to return matches in. The *view*'s order is
        // `resolve`'s business (by grant time); this is only the carrier.
        instances.sort_by(|a, b| a.instance_id.cmp(&b.instance_id));

        evidence.push(RoleGrantEvidence {
            to_state: to_state.to_string(),
            role_class: role.class_name.clone(),
            did: did.clone(),
            instances,
        });
    }
    Ok(evidence)
}

/// The DID a grant link's target names, in either spelling the SDNA writes —
/// the bare `did:…` or the `literal:string:`-encoded one. `None` for a
/// target that names no DID: it cannot make anyone a member.
fn did_named_by_target(target: &str) -> Option<String> {
    // The legacy `literal://` spelling first: `parse_literal_value` reads
    // only the current `literal:` form.
    let target = crate::utils::normalize_legacy_literal(target);
    let decoded = parse_literal_value(&target).as_str()?.to_string();
    decoded.starts_with("did:").then_some(decoded)
}

/// The most members a `ratio` rule's role may hold, former holders included.
/// Each one's grant history is in the read set. Only a DID an *authorised*
/// grant link names is counted, so a member who cannot grant cannot push the
/// count over the bound with links of its own.
pub(crate) const MAX_ELECTORATE: usize = 1_000;

/// Every member of a `ratio` rule's `fromRole`, as the same per-member
/// [`RoleGrantEvidence`] [`resolve_role_grants`] collects — the electorate
/// the ratio is a fraction of. A ratio threshold divides by the
/// population's size, so it needs evidence for holders who never vote.
///
/// One [`population_query_input`] finds the role's instances, and their links
/// name the candidates. For a role that is a `didProperty` and plain
/// conditions, being named by a grant link on a matched instance is all a
/// member's own query asks, so the evidence is read off the same result.
/// Other roles ([`one_query_decides_members`]) say more about the member, and
/// each candidate is put to [`resolve_role_grants`], which costs one query
/// per candidate. Someone the voter gate would refuse is never a member:
/// counting them would let anybody raise the threshold.
///
/// The [`MAX_ELECTORATE`] bound counts only DIDs an authorised grant link
/// names (see the scan below): a link nobody's rule accepts names nobody, so
/// it cannot inflate the electorate. A role with more members than that has
/// no population, so its `ratio` never passes, and the other edges of the
/// flow still settle.
///
/// Fail-closed like its sibling: a role whose member set cannot be
/// enumerated (the shapes `consensus_ratio_ok` already refuses) is an `Err`,
/// and every store error propagates.
pub async fn resolve_role_population<Q: RequiresQueryable + ?Sized>(
    perspective: &Q,
    to_state: &str,
    role: &ModelQuery,
    record: &FlowInstanceRecord,
) -> anyhow::Result<Vec<RoleGrantEvidence>> {
    if !role_names_member_field(role) || cardinality_satisfied(role.count.as_ref(), 0) {
        anyhow::bail!(
            "resolve_role_population: fromRole on `{}` names no enumerable member field, or its `count` is satisfied by zero — it cannot be counted, so its population is undeterminable; refusing (fail-closed)",
            role.class_name
        );
    }
    // One field for the whole role (`role_names_member_field`); `author`: the
    // member is the instance's author.
    let field = role.did_property.as_deref().filter(|p| *p != "author");

    let mut input = population_query_input(role, record)?;
    let one_query = one_query_decides_members(role, &input);
    let mut link_keys: Vec<String> = field.map(str::to_string).into_iter().collect();
    link_keys.push(super::atom::ROLE_GRANT_REVOKED_PREDICATE.to_string());
    input["links"] = Value::from(link_keys);
    let matched = run_query(perspective, &role.class_name, &input).await?;

    // `BTreeMap`/`BTreeSet`: the carried evidence must not depend on the
    // order the store returns anything in.
    let mut named: BTreeSet<String> = BTreeSet::new();
    let mut instances: Vec<(&str, Value, BTreeSet<String>)> = Vec::with_capacity(matched.len());
    for item in &matched {
        let content: Value = serde_json::from_str(&item.content)?;
        let candidates: BTreeSet<String> = match field {
            Some(field) => links_rows::<LinkExpression>(&content, field)?
                .iter()
                .filter_map(|link| did_named_by_target(&link.data.target))
                .collect(),
            None => content
                .get("author")
                .and_then(Value::as_str)
                .map(str::to_string)
                .into_iter()
                .collect(),
        };
        named.extend(candidates.iter().cloned());
        instances.push((&item.id, content, candidates));
    }

    // The DIDs the electorate bound counts: a DID counts only when a grant
    // link carrying the rule's `author` authority names it on a matched
    // instance — the same [`GrantDating::is_grant_link`] the member check
    // itself applies, signature included. Counting every target a member
    // field happens to name would let any agent write self-signed grant
    // links for DIDs it may not grant, push the electorate past the bound,
    // and so empty the population of a role it has no authority over.
    // An author-scoped member field is immune by construction: the named
    // DID is the instance's own author — a signature fact no added link can
    // multiply.
    let members: BTreeSet<String> = match field {
        None => named,
        Some(field) => {
            let mut members = BTreeSet::new();
            // One translated query per distinct DID, so the authority check
            // runs `granter_authorised` exactly as the member check does.
            let mut dating_by_did: BTreeMap<String, GrantDating> = BTreeMap::new();
            for (id, content, _) in &instances {
                for link in links_rows::<LinkExpression>(content, field)? {
                    let Some(did) = did_named_by_target(&link.data.target) else {
                        continue;
                    };
                    let dating = match dating_by_did.get(&did) {
                        Some(dating) => dating,
                        None => {
                            let input = requires_query_input(role, record, &did)?;
                            dating_by_did
                                .insert(did.clone(), GrantDating::new(role, &input, &did)?);
                            &dating_by_did[did.as_str()]
                        }
                    };
                    if dating.is_grant_link(&link, id) {
                        members.insert(did);
                    }
                }
            }
            members
        }
    };
    if members.len() > MAX_ELECTORATE {
        log::warn!(
            "the `{}` role has {} members under an authorised grant, more than the {MAX_ELECTORATE} \
             a `ratio` rule counts, so no transition into `{to_state}` passes",
            role.class_name,
            members.len()
        );
        return Ok(Vec::new());
    }
    if !one_query {
        let candidates: Vec<String> = members.into_iter().collect();
        let mut evidence =
            resolve_role_grants(perspective, to_state, role, record, &candidates).await?;
        evidence.retain(|e| !e.instances.is_empty());
        return Ok(evidence);
    }

    let mut by_did: BTreeMap<String, Vec<RoleInstanceHistory>> = BTreeMap::new();
    for (id, content, candidates) in &instances {
        for did in candidates {
            if !members.contains(did) {
                continue;
            }
            // The candidate's own translated query and dating rule, so
            // `from_instance` carries exactly the links that would ride for
            // this member under `resolve_role_grants`.
            let dating = GrantDating::new(role, &requires_query_input(role, record, did)?, did)?;
            let links = RoleGrantLinks::from_instance(content, &dating, &[])?;
            if dating
                .granted_at(id, &links.grant_links, &links.grantees_own_links)
                .is_some()
            {
                by_did
                    .entry(did.clone())
                    .or_default()
                    .push(RoleInstanceHistory {
                        instance_id: id.to_string(),
                        grant_links: links.grant_links,
                        grantees_own_links: links.grantees_own_links,
                        revocation_links: links.revocation_links,
                        produced_at: None,
                    });
            }
        }
    }
    Ok(by_did
        .into_iter()
        .map(|(did, mut instances)| {
            instances.sort_by(|a, b| a.instance_id.cmp(&b.instance_id));
            RoleGrantEvidence {
                to_state: to_state.to_string(),
                role_class: role.class_name.clone(),
                did,
                instances,
            }
        })
        .collect())
}

/// Whether the instances of [`population_query_input`] and their grant links
/// settle who a member is. Not when a condition depends on the member: the
/// member is the instance's author, an `or` arm may ask something else of
/// each member, a fixed DID in the `where` is a grant field for the member who
/// is that DID, and a `producedByFlow` date is not tied to a grant link.
fn one_query_decides_members(role: &ModelQuery, population_query: &Value) -> bool {
    role.did_property.as_deref() != Some("author")
        && role.or.as_ref().is_none_or(Vec::is_empty)
        && role.produced_by_flow.is_none()
        && !names_a_fixed_did(population_query)
}

/// The votes on `atom` that its rule admits — pure, so the fold's inputs can
/// be rebuilt from a serialised read-set. A rule without a `fromRole` admits
/// every vote; with one, a vote counts only when the grant for that atom's
/// target state and that voter satisfied the rule's `count` **at the vote's
/// own timestamp** ([`RoleGrant::eligible_at`]). No grant, no vote.
pub fn eligible_votes(
    atom: &TransitionAtom,
    rule: &ConsensusRule,
    grants: &[RoleGrant],
) -> Vec<Vote> {
    let Some(role) = rule.from_role.as_ref() else {
        return atom.votes.clone();
    };
    atom.votes
        .iter()
        .filter(|vote| {
            grants.iter().any(|g| {
                g.to_state == atom.to_state
                    && g.did == vote.did
                    && g.eligible_at(&vote.at, role.count.as_ref())
            })
        })
        .cloned()
        .collect()
}

#[cfg(test)]
mod tests {
    use super::test_support::*;
    use super::*;
    use serde_json::{json, Value};
    /// `(name, role query, member DIDs, candidates, expected eligible set,
    /// expected query count)`.
    #[tokio::test]
    #[rustfmt::skip]
    async fn both_role_query_shapes_resolve_per_candidate() {
        type Case = (&'static str, Value, Vec<&'static str>, Vec<&'static str>, Vec<&'static str>, Option<usize>);
        let cases: Vec<Case> = vec![
            ("shape 1: didProperty filters candidates",
             json!({ "className": "ns://Reviewer", "didProperty": "agent" }),
             vec![ALICE()], vec![ALICE(), BOB()], vec![ALICE()], Some(2)),
            ("shape 2: $did token substitutes per candidate",
             // `agent`, the stub's grant key: a `$did` field is dated by its own links.
             json!({ "className": "ns://Member", "where": { "agent": "$did" } }),
             vec![BOB()], vec![ALICE(), BOB()], vec![BOB()], None),
            ("one role instance does not satisfy count.min = 2",
             json!({ "className": "ns://Reviewer", "didProperty": "agent", "count": { "min": 2 } }),
             vec![ALICE()], vec![ALICE()], vec![], None),
        ];

        for (name, role_json, member_dids, candidates, expected, expect_calls) in cases {
            let stub = members(&member_dids);
            let role = role(role_json);
            let evidence =
                resolve_role_grants(&stub, "approved", &role, &record(), &dids(&candidates))
                    .await
                    .unwrap();
            let grants = views(&evidence, &role);
            assert_eq!(eligible_now(&grants, role.count.as_ref()), expected.to_vec(), "{name}");
            assert_eq!(grants.len(), candidates.len(), "{name}: one verdict per candidate");
            for g in &grants {
                assert_eq!(g.to_state, "approved", "{name}: verdicts are per target state");
                assert_eq!(g.instances, g.windows.iter().map(|w| w.instance_id.clone()).collect::<Vec<_>>(),
                           "{name}: `instances` is the windows' IDs");
                for w in &g.windows {
                    assert_eq!(w.granted_at, T0, "{name}: dated by admin's grant link");
                    assert!(w.revocations.is_empty(), "{name}: no tombstones were reported");
                }
            }

            if let Some(n) = expect_calls {
                let calls = stub.calls.lock().unwrap();
                assert_eq!(calls.len(), n, "{name}: one membership query per candidate");
                for (call, candidate) in calls.iter().zip(candidates) {
                    assert!(call.contains(candidate),
                            "{name}: each query carries its candidate's DID: {calls:?}");
                }
            }
        }
    }

    /// Every failure mode fails CLOSED — error out, never degrade to
    /// "everyone passes". A `fromRole` is a security rule, and a
    /// misconfigured security rule admits nobody.
    #[tokio::test]
    #[rustfmt::skip]
    async fn every_role_failure_is_an_error_not_allow_all() {
        let cases: Vec<(&str, RoleStub, Value, &str)> = vec![
            ("a query that cannot discriminate between DIDs",
             RoleStub { unconditional_instances: Some(1), ..Default::default() },
             json!({ "className": "ns://Quorum", "where": { "open": true } }), "cannot discriminate"),
            ("a store error",
             RoleStub { error: Some("store down".into()), ..Default::default() },
             json!({ "className": "ns://Reviewer", "didProperty": "agent" }), "store down"),
            ("a role query model_query cannot express",
             RoleStub::default(),
             json!({ "className": "ns://Reviewer", "didProperty": "agent",
                     "where": { "status": { "matches": ".*" } } }), ""),
        ];

        for (name, stub, role_json, expect_contains) in cases {
            let err = resolve_role_grants(&stub, "approved", &role(role_json), &record(), &dids(&[ALICE()]))
                .await
                .expect_err(name);
            assert!(err.to_string().contains(expect_contains), "{name}: got {err:#}");
        }

        // Timing fails closed one step later, in the pure resolve, so it fails
        // the same way for a reader off-perspective: an instance no link can
        // date grants nothing, rather than gating everything.
        let stub = RoleStub { undated_instances: true, ..members(&[ALICE()]) };
        let undated = role(json!({ "className": "ns://Reviewer", "didProperty": "agent" }));
        let evidence = resolve_role_grants(&stub, "approved", &undated, &record(), &dids(&[ALICE()]))
            .await
            .expect("collecting the links themselves cannot fail on timing");
        assert_eq!(evidence[0].instances.len(), 1, "the instance matched");
        let grant = evidence[0].resolve(&translated(&undated, ALICE()), &undated).expect("resolves");
        assert!(grant.windows.is_empty(), "but nothing dates it, so it is no grant");
        assert!(!grant.eligible_at(NOW, None));

        // And the undeterminable rule never even runs a query.
        let stub = RoleStub { unconditional_instances: Some(1), ..Default::default() };
        let _ = resolve_role_grants(
            &stub, "approved",
            &role(json!({ "className": "ns://Quorum", "where": { "open": true } })),
            &record(), &dids(&[ALICE()]),
        ).await;
        assert!(stub.calls.lock().unwrap().is_empty(), "no query may run for an undeterminable rule");
    }

    /// `resolve_role_population` enumerates the electorate one query could
    /// reach: each instance's DID fields name its member, and the member's
    /// evidence resolves to the same windows `resolve_role_grants` would
    /// collect for that DID. This is what a `ratio` threshold divides by —
    /// including holders who never cast a vote.
    #[tokio::test]
    async fn the_population_enumerates_every_member_from_the_grant_links() {
        // Three role instances: Alice's and Bob's stand, Lead's ended at
        // T1 — a member the windows still describe as a holder until then.
        let stub = RoleStub {
            unconditional_instances: Some(3),
            histories: [
                ("r0".to_string(), history(ALICE(), Some(T0), &[])),
                ("r1".to_string(), history(BOB(), Some(T0), &[])),
                (
                    "r2".to_string(),
                    history(LEAD(), Some(T0), &[(ADMIN(), T1)]),
                ),
            ]
            .into_iter()
            .collect(),
            ..Default::default()
        };
        let role = role(json!({ "className": "ns://Reviewer", "didProperty": "agent" }));

        let evidence = resolve_role_population(&stub, "approved", &role, &record())
            .await
            .expect("an enumerable role resolves");
        let mut member_dids: Vec<&str> = evidence.iter().map(|e| e.did.as_str()).collect();
        member_dids.sort();
        let mut expected = vec![ALICE(), BOB(), LEAD()];
        expected.sort_unstable();
        assert_eq!(member_dids, expected, "every holder is evidence");

        // The same `views` the fold consumes: all three held the role at
        // T0; after Lead's T1 tombstone the electorate is two.
        let grants = views(&evidence, &role);
        assert_eq!(grants.iter().filter(|g| g.eligible_at(T0, None)).count(), 3);
        let mut standing = eligible_now(&grants, None);
        standing.sort_unstable();
        let mut two = vec![ALICE(), BOB()];
        two.sort_unstable();
        assert_eq!(standing.to_vec(), two, "Lead's grant ended at T1");

        // One membership query, not one per member.
        let calls = stub.calls.lock().unwrap();
        assert_eq!(calls.len(), 1, "a single population query ran: {calls:?}");
        assert!(
            !member_dids.iter().any(|d| calls[0].contains(d)),
            "the population query names no member DID: {}",
            calls[0]
        );
    }

    /// Where the member's own query says more than "a grant link names me",
    /// each candidate is put to it: the fixed sponsor, and an instance's author.
    #[tokio::test]
    async fn the_population_asks_each_candidate_where_one_query_cannot_decide() {
        for role_json in [
            json!({ "className": "ns://Reviewer", "didProperty": "agent",
                    "where": { "sponsor": ALICE() } }),
            json!({ "className": "ns://Reviewer", "didProperty": "agent",
                    "or": [{ "className": "ns://Reviewer", "where": { "rank": "lead" } }] }),
        ] {
            let stub = RoleStub {
                unconditional_instances: Some(2),
                histories: [
                    ("r0".to_string(), history(ALICE(), Some(T0), &[])),
                    ("r1".to_string(), history(BOB(), Some(T0), &[])),
                ]
                .into_iter()
                .collect(),
                ..Default::default()
            };
            let role = role(role_json);
            let evidence = resolve_role_population(&stub, "approved", &role, &record())
                .await
                .expect("the population resolves");
            let asked = resolve_role_grants(
                &stub,
                "approved",
                &role,
                &record(),
                &evidence.iter().map(|e| e.did.clone()).collect::<Vec<_>>(),
            )
            .await
            .unwrap();
            assert_eq!(evidence.len(), 2);
            assert_eq!(
                json!(evidence),
                json!(asked),
                "the voter gate's own evidence"
            );
        }
    }

    /// Above the bound there is no population, so a `ratio` never passes.
    #[tokio::test]
    async fn a_role_with_too_many_dids_has_no_population() {
        for (holders, expected) in [(MAX_ELECTORATE, MAX_ELECTORATE), (MAX_ELECTORATE + 1, 0)] {
            let stub = RoleStub {
                unconditional_instances: Some(holders),
                histories: (0..holders)
                    .map(|i| {
                        let did = format!("did:key:holder{i}");
                        (format!("r{i}"), history(&did, Some(T0), &[]))
                    })
                    .collect(),
                ..Default::default()
            };
            let role = role(json!({ "className": "ns://Reviewer", "didProperty": "agent" }));
            let evidence = resolve_role_population(&stub, "approved", &role, &record())
                .await
                .expect("the bound is not an error: other edges still settle");
            assert_eq!(evidence.len(), expected);
        }
    }

    /// Naming new holders is grant authority. A member without it cannot
    /// empty the population of an admin-scoped role by stuffing its member
    /// field with self-signed grant links: the electorate bound counts only
    /// DIDs an authorised link names, so Alice stays the population no
    /// matter how many links Mallory writes.
    #[tokio::test]
    async fn self_signed_grants_do_not_count_toward_the_electorate_bound() {
        let histories = |grant_links: Vec<LinkExpression>| {
            [(
                "r0".to_string(),
                RoleGrantLinks {
                    grant_links,
                    grantees_own_links: Vec::new(),
                    revocation_links: Vec::new(),
                },
            )]
            .into_iter()
            .collect()
        };
        let mut grant_links = vec![grant_link_by(ADMIN(), ALICE(), T0)];
        for i in 0..MAX_ELECTORATE + 1 {
            grant_links.push(grant_link_by(MALLORY(), &format!("did:key:fake{i}"), T0));
        }

        // The plain didProperty role: one query decides its members, so the
        // population and member evidence share the same links.
        let stub = RoleStub {
            unconditional_instances: Some(1),
            histories: histories(grant_links.clone()),
            ..Default::default()
        };
        let admin_role = role(json!({
            "className": "ns://Reviewer",
            "didProperty": "agent",
            "where": { "author": ADMIN() }
        }));
        let evidence = resolve_role_population(&stub, "approved", &admin_role, &record())
            .await
            .expect("an enumerable role resolves");
        assert_eq!(
            evidence.iter().map(|e| e.did.as_str()).collect::<Vec<_>>(),
            vec![ALICE()]
        );

        // A role that asks more of a member than being named — a fixed DID
        // on a second field — resolves each member with a query of its own.
        // The bound must keep that loop bounded too: one population query,
        // then one member query for Alice alone.
        let stub = RoleStub {
            unconditional_instances: Some(1),
            histories: histories(grant_links),
            ..Default::default()
        };
        let sponsored_role = role(json!({
            "className": "ns://Reviewer",
            "didProperty": "agent",
            "where": { "author": ADMIN(), "sponsor": ALICE() }
        }));
        let evidence = resolve_role_population(&stub, "approved", &sponsored_role, &record())
            .await
            .expect("an enumerable role resolves");
        assert_eq!(
            evidence.iter().map(|e| e.did.as_str()).collect::<Vec<_>>(),
            vec![ALICE()]
        );
        assert_eq!(
            stub.calls.lock().unwrap().len(),
            2,
            "one population query, then one member query — the fakes never became candidates"
        );
    }

    /// `did_named_by_target` reads the two spellings a member DID reaches a
    /// grant link's target in — bare `did:` and `literal:string:`-encoded,
    /// the legacy `literal://` form included — and nothing else.
    #[test]
    fn did_named_by_target_reads_both_did_spellings_and_no_other_target() {
        let did = "did:key:zAlice";
        let encoded = format!("literal:string:{}", urlencoding::encode(did));
        let legacy = format!("literal://string:{}", urlencoding::encode(did));
        for target in [did, encoded.as_str(), legacy.as_str()] {
            assert_eq!(
                did_named_by_target(target).as_deref(),
                Some(did),
                "{target}"
            );
        }
        for target in [
            "",
            "ad4m://subject/x",
            "literal://",
            "literal:string:not-a-did",
            "literal:number:1",
            "literal:boolean:true",
        ] {
            assert_eq!(did_named_by_target(target), None, "{target}");
        }
    }

    /// A role whose members cannot be enumerated — the shapes
    /// `consensus_ratio_ok` refuses on the way in — still fails closed here:
    /// no `didProperty` and no `author`-scoped member means nothing to count.
    #[tokio::test]
    async fn a_role_with_no_enumerable_member_field_refuses_the_population() {
        for role_json in [
            json!({ "className": "ns://Quorum" }),
            json!({ "className": "ns://Quorum", "didProperty": "agent", "count": { "min": 0 } }),
            json!({ "className": "ns://Quorum", "where": { "agent": "$did" } }),
        ] {
            let stub = RoleStub {
                unconditional_instances: Some(1),
                ..Default::default()
            };
            let err = resolve_role_population(&stub, "approved", &role(role_json), &record())
                .await
                .expect_err("a member set that cannot be enumerated refuses");
            assert!(
                err.to_string().contains("enumerable member field"),
                "got {err:#}"
            );
            assert!(
                stub.calls.lock().unwrap().is_empty(),
                "no query runs for a population that cannot be determined"
            );
        }
    }

    fn atom_with_votes(votes: &[(&str, &str)]) -> TransitionAtom {
        let votes: Vec<Vote> = votes
            .iter()
            .map(|(did, at)| Vote {
                did: did.to_string(),
                at: at.to_string(),
                voter: None,
            })
            .collect();
        TransitionAtom {
            uri: "p1".into(),
            from_state: "review".into(),
            to_state: "approved".into(),
            proposer: votes.first().map(|v| v.did.clone()).unwrap_or_default(),
            proposed_at: votes.first().map(|v| v.at.clone()).unwrap_or_default(),
            evidence_hash: "seal".into(),
            outputs_hash: None,
            outputs: Vec::new(),
            votes,
        }
    }

    fn gated_rule(count: Option<Value>) -> ConsensusRule {
        let mut q = json!({ "className": "ns://Reviewer", "didProperty": "agent" });
        if let Some(c) = count {
            q["count"] = c;
        }
        ConsensusRule {
            n: Some(1),
            ratio: None,
            from_role: Some(role(q)),
        }
    }

    fn window(
        instance_id: &str,
        granted_at: &str,
        revocations: &[(&str, &str)],
    ) -> RoleGrantWindow {
        RoleGrantWindow {
            instance_id: instance_id.into(),
            granted_at: granted_at.into(),
            revocations: revocations
                .iter()
                .map(|(by, at)| revocation(by, at))
                .collect(),
        }
    }

    fn grant(to_state: &str, did: &str, windows: Vec<RoleGrantWindow>) -> RoleGrant {
        RoleGrant {
            to_state: to_state.into(),
            role_class: "ns://Reviewer".into(),
            did: did.into(),
            instances: windows.iter().map(|w| w.instance_id.clone()).collect(),
            windows,
        }
    }

    #[test]
    fn a_rule_without_a_role_admits_every_vote_and_one_with_a_role_admits_only_grantees() {
        let atom = atom_with_votes(&[(ALICE(), T1), (BOB(), T2)]);
        let open = ConsensusRule {
            n: Some(1),
            ratio: None,
            from_role: None,
        };
        assert_eq!(eligible_votes(&atom, &open, &[]).len(), 2);

        let gated = gated_rule(None);
        assert!(
            eligible_votes(&atom, &gated, &[]).is_empty(),
            "no grant, no vote — an unresolved gate admits nobody"
        );
        let grants = vec![
            grant("approved", BOB(), vec![window("r0", T0, &[])]),
            grant("approved", ALICE(), vec![]),
            grant("shipped", ALICE(), vec![window("r1", T0, &[])]),
        ];
        assert_eq!(
            eligible_votes(&atom, &gated, &grants)
                .into_iter()
                .map(|v| v.did)
                .collect::<Vec<_>>(),
            vec![BOB()],
            "a grant with no instances admits nobody, and a grant for another target state is not a grant for this one"
        );
    }

    /// The as-of rule, including both boundaries: an instance counts for a vote at
    /// `t` iff `granted_at <= t < revoked_at`. `(name, vote at, granted at,
    /// revoked at, counts?)`.
    #[test]
    #[rustfmt::skip]
    fn a_vote_counts_only_while_the_grant_was_open_at_its_own_timestamp() {
        let cases: Vec<(&str, &str, &str, Option<&str>, bool)> = vec![
            ("vote after grant, never revoked",             T2, T1, None,     true),
            ("vote before the grant existed",               T1, T2, None,     false),
            ("vote at exactly the grant's timestamp",       T1, T1, None,     true),
            ("vote before the revocation",                  T2, T1, Some(T3), true),
            ("vote after the revocation",                   T4, T1, Some(T3), false),
            ("vote at exactly the revocation's timestamp",  T3, T1, Some(T3), false),
            ("revocation back-dated before the grant",      T2, T1, Some(T0), false),
        ];
        for (name, vote_at, granted_at, revoked_at, counts) in cases {
            let revocations: Vec<(&str, &str)> = revoked_at.map(|at| (ADMIN(), at)).into_iter().collect();
            let grants = vec![grant("approved", ALICE(), vec![window("r0", granted_at, &revocations)])];
            let atom = atom_with_votes(&[(ALICE(), vote_at)]);
            assert_eq!(eligible_votes(&atom, &gated_rule(None), &grants).len(), usize::from(counts), "{name}");
        }
    }

    /// The gate is per vote, not per atom or per DID: on one atom, the same
    /// agent's vote before the tombstone counts and their vote after it does
    /// not — which is what keeps an edge they settled settled.
    #[test]
    fn a_revocation_gates_only_votes_cast_after_it() {
        let atom = atom_with_votes(&[(ALICE(), T2), (ALICE(), T4)]);
        let before = vec![grant("approved", ALICE(), vec![window("r0", T1, &[])])];
        let after = vec![grant(
            "approved",
            ALICE(),
            vec![window("r0", T1, &[(ADMIN(), T3)])],
        )];
        assert_eq!(eligible_votes(&atom, &gated_rule(None), &before).len(), 2);
        let eligible = eligible_votes(&atom, &gated_rule(None), &after);
        assert_eq!(
            eligible.iter().map(|v| v.at.as_str()).collect::<Vec<_>>(),
            vec![T2],
            "the pre-revocation vote survives the revocation; the later one is gated"
        );
    }

    /// `count` is evaluated as of the vote too: with `min: 2`, a DID whose
    /// second instance was revoked at T3 still had two instances at T2 and one at T4.
    #[test]
    fn the_rules_count_is_evaluated_as_of_the_vote() {
        let grants = vec![grant(
            "approved",
            ALICE(),
            vec![window("r0", T0, &[]), window("r1", T1, &[(ADMIN(), T3)])],
        )];
        let rule = gated_rule(Some(json!({ "min": 2 })));
        assert_eq!(
            eligible_votes(&atom_with_votes(&[(ALICE(), T2)]), &rule, &grants).len(),
            1
        );
        assert!(eligible_votes(&atom_with_votes(&[(ALICE(), T4)]), &rule, &grants).is_empty());
    }
}
