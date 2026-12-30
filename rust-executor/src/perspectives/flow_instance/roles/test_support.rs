//! Fixtures shared by the roles tests: signed personas, links, histories
//! and the query-aware store stub.

use super::{RoleGrant, RoleGrantEvidence, RoleRevocation};
use crate::agent::signatures::TestSigner;
use crate::perspectives::flow_context::FlowInstanceRecord;
use crate::perspectives::flow_evaluator::{
    requires_query_input, RequiresQueryable, RoleGrantLinks,
};
use crate::perspectives::model_query::ModelQueryInput;
use crate::perspectives::shacl_parser::{ModelQuery, ModelQueryCount};
use crate::types::LinkExpression;
use async_trait::async_trait;
use serde_json::{json, Map, Value};
use std::collections::HashMap;
use std::sync::Mutex;

/// Test personas hold **real** Ed25519 keypairs, not `did:key:alice`
/// placeholders, because [`RoleGrantEvidence::resolve`] recomputes every
/// tombstone's signature rather than reading its carried `proof.valid`.
/// A fixture that merely *claims* `valid: true` is precisely the minter's
/// word the reader no longer takes, so a fixture that wants a tombstone to
/// count has to sign it for real.
pub(super) use crate::perspectives::flow_instance::test_support::persona;

/// The signer behind a DID one of the fixtures produced, for re-signing.
pub(super) fn persona_for_did(did: &str) -> Option<&'static TestSigner> {
    SIGNER_NAMES
        .iter()
        .map(|n| persona(n))
        .find(|s| s.did == did)
}

pub(super) const SIGNER_NAMES: [&str; 5] = ["alice", "bob", "admin", "lead", "mallory"];

#[allow(non_snake_case)]
pub(super) fn ALICE() -> &'static str {
    &persona("alice").did
}
#[allow(non_snake_case)]
pub(super) fn BOB() -> &'static str {
    &persona("bob").did
}
#[allow(non_snake_case)]
pub(super) fn ADMIN() -> &'static str {
    &persona("admin").did
}
#[allow(non_snake_case)]
pub(super) fn LEAD() -> &'static str {
    &persona("lead").did
}
#[allow(non_snake_case)]
pub(super) fn MALLORY() -> &'static str {
    &persona("mallory").did
}
pub(super) const T0: &str = "2026-01-01T00:00:00.000Z";
pub(super) const T1: &str = "2026-01-02T00:00:00.000Z";
pub(super) const T2: &str = "2026-01-03T00:00:00.000Z";
pub(super) const T3: &str = "2026-01-04T00:00:00.000Z";
pub(super) const T4: &str = "2026-01-05T00:00:00.000Z";
/// Later than any grant or tombstone a test writes: "eligible now".
pub(super) const NOW: &str = "2030-01-01T00:00:00.000Z";

pub(super) fn record() -> FlowInstanceRecord {
    FlowInstanceRecord {
        flow_uri: "delivery://DeliveryFlow".into(),
        instance_uri: "ad4m://flow/instance/1".into(),
        subject: "ad4m://task/onboarding".into(),
        current_state: "review".into(),
        created_at: None,
    }
}

pub(super) fn role(v: Value) -> ModelQuery {
    serde_json::from_value(v).expect("role query deserializes")
}

pub(super) fn dids(names: &[&str]) -> Vec<String> {
    names.iter().map(|s| s.to_string()).collect()
}

pub(super) fn revocation(by: &str, at: &str) -> RoleRevocation {
    RoleRevocation {
        by: by.into(),
        at: at.into(),
    }
}

/// One link as the evidence types carry it. Author, target, signature
/// validity and timestamp are all inputs the filters read, so every
/// fixture states them explicitly.
///
/// `valid` is honoured **cryptographically** — the carried form has no
/// `proof.valid` a fixture could set: a valid link is signed by
/// `author`'s own key over its own data and timestamp, and a forged one
/// carries a signature from a key that is not `author`'s. The filters
/// compute the verdict from the signature, so that is the only lever a
/// fixture has.
pub(super) fn role_link(
    predicate: &str,
    target: &str,
    author: &str,
    valid: bool,
    timestamp: &str,
) -> LinkExpression {
    role_link_on("r0", predicate, target, author, valid, timestamp)
}

/// [`role_link`] on the instance `source`.
pub(super) fn role_link_on(
    source: &str,
    predicate: &str,
    target: &str,
    author: &str,
    valid: bool,
    timestamp: &str,
) -> LinkExpression {
    use crate::types::Link as CoreLink;
    let at = chrono::DateTime::parse_from_rfc3339(timestamp)
        .unwrap_or_else(|e| panic!("fixture timestamp `{timestamp}`: {e}"))
        .with_timezone(&chrono::Utc);
    let signer = persona_for_did(author)
        .unwrap_or_else(|| panic!("fixture author `{author}` is not a known persona"));
    // A forged link states `author` but is signed by somebody else's key —
    // exactly what a link whose signature does not check out looks like.
    let signing_key = if valid { signer } else { persona("forger") };
    let mut expr = signing_key.sign_at(
        CoreLink {
            source: source.to_string(),
            predicate: Some(predicate.to_string()),
            target: target.to_string(),
        }
        .normalize(),
        at,
    );
    expr.author = author.to_string();
    expr.proof.key = format!("{author}#key");
    LinkExpression::from(expr)
}

/// A signed `instance --agent--> did` grant link by admin at `at`.
pub(super) fn grant_link(did: &str, at: &str) -> LinkExpression {
    grant_link_by(ADMIN(), did, at)
}

/// A signed `instance --agent--> did` grant link by `granter` at `at`.
pub(super) fn grant_link_by(granter: &str, did: &str, at: &str) -> LinkExpression {
    role_link("agent", did, granter, true, at)
}

/// The same link on another instance, signed again by the same key, or by
/// the forger's when it did not verify. A link already there is returned
/// as it is, so a hand-damaged fixture stays damaged.
fn on_instance(link: &LinkExpression, source: &str) -> LinkExpression {
    if link.data.source == source {
        return link.clone();
    }
    role_link_on(
        source,
        link.data.predicate.as_deref().unwrap_or_default(),
        &link.data.target,
        &link.author,
        link.compute_proof_valid(),
        &link.timestamp,
    )
}

/// A signed tombstone by `by` at `at`.
pub(super) fn tombstone(did: &str, by: &str, at: &str) -> LinkExpression {
    role_link(
        crate::perspectives::flow_instance::atom::ROLE_GRANT_REVOKED_PREDICATE,
        did,
        by,
        true,
        at,
    )
}

/// The store's answer for one DID: admin's grant link at `granted_at` (when
/// given) plus one signed tombstone per `(by, at)`.
pub(super) fn history(
    did: &str,
    granted_at: Option<&str>,
    revocations: &[(&str, &str)],
) -> RoleGrantLinks {
    history_by(ADMIN(), did, granted_at, revocations)
}

/// [`history`] with the grant link written by `granter`.
pub(super) fn history_by(
    granter: &str,
    did: &str,
    granted_at: Option<&str>,
    revocations: &[(&str, &str)],
) -> RoleGrantLinks {
    RoleGrantLinks {
        grant_links: granted_at
            .map(|at| grant_link_by(granter, did, at))
            .into_iter()
            .collect(),
        grantees_own_links: Vec::new(),
        revocation_links: revocations
            .iter()
            .map(|(by, at)| tombstone(did, by, at))
            .collect(),
    }
}

/// The translated role query for `did` — what `resolve` reads the
/// authority rule from, exactly as `fold_read_set` builds it.
pub(super) fn translated(role: &ModelQuery, did: &str) -> Value {
    requires_query_input(role, &record(), did).expect("role query translates")
}

/// Resolve every candidate's evidence into the view the gate consumes.
pub(super) fn views(evidence: &[RoleGrantEvidence], role: &ModelQuery) -> Vec<RoleGrant> {
    evidence
        .iter()
        .map(|e| {
            e.resolve(&translated(role, &e.did), role)
                .unwrap_or_else(|err| panic!("evidence for {} resolves: {err:#}", e.did))
        })
        .collect()
}

/// The DIDs whose grants satisfy `count` at [`NOW`].
pub(super) fn eligible_now<'g>(
    grants: &'g [RoleGrant],
    count: Option<&ModelQueryCount>,
) -> Vec<&'g str> {
    grants
        .iter()
        .filter(|g| g.eligible_at(NOW, count))
        .map(|g| g.did.as_str())
        .collect()
}

/// Query-aware stub: a call whose JSON mentions one of `member_dids`
/// returns `rows_per_match` instances (`r0`, `r1`, …, each dated [`T0`] unless
/// `undated_instances`); `unconditional_instances` (for DID-independent queries)
/// wins over matching when set; `error` fails every call.
///
/// `histories` holds each **instance's** links, keyed by instance id, the
/// way the real store holds them. A history can hold links about several
/// DIDs. Picking out the candidate's links is `RoleGrantLinks::from_instance`'s
/// job, not the stub's. An instance with no entry holds admin's grant link
/// for the DID the query names, at [`T0`], unless `undated_instances`, where
/// it holds nothing and so nothing dates a grant. Every link is handed back
/// re-homed onto the instance asked about (re-signed by the same key, or by
/// the forger's when it did not verify), so one history can serve several
/// instances.
///
/// It answers `links` the way `model_query` does: under `__links`, one
/// array per requested key. [`STUB_GRANT_KEY`] gets `grant_links`,
/// [`STUB_OWN_KEY`] gets `grantees_own_links`, the tombstone predicate gets
/// `revocation_links`, and any other key gets `[]`. A key nobody wrote has
/// no links in the real store, so a misspelled or unexpected key reads as
/// "none" here too. Its class declares the two predicates
/// ([`RequiresQueryable::class_predicates`]), which is what an
/// `author: "$did"` rule reads the grantee's own links from.
#[derive(Default)]
pub(super) struct RoleStub {
    pub(super) member_dids: Vec<String>,
    pub(super) rows_per_match: usize,
    pub(super) unconditional_instances: Option<usize>,
    pub(super) undated_instances: bool,
    pub(super) error: Option<String>,
    pub(super) calls: Mutex<Vec<String>>,
    pub(super) histories: HashMap<String, RoleGrantLinks>,
}

/// The `didProperty` every stubbed role query uses, and so the one `links`
/// key the stub answers with grant links. [`grant_link`] writes it as the
/// predicate.
pub(super) const STUB_GRANT_KEY: &str = "agent";

/// The other predicate the stubbed class declares: where `grantees_own_links`
/// live. An `author: "$did"` rule reads it, with [`STUB_GRANT_KEY`], as the
/// class's predicates.
pub(super) const STUB_OWN_KEY: &str = "rank";

#[async_trait]
impl RequiresQueryable for RoleStub {
    async fn model_query(&self, _class: &str, input: &ModelQueryInput) -> anyhow::Result<String> {
        let query_json = serde_json::to_string(input)?;
        self.calls.lock().unwrap().push(query_json.clone());
        if let Some(msg) = &self.error {
            return Err(anyhow::anyhow!(msg.clone()));
        }
        let n = self.unconditional_instances.unwrap_or_else(|| {
            if self
                .member_dids
                .iter()
                .any(|d| query_json.contains(d.as_str()))
            {
                self.rows_per_match
            } else {
                0
            }
        });
        let keys: Option<Vec<&str>> = input
            .links
            .as_ref()
            .map(|keys| keys.iter().map(String::as_str).collect());
        let named = self
            .member_dids
            .iter()
            .find(|d| query_json.contains(d.as_str()));
        let links_of = |id: &str, keys: &[&str]| -> Map<String, Value> {
            let history = match (self.histories.get(id), named) {
                (Some(history), _) => history.clone(),
                (None, Some(did)) if !self.undated_instances => history(did, Some(T0), &[]),
                (None, _) => RoleGrantLinks::default(),
            };
            let here = |links: &[LinkExpression]| -> Value {
                json!(links.iter().map(|l| on_instance(l, id)).collect::<Vec<_>>())
            };
            keys.iter()
                .map(|&key| {
                    let rows = if key
                        == crate::perspectives::flow_instance::atom::ROLE_GRANT_REVOKED_PREDICATE
                    {
                        here(&history.revocation_links)
                    } else if key == STUB_GRANT_KEY {
                        here(&history.grant_links)
                    } else if key == STUB_OWN_KEY {
                        here(&history.grantees_own_links)
                    } else {
                        json!([])
                    };
                    (key.to_string(), rows)
                })
                .collect()
        };
        let instances: Vec<Value> = (0..n)
            .map(|i| {
                let id = format!("r{i}");
                let mut inst = if self.undated_instances {
                    json!({ "id": id })
                } else {
                    json!({ "id": id, "timestamp": T0, "author": ADMIN() })
                };
                if let Some(keys) = &keys {
                    inst["__links"] = Value::Object(links_of(&id, keys));
                }
                inst
            })
            .collect();
        Ok(json!({ "instances": instances, "totalCount": n }).to_string())
    }

    async fn class_predicates(&self, _class_name: &str) -> anyhow::Result<Vec<String>> {
        Ok(vec![STUB_GRANT_KEY.to_string(), STUB_OWN_KEY.to_string()])
    }
}

pub(super) fn members(member_dids: &[&str]) -> RoleStub {
    RoleStub {
        member_dids: dids(member_dids),
        rows_per_match: 1,
        ..Default::default()
    }
}
