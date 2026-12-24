//! Per-link provenance on request: the `links` query option.
//!
//! Hydration folds an instance's links into one flat object — last write wins
//! for a scalar, one array of targets for a collection, and `createdAt` /
//! `updatedAt` / `author` computed across *every* link. Two questions do not
//! survive that fold (#1046 §3, §4):
//!
//! - **Annotation links.** A link on the instance whose predicate the shape does
//!   not declare is never fetched (the instance query filters `?predicate`
//!   to the shape's predicates) and would be ignored by hydration anyway. A
//!   role-revocation tombstone (`ad4m://flow/role_grant_revoked`) is exactly
//!   such a link, so a class-layer read could not see a revocation — the
//!   fail-open direction for role gating.
//! - **When one link was written.** `createdAt` is the instance's earliest link.
//!   A member added to an existing role instance must be dated from its own
//!   `instance --didProperty--> did` link, not from the instance.
//!
//! `links: ["owner", "ad4m://flow/role_grant_revoked"]` answers both. Each entry
//! is a property or relation **name** the shape declares, or an absolute
//! predicate IRI. The result gains one key, [`LINKS_KEY`], mapping each
//! requested entry — spelled as requested — to every link on that predicate,
//! shaped as a [`DecoratedLinkExpression`](crate::types::DecoratedLinkExpression)
//! (author, timestamp, data, proof with the stored signature verdict, status) so a
//! consumer can deserialize it directly, gate on the verdict, or verify the
//! signature itself.
//!
//! For a collection that is per-item provenance (#1046 §6, #1115):
//! `links: ["members"]` gives each member its own author, timestamp and
//! verdict next to the plain `members` array, which stays as it is.
//!
//! The read is one extra query over the page that is actually returned, run
//! after hydration. That placement is deliberate: the instance query and its
//! hydration are left byte-for-byte as they were, so an annotation link cannot
//! move `updatedAt`, `author` or a property value, and both instance-query plans
//! (single and two-phase) are covered by the same code instead of by two copies
//! of a predicate list. A query that does not ask for `links` issues no extra
//! query and returns exactly the JSON it returned before.
//!
//! The price of that placement: `__links` is a second read, not the same
//! snapshot as the instance. A member added or removed between the two can be
//! in the hydrated collection without a row here, or the reverse. A consumer
//! dating members by their own link (#1112, #1103) must treat "in the
//! collection, no row in `__links`" as an error, never fall back to
//! `createdAt`: that is the earlier date, so for role eligibility it widens
//! the window.

use anyhow::{anyhow, Error};
use serde::de::DeserializeOwned;
use serde_json::{json, Map, Value};
use std::collections::BTreeMap;

use super::sparql_builder::{link_status_filter, local_status_filter, proof_valid_filter};
use super::types::{IncludeValue, ModelQueryInput, ModelShape, ShapeResolver};
use super::utils::{emittable_iri, predicate_in_filter, values_or_str_filter};
use crate::perspectives::sparql_store::{status_from_str, EvalStop, SparqlStore};
use crate::types::LinkStatus;

/// Instance key carrying the requested per-link rows. Reserved as a property
/// name in `shacl_parser`, so a class cannot declare a property it would
/// overwrite.
pub(crate) const LINKS_KEY: &str = "__links";

/// The rows of one requested `links` key on one result instance, each read as
/// a `T`. A key missing from [`LINKS_KEY`], or a row that is not a `T`, is an
/// `Err`, never an empty list: read as "no links", a missing `acceptedBy` or
/// grant key would silently drop every vote or grant.
pub(crate) fn links_rows<T: DeserializeOwned>(
    instance: &Value,
    key: &str,
) -> Result<Vec<T>, Error> {
    instance
        .get(LINKS_KEY)
        .and_then(|links| links.get(key))
        .and_then(Value::as_array)
        .ok_or_else(|| anyhow!("no `{LINKS_KEY}.{key}` rows"))?
        .iter()
        .map(|row| {
            serde_json::from_value(row.clone())
                .map_err(|e| anyhow!("a `{key}` row is not a link ({e}): {row}"))
        })
        .collect()
}

/// Resolve each requested entry to the predicate it reads, as
/// `(requested spelling, predicate)`.
///
/// A property or relation name wins over the IRI reading, mirroring how the
/// flow engine resolves `didProperty`. An entry that is neither is an error,
/// not an empty list: a caller that misspells `role_grant_revoked` must not be
/// told there are no revocations. A reverse relation (`belongsToOne` /
/// `belongsToMany`) is an error for the same reason: its links are incoming,
/// and reading outgoing ones would always find none.
pub(super) fn resolve_link_keys(
    shape: &ModelShape,
    requested: &[String],
) -> Result<Vec<(String, String)>, Error> {
    let mut out: Vec<(String, String)> = Vec::new();
    for key in requested {
        if out.iter().any(|(k, _)| k == key) {
            continue;
        }
        // (predicate, is_reverse)
        let by_name = shape
            .properties
            .iter()
            .find(|p| p.name == *key && !p.predicate.is_empty())
            .map(|p| {
                (
                    p.predicate.clone(),
                    p.direction.as_deref() == Some("reverse"),
                )
            })
            .or_else(|| {
                shape
                    .include_relations
                    .iter()
                    .find(|r| r.name == *key && !r.predicate.is_empty())
                    .map(|r| (r.predicate.clone(), r.direction == "reverse"))
            });
        let predicate = match by_name {
            // A reverse relation's links point at the instance
            // (`other --predicate--> this`); `attach_links` reads outgoing
            // links only, so resolving it would answer `[]` for a question
            // the store was never asked.
            Some((_, true)) => {
                return Err(anyhow!(
                    "links: `{key}` is a reverse relation of class `{}`; its links point at the \
                     instance and `links` reads outgoing links only. Ask for it on the class at \
                     the other end",
                    shape.target_class
                ))
            }
            Some((p, false)) => p,
            None if emittable_iri(key) => key.clone(),
            None => {
                return Err(anyhow!(
                    "links: `{key}` is neither a property or relation of class `{}` nor an \
                     absolute predicate IRI",
                    shape.target_class
                ))
            }
        };
        if !emittable_iri(&predicate) {
            return Err(anyhow!(
                "links: `{key}` resolves to predicate `{predicate}`, which is not an IRI the \
                 store can be queried with"
            ));
        }
        out.push((key.clone(), predicate));
    }
    Ok(out)
}

/// Attach [`LINKS_KEY`] to every instance in `instances`.
///
/// Every requested key is present on every instance, as an empty array when the
/// instance has no such link — "asked, none found" must read differently from
/// "not asked". Rows are ordered by timestamp, then target (the same string
/// order `createdAt` and collection hydration use), then author and signature
/// so the order is total — see [`sort_link_rows`].
///
/// `local: true` properties get the same `LinkStatus::Local` restriction the
/// instance query applies, so a gossiped Shared link on a local predicate is not
/// reintroduced through this side door. The query's `linkStatus` (#1116)
/// applies here too, so a Shared-only read lists only Shared links.
///
/// Links whose signature did not verify are withheld by default, the same
/// [`proof_valid_filter`] the instance query applies (#1113), so a forged
/// annotation or member link is not reintroduced here either. With
/// `include_unverified` they are returned, and the consumer gates on the
/// verdict below or verifies `proof` itself.
///
/// Each row's `proof` carries the store's signature verdict as `valid` /
/// `invalid` (#1115), recorded at insert time from the signature itself, so a
/// row deserializes as a [`DecoratedLinkExpression`](crate::types::DecoratedLinkExpression)
/// — the shape `perspective.get` returns — and a consumer can gate on the
/// verdict without redoing the crypto. Only a stored `"true"` reads as valid;
/// a missing annotation reads `valid: false`, never "unsigned but valid". So
/// under the default filter every row reads `valid: true`; only
/// `include_unverified` surfaces `valid: false` rows. A link stored without a
/// proof comes back as `{"key": "", "signature": "", "valid": false,
/// "invalid": true}`: `LinkExpression::compute_proof_valid` returns `false`
/// for it.
///
/// Each row carries the link's `status` (`"SHARED"` / `"LOCAL"`), so a row is
/// the whole [`LinkExpression`](crate::types::LinkExpression) that
/// `perspective.get` returns (`LinkRow.status` in the SDK), not one missing a
/// field. It is not signed: it says where this executor holds the link, not who
/// wrote it.
///
/// `data.target` is the target the link was signed over (the store's
/// `wireTarget` annotation when a literal was written in another encoding
/// than the store's canonical one), and the verdict was computed over those
/// same bytes, so the verdict and a consumer's own re-verification agree.
///
/// A row also carries the stored `verdict` when the query binds `linkVerdict`
/// (the container's child rows): decoded the way `sparql_store` does (a row
/// without the annotation falls back to `proofValid`). `verdict.kind` is the
/// judgement a UI marks "unverified" — a `cantCheck` or `flagged` link is told
/// apart from `invalid` there, not by `proof.valid` alone.
///
/// Not viewer-scoped: like the rest of `model_query` on `dev`, this read does
/// not take a `viewer_did`. When #1058 threads `viewer_author_filter` through
/// `model_query`, this query needs it too, after `{local_status}`. It accepts
/// arbitrary predicate IRIs, so it is the widest read to leave unscoped.
pub(super) async fn attach_links(
    stop: &EvalStop,
    store: &SparqlStore,
    shape: &ModelShape,
    keys: &[(String, String)],
    link_status: Option<&LinkStatus>,
    include_unverified: Option<bool>,
    instances: &mut [Value],
) -> Result<(), Error> {
    if keys.is_empty() || instances.is_empty() {
        return Ok(());
    }
    let ids: Vec<String> = instances
        .iter()
        .filter_map(|i| i["id"].as_str().map(str::to_string))
        .collect();

    let mut predicates: Vec<&str> = keys.iter().map(|(_, p)| p.as_str()).collect();
    predicates.sort();
    predicates.dedup();

    // source -> predicate -> rows
    let mut found: BTreeMap<String, BTreeMap<String, Vec<Value>>> = BTreeMap::new();
    if !ids.is_empty() {
        let source_constraint = values_or_str_filter("source", &ids);
        // A filter, not `VALUES`: see `predicate_in_filter`.
        let predicate_filter = predicate_in_filter(&predicates);
        let local_status = local_status_filter(shape);
        let link_status = link_status_filter(link_status);
        let proof_valid = proof_valid_filter(include_unverified);
        // Required patterns before the first OPTIONAL: oxigraph does not reorder joins inside
        // an OPTIONAL chain that a required pattern follows, so they run as cartesian products.
        let sparql = format!(
            r#"SELECT ?source ?predicate ?target ?wireTarget ?author ?timestamp ?wireTimestamp ?proofKey ?proofSig ?proofAnchor ?proofValid ?person ?byBot ?rowStatus WHERE {{
    {source_constraint}
{predicate_filter}    ?source ?predicate ?target .
    ?_reifier <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?source ?predicate ?target )>> .
    ?_reifier <ad4m://ontology/author> ?author .
    ?_reifier <ad4m://ontology/timestamp> ?timestamp .
{link_status}{proof_valid}    OPTIONAL {{ ?_reifier <ad4m://ontology/proofKey> ?proofKey . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/proofSignature> ?proofSig . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/proofAnchor> ?proofAnchor . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/proofValid> ?proofValid . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/wireTarget> ?wireTarget . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/wireTimestamp> ?wireTimestamp . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/person> ?person . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/byBot> ?byBot . }}
    OPTIONAL {{ ?_reifier <ad4m://ontology/status> ?rowStatus . }}
{local_status}}}"#
        );
        let rows: Vec<Value> = serde_json::from_str(&store.query_async(stop, &sparql).await?)?;
        for row in &rows {
            let s = |var: &str| row[var].as_str().unwrap_or("").to_string();
            let source = s("source");
            let predicate = s("predicate");
            let mut link = decorated_link(row);
            // Spelled as `perspective.get` spells it (`"SHARED"` / `"LOCAL"`),
            // and absent when the store recorded none, like `status` there.
            // `decorated_link` does not set it: this query is the one that
            // selects `rowStatus`.
            if let Some(status) = status_from_str(&s("rowStatus")) {
                link["status"] = serde_json::to_value(status)?;
            }
            found
                .entry(source)
                .or_default()
                .entry(predicate)
                .or_default()
                .push(link);
        }
        for by_predicate in found.values_mut() {
            for rows in by_predicate.values_mut() {
                sort_link_rows(rows);
            }
        }
    }

    for inst in instances.iter_mut() {
        let id = inst["id"].as_str().unwrap_or("").to_string();
        let mut out = Map::new();
        for (key, predicate) in keys {
            let rows = found
                .get(&id)
                .and_then(|p| p.get(predicate))
                .cloned()
                .unwrap_or_default();
            out.insert(key.clone(), Value::Array(rows));
        }
        if let Value::Object(obj) = inst {
            obj.insert(LINKS_KEY.to_string(), Value::Object(out));
        }
    }
    Ok(())
}

/// One `__links` row from a result row binding `source`, `predicate`,
/// `target`, `wireTarget`, `author`, `timestamp`, `wireTimestamp`, `proofKey`,
/// `proofSig`, `proofAnchor`, `proofValid`, `person` and `byBot`, shaped as a
/// `DecoratedLinkExpression`.
pub(super) fn decorated_link(row: &Value) -> Value {
    let s = |var: &str| row[var].as_str().unwrap_or("").to_string();
    // Same decoding as `sparql_store::decode_proof_valid`: only a
    // stored "true" is valid; an absent annotation is not. As in
    // `VerifiedExpression::from`, `invalid` is `!valid`, so it covers
    // a failed signature, a missing verdict and a missing proof alike;
    // an empty `signature` is what tells an unsigned link apart.
    let valid = s("proofValid") == "true";
    let mut row = json!({
        "author": s("author"),
        // The signed text of the time when the store keeps it apart from its own.
        "timestamp": match s("wireTimestamp") {
            w if w.is_empty() => s("timestamp"),
            w => w,
        },
        "data": {
            "source": s("source"),
            "predicate": s("predicate"),
            // The signed bytes when the store keeps them apart
            // from its canonical literal rendering.
            "target": match s("wireTarget") {
                w if w.is_empty() => s("target"),
                w => w,
            },
        },
        "proof": {
            "key": s("proofKey"),
            "signature": s("proofSig"),
            "valid": valid,
            "invalid": !valid,
        },
    });
    // The anchor is part of the signed bytes when present (`ExpressionProof::anchor`): a row
    // read here and signed again, or forwarded, verifies only with it. Absent when the proof
    // has none, as the typed expression serialises it.
    if let Ok(anchor) = s("proofAnchor").parse::<u64>() {
        row["proof"]["anchor"] = json!(anchor);
    }
    // The person the store derived for the signing key and the bot mark, as
    // `perspective.get` returns them (`sparql_store::decode_proof`): the person on a valid
    // row only, the bot mark only beside it. A flow reader counts a device-signed vote or
    // proposer link that names the person by it, and never a bot's (`flow_person`).
    let person = s("person");
    if valid && !person.is_empty() {
        row["person"] = json!(person);
        if s("byBot") == "true" {
            row["byBot"] = json!(true);
        }
    }
    // The stored verdict, on the queries that bind `linkVerdict` (the container's child
    // rows): decoded the way `sparql_store` decodes it. `verdict.kind != "valid"` is what
    // a UI marks "unverified" — a `cantCheck` or `flagged` child shows beside the row's
    // `proof.valid`, and a row read under `include_unverified` says which it is.
    let link_verdict = s("linkVerdict");
    if !link_verdict.is_empty() {
        row["verdict"] = serde_json::to_value(crate::perspectives::sparql_store::decode_verdict(
            &link_verdict,
            &s("proofValid"),
        ))
        .expect("a LinkVerdict always serializes");
    }
    row
}

/// Order one predicate's rows by timestamp, then target, author and
/// signature. The last two make the order total: two agents can write the same
/// triple in the same millisecond, and the store returns those rows in no fixed
/// order. Anything hashing `__links` (an evidence seal, a receipt) needs every
/// replica to produce the same array, and `canonical_json` sorts keys, not
/// arrays.
pub(super) fn sort_link_rows(rows: &mut [Value]) {
    rows.sort_by_cached_key(|v| {
        let s = |x: &Value| x.as_str().unwrap_or("").to_string();
        (
            s(&v["timestamp"]),
            s(&v["data"]["target"]),
            s(&v["author"]),
            s(&v["proof"]["signature"]),
        )
    });
}

/// Every predicate a `links` request reads, at every `include` depth, for a
/// subscription's trigger set.
///
/// The trigger set is otherwise built from the shape's predicates, and an IRI
/// entry is by definition one the shape does not declare. Without this, a
/// subscription asking for a revocation tombstone would never re-run when the
/// tombstone lands and would keep reporting `[]`: "not revoked", fail-open.
///
/// Entries are resolved the way [`resolve_link_keys`] resolves them, against
/// the class the (sub-)query reads; an entry that does not resolve is left out
/// here, since the query itself rejects it. An include whose target class
/// cannot be resolved (a polymorphic relation that declares none) still
/// contributes its IRI entries.
pub(crate) fn links_trigger_predicates(
    shape: &ModelShape,
    query: &ModelQueryInput,
    resolver: &dyn ShapeResolver,
) -> Vec<String> {
    let mut out = Vec::new();
    collect_links_predicates(Some(shape), query, resolver, &mut out);
    out.sort();
    out.dedup();
    out
}

fn collect_links_predicates(
    shape: Option<&ModelShape>,
    query: &ModelQueryInput,
    resolver: &dyn ShapeResolver,
    out: &mut Vec<String>,
) {
    for key in query.links.iter().flatten() {
        let by_name = shape.and_then(|s| {
            s.properties
                .iter()
                .find(|p| p.name == *key && !p.predicate.is_empty())
                .map(|p| p.predicate.clone())
                .or_else(|| {
                    s.include_relations
                        .iter()
                        .find(|r| r.name == *key && !r.predicate.is_empty())
                        .map(|r| r.predicate.clone())
                })
        });
        match by_name {
            Some(p) => out.push(p),
            None if emittable_iri(key) => out.push(key.clone()),
            None => {}
        }
    }
    for (name, value) in query.include.iter().flatten() {
        let IncludeValue::SubQuery(sub) = value else {
            continue;
        };
        let target = shape
            .and_then(|s| s.include_relations.iter().find(|r| r.name == *name))
            .filter(|r| !r.target_class_name.is_empty())
            .and_then(|r| resolver.get_shape(r.target()).ok());
        collect_links_predicates(target.as_deref(), sub, resolver, out);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn row(author: &str, timestamp: &str, target: &str, signature: &str) -> Value {
        json!({
            "author": author,
            "timestamp": timestamp,
            "data": { "source": "we://i", "predicate": "we://p", "target": target },
            "proof": { "key": "k", "signature": signature },
        })
    }

    /// `links` names resolve against the class each (sub-)query reads, at every
    /// include depth; IRI entries are taken as they are; an entry that is
    /// neither contributes nothing (the query itself rejects it).
    #[test]
    fn links_trigger_predicates_walk_every_include_depth() {
        use super::super::test_helpers::{prop, relation, shape, StaticShapeResolver};
        use super::super::types::ShapeRelation;
        use std::collections::HashMap;

        let rel = |name: &str, predicate: &str, target: &str| ShapeRelation {
            name: name.into(),
            predicate: predicate.into(),
            direction: "forward".into(),
            kind: "hasMany".into(),
            max_count: None,
            target_class_name: target.into(),
            target_class_uri: String::new(),
            target_class: String::new(),
            polymorphic: false,
        };
        let mut top = shape("Top", vec![relation("mids", "we://mids")]);
        top.include_relations = vec![rel("mids", "we://mids", "Mid")];
        let mut mid = shape("Mid", vec![relation("leaves", "we://leaves")]);
        mid.include_relations = vec![rel("leaves", "we://leaves", "Leaf")];
        let leaf = shape("Leaf", vec![prop("note", "we://leaf_note")]);
        let resolver = StaticShapeResolver::new();
        resolver.register("Mid", mid);
        resolver.register("Leaf", leaf);

        let sub = |links: &[&str], include: Option<(&str, ModelQueryInput)>| ModelQueryInput {
            links: Some(links.iter().map(|s| s.to_string()).collect()),
            include: include.map(|(k, q)| {
                HashMap::from([(k.to_string(), IncludeValue::SubQuery(Box::new(q)))])
            }),
            ..Default::default()
        };
        let query = sub(
            &["we://top_tombstone"],
            Some((
                "mids",
                sub(
                    &["we://mid_tombstone", "not-a-key"],
                    Some(("leaves", sub(&["note"], None))),
                ),
            )),
        );
        assert_eq!(
            links_trigger_predicates(&top, &query, &resolver),
            vec!["we://leaf_note", "we://mid_tombstone", "we://top_tombstone"]
        );
    }

    /// Two agents write the same triple in the same millisecond. The store
    /// returns the two rows in whatever order it holds them, so a sort that
    /// stops at `(timestamp, target)` hands two replicas the same rows in
    /// different orders -- and anything hashing `__links` (an evidence seal, a
    /// receipt) then disagrees between them. The order must be total.
    #[test]
    fn row_order_is_total_and_independent_of_store_order() {
        let t = "2026-09-23T10:00:00.000Z";
        let rows = vec![
            row("did:key:b", t, "we://x", "s2"),
            row("did:key:a", t, "we://x", "s3"),
            row("did:key:a", t, "we://x", "s1"),
        ];
        let mut forward = rows.clone();
        let mut reversed: Vec<Value> = rows.into_iter().rev().collect();
        sort_link_rows(&mut forward);
        sort_link_rows(&mut reversed);
        assert_eq!(forward, reversed, "row order depends on store order");
        let order: Vec<(&str, &str)> = forward
            .iter()
            .map(|r| {
                (
                    r["author"].as_str().unwrap(),
                    r["proof"]["signature"].as_str().unwrap(),
                )
            })
            .collect();
        assert_eq!(
            order,
            vec![
                ("did:key:a", "s1"),
                ("did:key:a", "s3"),
                ("did:key:b", "s2")
            ]
        );
    }

    /// A `__links` row is documented as a signed link a consumer can verify
    /// itself, so its target must be the signed bytes, not the store's
    /// canonical rendering of a literal written in another encoding.
    #[tokio::test]
    async fn a_links_row_carries_the_signed_target() {
        use super::super::test_helpers::execute_model_query_from_json;
        use crate::agent::signatures::TestSigner;
        use crate::types::{Link, LinkExpression, LinkStatus};

        let signer = TestSigner::generate();
        let store = SparqlStore::new(None).unwrap();
        let sign = |predicate: &str, target: &str| {
            let e = signer.sign(Link {
                source: "we://i".into(),
                predicate: Some(predicate.into()),
                target: target.into(),
            });
            LinkExpression {
                author: e.author,
                timestamp: e.timestamp,
                data: e.data,
                proof: e.proof,
                status: Some(LinkStatus::Shared),
            }
        };
        let raw = "literal:string:Write the guide";
        store.add_link(&sign("ad4m://type", "we://Note")).unwrap();
        store.add_link(&sign("we://name", raw)).unwrap();

        let shape = r#"{
            "className": "Note",
            "properties": {
                "type": { "predicate": "ad4m://type", "required": true, "flag": true,
                          "initial": "we://Note" },
                "name": { "predicate": "we://name", "required": false }
            }
        }"#;
        let result = execute_model_query_from_json(
            &store,
            "Note",
            &ModelQueryInput {
                links: Some(vec!["name".into()]),
                ..Default::default()
            },
            shape,
        )
        .await
        .unwrap();
        let rows = result.instances[0][LINKS_KEY]["name"].as_array().unwrap();
        assert_eq!(rows.len(), 1);
        let row = &rows[0];
        assert_eq!(row["data"]["target"], raw);
        assert_eq!(row["proof"]["valid"], true, "the stored verdict");
        assert_eq!(row["proof"]["invalid"], false);
        let link = LinkExpression {
            author: row["author"].as_str().unwrap().into(),
            timestamp: row["timestamp"].as_str().unwrap().into(),
            data: serde_json::from_value(row["data"].clone()).unwrap(),
            proof: serde_json::from_value(row["proof"].clone()).unwrap(),
            status: None,
        };
        assert!(link.compute_proof_valid(), "the row verifies as returned");
    }

    /// A `__links` row of a link a person's device signed carries the person the store
    /// derived, as `perspective.get` does: a flow reader counts a vote or proposer link that
    /// names the person by it.
    #[tokio::test]
    async fn a_links_row_carries_the_stored_person() {
        use super::super::test_helpers::{prop, shape};
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use crate::types::{ExpressionProof, Link, LinkExpression};
        use ad4m_identity_core::build::Signer;

        let log = TestLog::new(67);
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 0,
            },
        );
        map.note_confirmed(&log.scid(), chrono::Utc::now().timestamp() as u64);
        let key = log.device.key();
        let data = Link {
            source: "we://proposal".into(),
            predicate: Some("we://acceptedBy".into()),
            target: "we://someone".into(),
        };
        let timestamp = chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
        let bytes = crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, 0).unwrap();
        let link = LinkExpression {
            author: format!("did:key:{key}"),
            timestamp,
            data,
            proof: ExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature: hex::encode(log.device.sign(&bytes)),
                anchor: Some(0),
            },
            status: Some(LinkStatus::Shared),
        };
        let store = SparqlStore::new(None).unwrap();
        store.add_link(&link).unwrap();
        let person = store.get_all_links(&EvalStop::none()).unwrap()[0]
            .person
            .clone();
        assert!(person.is_some(), "the store derived the person");

        let shape = shape("Proposal", vec![prop("name", "we://name")]);
        let keys = vec![("votes".to_string(), "we://acceptedBy".to_string())];
        let mut instances = vec![json!({ "id": "we://proposal" })];
        attach_links(
            &EvalStop::none(),
            &store,
            &shape,
            &keys,
            None,
            None,
            &mut instances,
        )
        .await
        .unwrap();
        let row = &instances[0][LINKS_KEY]["votes"][0];
        assert_eq!(row["person"].as_str(), person.as_deref(), "{row}");
        let decorated: crate::types::DecoratedLinkExpression =
            serde_json::from_value(row.clone()).unwrap();
        assert_eq!(decorated.person, person);
        map.forget(&log.scid());
    }

    /// The `__links` read for one instance stays an indexed lookup on a large
    /// perspective. With its required reifier patterns after the `OPTIONAL`s,
    /// oxigraph joined the triple and reifier patterns without keys, as a
    /// cartesian product: seconds on a few thousand links, which pushed the
    /// flow engine's proposal reads past the 30 s RPC limit. Each required
    /// pattern after the `OPTIONAL`s (the default `proofValid` cut, a
    /// `linkStatus`) triggered it on its own, so both are checked.
    #[tokio::test]
    async fn links_for_one_instance_stay_fast_on_a_large_perspective() {
        use super::super::test_helpers::{prop, shape};
        use crate::agent::signatures::TestSigner;
        use crate::types::{Link, LinkExpression};

        // 400 instances with 10 links each over 40 distinct predicates, written
        // through the normal add-link path (one reifier and its annotations per
        // link).
        let signer = TestSigner::generate();
        let store = SparqlStore::new(None).unwrap();
        for i in 0..4000 {
            let e = signer.sign(
                Link {
                    source: format!("we://s{}", i / 10),
                    predicate: Some(format!("we://p{}", i % 40)),
                    target: format!("we://v{i}"),
                }
                .normalize(),
            );
            store
                .add_link(&LinkExpression {
                    author: e.author,
                    timestamp: e.timestamp,
                    data: e.data,
                    proof: e.proof,
                    status: Some(LinkStatus::Shared),
                })
                .unwrap();
        }

        let shape = shape("Thing", vec![prop("name", "we://name")]);
        // we://s7 holds links 70..=79, on predicates p30..=p39.
        let keys: Vec<(String, String)> = ["we://p31", "we://p35", "we://p0"]
            .iter()
            .map(|p| (p.to_string(), p.to_string()))
            .collect();
        for (status, include_unverified) in [(None, None), (Some(LinkStatus::Shared), Some(true))] {
            let mut instances = vec![json!({ "id": "we://s7" })];
            let started = web_time::Instant::now();
            attach_links(
                &crate::perspectives::sparql_store::EvalStop::none(),
                &store,
                &shape,
                &keys,
                status.as_ref(),
                include_unverified,
                &mut instances,
            )
            .await
            .unwrap();
            let elapsed = started.elapsed();
            assert!(
                elapsed < std::time::Duration::from_secs(1),
                "__links for one instance took {elapsed:?} (status {status:?})"
            );

            let links = &instances[0][LINKS_KEY];
            let targets = |key: &str| -> Vec<String> {
                links[key]
                    .as_array()
                    .unwrap()
                    .iter()
                    .map(|r| r["data"]["target"].as_str().unwrap().to_string())
                    .collect()
            };
            assert_eq!(targets("we://p31"), vec!["we://v71"], "{links}");
            assert_eq!(targets("we://p35"), vec!["we://v75"], "{links}");
            assert!(targets("we://p0").is_empty(), "{links}");
            let row = &links["we://p31"][0];
            assert_eq!(row["data"]["source"], "we://s7");
            assert_eq!(row["author"], signer.did.as_str());
            assert_eq!(row["proof"]["valid"], true);
            assert_eq!(row["status"], "SHARED");
        }
    }
}
