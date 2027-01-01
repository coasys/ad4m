//! #1116: `linkStatus` reads an instance from links of one status only, for
//! every predicate.
//!
//! A `local: true` property reads only the Local links of the private store. Here the class declares nothing local. `note` is an ordinary
//! property that happens to have been written Local, which is the case a
//! multi-user read (#1024) must not leak to another user.
//!
//! The links carry real signatures ([`TestSigner`]), so these tests do not
//! depend on whether the store's signature verdict is honoured by the read.

use super::shape::parse_shape_from_json;
use super::test_helpers::{execute_model_query_from_json, StaticShapeResolver};
use super::types::{IncludeValue, ModelQueryInput, WhereCondition};
use crate::agent::signatures::TestSigner;
use crate::perspectives::sparql_store::SparqlStore;
use crate::types::{Link, LinkExpression, LinkStatus};
use serde_json::{json, Value};
use std::collections::{BTreeMap, HashMap};

pub(super) const LS_SHAPE_JSON: &str = r#"{
    "className": "Card",
    "properties": {
        "type": {"predicate":"ad4m://type","required":true,"flag":true,"initial":"ls://Card"},
        "title": {"predicate":"ls://title","required":false},
        "note": {"predicate":"ls://note","required":false}
    },
    "relations": {
        "comments": { "predicate": "ls://comment", "kind": "hasMany", "targetClassName": "Remark" },
        "markedBy": { "predicate": "ls://marks", "kind": "belongsToMany", "targetClassName": "", "direction": "reverse" }
    }
}"#;

pub(super) const LS_REMARK_SHAPE_JSON: &str = r#"{
    "className": "Remark",
    "properties": {
        "type": {"predicate":"ad4m://type","required":true,"flag":true,"initial":"ls://Remark"},
        "body": {"predicate":"ls://body","required":false},
        "aside": {"predicate":"ls://aside","required":false}
    },
    "relations": {}
}"#;

pub(super) fn ls_at(second: u32) -> chrono::DateTime<chrono::Utc> {
    use chrono::TimeZone;
    chrono::Utc
        .with_ymd_and_hms(2026, 9, 24, 12, 0, second)
        .unwrap()
}

pub(super) fn ls_link(
    signer: &TestSigner,
    source: &str,
    predicate: &str,
    target: &str,
    second: u32,
    status: LinkStatus,
) -> LinkExpression {
    let mut l = LinkExpression::from(signer.sign_at(
        Link {
            source: source.to_string(),
            predicate: Some(predicate.to_string()),
            target: target.to_string(),
        },
        ls_at(second),
    ));
    l.status = Some(status);
    l
}

/// The flag link that makes `id` an instance of `class` in Local links.
///
/// Selection reads links of the requested status too (#1120), so an instance
/// a `linkStatus: local` read returns must be flagged in a Local link. The
/// fixtures flag it in both: an instance a Shared-only read returns carries a
/// Shared flag as well.
pub(super) fn ls_local_type(
    signer: &TestSigner,
    id: &str,
    class: &str,
    second: u32,
) -> LinkExpression {
    ls_link(signer, id, "ad4m://type", class, second, LinkStatus::Local)
}

/// Card `ls://c/1`: its type and `title` are Shared, its `note` is Local, and
/// it is typed in a Local link as well.
pub(super) fn ls_seed(store: &SparqlStore) -> TestSigner {
    let signer = TestSigner::generate();
    let c = "ls://c/1";
    for l in [
        ls_link(
            &signer,
            c,
            "ad4m://type",
            "ls://Card",
            0,
            LinkStatus::Shared,
        ),
        ls_local_type(&signer, c, "ls://Card", 1),
        ls_link(
            &signer,
            c,
            "ls://title",
            "literal:string:shared",
            1,
            LinkStatus::Shared,
        ),
        ls_link(
            &signer,
            c,
            "ls://note",
            "literal:string:local",
            2,
            LinkStatus::Local,
        ),
    ] {
        store.add_link(&l).unwrap();
    }
    signer
}

/// `true` when `key` did not hydrate: absent or null.
pub(super) fn unset(instance: &Value, key: &str) -> bool {
    instance.get(key).is_none_or(Value::is_null)
}

/// #1116's "done when": an instance with one Local and one Shared property
/// link, where the Shared-only read returns only the Shared one. Also
/// `linkStatus: local` (the converse) and the default (both), on both
/// instance-query plans.
#[tokio::test]
async fn link_status_shared_reads_only_the_shared_property() {
    let store = SparqlStore::new(None).unwrap();
    ls_seed(&store);

    // `limit` switches to the two-phase plan, whose property query is built
    // separately in `query.rs`.
    for limit in [None, Some(10)] {
        let read = |link_status: Option<LinkStatus>| {
            let store = &store;
            async move {
                let result = execute_model_query_from_json(
                    store,
                    "Card",
                    &ModelQueryInput {
                        limit,
                        link_status,
                        ..Default::default()
                    },
                    LS_SHAPE_JSON,
                )
                .await
                .unwrap();
                assert_eq!(result.instances.len(), 1, "limit {limit:?}");
                result.instances[0].clone()
            }
        };

        let both = read(None).await;
        assert_eq!(both["title"], json!("shared"), "limit {limit:?}: {both}");
        assert_eq!(both["note"], json!("local"), "limit {limit:?}: {both}");

        let shared = read(Some(LinkStatus::Shared)).await;
        assert_eq!(
            shared["title"],
            json!("shared"),
            "limit {limit:?}: {shared}"
        );
        assert!(
            unset(&shared, "note"),
            "limit {limit:?}: a Shared-only read must not return the Local note: {shared}"
        );
        assert_eq!(
            shared["updatedAt"],
            json!(ls_at(1).to_rfc3339_opts(chrono::SecondsFormat::Millis, true)),
            "limit {limit:?}: nor let it move `updatedAt`"
        );

        let local = read(Some(LinkStatus::Local)).await;
        assert_eq!(local["note"], json!("local"), "limit {limit:?}: {local}");
        assert!(unset(&local, "title"), "limit {limit:?}: {local}");
    }
}

/// The same rule on the other hydration paths: an `include` sub-query inherits
/// the caller's `linkStatus` (its own setting wins), and a reverse relation
/// (`belongsToMany`) reads only links of that status.
#[tokio::test]
async fn link_status_applies_to_includes_and_reverse_relations() {
    let store = SparqlStore::new(None).unwrap();
    let signer = ls_seed(&store);
    let r = "ls://r/1";
    for l in [
        ls_link(
            &signer,
            "ls://c/1",
            "ls://comment",
            r,
            3,
            LinkStatus::Shared,
        ),
        ls_link(
            &signer,
            r,
            "ad4m://type",
            "ls://Remark",
            3,
            LinkStatus::Shared,
        ),
        ls_local_type(&signer, r, "ls://Remark", 4),
        ls_link(
            &signer,
            r,
            "ls://body",
            "literal:string:shared",
            4,
            LinkStatus::Shared,
        ),
        ls_link(
            &signer,
            r,
            "ls://aside",
            "literal:string:local",
            5,
            LinkStatus::Local,
        ),
        // Reverse relation: one Shared mark, one Local.
        ls_link(
            &signer,
            "ls://m/shared",
            "ls://marks",
            "ls://c/1",
            6,
            LinkStatus::Shared,
        ),
        ls_link(
            &signer,
            "ls://m/local",
            "ls://marks",
            "ls://c/1",
            7,
            LinkStatus::Local,
        ),
    ] {
        store.add_link(&l).unwrap();
    }
    let (resolver, shape) = StaticShapeResolver::from_json("Card", LS_SHAPE_JSON).unwrap();
    resolver.register(
        "Remark",
        parse_shape_from_json(LS_REMARK_SHAPE_JSON, "Remark").unwrap(),
    );
    let run = |top: Option<LinkStatus>, sub: Option<LinkStatus>| {
        let query = ModelQueryInput {
            link_status: top,
            include: Some(HashMap::from([(
                "comments".to_string(),
                IncludeValue::SubQuery(Box::new(ModelQueryInput {
                    link_status: sub,
                    ..Default::default()
                })),
            )])),
            ..Default::default()
        };
        let store = &store;
        let shape = shape.clone();
        let resolver = &resolver;
        async move {
            super::query::execute_model_query(
                &store.as_sole_private_owner(),
                shape.as_ref(),
                &query,
                resolver,
            )
            .await
            .unwrap()
            .instances[0]
                .clone()
        }
    };

    let marks = |v: &Value| -> Vec<String> {
        let mut m: Vec<String> = serde_json::from_value(v["markedBy"].clone()).unwrap();
        m.sort();
        m
    };

    let both = run(None, None).await;
    assert_eq!(both["comments"][0]["aside"], json!("local"), "{both}");
    assert_eq!(marks(&both), vec!["ls://m/local", "ls://m/shared"]);

    let shared = run(Some(LinkStatus::Shared), None).await;
    assert_eq!(shared["comments"][0]["body"], json!("shared"), "{shared}");
    assert!(
        unset(&shared["comments"][0], "aside"),
        "inherited by the include: {shared}"
    );
    assert_eq!(marks(&shared), vec!["ls://m/shared"], "{shared}");

    let overridden = run(Some(LinkStatus::Shared), Some(LinkStatus::Local)).await;
    assert_eq!(
        overridden["comments"][0]["aside"],
        json!("local"),
        "the sub-query's own linkStatus wins: {overridden}"
    );
}

/// The `__links` rows (#1117's `links` option) are read by their own query
/// after hydration, so they need the same restriction. Otherwise a Shared-only
/// read that asks for `links: ["note"]` returns the Local note link there,
/// while `note` itself is withheld. Both plans, and an absolute IRI entry as
/// well as a property name.
#[tokio::test]
async fn link_status_restricts_links_rows() {
    let store = SparqlStore::new(None).unwrap();
    ls_seed(&store);
    let targets = |inst: &Value, key: &str| -> Vec<String> {
        inst["__links"][key]
            .as_array()
            .unwrap_or_else(|| panic!("`__links.{key}` missing: {inst}"))
            .iter()
            .map(|r| r["data"]["target"].as_str().unwrap().to_string())
            .collect()
    };
    for limit in [None, Some(10)] {
        let read = |link_status: Option<LinkStatus>| {
            let store = &store;
            async move {
                execute_model_query_from_json(
                    store,
                    "Card",
                    &ModelQueryInput {
                        limit,
                        link_status,
                        links: Some(vec!["title".to_string(), "ls://note".to_string()]),
                        ..Default::default()
                    },
                    LS_SHAPE_JSON,
                )
                .await
                .unwrap()
                .instances[0]
                    .clone()
            }
        };

        let both = read(None).await;
        assert_eq!(targets(&both, "title"), vec!["literal:string:shared"]);
        assert_eq!(targets(&both, "ls://note"), vec!["literal:string:local"]);

        let shared = read(Some(LinkStatus::Shared)).await;
        assert_eq!(targets(&shared, "title"), vec!["literal:string:shared"]);
        assert!(
            targets(&shared, "ls://note").is_empty(),
            "limit {limit:?}: a Shared-only read must not return the Local note link: {shared}"
        );

        let local = read(Some(LinkStatus::Local)).await;
        assert!(targets(&local, "title").is_empty(), "{local}");
        assert_eq!(targets(&local, "ls://note"), vec!["literal:string:local"]);
    }
}

/// Instance *selection* is restricted by `linkStatus` too (#1120).
///
/// `where: {note: "local"}` is pushed into SPARQL. Were it to match the bare
/// triple, which the Local link asserts, a Shared-only read would return the
/// card with `note` withheld, so a condition on a Local value would reveal
/// which instances carry it. A `limit: 0` count must not report it either.
#[tokio::test]
async fn link_status_shared_does_not_select_on_a_local_value() {
    let store = SparqlStore::new(None).unwrap();
    ls_seed(&store);
    let by_local_note = || ModelQueryInput {
        where_clause: Some(BTreeMap::from([(
            "note".to_string(),
            WhereCondition::String("local".to_string()),
        )])),
        link_status: Some(LinkStatus::Shared),
        ..Default::default()
    };

    let rows = execute_model_query_from_json(&store, "Card", &by_local_note(), LS_SHAPE_JSON)
        .await
        .unwrap();
    assert!(
        rows.instances.is_empty(),
        "selected by a Local value: {:?}",
        rows.instances
    );

    let count = execute_model_query_from_json(
        &store,
        "Card",
        &ModelQueryInput {
            limit: Some(0),
            count: Some(true),
            ..by_local_note()
        },
        LS_SHAPE_JSON,
    )
    .await
    .unwrap();
    assert_eq!(count.total_count.unwrap(), 0, "counted by a Local value");
}

/// Merge guard for #1123 (the default invalid-proof filter), which adds its own
/// check to the reverse-relation reads next to this PR's.
///
/// Two `FILTER EXISTS` clauses over two reifier variables mean "a Shared link
/// exists and a verified link exists", not "one link is both". Here the mark
/// has a valid Local link and a forged Shared link on the same triple, so
/// together they would pass a Shared, verified-only read, and a Local value
/// would reach the Shared-only caller. `verified_link_exists` checks both on
/// one reifier.
#[tokio::test]
async fn link_status_shared_does_not_combine_a_local_link_with_a_forged_shared_one() {
    let store = SparqlStore::new(None).unwrap();
    let signer = ls_seed(&store);
    let valid_local = ls_link(
        &signer,
        "ls://m/secret",
        "ls://marks",
        "ls://c/1",
        8,
        LinkStatus::Local,
    );
    // The same triple, Shared, carrying a signature over a different target.
    let mut forged_shared = ls_link(
        &signer,
        "ls://m/secret",
        "ls://marks",
        "ls://c/other",
        9,
        LinkStatus::Shared,
    );
    forged_shared.data.target = "ls://c/1".to_string();
    assert!(
        !forged_shared.compute_proof_valid(),
        "the fixture must not verify"
    );
    store.add_link(&valid_local).unwrap();
    store.add_link(&forged_shared).unwrap();

    let result = execute_model_query_from_json(
        &store,
        "Card",
        &ModelQueryInput {
            link_status: Some(LinkStatus::Shared),
            ..Default::default()
        },
        LS_SHAPE_JSON,
    )
    .await
    .unwrap();
    let marks = &result.instances[0]["markedBy"];
    assert!(
        marks.is_null() || marks == &json!([]),
        "no single link is both Shared and verified: {}",
        result.instances[0]
    );
}

/// How `linkStatus` combines with admission: both apply to the same link,
/// independently. A Local link that does not verify is not in a query's
/// dataset, whatever its `linkStatus`. A handle that reads the unadmitted
/// links keeps the narrowing: it has the link under `local` or no status, and
/// never under `shared`. Checked on the hydrated `note` and on its `__links`
/// rows, on both instance-query plans.
#[tokio::test]
async fn link_status_and_admission_both_apply_to_a_local_unverified_link() {
    let store = SparqlStore::new(None).unwrap();
    let signer = TestSigner::generate();
    let c = "ls://c/1";
    store
        .add_link(&ls_link(
            &signer,
            c,
            "ad4m://type",
            "ls://Card",
            0,
            LinkStatus::Shared,
        ))
        .unwrap();
    store
        .add_link(&ls_local_type(&signer, c, "ls://Card", 1))
        .unwrap();
    // A verified Local `title`, so every read has at least one row and returns
    // the card: the question is only whether `note` hydrates.
    store
        .add_link(&ls_link(
            &signer,
            c,
            "ls://title",
            "literal:string:local",
            1,
            LinkStatus::Local,
        ))
        .unwrap();
    // Local, signed over a different target, so it does not verify.
    let mut forged_local = ls_link(
        &signer,
        c,
        "ls://note",
        "literal:string:signed",
        2,
        LinkStatus::Local,
    );
    forged_local.data.target = "literal:string:unverified".to_string();
    assert!(
        !forged_local.compute_proof_valid(),
        "the fixture must not verify"
    );
    store.add_link(&forged_local).unwrap();

    for limit in [None, Some(10)] {
        for (link_status, unadmitted, read) in [
            (None, false, false),
            (None, true, true),
            (Some(LinkStatus::Local), false, false),
            (Some(LinkStatus::Local), true, true),
            (Some(LinkStatus::Shared), false, false),
            (Some(LinkStatus::Shared), true, false),
        ] {
            let dataset = if unadmitted {
                store.with_unadmitted()
            } else {
                store.clone()
            };
            let result = execute_model_query_from_json(
                &dataset,
                "Card",
                &ModelQueryInput {
                    limit,
                    link_status: link_status.clone(),
                    links: Some(vec!["note".to_string()]),
                    ..Default::default()
                },
                LS_SHAPE_JSON,
            )
            .await
            .unwrap();
            let case =
                format!("limit {limit:?}, linkStatus {link_status:?}, unadmitted {unadmitted}");
            let inst = result
                .instances
                .first()
                .unwrap_or_else(|| panic!("{case}: the card must be returned"));
            let rows: Vec<&str> = inst["__links"]["note"]
                .as_array()
                .unwrap_or_else(|| panic!("{case}: `__links.note` missing: {inst}"))
                .iter()
                .map(|r| r["data"]["target"].as_str().unwrap())
                .collect();
            if read {
                assert_eq!(inst["note"], json!("unverified"), "{case}: {inst}");
                assert_eq!(rows, vec!["literal:string:unverified"], "{case}");
            } else {
                assert!(unset(inst, "note"), "{case}: note must be withheld: {inst}");
                assert!(rows.is_empty(), "{case}: `__links` must be empty: {rows:?}");
            }
        }
    }
}

/// `linkStatus` parses fail-closed: only `"shared"` and `"local"` are accepted,
/// at the top level and inside an `include` sub-query. A misspelt value must
/// not fall back to reading both statuses. `null` is the same as unset.
#[test]
fn link_status_rejects_an_unknown_value() {
    for bad in [r#""bogus""#, r#""Shared""#, r#""""#] {
        assert!(
            serde_json::from_str::<ModelQueryInput>(&format!(r#"{{"linkStatus":{bad}}}"#)).is_err(),
            "top level: {bad}"
        );
        assert!(
            serde_json::from_str::<ModelQueryInput>(&format!(
                r#"{{"include":{{"comments":{{"linkStatus":{bad}}}}}}}"#
            ))
            .is_err(),
            "include sub-query: {bad}"
        );
    }
    for (raw, want) in [
        (r#""shared""#, Some(LinkStatus::Shared)),
        (r#""local""#, Some(LinkStatus::Local)),
        ("null", None),
    ] {
        let q: ModelQueryInput =
            serde_json::from_str(&format!(r#"{{"linkStatus":{raw}}}"#)).unwrap();
        assert_eq!(q.link_status, want, "{raw}");
    }
}

/// A Card whose `title` is required: its flag and `title` together make an instance.
const MIXED_SHAPE_JSON: &str = r#"{
    "className": "Card",
    "properties": {
        "type": {"predicate":"ad4m://type","required":true,"flag":true,"initial":"ls://Card"},
        "title": {"predicate":"ls://title","required":true},
        "note": {"predicate":"ls://note","required":false}
    },
    "relations": {}
}"#;

/// Membership under `linkStatus: local` counts the Shared links with the Local ones, and the
/// values still come from Local links alone: an instance whose flag and required `title` differ
/// in status is returned and counted, as the private type index classified it from both stores.
/// An instance with no Local flag or required link is not one under `"local"`. Rows and counts,
/// on both instance-query plans, under every status.
#[tokio::test]
async fn local_membership_counts_shared_and_local_links_together() {
    // (flag, title, note) status; then per read (default, shared, local): the title and note
    // returned, `None` for no row.
    type Row = Option<(Option<&'static str>, Option<&'static str>)>;
    let cases: [(LinkStatus, LinkStatus, LinkStatus, [Row; 3]); 3] = [
        (
            LinkStatus::Local,
            LinkStatus::Shared,
            LinkStatus::Local,
            [
                Some((Some("shared"), Some("local"))),
                None,
                Some((None, Some("local"))),
            ],
        ),
        (
            LinkStatus::Shared,
            LinkStatus::Local,
            LinkStatus::Shared,
            [
                Some((Some("local"), Some("shared"))),
                None,
                Some((Some("local"), None)),
            ],
        ),
        (
            LinkStatus::Shared,
            LinkStatus::Shared,
            LinkStatus::Local,
            [
                Some((Some("shared"), Some("local"))),
                Some((Some("shared"), None)),
                None,
            ],
        ),
    ];
    for (flag, title, note, want) in cases {
        let store = SparqlStore::new(None).unwrap();
        let signer = TestSigner::generate();
        let c = "ls://c/1";
        let text = |s: &LinkStatus| match s {
            LinkStatus::Shared => "literal:string:shared",
            LinkStatus::Local => "literal:string:local",
        };
        for l in [
            ls_link(&signer, c, "ad4m://type", "ls://Card", 0, flag.clone()),
            ls_link(&signer, c, "ls://title", text(&title), 1, title.clone()),
            ls_link(&signer, c, "ls://note", text(&note), 2, note.clone()),
        ] {
            store.add_link(&l).unwrap();
        }
        for limit in [None, Some(10)] {
            for (link_status, want) in [None, Some(LinkStatus::Shared), Some(LinkStatus::Local)]
                .into_iter()
                .zip(want)
            {
                let case = format!(
                    "flag {flag:?}, title {title:?}, note {note:?}; linkStatus {link_status:?}, \
                     limit {limit:?}"
                );
                let result = execute_model_query_from_json(
                    &store,
                    "Card",
                    &ModelQueryInput {
                        limit,
                        count: Some(true),
                        link_status: link_status.clone(),
                        ..Default::default()
                    },
                    MIXED_SHAPE_JSON,
                )
                .await
                .unwrap();
                let rows: Vec<(Option<String>, Option<String>)> = result
                    .instances
                    .iter()
                    .map(|i| {
                        let value = |k: &str| i.get(k).and_then(Value::as_str).map(str::to_string);
                        (value("title"), value("note"))
                    })
                    .collect();
                let want_rows: Vec<(Option<String>, Option<String>)> = want
                    .iter()
                    .map(|(t, n)| (t.map(str::to_string), n.map(str::to_string)))
                    .collect();
                assert_eq!(rows, want_rows, "{case}");
                assert_eq!(
                    result.total_count,
                    Some(want_rows.len()),
                    "{case}: the count agrees with the rows"
                );

                let count = execute_model_query_from_json(
                    &store,
                    "Card",
                    &ModelQueryInput {
                        limit: Some(0),
                        count: Some(true),
                        link_status: link_status.clone(),
                        ..Default::default()
                    },
                    MIXED_SHAPE_JSON,
                )
                .await
                .unwrap();
                assert_eq!(
                    count.total_count,
                    Some(want_rows.len()),
                    "{case}: a `limit: 0` count"
                );
            }
        }
    }
}

/// A `local` read needs `Local` evidence of the class read: a `Local` link with a flag's
/// predicate but another value is no such evidence, even though the `Shared` links prove
/// the class.
#[tokio::test]
async fn a_local_read_needs_the_flag_value_in_the_local_evidence() {
    let store = SparqlStore::new(None).unwrap();
    let signer = TestSigner::generate();
    let c = "ls://c/1";
    for l in [
        ls_link(
            &signer,
            c,
            "ad4m://type",
            "ls://Card",
            0,
            LinkStatus::Shared,
        ),
        ls_link(
            &signer,
            c,
            "ls://title",
            "literal:string:shared",
            1,
            LinkStatus::Shared,
        ),
        ls_link(
            &signer,
            c,
            "ad4m://type",
            "ls://Other",
            2,
            LinkStatus::Local,
        ),
    ] {
        store.add_link(&l).unwrap();
    }
    for limit in [None, Some(10), Some(0)] {
        let result = execute_model_query_from_json(
            &store,
            "Card",
            &ModelQueryInput {
                limit,
                count: Some(true),
                link_status: Some(LinkStatus::Local),
                ..Default::default()
            },
            MIXED_SHAPE_JSON,
        )
        .await
        .unwrap();
        assert!(result.instances.is_empty(), "limit {limit:?}: no row");
        assert_eq!(result.total_count, Some(0), "limit {limit:?}: no count");
    }
}
