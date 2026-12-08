//! Fixtures for the scope index tests: signed links at a stated time, a
//! forged link, a flagged shape and its type rules, and a view of the index
//! that two stores can be compared by.

use chrono::{TimeZone, Utc};
use std::collections::BTreeMap;

use super::{COUNT, ENTRY, RECORD};
use crate::agent::signatures::TestSigner;
use crate::perspectives::model_query::shape::parse_shape_from_json;
use crate::perspectives::model_query::types::ModelShape;
use crate::perspectives::sparql_store::type_index::{ClassRule, TypeRules};
use crate::perspectives::sparql_store::SparqlStore;
use crate::types::{Link, LinkExpression, LinkStatus};

/// The flag predicate of the test classes.
pub const TYPE: &str = "ad4m://type";
/// The flag value of class `Message`.
pub const MESSAGE: &str = "si://Message";
/// The relation from a channel to its messages.
pub const IN_CHANNEL: &str = "si://message";
/// A time in 2026, in milliseconds, that test times count from.
pub const T0: u64 = 1_790_000_000_000;

/// `Message`: flag `ad4m://type = si://Message`, a body, and nothing else
/// required.
pub fn message_shape() -> ModelShape {
    parse_shape_from_json(
        &format!(
            r#"{{
    "className": "Message",
    "properties": {{
        "type": {{"predicate":"{TYPE}","required":true,"flag":true,"initial":"{MESSAGE}"}},
        "body": {{"predicate":"si://body","required":false}}
    }},
    "relations": {{}}
}}"#
        ),
        "Message",
    )
    .expect("the test shape parses")
}

/// The type rules of [`message_shape`]'s class: members are the subjects of the flag link.
pub fn message_rules() -> TypeRules {
    TypeRules {
        classes: vec![ClassRule {
            class: "Message".to_string(),
            flags: vec![(TYPE.to_string(), MESSAGE.to_string())],
            required: Vec::new(),
            single: Vec::new(),
        }],
        ..TypeRules::default()
    }
}

/// A link `source predicate target` signed by `signer` at `ms` (milliseconds
/// since the epoch), stored as `Shared`.
pub fn signed(
    signer: &TestSigner,
    source: &str,
    predicate: &str,
    target: &str,
    ms: u64,
) -> LinkExpression {
    signed_at(
        signer,
        source,
        predicate,
        target,
        Utc.timestamp_millis_opt(ms as i64)
            .single()
            .expect("a valid test time"),
    )
}

/// A link signed at the instant `at`, stored as `Shared`.
pub fn signed_at(
    signer: &TestSigner,
    source: &str,
    predicate: &str,
    target: &str,
    at: chrono::DateTime<Utc>,
) -> LinkExpression {
    let mut l = LinkExpression::from(signer.sign_at(
        Link {
            source: source.to_string(),
            predicate: Some(predicate.to_string()),
            target: target.to_string(),
        },
        at,
    ));
    l.status = Some(LinkStatus::Shared);
    l
}

/// A link that names `signer` as its author but whose signature covers
/// another target, so it does not verify.
pub fn forged(
    signer: &TestSigner,
    source: &str,
    predicate: &str,
    target: &str,
    ms: u64,
) -> LinkExpression {
    let mut l = signed(signer, source, predicate, "literal:string:signed", ms);
    l.data.target = target.to_string();
    assert!(
        !l.compute_proof_valid(),
        "the forged fixture must not verify"
    );
    l
}

/// The flag link of message `id` at `ms`.
pub fn flag_link(signer: &TestSigner, id: &str, ms: u64) -> LinkExpression {
    signed(signer, id, TYPE, MESSAGE, ms)
}

/// The link from `channel` to message `id` at `ms`.
pub fn channel_link(signer: &TestSigner, channel: &str, id: &str, ms: u64) -> LinkExpression {
    signed(signer, channel, IN_CHANNEL, id, ms)
}

/// The index of a store: entries per scope, records, and counters other than
/// 0, so two stores that reached one state by different ways can be compared.
#[derive(Debug, PartialEq, Eq)]
pub struct IndexView {
    /// Per scope: `(time_ns, name)`, sorted.
    pub entries: BTreeMap<Vec<u8>, Vec<(u64, String)>>,
    /// `(member hash, class hash)` → the record's bytes.
    pub records: BTreeMap<Vec<u8>, Vec<u8>>,
    /// Counters other than 0.
    pub counts: BTreeMap<Vec<u8>, i64>,
}

pub fn index_view(store: &SparqlStore) -> IndexView {
    let raw = store.raw_store();
    let mut view = IndexView {
        entries: BTreeMap::new(),
        records: BTreeMap::new(),
        counts: BTreeMap::new(),
    };
    for item in raw.aux_scan(&[], &[], false) {
        let (key, value) = item.expect("aux scan");
        match key[0] {
            ENTRY => {
                let time_ns = u64::from_be_bytes(key[17..25].try_into().unwrap());
                view.entries
                    .entry(key[1..17].to_vec())
                    .or_default()
                    .push((time_ns, String::from_utf8(key[25..].to_vec()).unwrap()));
            }
            RECORD => {
                view.records.insert(key[1..].to_vec(), value);
            }
            COUNT => {
                let n = raw.aux_count(&key).expect("aux count");
                if n != 0 {
                    view.counts.insert(key[1..].to_vec(), n);
                }
            }
            _ => {}
        }
    }
    for list in view.entries.values_mut() {
        list.sort();
    }
    view
}

/// Every scope's counter equals its entries, and no name has two entries in
/// one scope.
pub fn assert_consistent(store: &SparqlStore) {
    let raw = store.raw_store();
    let view = index_view(store);
    for (scope, list) in &view.entries {
        let mut names: Vec<&String> = list.iter().map(|(_, n)| n).collect();
        names.sort();
        names.dedup();
        assert_eq!(names.len(), list.len(), "a name has two entries in a scope");
        let mut ckey = vec![COUNT];
        ckey.extend_from_slice(scope);
        assert_eq!(
            raw.aux_count(&ckey).unwrap(),
            list.len() as i64,
            "a scope's count equals its entries"
        );
    }
}
