use super::hosted_status;
use super::model_query::is_safe_iri_target;
use super::model_query::load_shape_from_store;
use super::model_query::shape::find_class;
use super::model_query::types::{ModelShape, ShapeResolver};
use super::monotonic::{committable, drop_monotonic_removals, refuse_monotonic_removal};
use super::sdna::{generic_link_fact, is_sdna_link};
use super::shacl_parser::check_consensus_rule_links;
use super::shacl_parser::is_own_link;
use super::shacl_parser::property_node_name;
use super::shacl_parser::ShapeNode;
use super::sparql_store::EvalStop;
use super::update_perspective_with;
use super::utils::prolog_get_all_string_bindings;
use crate::agent::{create_signed_expression_anchored, create_signed_link, did_for_context};
use crate::agent::{AgentContext, AgentService};
use crate::events::{Audience, Event, Topic};
use crate::identity::verdict::LinkVerdict;
use crate::languages::language::Language;
use crate::languages::LanguageController;
use crate::perspectives::utils::{prolog_get_first_binding, prolog_value_to_json_string};
use crate::prolog_service::get_prolog_service;
use crate::prolog_service::types::QueryResolution;
use crate::prolog_service::PrologService;
use crate::prolog_service::{
    engine_pool::FILTERING_THRESHOLD, DEFAULT_POOL_SIZE, DEFAULT_POOL_SIZE_WITH_FILTERING,
};
use crate::prolog_service::{PrologMode, PROLOG_MODE};
use crate::pubsub::get_global_pubsub;
use crate::rt::time::{sleep, TimerInstant as Instant};
use crate::runtime_service::notification_access::notifications_to_fire;
use crate::types::prefixes;
use crate::types::*;
use crate::types::{
    DecoratedPerspectiveDiff, LinkMutations, LinkQuery, LinkStatus, OnlineAgent,
    PerspectiveExpression, PerspectiveHandle, PerspectiveLinkEvent, PerspectiveLinkUpdatedEvent,
    PerspectiveState, PerspectiveStateFilter,
};
use ad4m_literal::Literal;
use anyhow::anyhow;
use anyhow::Error as AnyError;
use chrono::DateTime;
use futures::future;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::future::Future;
#[cfg(test)]
use std::sync::atomic::AtomicI64;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, LazyLock, PoisonError};
use std::time::Duration;
use tokio::join;
use tokio::sync::{Mutex, Notify, RwLock};
use urlencoding;

/// Tracks which predicates have changed since the last subscription check.
#[derive(Debug, Clone)]
enum ChangedPredicates {
    /// No changes recorded yet (initial state)
    NoneRecorded,
    /// A predicate-less diff was seen — must check ALL subscriptions
    CheckAll,
    /// Only these links changed
    Specific(subscription_triggers::Writes),
}
use uuid;
use uuid::Uuid;

// Live query subscriptions, split out per the planned
// `perspective_instance/` layout (see perspectives/AGENTS.md).
// Abstract classes: resolution cache, queries, subscriptions (#1435).
mod abstract_classes;
#[cfg(test)]
thread_local! {pub(super) static FAIL_REFRESH:std::cell::Cell<bool>=const{std::cell::Cell::new(false)};}
// `interact` commands: shape actions that invoke a language interaction (design §3).
mod interaction_commands;
pub(crate) use abstract_classes::Staged;
mod containment;
// Class registration and the registry of shapes.
mod shapes;
#[cfg(test)]
pub(crate) use abstract_classes::faults::fail_next_index;
#[cfg(not(target_arch = "wasm32"))]
pub(crate) use interaction_commands::complete_started_interaction_commands;
pub(crate) use interaction_commands::{
    defer_interaction_commands, language_interaction_attempted, track_language_interaction_effects,
    with_owned_language_interaction_batch,
};
pub use shapes::{RegisterResult, ShapeSummary};
mod runner;
#[cfg(test)]
pub(crate) use runner::hold_all_but;
mod subscriptions;
pub(crate) use subscriptions::{result_json, SubscriptionIdTaken};
// Which writes re-run a model subscription (#1237).
mod subscription_triggers;
// Registering this executor's owners with the link language.
mod local_agents;
mod persisted_handle;
pub use persisted_handle::PersistedHandle;
// Committing a batch only if the links it expects still stand.
mod expected_links;
pub use expected_links::{ExpectedLinks, LinksChanged};
// The ordering entry for members just appended to a collection.
mod order_appended;
// A batch's effective view of the graph for the validated write core.
mod batch_view;
pub(crate) use batch_view::MergeOutcome;
// The judgement the store holds for a link a write path just persisted.
mod stored_judgements;
// Bulk-loading a perspective-export file straight into the SPARQL store.
mod import;
// Remote telepresence broadcasts, off the link-language queue's critical path.
mod language_broadcasts;
// Committing one queued pending-diff row, a batch at a time.
mod commit_pending_row;
use commit_pending_row::is_transport_failure;
// `perspective.status`: the records the loops keep, and the status read.
mod status;
pub use status::PerspectiveStatus;
// A link re-check's wait for the write in progress.
mod write_barrier;

#[cfg(test)]
#[path = "perspective_instance_subscription_tests.rs"]
mod subscription_tests;

#[cfg(test)]
#[path = "perspective_instance_subscription_recheck_tests.rs"]
mod subscription_recheck_tests;

#[cfg(test)]
#[path = "perspective_instance_abstract_tests.rs"]
mod abstract_tests;

#[cfg(test)]
#[path = "perspective_instance/interaction_commands_tests.rs"]
mod interaction_commands_tests;

#[cfg(test)]
#[path = "perspective_instance_join_tests.rs"]
mod join_tests;

#[cfg(test)]
#[path = "perspective_instance_prefix_tests.rs"]
mod prefix_tests;

#[cfg(test)]
#[path = "perspective_instance_broadcast_diag_tests.rs"]
mod broadcast_diag_tests;

#[cfg(test)]
#[path = "perspective_instance_pending_diffs_tests.rs"]
mod pending_diffs_tests;

/// The most links one re-check of verdicts judges in one perspective.
const RECHECK_BATCH: usize = 10_000;

#[cfg(test)]
#[path = "perspective_instance_import_tests.rs"]
mod import_tests;

#[cfg(test)]
#[path = "perspective_instance_telepresence_tests.rs"]
mod telepresence_tests;

#[cfg(test)]
#[path = "perspective_instance_restart_tests.rs"]
mod restart_tests;

/// The most one commit from the pending-diff queue, or of the shared links sent after a
/// publish or by the fallback sync, carries, serialized. A single link above it goes alone.
/// `commit` sends a larger diff to the queue, which splits it.
///
/// The limit is the Holochain entry: p-diff-sync stores a diff of up to 500 links as one
/// entry, and an entry holds at most 4,000,000 bytes. Its msgpack is 0.93 to 1.0 times this
/// JSON, so 3 MB keeps a margin of 25%. The other limits are far: the server link language
/// refuses more than 10 MiB of JSON; a 3 MB commit seals (brotli, AES-GCM) in about 0.25 s
/// against the 60 s call deadline, takes about 27 MiB of isolate heap, and posts about 0.8 MB.
/// A larger cap does not make a publish faster: 100k links over loopback took as long at 4
/// and 8 MB as at 1 and 3 MB.
pub(crate) static MAX_COMMIT_BYTES: usize = 3_000_000;
static MAX_PENDING_DIFFS_COUNT: usize = 150;
static MAX_PENDING_SECONDS: u64 = 3;
static IMMEDIATE_COMMITS_COUNT: usize = 20;
static QUERY_SUBSCRIPTION_CHECK_INTERVAL: u64 = 200; // 200ms
/// How long `model_query` will poll a shared perspective for a
/// class's SHACL to arrive over p-diff-sync before erroring — see
/// `PerspectiveInstance::get_shape_or_wait`. Deliberately shorter
/// than the WS handler's `SPARQL_QUERY_TIMEOUT_SECS` (30s) so a run
/// that spent most of its budget waiting still has headroom to
/// execute the query itself before the outer WS timeout fires.
/// Local-only perspectives never enter the wait path.
const MODEL_QUERY_SHAPE_WAIT: Duration = Duration::from_secs(20);

fn notification_pool_name(uuid: &str) -> String {
    format!("notification_{}", uuid)
}

/// True iff any of the links could be a class's own link on any of its
/// nodes — [`is_own_link`] tried with each [`ShapeNode`], since a diff does
/// not say which of a class's nodes its link sits on. Used by every store
/// write (`write_link_diff`, `persist_remote_diff`) to decide whether it
/// changed a stored SHACL definition, so the cached shapes (registry,
/// own-link sets, `shape_cache`) must be dropped before the write returns.
///
/// The match is the whole own-link vocabulary, the same one the
/// registry's cached triple sets hold. Only the SHACL writers
/// (`SHACLShape.toLinks`, the MCP model tools) put `ad4m://constructor`,
/// `setter`, `resolveLanguage` etc. on shape and property nodes, so
/// application writes do not clear the cache. A link outside a shape that
/// still uses one of those predicates only costs a refill. An own-link
/// change the scan misses would leave `register_shapes` answering a
/// stale `unchanged`, so matching too much is safe and too little is not.
pub(super) fn touches_shape<'a>(links: impl IntoIterator<Item = &'a Link>) -> bool {
    links.into_iter().any(|link| {
        let predicate = link.predicate.as_deref().unwrap_or("");
        shape_fact(predicate, &link.target)
    })
}

pub(super) fn shape_fact(predicate: &str, target: &str) -> bool {
    [ShapeNode::Class, ShapeNode::Shape, ShapeNode::Property]
        .into_iter()
        .any(|node| is_own_link(node, predicate, target))
}

/// The error a live query that is not SPARQL gets. Live queries are SPARQL or
/// model queries; Prolog live queries were removed (a one-shot Prolog query
/// still runs through `perspective.queryProlog`).
pub(crate) const PROLOG_LIVE_QUERY_UNSUPPORTED: &str = "Prolog live queries are no longer supported; subscribe with a SPARQL query or a model query (perspective.subscribe with `model`)";

/// The error a model subscription that sends `after` gets. A subscription
/// re-runs one query on every matching write, so a cursor would re-read the
/// same page forever; cursor paging is a one-shot `perspective.modelQuery`.
pub(crate) const MODEL_SUBSCRIPTION_CURSOR_UNSUPPORTED: &str = "Model subscriptions do not take an `after` cursor: a subscription re-runs one query, so it would re-read the same page forever. Subscribe without `after` (use `limit`/`offset`), and page by cursor with perspective.modelQuery";

/// Whether a model query JSON sends a cursor (`after`, even `""`). `null`
/// reads as no cursor, as it does in the query itself. JSON that does not
/// parse is left to the query, which reports it.
pub(crate) fn model_query_sends_cursor(query_json: &str) -> bool {
    serde_json::from_str::<serde_json::Value>(query_json)
        .ok()
        .and_then(|q| q.get("after").map(|a| !a.is_null()))
        .unwrap_or(false)
}

/// The refusals [`PerspectiveInstance::model_query_classes_within`]'s early
/// answers would skip — the `after` rules that need no shape. A union (or
/// an abstract class, which resolves to one) refuses `after` reads itself
/// ([`super::model_query::refuse_union_reads`]); one class refuses the
/// unsupported cursors of [`super::model_query::refuse_unsupported_cursor`].
fn refuse_before_empty_model_answer(
    classes: &super::model_query::QueryClasses,
    query_input: &super::model_query::ModelQueryInput,
) -> Result<(), anyhow::Error> {
    match classes {
        super::model_query::QueryClasses::Union(_) => {
            super::model_query::refuse_union_reads(query_input)
        }
        super::model_query::QueryClasses::One(_) => {
            super::model_query::refuse_unsupported_cursor(query_input).map(|_| ())
        }
    }
}

pub(crate) fn is_sparql_query(query: &str) -> bool {
    let trimmed = query.trim();
    // Match SPARQL keywords followed by whitespace or '{' / '<' to avoid
    // false-positives on Prolog atoms like `base(X).`
    let upper = trimmed.to_ascii_uppercase();
    for keyword in &["SELECT", "ASK", "CONSTRUCT", "DESCRIBE", "PREFIX", "BASE"] {
        if upper.starts_with(keyword) {
            let rest = &trimmed[keyword.len()..];
            if rest.is_empty()
                || rest.starts_with(|c: char| c.is_whitespace() || c == '{' || c == '<')
            {
                return true;
            }
        }
    }
    false
}

#[cfg(test)]
mod touches_shape_tests {
    //! Regression guard for the shape-cache invalidation predicate. If
    //! either the positive OR the negative set drifts, `diff_from_link_language`
    //! either misses SHACL updates (stale cache) or thrashes the cache
    //! on every application-data diff.
    use super::*;
    use crate::types::{DecoratedExpressionProof, LinkStatus};

    fn link(source: &str, predicate: &str, target: &str) -> DecoratedLinkExpression {
        DecoratedLinkExpression {
            author: String::new(),
            timestamp: String::new(),
            data: Link {
                source: source.into(),
                predicate: Some(predicate.into()),
                target: target.into(),
            },
            proof: DecoratedExpressionProof {
                key: String::new(),
                signature: String::new(),
                valid: Some(true),
                invalid: Some(false),
                anchor: None,
            },
            status: Some(LinkStatus::Shared),
            verdict: None,
            person: None,
            by_bot: None,
        }
    }

    fn diff_touches_shape(diff: &DecoratedPerspectiveDiff) -> bool {
        touches_shape(
            diff.additions
                .iter()
                .chain(diff.removals.iter())
                .map(|l| &l.data),
        )
    }

    fn diff(additions: Vec<DecoratedLinkExpression>) -> DecoratedPerspectiveDiff {
        DecoratedPerspectiveDiff {
            additions,
            removals: vec![],
        }
    }

    /// The abstract-class marker and an alias can arrive in a diff of their
    /// own; the cached abstract index must still be dropped (#1435).
    #[test]
    fn abstract_marker_and_alias_count_as_shacl() {
        assert!(diff_touches_shape(&diff(vec![link(
            "ns://TextContentShape",
            crate::perspectives::shacl_parser::ABSTRACT_PREDICATE,
            "literal:true",
        )])));
        assert!(diff_touches_shape(&diff(vec![link(
            "ns://Message.body",
            crate::perspectives::shacl_parser::ALIAS_PREDICATE,
            "literal:string:%7B%7D",
        )])));
    }

    #[test]
    fn class_shape_assignment_triggers_invalidation() {
        assert!(diff_touches_shape(&diff(vec![link(
            "ad4m://InterpretationRun",
            "ad4m://shape",
            "ad4m://InterpretationRunShape",
        )])));
    }

    /// The old name index is no longer read, so it changes no shape.
    #[test]
    fn old_name_index_does_not_invalidate() {
        for predicate in [
            "ad4m://has_subject_class",
            "ad4m://sdna",
            "ad4m://has_shacl",
        ] {
            assert!(
                !diff_touches_shape(&diff(vec![link(
                    "ad4m://self",
                    predicate,
                    "literal:string:Recipe"
                )])),
                "predicate `{predicate}` must not invalidate"
            );
        }
    }

    #[test]
    fn class_marker_rdf_type_triggers_invalidation() {
        assert!(diff_touches_shape(&diff(vec![link(
            "ad4m://InterpretationRun",
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            "ad4m://SubjectClass",
        )])));
    }

    #[test]
    fn generic_rdf_type_on_application_data_does_not_invalidate() {
        // A normal application instance's http://www.w3.org/1999/02/22-rdf-syntax-ns#type link (e.g. a Flux
        // message declaring its class) MUST NOT flush the cache — every
        // message send would churn it.
        assert!(!diff_touches_shape(&diff(vec![link(
            "flux://message/abc",
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            "ns://Message",
        )])));
    }

    #[test]
    fn sh_vocabulary_triggers_invalidation() {
        for predicate in [
            "http://www.w3.org/ns/shacl#property",
            "http://www.w3.org/ns/shacl#path",
            "http://www.w3.org/ns/shacl#datatype",
            "http://www.w3.org/ns/shacl#minCount",
        ] {
            assert!(
                diff_touches_shape(&diff(vec![link(
                    "ad4m://SomeShape.prop",
                    predicate,
                    "xsd:string"
                )])),
                "predicate `{predicate}` should invalidate"
            );
        }
    }

    #[test]
    fn plain_data_link_does_not_invalidate() {
        // Application data — the common case, must not touch the cache.
        assert!(!diff_touches_shape(&diff(vec![link(
            "msg://hello",
            "ns://body",
            "literal:string:hi",
        )])));
    }

    #[test]
    fn own_link_predicates_invalidate_on_any_node() {
        // `resolveLanguage`, `getter`, `interpretation_hint`, `identity`
        // are own-link predicates of a property shape. The check cannot
        // tell which node a diff's link sits on, so it clears the cache on
        // any node: an over-clear only costs a refill, and a missed
        // own-link change would leave the registry answering a stale
        // `unchanged`.
        for predicate in [
            "ad4m://resolveLanguage",
            "ad4m://getter",
            "ad4m://interpretation_hint",
            "ad4m://identity",
            "ad4m://transform",
        ] {
            assert!(
                diff_touches_shape(&diff(vec![link(
                    "flux://message/abc.body",
                    predicate,
                    "some-value"
                )])),
                "predicate `{predicate}` is in the own-link vocabulary, so it invalidates"
            );
        }
    }

    #[test]
    fn removals_are_also_scanned() {
        let mut diff = DecoratedPerspectiveDiff::default();
        diff.removals.push(link(
            "ad4m://InterpretationRun",
            "ad4m://shape",
            "ad4m://oldShape",
        ));
        assert!(diff_touches_shape(&diff));
    }

    #[test]
    fn empty_diff_does_not_invalidate() {
        assert!(!diff_touches_shape(&DecoratedPerspectiveDiff::default()));
    }
}

#[derive(Debug, Deserialize, Serialize, Clone, PartialEq)]
pub enum Action {
    #[serde(rename = "addLink")]
    AddLink,
    #[serde(rename = "removeLink")]
    RemoveLink,
    #[serde(rename = "setSingleTarget")]
    SetSingleTarget,
    #[serde(rename = "collectionSetter")]
    CollectionSetter,
    #[serde(rename = "interact")]
    Interact,
}

#[derive(Debug, Deserialize, Serialize, Clone, PartialEq)]
pub struct Command {
    source: Option<String>,
    predicate: Option<String>,
    target: Option<String>,
    local: Option<bool>,
    action: Action,
}

#[derive(Debug, Deserialize, Serialize, Clone, PartialEq)]
pub struct SubjectClass {
    #[serde(rename = "C")]
    c: Option<String>,
    #[serde(rename = "Class")]
    class: Option<String>,
}

#[derive(Debug, Deserialize, Serialize, Clone, PartialEq)]
pub struct SubjectClassProperty {
    #[serde(rename = "C")]
    c: Option<String>,
    #[serde(rename = "Property")]
    property: Option<String>,
}

#[derive(Debug, Deserialize, Serialize, Clone, PartialEq)]
pub struct SubjectClassCollection {
    #[serde(rename = "C")]
    c: Option<String>,
    #[serde(rename = "Collection")]
    collection: Option<String>,
}

#[derive(Debug, Deserialize, Serialize, Clone, PartialEq)]
pub struct SubjectClassActions {
    #[serde(rename = "C")]
    c: Option<String>,
    #[serde(rename = "Actions")]
    actions: Option<String>,
}

#[derive(Debug, Deserialize, Serialize, Clone, PartialEq)]
pub struct PorpertyValue {
    #[serde(rename = "C")]
    c: Option<String>,
    #[serde(rename = "Value")]
    value: Option<String>,
}

#[derive(Debug, Deserialize, Serialize, Clone, PartialEq)]
pub struct SubjectClassOption {
    #[serde(rename = "className")]
    pub class_name: Option<String>,
    #[serde(rename = "query")]
    pub query: Option<String>,
}

#[derive(Debug, Deserialize, Serialize, Clone, PartialEq)]
pub struct Parameter {
    name: String,
    value: serde_json::Value,
}

#[derive(Clone)]
struct SubscribedQuery {
    query: String,
    last_result: String,
    /// Predicate IRIs extracted from the SPARQL query at registration time.
    /// If empty, the subscription is always re-checked (safe fallback for variable predicates).
    predicates: HashSet<String>,
    /// When set, this subscription was registered via `model_subscribe_and_query`.
    /// On trigger, `execute_model_query` is called instead of re-running raw SPARQL.
    model_query_params: Option<ModelSubscriptionParams>,
    /// Number of updates sent so far; 0 = the subscribe reply. Each update
    /// carries the change from the previous result (see
    /// `perspective_instance/subscriptions.rs`).
    revision: u64,
    /// The RPC connection (`RequestContext::connection_id`) that opened it.
    /// Only that connection receives its updates, and the subscription ends
    /// when that socket closes.
    connection: String,
    /// The agent that subscribed: a managed agent's DID, or `None` for the
    /// main agent. Its updates go to that agent's sessions only, and only while
    /// it owns the perspective (`send_delta_update`).
    subscriber: Option<String>,
}

impl SubscribedQuery {
    /// A SPARQL subscription of `subscriber` for `connection`, before its
    /// first result.
    fn new(query: String, connection: String, subscriber: Option<String>) -> Self {
        let predicates = extract_predicates_from_sparql(&query);
        SubscribedQuery {
            query,
            last_result: String::new(),
            predicates,
            model_query_params: None,
            revision: 0,
            connection,
            subscriber,
        }
    }
}

/// A batch with its creation timestamp, for timeout-based cleanup.
struct TimestampedBatch {
    diff: PerspectiveDiff,
    /// `(old, new)` pairs staged by `update_link`. Each half also sits in
    /// `diff`, so batch-aware reads see it; `commit_batch` publishes a pair
    /// whose halves are both still there as one update.
    updates: Vec<(LinkExpression, LinkExpression)>,
    /// What the replacing commands of this batch (a single-valued setter, a collection setter,
    /// a clear) read from the store, as they read it: [`Self::commit_batch_if`] can expect it
    /// still to stand, an empty read included.
    reads: Vec<ExpectedLinks>,
    created_at: Instant,
}

/// Maximum age of an uncommitted batch before it is automatically cleaned up.
static BATCH_TIMEOUT_SECS: u64 = 300; // 5 minutes

/// Diagnostic stats for a single perspective's memory-relevant data structures.
pub struct PerspectiveMemoryStats {
    pub uuid: String,
    pub name: String,
    pub subscriptions: usize,
    pub sub_result_bytes: usize,
    pub batches: usize,
    pub batch_links: usize,
    pub quad_count: usize,
}

/// Parameters for a model query subscription. Stored alongside the trigger SPARQL
/// so that `check_subscribed_queries` can re-execute the model query in Rust.
/// Shape is resolved from the perspective's cache at each re-evaluation —
/// no JSON metadata is held here.
#[derive(Clone)]
struct ModelSubscriptionParams {
    classes: super::model_query::QueryClasses,
    /// When `classes` is an abstract class (#1435): the shapes generation its
    /// classes were resolved at, or `abstract_classes::UNRESOLVED`. See
    /// `refresh_abstract_subscriptions`.
    abstract_read: Option<u64>,
    query_json: String,
    /// Which writes re-run it; holds the nodes of `last_result`.
    trigger: subscription_triggers::ModelTrigger,
}

/// Extract predicate IRIs from a SPARQL query by finding triple patterns.
/// Returns an empty set if no fixed predicates are found (e.g. `?s ?p ?o`),
/// which means the subscription should always be re-checked.
///
/// Also returns an empty set if a `GRAPH` pattern uses a variable predicate
/// (e.g. `GRAPH ?g { ?source ?predicate ?target }`). Such patterns match links
/// with ANY predicate, so we cannot narrow the subscription to a fixed set.
/// Compiled regexes for SPARQL predicate extraction — compiled once, reused on every call.
static RE_GRAPH_VAR_PRED: LazyLock<regex::Regex> = LazyLock::new(|| {
    regex::Regex::new(
        r"GRAPH\s+\?\w+\s*\{[^}]*(?:\?\w+|<[^>]+>)\s+(\?\w+)\s+(?:\?\w+|<[^>]+>)[^}]*\}",
    )
    .unwrap()
});
static RE_VAR_PRED: LazyLock<regex::Regex> = LazyLock::new(|| {
    regex::Regex::new(r"(?:\?\w+|<[^>]+>)\s+\?\w+\s+(?:\?\w+|<[^>]+>)\s*\.").unwrap()
});
static RE_IRI_PRED: LazyLock<regex::Regex> = LazyLock::new(|| {
    regex::Regex::new(r"(?:\?\w+|<[^>]+>)\s+(<[^>]+>)\s+(?:\?\w+|<[^>]+>)").unwrap()
});

fn extract_predicates_from_sparql(query: &str) -> HashSet<String> {
    // Detect variable predicate inside GRAPH patterns:
    // GRAPH ?var { ... ?var1 ?varPred ?var2 ... }
    // This is the pattern our model queries use for fetching all links.
    if RE_GRAPH_VAR_PRED.is_match(query) {
        return HashSet::new();
    }

    // Detect variable predicate in regular triple patterns (e.g. ?source ?predicate ?target)
    // When a query uses a variable predicate, it can match any predicate,
    // so we must always re-check.
    if RE_VAR_PRED.is_match(query) {
        return HashSet::new();
    }

    let mut predicates = HashSet::new();
    // Match triple patterns: (var|uri) <uri> (var|uri)
    // The middle <uri> is the predicate
    for cap in RE_IRI_PRED.captures_iter(query) {
        let pred = cap[1].trim_matches(|c| c == '<' || c == '>');
        predicates.insert(pred.to_string());
    }
    predicates
}

/// One wake per background loop that waits on an event; see `PerspectiveInstance::wakes`.
#[derive(Default)]
struct LoopWakes {
    link_language: Notify,
    sync: Notify,
    notification: Notify,
}

impl LoopWakes {
    fn all(&self) {
        self.link_language.notify_one();
        self.sync.notify_one();
        self.notification.notify_one();
    }
}

/// The first and the longest wait before `ensure_link_language` retries an
/// install that failed (the language-language still loading, a bundle not
/// yet fetchable). A new link language on the handle retries at once.
const LINK_LANGUAGE_RETRY_MIN: Duration = Duration::from_millis(500);
const LINK_LANGUAGE_RETRY_MAX: Duration = Duration::from_secs(30);
/// How long `online_agents` waits on the link language's roster call before
/// answering the locally known users instead: the language runtime serves
/// one call at a time, and a stalled call must not stall the roster.
const ONLINE_AGENTS_LANGUAGE_TIMEOUT: Duration = Duration::from_secs(2);
/// How long a notification check waits after the first changed link, so a
/// burst of links is checked once.
const NOTIFICATION_DEBOUNCE: Duration = Duration::from_millis(100);
/// The shortest time between two notification checks: each one runs every
/// notification's query.
const NOTIFICATION_MIN_SPACING: Duration = Duration::from_secs(1);

/// See `PerspectiveInstance::mutate_gap_hook`.
#[cfg(test)]
pub(crate) type MutateGapHook =
    Box<dyn FnOnce() -> std::pin::Pin<Box<dyn std::future::Future<Output = ()> + Send>> + Send>;

/// See `PerspectiveInstance::ingest_gap_hook`.
#[cfg(test)]
pub(crate) type IngestGapHook = Box<dyn FnOnce() + Send>;

#[derive(Clone)]
pub struct PerspectiveInstance {
    pub persisted: Arc<PersistedHandle>,
    /// Cached UUID — never changes after construction, avoids loading `persisted`.
    pub uuid: String,

    pub created_from_join: bool,
    pub is_fast_polling: bool,
    pub retries: u32,

    pub(crate) is_teardown: Arc<AtomicBool>,
    sdna_change_mutex: Arc<Mutex<()>>,
    /// Serialises `ensure_public_links_are_shared`: a publish and the link
    /// language loop it wakes both call it, and two concurrent calls would
    /// each find the remote empty and commit every shared link. The commit
    /// loop holds it from sending the rest of a batch to parking the oldest
    /// diff, so a fallback sync either runs before the rest or sees the park.
    pub(super) share_links_mutex: Arc<Mutex<()>>,
    /// Serialises `register_local_agents`. server-link-language replaces its
    /// local agent list (p-diff-sync adds to it), so a registration that
    /// read the owners earlier must not land after one that read them later.
    local_agents_mutex: Arc<Mutex<()>>,
    prolog_update_mutex: Arc<RwLock<()>>,
    pub(super) link_language: Arc<RwLock<Option<Language>>>,
    /// Remote telepresence broadcasts waiting on the link language, drained
    /// one at a time by a background task so `send_broadcast` never waits on
    /// the language's serial queue (see `language_broadcasts`).
    language_broadcasts: Arc<std::sync::Mutex<language_broadcasts::BroadcastQueue>>,
    /// Wakes the background loops that wait on state changes instead of a
    /// timer: `ensure_link_language` when the handle's link language changes
    /// (a publish sets `neighbourhood`), `nh_sync_loop` once it attaches,
    /// `notification_check_loop` when links change. Each stores one permit,
    /// so a wake that lands while its loop is busy is not lost. Teardown
    /// wakes all three.
    wakes: Arc<LoopWakes>,
    trigger_notification_check: Arc<AtomicBool>,
    trigger_subscription_check: Arc<AtomicBool>,
    /// Predicates of links changed since last subscription check.
    changed_predicates: Arc<Mutex<ChangedPredicates>>,
    /// Where the next re-check of `cantCheck` links continues (the reifier of the last link
    /// of the previous page); `None` starts from the first.
    recheck_cursor: Arc<Mutex<Option<String>>>,
    commit_debounce_timer: Arc<Mutex<Option<crate::rt::time::TimerInstant>>>,
    immediate_commits_remaining: Arc<Mutex<usize>>,
    /// Held by `commit` from its pending-queue check until the diff is sent or
    /// queued, so a diff that fails after a slow language call is queued ahead
    /// of every diff committed after it.
    commit_order: Arc<Mutex<()>>,
    subscribed_queries: Arc<Mutex<HashMap<String, SubscribedQuery>>>,
    /// Model query runs in flight, shared by identical calls (see `runner.rs`).
    runs: runner::Runs,
    batch_store: Arc<RwLock<HashMap<String, TimestampedBatch>>>,
    // Fallback sync tracking for ensure_public_links_are_shared
    last_successful_fallback_sync: Arc<Mutex<Option<crate::rt::time::TimerInstant>>>,
    fallback_sync_interval: Arc<Mutex<Duration>>,
    pub(crate) sparql_store: Arc<crate::perspectives::sparql_store::SparqlStore>,
    /// Held by every write to `sparql_store` ([`Self::persist_link_diff`]), and by
    /// [`Self::commit_batch_if`] from checking what it expects through its write, so no other
    /// write lands in between; and by `queue_still_shared` from its store check through its
    /// queue write. A std mutex: held for store and queue calls, never across an await.
    pub(super) persist_lock: Arc<std::sync::Mutex<()>>,
    /// In-memory cache of parsed `ModelShape` instances keyed by class name.
    /// Populated lazily from SHACL triples in `sparql_store`; invalidated by
    /// `register_shapes` and inbound SHACL links for a class.  No persistence.
    shape_cache: Arc<std::sync::RwLock<HashMap<String, Arc<ModelShape>>>>,
    /// Receipt verdicts this perspective has already taken, keyed by
    /// `(receipt URI, flow DNA hash)` so a DNA change can never be served a
    /// stale answer — see `flow_instance::verify::memo` (#1177).
    pub(crate) receipt_verdict_memo:
        Arc<crate::perspectives::flow_instance::verify::memo::VerdictMemo>,
    /// The abstract classes and aliases installed here, the classes each
    /// abstract class reads (#1435), and the predicates some class orders.
    /// Derived from every class's shape, so dropped whenever any shape is
    /// (see `forget_derived_shapes`).
    abstract_cache: Arc<std::sync::RwLock<abstract_classes::AbstractCache>>,
    /// The one debounced flow consensus pass this perspective may have
    /// queued for inbound neighbourhood links — see
    /// `flow_instance::trigger`. A std mutex: held for a field swap, never
    /// across an await.
    pub(crate) flow_pass_queue:
        Arc<std::sync::Mutex<crate::perspectives::flow_instance::trigger::FlowPassQueue>>,
    /// Serializes this perspective's flow passes with its flow votes. A vote
    /// holds it from its catch-up through its own pass, so no background
    /// pass can record the vote's settle in between and leave the voter's
    /// call returning no outcome. Taken at the entry points (`accept`,
    /// `propose`, the engine's mint-and-sweep, the sync-triggered sweep),
    /// never inside `run_flow_consensus_pass`, which those nest.
    pub(crate) flow_pass_lock: Arc<Mutex<()>>,
    /// Resource counters of this perspective (`GET /metrics`). They go with the instance:
    /// a removed perspective leaves the output.
    pub metrics: Arc<crate::metrics::PerspectiveCounters>,
    /// The last sync, commit and inbound diff (`perspective.status`). A std mutex: held
    /// for a field write, never across an await.
    status_records: Arc<std::sync::Mutex<status::StatusRecords>>,
    /// The last size of the link language's storage directory (`perspective.status`). Its
    /// lock lets one walk run at a time.
    #[cfg(not(target_arch = "wasm32"))]
    language_storage: Arc<tokio::sync::Mutex<Option<status::StorageSize>>>,
    /// Test-only fault injection for [`Self::add_link_expression`] (#981).
    /// Compiled out entirely in non-test builds — see [`Self::fail_next_add_link`].
    /// `0` means the *next* call returns an error instead of writing, then
    /// resets to `-1` so later calls in the same test succeed normally; a
    /// positive `n` counts down without failing until it reaches `0`. Lets a
    /// test force a batch write to fail partway through — after a subject is
    /// already staged, or after some of its collection links have landed —
    /// without a real store fault, to assert `discard_batch` actually leaves
    /// nothing behind.
    #[cfg(test)]
    fail_add_link_after: Arc<AtomicI64>,
    /// Test-only hook run once by [`Self::diff_from_link_language`] after
    /// its ingest filter and before the store write, so a test can land a
    /// concurrent local write in that gap deterministically (#1146).
    #[cfg(test)]
    pub(crate) ingest_gap_hook: Arc<std::sync::Mutex<Option<IngestGapHook>>>,
    /// Test-only hook run once by `perspective.mutate` after the first op of a call, so a test
    /// can land a commit or a raw write on the caller's batch while the call is in flight.
    #[cfg(test)]
    pub(crate) mutate_gap_hook: Arc<std::sync::Mutex<Option<MutateGapHook>>>,
    /// Test-only hook run once by a validated write after it read the committed links its
    /// decision rests on (existence links, remaining members or collection actions) and before
    /// it decides, so a test can land a competing write between the two.
    /// A write that decided from a second read would see it; one that decides from the read it
    /// recorded does not.
    #[cfg(test)]
    pub(crate) read_gap_hook: Arc<std::sync::Mutex<Option<MutateGapHook>>>,
    /// Test-only: makes the next [`Self::commit_batch`] fail, dropping the
    /// batch as a real failure does. Compiled out in non-test builds — see
    /// [`Self::fail_next_commit_batch`].
    #[cfg(test)]
    fail_next_commit: Arc<AtomicBool>,
    /// Test-only: makes [`Self::get_shape_or_wait`] treat this perspective as
    /// joined to a neighbourhood, so a test can exercise the cross-peer wait
    /// without a running link language. Compiled out in non-test builds.
    #[cfg(test)]
    force_shape_sync_wait: Arc<AtomicBool>,
}

/// Before a re-check judges `stored` again: a stored person names the log its link was judged
/// by, so read it back into the key map where the map's bound dropped it, and the link is judged
/// by that log again (with no key index call), not kept on its old verdict. `Err` when the cache
/// could not read such a log: the page is judged without it, and the re-check must run again.
async fn read_back_logs(stored: &[DecoratedLinkExpression]) -> Result<(), String> {
    let people: Vec<&str> = stored.iter().filter_map(|l| l.person.as_deref()).collect();
    crate::identity::read_logs_of(&people).await
}

/// The diff a re-check's rewrites (`(old, new)`) make: each old link removed, each new one
/// added, as [`PerspectiveInstance::update_link`] passes an update on.
fn rewrite_diff(
    rewrites: &[(DecoratedLinkExpression, DecoratedLinkExpression)],
) -> DecoratedPerspectiveDiff {
    DecoratedPerspectiveDiff {
        additions: rewrites.iter().map(|(_, new)| new.clone()).collect(),
        removals: rewrites.iter().map(|(old, _)| old.clone()).collect(),
    }
}

/// The local Shared links the remote render lacks, without the links of the diffs the
/// queue still holds (queued or parked). Links compare by author, timestamp, source,
/// predicate (an empty predicate counts as none) and target; one set of those
/// identities for remote and unsent keeps the pass linear.
pub(super) fn links_missing_remotely(
    local_links: &[(LinkExpression, LinkStatus)],
    remote_links: &[LinkExpression],
    unsent: &[LinkExpression],
) -> Vec<LinkExpression> {
    fn identity(l: &LinkExpression) -> (&str, &str, &str, Option<&str>, &str) {
        (
            &l.author,
            &l.timestamp,
            &l.data.source,
            l.data.predicate.as_deref().filter(|p| !p.is_empty()),
            &l.data.target,
        )
    }
    let known: HashSet<_> = remote_links.iter().chain(unsent).map(identity).collect();
    local_links
        .iter()
        .map(|(link, _)| link)
        .filter(|link| !known.contains(&identity(link)))
        .cloned()
        .collect()
}

/// Cache-backed `ShapeResolver` borrowed from a `PerspectiveInstance` for the
/// lifetime of a single query.  On miss it parses SHACL from the perspective's
/// store and memoizes the result.
struct PerspectiveShapeResolver<'a> {
    cache: &'a std::sync::RwLock<HashMap<String, Arc<ModelShape>>>,
    store: &'a crate::perspectives::sparql_store::SparqlStore,
}

impl<'a> ShapeResolver for PerspectiveShapeResolver<'a> {
    fn has_type_rule(&self, class: &str) -> bool {
        !self.store.types_dirty()
            && self
                .store
                .type_rules()
                .classes
                .iter()
                .any(|r| r.class == class)
    }

    fn get_shape(&self, class_name: &str) -> Result<Arc<ModelShape>, AnyError> {
        // The read guard is taken and released before the match: a scrutinee
        // temporary lives for the whole match, and the `None` arm takes the
        // write lock — it would wait on its own read guard forever.
        let cached = self.cache.read().unwrap().get(class_name).cloned();
        let shape = match cached {
            Some(shape) => shape,
            None => {
                let shape = Arc::new(load_shape_from_store(self.store, class_name)?);
                self.cache
                    .write()
                    .unwrap()
                    .insert(class_name.to_string(), shape.clone());
                shape
            }
        };
        // A class with a flag gets a scope index (built in the background the
        // first time, or when its flag changed). Its queries read it once it
        // is ready; until then, or if this fails, they use SPARQL. On a
        // cached shape this also restarts a build that failed.
        if let Err(e) = self.store.scope_index_ensure(&shape) {
            log::warn!("Scope index: could not register class '{class_name}': {e}");
        }
        Ok(shape)
    }
}

impl PerspectiveInstance {
    pub fn new(handle: PerspectiveHandle, created_from_join: Option<bool>) -> Self {
        // Build per-perspective data path for persistent SPARQL store
        let sparql_data_path = crate::perspectives::get_app_data_path().map(|base| {
            let p = std::path::PathBuf::from(&base)
                .join("perspectives")
                .join(&handle.uuid);
            p.to_string_lossy().to_string()
        });

        PerspectiveInstance {
            persisted: Arc::new(PersistedHandle::new(handle.clone())),
            uuid: handle.uuid.clone(),

            created_from_join: created_from_join.unwrap_or(false),
            is_fast_polling: false,
            retries: 0,
            is_teardown: Arc::new(AtomicBool::new(false)),
            sdna_change_mutex: Arc::new(Mutex::new(())),
            share_links_mutex: Arc::new(Mutex::new(())),
            local_agents_mutex: Arc::new(Mutex::new(())),
            prolog_update_mutex: Arc::new(RwLock::new(())),
            link_language: Arc::new(RwLock::new(None)),
            language_broadcasts: Arc::new(std::sync::Mutex::new(Default::default())),
            wakes: Arc::new(LoopWakes::default()),
            trigger_notification_check: Arc::new(AtomicBool::new(false)),
            trigger_subscription_check: Arc::new(AtomicBool::new(false)),
            changed_predicates: Arc::new(Mutex::new(ChangedPredicates::NoneRecorded)),
            recheck_cursor: Arc::new(Mutex::new(None)),
            commit_debounce_timer: Arc::new(Mutex::new(None)),
            immediate_commits_remaining: Arc::new(Mutex::new(IMMEDIATE_COMMITS_COUNT)),
            commit_order: Arc::new(Mutex::new(())),
            subscribed_queries: Arc::new(Mutex::new(HashMap::new())),
            runs: runner::Runs::default(),
            batch_store: Arc::new(RwLock::new(HashMap::new())),
            last_successful_fallback_sync: Arc::new(Mutex::new(None)),
            fallback_sync_interval: Arc::new(Mutex::new(Duration::from_secs(30))),
            sparql_store: Arc::new(
                crate::perspectives::sparql_store::SparqlStore::new(sparql_data_path.as_deref())
                    .expect("Failed to create per-perspective SPARQL service"),
            ),
            persist_lock: Arc::new(std::sync::Mutex::new(())),
            shape_cache: Arc::new(std::sync::RwLock::new(HashMap::new())),
            receipt_verdict_memo: Arc::new(Default::default()),
            abstract_cache: Arc::new(std::sync::RwLock::new(Default::default())),
            flow_pass_queue: Arc::new(std::sync::Mutex::new(Default::default())),
            flow_pass_lock: Arc::new(Mutex::new(())),
            metrics: Arc::new(Default::default()),
            status_records: Arc::new(Default::default()),
            #[cfg(not(target_arch = "wasm32"))]
            language_storage: Arc::new(Default::default()),
            #[cfg(test)]
            fail_add_link_after: Arc::new(AtomicI64::new(-1)),
            #[cfg(test)]
            ingest_gap_hook: Arc::new(std::sync::Mutex::new(None)),
            #[cfg(test)]
            mutate_gap_hook: Arc::new(std::sync::Mutex::new(None)),
            #[cfg(test)]
            read_gap_hook: Arc::new(std::sync::Mutex::new(None)),
            #[cfg(test)]
            fail_next_commit: Arc::new(AtomicBool::new(false)),
            #[cfg(test)]
            force_shape_sync_wait: Arc::new(AtomicBool::new(false)),
        }
    }

    /// Test seam (#981): make the *next* [`Self::add_link_expression`] call
    /// fail instead of writing, then resume normal behaviour. `after_n_calls`
    /// lets calls that must succeed first (e.g. staging the subject itself)
    /// through before the induced failure — `0` fails immediately, `1` lets
    /// one call through first, and so on. Never called from production code;
    /// exists so a test can prove a partial batch write actually rolls back
    /// rather than only reading the `discard_batch` call sites and trusting
    /// they run. The backing field only exists in test builds (`cfg(test)`),
    /// so this seam has zero footprint in production.
    #[cfg(test)]
    pub(crate) fn fail_next_add_link(&self, after_n_calls: i64) {
        self.fail_add_link_after
            .store(after_n_calls, Ordering::SeqCst);
    }

    /// Test seam: make the next [`Self::commit_batch`] fail after removing
    /// the batch, as its contract says a failed commit does, so a test can
    /// prove that nothing a caller defers to a successful commit happens.
    #[cfg(test)]
    pub(crate) fn fail_next_commit_batch(&self) {
        self.fail_next_commit.store(true, Ordering::SeqCst);
    }

    /// Look up a cached `ModelShape` for a class, by its target class IRI or
    /// its bare name (`find_class`: the least IRI of that name), loading it
    /// from the perspective's SHACL triples on cache miss. The cache keeps
    /// each key as asked; every write of SHACL (`register_shapes`, a synced
    /// diff) clears all of it, so an IRI key and a name key never
    /// hold a stale or another class's shape. Returns an `Arc<ModelShape>`
    /// shared across query and subscription re-evaluation.
    pub fn get_shape(&self, class_name: &str) -> Result<Arc<ModelShape>, AnyError> {
        self.shape_resolver().get_shape(class_name)
    }

    /// Like [`get_shape`], but for perspectives joined to a
    /// neighbourhood (link language attached) it will poll for the
    /// SHACL triples to arrive over p-diff-sync up to `budget`. Fixes
    /// the cross-peer race where a peer that just joined a shared
    /// perspective calls `findAll(ClassX)` before `ClassX`'s SDNA has
    /// synced from the peer that registered it — the shape lives in
    /// the shared graph, but it takes a moment to arrive.
    ///
    /// Local-only perspectives (no link language) behave identically
    /// to `get_shape` — a missing class there is a genuine
    /// caller bug, not a sync race, so we surface the error immediately.
    ///
    /// The wait ends with `stop`, returning its error.
    pub async fn get_shape_or_wait(
        &self,
        stop: &EvalStop,
        class_name: &str,
        budget: Duration,
    ) -> Result<Arc<ModelShape>, AnyError> {
        match self.get_shape(class_name) {
            Ok(shape) => return Ok(shape),
            Err(e) => {
                if !self.shapes_may_still_sync().await {
                    return Err(e);
                }
            }
        }
        let deadline = Instant::now() + budget;
        let poll = Duration::from_millis(100);
        loop {
            let now = Instant::now();
            if now >= deadline {
                // Keeps the original message as a prefix (callers match on
                // it) and says a wait happened, so "registerShapes first" is not
                // read as the whole story by a peer whose shape is syncing.
                return self.get_shape(class_name).map_err(|e| {
                    if budget.is_zero() {
                        e
                    } else {
                        anyhow!("{e} (waited {budget:?} for it to sync from a peer)")
                    }
                });
            }
            // Never sleep past the deadline: the caller's budget is shared.
            tokio::select! {
                _ = sleep(poll.min(deadline - now)) => {}
                err = runner::stopped(stop) => return Err(err),
            }
            if let Ok(shape) = self.get_shape(class_name) {
                return Ok(shape);
            }
        }
    }

    /// Whether a class missing from the store can still arrive from a peer:
    /// true once the perspective has a link language.
    async fn shapes_may_still_sync(&self) -> bool {
        #[cfg(test)]
        if self.force_shape_sync_wait.load(Ordering::SeqCst) {
            return true;
        }
        self.has_link_language().await
    }

    /// Borrow a cache-backed `ShapeResolver` for the lifetime of a single
    /// query.  Used by `execute_model_query` for include recursion.
    fn shape_resolver(&self) -> PerspectiveShapeResolver<'_> {
        PerspectiveShapeResolver {
            cache: &self.shape_cache,
            store: &self.sparql_store,
        }
    }

    pub async fn start_background_tasks(self) {
        let _ = join!(
            self.ensure_link_language(),
            self.notification_check_loop(),
            self.nh_sync_loop(),
            self.pending_diffs_loop(),
            self.subscribed_queries_loop(),
            self.fallback_sync_loop(),
            self.auto_processor_supervisor(),
            self.flow_pass_at_load(),
        );
    }

    /// Dispatch between single-user (one main-agent loop) and multi-user
    /// (main-agent loop PLUS a per-online-managed-user loop) auto-processor
    /// spawning.
    ///
    /// The main-agent loop always runs. In multi-user mode `elect_author`
    /// walks the batch's message-order authors and returns `Other(managed-user)`
    /// on any batch authored by a managed user, so the main-agent loop stands
    /// down cheaply (no LLM call) and the winning managed user's own loop does
    /// the interpretation with the correct provenance DID. When no managed
    /// user is present as a batch author — e.g. the host itself posted, or
    /// a JS integration test drives the perspective through the admin client
    /// before any managed user comes online — the main-agent loop is the only
    /// eligible processor and runs the pass itself. This keeps
    /// `auto-processor.test.ts` (multi-user mode set, but no managed users
    /// created) working without regressing the Marvin per-user attribution.
    async fn auto_processor_supervisor(&self) {
        if crate::user_management::is_multi_user_enabled() {
            let _ = join!(
                self.auto_processor_watch_loop(AgentContext::main_agent()),
                self.managed_user_auto_processor_supervisor(),
            );
        } else {
            self.auto_processor_watch_loop(AgentContext::main_agent())
                .await;
        }
    }

    /// Multi-user auto-processor spawn loop. Every supervisor tick it
    /// re-computes the set of managed users whose `last_seen` falls inside
    /// `MANAGED_USER_ONLINE_WINDOW_S` (see [`crate::presence`]: three times the
    /// `last_seen` write-throttle, so active users do not flap — #1070), and
    /// the same window `online_agents` elects authors with, spawns a per-user
    /// `auto_processor_watch_loop` for any newly-online user, and aborts the
    /// loop of any user who has aged out. Users that go offline are cheap to
    /// re-spawn on next activity, so the transient churn is bounded.
    ///
    /// Why per-user rather than a single main-agent loop:
    ///   `elect_author` returns `Me` only when the loop's `AgentContext` DID
    ///   is among the batch's authors. On a hosting node whose main agent is
    ///   the host key, every managed user's utterance elects `Other(user)`
    ///   forever and no pass ever runs — the exact symptom we hit on Marvin
    ///   with James in a live call.
    async fn managed_user_auto_processor_supervisor(&self) {
        use crate::perspectives::auto_processor::watcher::select_online_managed_users;
        use crate::rt::time::{SystemTime, UNIX_EPOCH};
        use crate::rt::JoinHandle;
        use std::collections::HashMap;

        /// How often the supervisor re-evaluates the online-user set. Short
        /// enough that a user joining a call sees interpretation within
        /// ~1 tick; long enough that we do not hammer the DB.
        const SUPERVISOR_TICK_MS: u64 = 5_000;

        let mut per_user_loops: HashMap<String, JoinHandle<()>> = HashMap::new();
        let uuid = self.uuid.clone();

        while !self.is_teardown.load(Ordering::Acquire) {
            let now_s = match SystemTime::now().duration_since(UNIX_EPOCH) {
                Ok(d) => d.as_secs() as i64,
                Err(_) => {
                    sleep(Duration::from_millis(SUPERVISOR_TICK_MS)).await;
                    continue;
                }
            };

            let users_result = crate::db_backend::db_backend()
                .list_users()
                .map_err(|e| e.to_string());
            let user_tuples: Vec<(String, Option<i64>)> = match users_result {
                // Keyed by agent DID: a user without an agent has no loop to run.
                Ok(users) => users
                    .into_iter()
                    .filter(|u| !u.did.is_empty())
                    .map(|u| (u.did, u.last_seen))
                    .collect(),
                Err(e) => {
                    log::warn!(
                        "auto_processor supervisor `{uuid}`: could not list users ({e}); \
                         retrying in {SUPERVISOR_TICK_MS}ms"
                    );
                    sleep(Duration::from_millis(SUPERVISOR_TICK_MS)).await;
                    continue;
                }
            };

            let online = select_online_managed_users(user_tuples, now_s);
            let online_set: std::collections::HashSet<&String> = online.iter().collect();

            // Reap: drop entries for users who finished, aged out, or are no
            // longer online. `handle.abort()` unwinds the loop's await points;
            // `is_teardown` is not toggled by abort so the perspective stays
            // healthy for other tasks.
            per_user_loops.retain(|did, handle| {
                if handle.is_finished() {
                    log::debug!(
                        "auto_processor supervisor `{uuid}`: loop for agent `{did}` finished; \
                         removing"
                    );
                    return false;
                }
                if !online_set.contains(did) {
                    log::debug!(
                        "auto_processor supervisor `{uuid}`: agent `{did}` aged out of \
                         freshness window; aborting loop"
                    );
                    handle.abort();
                    return false;
                }
                true
            });

            // Spawn loops for newly-online users' agents. `AgentContext::managed` is a
            // pure constructor; wallet resolution happens lazily inside the loop, so an
            // agent whose key never loaded still fails loudly there — not silently at spawn.
            for did in online {
                if per_user_loops.contains_key(&did) {
                    continue;
                }
                let ctx = AgentContext::managed(did.clone());
                let this = self.clone();
                let uuid_clone = uuid.clone();
                let did_clone = did.clone();
                let handle = crate::rt::spawn(async move {
                    log::debug!(
                        "auto_processor supervisor `{uuid_clone}`: starting loop for agent \
                         `{did_clone}`"
                    );
                    this.auto_processor_watch_loop(ctx).await;
                });
                per_user_loops.insert(did, handle);
            }

            sleep(Duration::from_millis(SUPERVISOR_TICK_MS)).await;
        }

        // Teardown: abort every per-user loop deliberately. `is_teardown` is
        // already visible to the child loops, but aborting is faster than
        // waiting for their 500ms tick to observe it.
        for (email, handle) in per_user_loops.drain() {
            log::debug!(
                "auto_processor supervisor `{uuid}`: teardown — aborting loop for `{email}`"
            );
            handle.abort();
        }
    }

    pub async fn teardown_background_tasks(&self) {
        self.is_teardown.store(true, Ordering::Release);
        self.wakes.all();
        self.language_broadcasts.lock().unwrap().abort();
    }

    /// Return diagnostic stats for this perspective's memory-relevant data structures.
    pub async fn memory_diagnostics(&self) -> PerspectiveMemoryStats {
        let (subscriptions, sub_result_bytes) = {
            let subs = self.subscribed_queries.lock().await;
            let count = subs.len();
            let bytes: usize = subs
                .values()
                .map(|q| q.last_result.len() + q.query.len())
                .sum();
            (count, bytes)
        };
        let (batches, batch_links) = {
            let bs = self.batch_store.read().await;
            let count = bs.len();
            let links: usize = bs
                .values()
                .map(|b| b.diff.additions.len() + b.diff.removals.len())
                .sum();
            (count, links)
        };
        let quad_count = self.sparql_store.quad_count();
        let name = self.persisted.load().name.clone().unwrap_or_default();

        PerspectiveMemoryStats {
            uuid: self.uuid.clone(),
            name,
            subscriptions,
            sub_result_bytes,
            batches,
            batch_links,
            quad_count,
        }
    }

    /// Synchronous version of memory_diagnostics for use from sync contexts
    /// (e.g. when holding the sync PERSPECTIVES RwLock).
    pub fn memory_diagnostics_sync(&self) -> PerspectiveMemoryStats {
        let (subscriptions, sub_result_bytes) = {
            let subs = self.subscribed_queries.blocking_lock();
            let count = subs.len();
            let bytes: usize = subs
                .values()
                .map(|q| q.last_result.len() + q.query.len())
                .sum();
            (count, bytes)
        };
        let (batches, batch_links) = {
            let bs = self.batch_store.blocking_read();
            let count = bs.len();
            let links: usize = bs
                .values()
                .map(|b| b.diff.additions.len() + b.diff.removals.len())
                .sum();
            (count, links)
        };
        let quad_count = self.sparql_store.quad_count();
        let name = self.persisted.load().name.clone().unwrap_or_default();

        PerspectiveMemoryStats {
            uuid: self.uuid.clone(),
            name,
            subscriptions,
            sub_result_bytes,
            batches,
            batch_links,
            quad_count,
        }
    }

    /// Attach this neighbourhood's link language as soon as it can be: at
    /// once for a perspective that is one, the moment a publish makes it one
    /// (`update_perspective_with` wakes this loop), and with backoff while the
    /// install fails. A private perspective waits without a timer.
    async fn ensure_link_language(&self) {
        let mut retry = LINK_LANGUAGE_RETRY_MIN;
        // One immediate check after an install that worked, rather than a wait.
        let mut just_installed = false;
        while !self.is_teardown.load(Ordering::Acquire) {
            let Some(nh) = self.persisted.load().neighbourhood.clone() else {
                self.wakes.link_language.notified().await;
                continue;
            };
            log::debug!(
                "ensure_link_language: checking language {} for perspective",
                nh.data.link_language
            );

            match LanguageController::language_by_address(nh.data.link_language.clone()).await {
                Ok(Some(language)) => {
                    self.attach_link_language(&nh, language).await;
                    return;
                }
                Ok(None) if !just_installed => {
                    // `language_by_address` only checks the loaded runtimes;
                    // install it. A perspective whose install in
                    // `install_neighbourhood_with_context` failed (the
                    // language-language still warming up) gets it here.
                    log::debug!(
                        "Link language {} not installed yet, attempting install...",
                        nh.data.link_language
                    );
                    match LanguageController::install_language(nh.data.link_language.clone()).await
                    {
                        Ok(()) => {
                            just_installed = true;
                            continue;
                        }
                        Err(e) => {
                            log::debug!(
                                "ensure_link_language: install_language({}) failed, retrying in {:?}: {}",
                                nh.data.link_language, retry, e
                            );
                            self.update_perspective_state_log_error(
                                PerspectiveState::LinkLanguageFailedToInstall,
                            )
                            .await;
                        }
                    }
                }
                Ok(None) => log::debug!(
                    "ensure_link_language: {} installed but not loaded yet",
                    nh.data.link_language
                ),
                Err(e) => {
                    log::error!("Error when calling language_by_address: {:?}", e);
                    self.update_perspective_state_log_error(
                        PerspectiveState::LinkLanguageFailedToInstall,
                    )
                    .await;
                }
            }

            just_installed = false;
            tokio::select! {
                _ = sleep(retry) => retry = std::cmp::min(retry * 2, LINK_LANGUAGE_RETRY_MAX),
                // A new link language starts from the shortest wait.
                _ = self.wakes.link_language.notified() => retry = LINK_LANGUAGE_RETRY_MIN,
            }
        }
    }

    /// Make `language` this perspective's link language, queue the shared
    /// links after a publish, then let the sync loop run its first sync at
    /// once. After a publish the state is `NeighbourhoodCreationInitiated`,
    /// and only this leaves it, once the links are queued
    /// (`update_perspective_state` holds back every other writer), so a
    /// restart before that finds it again. While the shared links cannot be
    /// queued, it retries with the backoff of `ensure_link_language`; it
    /// stops at teardown.
    async fn attach_link_language(
        &self,
        nh: &crate::types::DecoratedNeighbourhoodExpression,
        mut language: Language,
    ) {
        // After a publish: the links made before the neighbourhood existed
        // were never sent. They are queued before the language is set, so
        // neither the pending-diffs loop nor a fallback pass (both need the
        // language) sends a row while a retry waits: the retry would queue
        // the sent links again. The pending-diffs loop polls the queue every
        // tick, so it needs no wake. The state moves on only after they are
        // queued: after that, a fallback pass refuses to send most of the
        // shared set (`fallback_push_refused`), and a restart queues them
        // again only when it finds `NeighbourhoodCreationInitiated`.
        if self.persisted.load().state == PerspectiveState::NeighbourhoodCreationInitiated {
            let mut retry = LINK_LANGUAGE_RETRY_MIN;
            while !self.queue_unsent_shared_links().await {
                if self.is_teardown.load(Ordering::Acquire) {
                    return;
                }
                log::error!(
                    "attach_link_language: could not queue the shared links of perspective {}, retrying in {:?}",
                    self.uuid, retry
                );
                tokio::select! {
                    _ = sleep(retry) => retry = std::cmp::min(retry * 2, LINK_LANGUAGE_RETRY_MAX),
                    // Teardown wakes this loop.
                    _ = self.wakes.link_language.notified() => {}
                }
            }
        }
        let registered = self.register_local_agents(&mut language, None).await;

        *self.link_language.write().await = Some(language.clone());
        // A user who joined while this attached (`install_neighbourhood_with_context`
        // adds them as an owner) found no link language to tell, and joins
        // now land straight after a publish. From here on the join tells it
        // itself; before here, tell it now.
        self.register_local_agents(&mut language, registered.as_deref())
            .await;
        // Cache language→perspective mapping for fast signal routing
        self.persisted
            .update(|handle| {
                crate::perspectives::register_link_language_perspective(
                    nh.data.link_language.clone(),
                    handle.clone(),
                );
            })
            .await;
        // Callers read this state as "the language is usable", so it follows
        // the language. The sync loop waits for it (it skips its turns in
        // `NeighbourhoodCreationInitiated`), and this wake runs its first
        // sync.
        if let Err(e) = self
            .write_perspective_state(PerspectiveState::LinkLanguageInstalledButNotSynced)
            .await
        {
            log::error!("Error updating perspective state: {:?}", e);
        }
        self.wakes.sync.notify_one();
    }

    async fn nh_sync_loop(&self) {
        // Exponential backoff on sync failure. A perspective whose link
        // language is unreachable (e.g. Holochain timing out because the
        // parent test long since finished) used to hammer sync() every 3
        // seconds forever, piling zome calls onto HC for every leaked
        // instance. Back off up to 5 minutes on repeated failure; reset
        // to the base interval as soon as a sync succeeds.
        const BASE_INTERVAL: Duration = Duration::from_secs(3);
        const MAX_INTERVAL: Duration = Duration::from_secs(300);
        let mut current_interval = BASE_INTERVAL;
        while !self.is_teardown.load(Ordering::Acquire) {
            // Clone the link_language without holding the lock during sync
            let link_language_clone = {
                let link_language_guard = self.link_language.read().await;
                link_language_guard.clone()
            };

            if let Some(mut link_language) = link_language_clone {
                // If the loaded link language does not export a
                // perspective-sync capability, the sync loop has nothing
                // to do — mark the perspective synced and stop polling
                // so we don't burn a task slot on a no-op tick forever.
                // In `NeighbourhoodCreationInitiated` that one write would be
                // held back and lost: the attach sets the language before it
                // leaves that state, so wait for its wake.
                if !link_language.has(crate::languages::capability::Capability::PerspectiveSync) {
                    if self.persisted.load().state
                        != PerspectiveState::NeighbourhoodCreationInitiated
                    {
                        let _ = self
                            .update_perspective_state(PerspectiveState::Synced)
                            .await;
                        return;
                    }
                } else {
                    let result = link_language.sync().await;
                    current_interval = match &result {
                        Ok(()) => BASE_INTERVAL,
                        Err(_) => std::cmp::min(current_interval.saturating_mul(2), MAX_INTERVAL),
                    };
                    // Recorded before the state changes, so a reader woken by the state
                    // event finds the record.
                    self.record_sync(&result, current_interval);
                    let state = match &result {
                        Ok(()) => PerspectiveState::Synced,
                        Err(e) => {
                            log::error!("Error calling sync on link language: {:?}", e);
                            PerspectiveState::LinkLanguageInstalledButNotSynced
                        }
                    };
                    let _ = self.update_perspective_state(state).await;
                }
            }
            // The first sync follows the link language attaching, not the
            // interval; teardown wakes this too.
            tokio::select! {
                _ = sleep(current_interval) => {}
                _ = self.wakes.sync.notified() => {}
            }
        }
    }

    async fn pending_diffs_loop(&self) {
        let uuid = self.uuid.clone();
        let mut interval = crate::rt::time::interval(Duration::from_millis(100));
        let mut last_diff_time = None;
        // A failed commit waits 100 ms × 2^failures (at most 30 s) before
        // the next attempt, instead of retrying on every tick.
        let mut failures: u32 = 0;
        let mut retry_at = Instant::now();

        while !self.is_teardown.load(Ordering::Acquire) {
            interval.tick().await;

            if Instant::now() >= retry_at && self.has_link_language().await {
                let ids = crate::db_backend::db_backend()
                    .pending_diff_ids(&uuid, MAX_PENDING_DIFFS_COUNT)
                    .unwrap_or_default();

                if ids.is_empty() {
                    continue;
                }

                if last_diff_time.is_none() {
                    // First diff in a burst - start timer
                    last_diff_time = Some(crate::rt::time::TimerInstant::now());
                }

                // Commit if either:
                // 1. It's been MAX_PENDING_SECONDS since first diff in burst (don't collect longer than MAX_PENDING_SECONDS)
                let reason = if last_diff_time.unwrap().elapsed()
                    >= Duration::from_secs(MAX_PENDING_SECONDS)
                {
                    format!("after the {}s maximum wait", MAX_PENDING_SECONDS)
                // 2. It's been > 1s since last new diff (burst is over)
                } else if !self.has_new_diffs_in_last_second().await {
                    "after 1s of inactivity".to_string()
                // 3. We have collected MAX_PENDING_DIFFS_COUNT diffs
                } else if ids.len() >= MAX_PENDING_DIFFS_COUNT {
                    format!("after collecting {}", MAX_PENDING_DIFFS_COUNT)
                } else {
                    continue;
                };

                match self.commit_pending_diffs().await {
                    Ok(()) => {
                        last_diff_time = None;
                        failures = 0;
                        log::debug!("💾 committed diffs {}", reason);
                    }
                    Err(e) => {
                        let wait = Duration::from_millis((100 << failures.min(9)).min(30_000));
                        failures += 1;
                        retry_at = Instant::now() + wait;
                        log::warn!(
                            "💾 perspective {}: committing pending diffs failed, retrying in {:?}: {:#}",
                            uuid, wait, e
                        );
                    }
                }
            }
        }
    }

    async fn has_new_diffs_in_last_second(&self) -> bool {
        let timer = self.commit_debounce_timer.lock().await;
        timer
            .map(|instant| instant.elapsed() < tokio::time::Duration::from_secs(1))
            .unwrap_or(false)
    }

    /// Whether the link language is attached to this perspective. A
    /// neighbourhood without one has no remote members to check.
    pub(crate) async fn has_link_language(&self) -> bool {
        let link_language_guard = self.link_language.read().await;
        link_language_guard.is_some()
    }

    async fn commit_pending_diffs(&self) -> Result<(), AnyError> {
        let uuid = self.uuid.clone();

        let (pending_diffs, pending_ids) = crate::db_backend::db_backend()
            .get_pending_diffs_by_size(&uuid, MAX_COMMIT_BYTES, Some(MAX_PENDING_DIFFS_COUNT))?;

        if !pending_ids.is_empty() {
            let link_language_clone = {
                let link_language_guard = self.link_language.read().await;
                link_language_guard.clone()
            };

            if let Some(mut link_language) = link_language_clone {
                // From the first send until the clear or the park lands, the fallback
                // sync must not run: it would send the same pending links again, or,
                // reading no parked row yet, send the oldest diff's links after the
                // rest. It holds this lock across its read and commit, and never
                // waits on this loop.
                let _sharing = self.share_links_mutex.lock().await;
                // A row the size cap selects alone (one above the cap, or one that
                // does not fit with the next) is isolated like a batch below: if the
                // language fails it twice (the first failure can be transient) and
                // then takes the next row, it is parked before the next row's
                // checkpoint, so a failed park leaves the next row queued, to go again
                // after it; if it takes neither, it is down. A failed database write
                // is not a refusal: it returns. Nor is a second failure without an
                // answer (`is_transport_failure`): the row stays first, and the next
                // row is not tried.
                if let [id] = pending_ids[..] {
                    match self
                        .send_pending_row(&mut link_language, id, &pending_diffs)
                        .await
                    {
                        Ok(rest) => Self::checkpoint_pending_row(&uuid, id, rest)?,
                        Err(failure) => {
                            let ids = crate::db_backend::db_backend().pending_diff_ids(&uuid, 2)?;
                            let Some(&next) = ids.iter().find(|&&other| other != id) else {
                                return Err(failure);
                            };
                            match self
                                .send_pending_row(&mut link_language, id, &pending_diffs)
                                .await
                            {
                                Ok(rest) => Self::checkpoint_pending_row(&uuid, id, rest)?,
                                // No answer is not a refusal: the row stays first.
                                Err(failure) if is_transport_failure(&failure) => {
                                    return Err(failure);
                                }
                                Err(refusal) => {
                                    let next_diff = crate::db_backend::db_backend()
                                        .get_pending_diffs_among(&uuid, &[next])?;
                                    let Ok(next_rest) = self
                                        .send_pending_row(&mut link_language, next, &next_diff)
                                        .await
                                    else {
                                        return Err(refusal);
                                    };
                                    log::error!(
                                        "💾 perspective {}: the link language failed pending diff {} twice and accepted the one after it; parked it (kept, no longer sent), its links stay local only: {:#}",
                                        uuid,
                                        id,
                                        refusal
                                    );
                                    crate::db_backend::db_backend()
                                        .park_pending_diffs(&uuid, vec![id])?;
                                    Self::checkpoint_pending_row(&uuid, next, next_rest)?;
                                }
                            }
                        }
                    }
                    self.set_immediate_commits(IMMEDIATE_COMMITS_COUNT).await;
                    return Ok(());
                }
                log::debug!("💾 committing {} pending diffs...", pending_ids.len());
                let committed_ids = match self
                    .commit_to_language(&mut link_language, pending_diffs.clone())
                    .await
                {
                    // Spec §5.2 splits perspective-commit (write) from
                    // perspective-sync (revision read), so a spec-compliant
                    // flat language that implements only perspective-commit
                    // returns Ok(None). Previously we treated Ok(None) as
                    // an error and left the diffs pending forever, so any
                    // language without a perspective-sync capability could
                    // never drain its retry queue. The success signal for
                    // the retry path is "commit didn't throw" — clear the
                    // diffs regardless of whether a revision came back.
                    Ok(_) => pending_ids,
                    // One diff the language refuses must not hold back the
                    // diffs behind it. Send the oldest alone: if it goes
                    // through, the next tick sends the rest. If the language
                    // fails it but takes the rest, park it: keep its row, out
                    // of the queue. A failure alone does not prove a permanent
                    // refusal, so it is not deleted; it is not sent again
                    // either, since that would reorder it behind newer diffs.
                    // If it takes neither, or the oldest alone gets no answer
                    // (`is_transport_failure`), it is down: keep the batch and
                    // back off.
                    Err(e) => {
                        let (oldest, oldest_ids) =
                            crate::db_backend::db_backend().get_pending_diffs(&uuid, Some(1))?;
                        match self
                            .commit_to_language(&mut link_language, oldest.clone())
                            .await
                        {
                            Ok(_) => oldest_ids,
                            // No answer is not a refusal: the batch stays queued.
                            Err(failure) if is_transport_failure(&failure) => {
                                return Err(failure.context(format!(
                                    "the oldest of a batch of {} diffs",
                                    pending_ids.len()
                                )));
                            }
                            Err(refusal) => {
                                // The batch's other rows, merged on their own: the
                                // batch's merge may have cancelled the oldest's links
                                // against them.
                                let rest_ids: Vec<u64> = pending_ids
                                    .iter()
                                    .filter(|id| !oldest_ids.contains(id))
                                    .copied()
                                    .collect();
                                let rest = crate::db_backend::db_backend()
                                    .get_pending_diffs_among(&uuid, &rest_ids)?;
                                if self
                                    .commit_to_language(&mut link_language, rest)
                                    .await
                                    .is_err()
                                {
                                    return Err(e.context(format!(
                                        "a batch of {} diffs",
                                        pending_ids.len()
                                    )));
                                }
                                log::error!(
                                    "💾 perspective {}: the link language failed pending diff {:?} and accepted the {} after it; parked it (kept, no longer sent), its links stay local only: {:#}",
                                    uuid,
                                    oldest_ids,
                                    pending_ids.len() - 1,
                                    refusal
                                );
                                crate::db_backend::db_backend()
                                    .park_pending_diffs(&uuid, oldest_ids.clone())?;
                                rest_ids
                            }
                        }
                    }
                };
                crate::db_backend::db_backend().clear_pending_diffs(&uuid, committed_ids)?;
                // Reset immediate commits counter after successful commit
                self.set_immediate_commits(IMMEDIATE_COMMITS_COUNT).await;
                log::debug!("✅ 💾 successfully committed pending diffs");
                Ok(())
            } else {
                Ok(()) // Keep diffs if no link language
            }
        } else {
            Ok(())
        }
    }

    /// Mark links changed for `notification_check_loop` and wake it.
    fn request_notification_check(&self) {
        self.trigger_notification_check
            .store(true, Ordering::Release);
        self.wakes.notification.notify_one();
    }

    /// Fire notifications for links that start matching. Woken by a link
    /// change; one check covers a burst, and checks run at most once per
    /// `NOTIFICATION_MIN_SPACING`, since each one runs every query.
    async fn notification_check_loop(&self) {
        let uuid = self.uuid.clone();
        let mut before = self.notification_trigger_snapshot().await;
        while !self.is_teardown.load(Ordering::Acquire) {
            self.wakes.notification.notified().await;
            sleep(NOTIFICATION_DEBOUNCE).await;
            if self.is_teardown.load(Ordering::Acquire) {
                return;
            }
            let checked_at = Instant::now();
            if self
                .trigger_notification_check
                .swap(false, Ordering::AcqRel)
            {
                let after = self.notification_trigger_snapshot().await;
                let new_matches = Self::subtract_before_notification_matches(&before, &after);
                crate::rt::spawn(Self::publish_notification_matches(
                    uuid.clone(),
                    new_matches,
                ));
                before = after;
            }
            crate::rt::time::sleep_until(checked_at + NOTIFICATION_MIN_SPACING).await;
        }
    }

    /// Sets and announces the state, except out of
    /// `NeighbourhoodCreationInitiated`: that state records that a published
    /// perspective's shared links are not queued yet, and only
    /// `attach_link_language` leaves it.
    pub async fn update_perspective_state(&self, state: PerspectiveState) -> Result<(), AnyError> {
        let creating = PerspectiveState::NeighbourhoodCreationInitiated;
        if self.persisted.load().state == creating && state != creating {
            log::debug!(
                "Perspective {} stays {:?} until its shared links are queued; held back {:?}",
                self.uuid,
                creating,
                state
            );
            return Ok(());
        }
        self.write_perspective_state(state).await
    }

    /// `update_perspective_state` without its hold on the creation state.
    async fn write_perspective_state(&self, state: PerspectiveState) -> Result<(), AnyError> {
        if self.persisted.load().state != state {
            let handle = update_perspective_with(&self.uuid, |h| h.state = state.clone())
                .await
                .map_err(|e| anyhow!(e))?;

            let audience = Audience::Dids(super::event_recipients(&handle));
            get_global_pubsub().await.publish_event(Event::new(
                Topic::PerspectiveSyncStateChange,
                audience,
                PerspectiveStateFilter {
                    perspective_uuid: handle.uuid.clone(),
                    perspective: handle,
                    state: state.clone(),
                },
            ));
        }
        Ok(())
    }

    async fn update_perspective_state_log_error(&self, state: PerspectiveState) {
        if let Err(e) = self.update_perspective_state(state).await {
            log::error!("Error updating perspective state: {:?}", e);
        }
    }

    /// Wakes the link-language loop: a change set or replaced the handle's link language
    /// (a publish). Only `update_perspective_with` calls it, and only on such a change: the
    /// loop writes its own state through there and must not cut its backoff short.
    pub(crate) fn link_language_changed(&self) {
        self.wakes.link_language.notify_one();
    }

    pub async fn commit(&self, diff: &PerspectiveDiff) -> Result<(), AnyError> {
        let handle = self.persisted.snapshot();
        if handle.neighbourhood.is_none() {
            log::debug!("commit({}): skipping — no neighbourhood", handle.uuid);
            return Ok(());
        }

        // One commit at a time decides "send now or queue". Without this, a
        // diff committed while a slow language call is in flight is queued
        // (or sent) first, and if that call then fails, its diff is queued
        // behind the newer one: peers see the newer diff first. The
        // immediate-commit counter has its own short lock, so
        // set_immediate_commits never waits for a language call.
        let _commit_order = self.commit_order.lock().await;

        // Seeing if we already have pending diffs, to not overtake older commits but instead add this one to the queue
        let queued = self.has_queued_diffs();

        log::debug!(
            "commit({}): state={:?} link_language={} queued={} adds={} removes={}",
            handle.uuid,
            handle.state,
            self.has_link_language().await,
            queued,
            diff.additions.len(),
            diff.removals.len(),
        );

        // A diff queued by choice, not after a failure: logged at debug.
        let mut queue_reason = if queued {
            Some("older diffs are queued")
        } else if crate::db::split_off_commit_batch(diff, MAX_COMMIT_BYTES)?.is_some() {
            // Only the queue splits a diff into commits of at most
            // `MAX_COMMIT_BYTES` (a larger link alone): queue it at once.
            Some("the diff is above MAX_COMMIT_BYTES, the queue splits it")
        } else {
            None
        };

        let commit_result = if queue_reason.is_some() {
            Ok(None)
        } else {
            // No pending diffs, let's try
            // Clone link_language without holding the lock
            let link_language_clone = {
                let link_language_guard = self.link_language.read().await;
                link_language_guard.clone()
            };

            if let Some(mut link_language) = link_language_clone {
                // Spec §5.2 separates perspective-commit from perspective-sync,
                // so a commit-only flat language has no meaningful notion of
                // "current revision" — the previous `current_revision().is_some()`
                // pre-check would always fail for such a language and force
                // every commit through the pending-diffs retry queue, which is
                // (a) slow and (b) architecturally wrong: the retry queue is
                // for transient failures, not for gating healthy commits.
                //
                // Drop the pre-check. The DoS counter still throttles bursts
                // independently, and link_language.commit() itself is the
                // authoritative signal for whether the commit succeeded — if
                // the underlying language isn't ready, it throws and the
                // error path below queues the diff. Legacy languages that
                // implement perspective-sync still behave correctly because
                // they throw from commit() when not synced.
                // Take the slot and release the counter lock before the
                // language call: a slow commit must not hold up
                // set_immediate_commits.
                let immediate = {
                    let mut immediate_commits_remaining =
                        self.immediate_commits_remaining.lock().await;
                    if *immediate_commits_remaining > 0 {
                        *immediate_commits_remaining -= 1;
                        true
                    } else {
                        false
                    }
                };
                if immediate {
                    self.commit_to_language(&mut link_language, diff.clone())
                        .await
                } else {
                    queue_reason = Some("a commit burst is debounced");
                    Ok(None)
                }
            } else {
                Err(anyhow!("LinkLanguage not available"))
            }
        };

        let ok = match (queue_reason, commit_result) {
            (Some(reason), _) => {
                log::debug!("commit({}): queued, {}", handle.uuid, reason);
                false
            }
            (None, Ok(Some(rev))) => {
                if rev.trim().is_empty() {
                    log::warn!("LinkLanguage.commit returned an empty revision string; treating as success");
                    true
                } else {
                    log::debug!("💾 committed to revision: {}", rev);
                    true
                }
            }
            (None, Ok(None)) => true,
            (None, Err(e)) => {
                log::warn!(
                    "Error trying to commit diff: {:?}\nStoring in pending diffs for later",
                    e
                );
                false
            }
        };

        if !ok {
            // Store diff in DB
            crate::db_backend::db_backend().add_pending_diff(&handle.uuid, diff)?;
            // Update or start timer
            let mut timer = self.commit_debounce_timer.lock().await;
            *timer = Some(crate::rt::time::TimerInstant::now());
        }

        Ok(())
    }

    // Add method to configure immediate commits
    pub async fn set_immediate_commits(&self, count: usize) {
        *self.immediate_commits_remaining.lock().await = count;
    }

    fn spawn_commit_and_handle_error(&self, diff: &PerspectiveDiff) {
        let self_clone = self.clone();
        let diff_clone = diff.clone();

        crate::rt::spawn(async move {
            if let Err(e) = self_clone.commit(&diff_clone).await {
                log::error!("PerspectiveInstance::commit() returned error: {:?}\nStoring in pending diffs for later", e);
                let handle_clone = self_clone.persisted.snapshot();
                crate::db_backend::db_backend().add_pending_diff(&handle_clone.uuid, &diff_clone).expect("Couldn't write pending diff. DB should be initialized and usable at this point");
            }
        });
    }

    pub async fn diff_from_link_language(&self, diff: PerspectiveDiff) -> Result<(), AnyError> {
        // Deduplicate by (author, timestamp, source, predicate, target)
        // Use structured keys to avoid delimiter collision issues
        let mut seen_add: std::collections::HashSet<String> = std::collections::HashSet::new();
        let mut unique_additions: Vec<LinkExpression> = Vec::new();
        for link in diff.additions.iter() {
            let key_tuple = (
                &link.author,
                &link.timestamp,
                &link.data.source,
                link.data.predicate.as_deref().unwrap_or(""),
                &link.data.target,
            );
            let key = serde_json::to_string(&key_tuple).unwrap_or_else(|_| {
                // Fallback to a simple hash if serialization fails
                format!("{:?}", key_tuple)
            });
            if seen_add.insert(key) {
                unique_additions.push(link.clone());
            }
        }

        let mut seen_rem: std::collections::HashSet<String> = std::collections::HashSet::new();
        let mut unique_removals: Vec<LinkExpression> = Vec::new();
        // A peer's removal never ends a monotonic link (#1176); dropped here
        // rather than in `persist_link_diff`, whose local callers get an error.
        for link in drop_monotonic_removals(diff.removals).iter() {
            let key_tuple = (
                &link.author,
                &link.timestamp,
                &link.data.source,
                link.data.predicate.as_deref().unwrap_or(""),
                &link.data.target,
            );
            let key = serde_json::to_string(&key_tuple).unwrap_or_else(|_| {
                // Fallback to a simple hash if serialization fails
                format!("{:?}", key_tuple)
            });
            if seen_rem.insert(key) {
                unique_removals.push(link.clone());
            }
        }

        // The verdicts below come from the key map without I/O: fill it for the
        // signers first, before `persist_remote_diff` takes `persist_lock`.
        // Held until the store has judged them (`persist_remote_diff`).
        let signers = crate::identity::prepare_link_signers(&unique_additions).await;
        super::ingest::retain_ingestible(&mut unique_additions);

        #[cfg(test)]
        if let Some(hook) = self.ingest_gap_hook.lock().unwrap().take() {
            hook();
        }

        // Links arriving from the link language are shared by definition, but
        // the wire form usually carries `status: None`. Assign it explicitly
        // here — the store refuses status-less inserts rather than defaulting.
        let store_diff = PerspectiveDiff {
            additions: unique_additions
                .iter()
                .cloned()
                .map(|mut l| {
                    l.status = Some(LinkStatus::Shared);
                    l
                })
                .collect(),
            removals: unique_removals,
        };

        // Write to SPARQL store (primary storage for links). Only what was
        // applied is decorated and published, with what the diff's
        // tombstones did folded in. The write is synchronous (SQLite and the
        // SPARQL store, under `persist_lock`): on the blocking pool, so many
        // neighbourhoods catching up at once hold no runtime worker. The
        // signer hold goes with it and ends when the store has judged the links.
        // `persist_remote_diff` counts the links the write changed.
        self.record_inbound_diff();
        let this = self.clone();
        let (applied, effects) = tokio::task::spawn_blocking(move || {
            let persisted = this.persist_remote_diff(store_diff);
            drop(signers);
            persisted
        })
        .await??;
        let mut decorated_diff = DecoratedPerspectiveDiff {
            additions: applied
                .additions
                .into_iter()
                .map(|link| DecoratedLinkExpression::from((link, LinkStatus::Shared)))
                .collect(),
            removals: applied
                .removals
                .into_iter()
                .map(|link| DecoratedLinkExpression::from((link, LinkStatus::Shared)))
                .collect(),
        };
        effects.fold_into(&mut decorated_diff);

        // A class's SHACL arriving here has already dropped the cached
        // shapes: `persist_remote_diff` does it with the store write.

        // Queue the Prolog fact update and the notification + live-query checks
        self.update_prolog_engines(decorated_diff.clone()).await;

        // A peer's proposal, vote or flow-instance row changes what this
        // replica's flow consensus pass would derive, and only that pass can
        // update the (Local) cache and marks here — so queue one. Debounced
        // and scoped; a no-op for diffs outside the flow vocabulary.
        self.schedule_flow_consensus_pass(&decorated_diff);

        self.pubsub_publish_diff(&decorated_diff).await;

        Ok(())
    }

    /// Publishes `signal` to the recipients of this perspective. The caller judged it
    /// (`verify_signatures`): the telepresence queue after the signers' key logs were read; a
    /// signal this executor's own agent signed (`sendSignal`, `sendBroadcast`) on that agent's own
    /// key (`verify_own_signatures`).
    pub async fn telepresence_signal_from_link_language(
        &self,
        signal: PerspectiveExpression,
        recipient_did: Option<String>,
    ) {
        let handle = self.persisted.snapshot();

        log::debug!("telepresence_signal_from_link_language: perspective={}, recipient_did={:?}, signal_author={}",
            handle.uuid, recipient_did, signal.author);

        super::publish_telepresence_signal(handle, signal, recipient_did);
    }

    pub async fn add_link(
        &mut self,
        link: Link,
        status: LinkStatus,
        batch_id: Option<String>,
        context: &AgentContext,
    ) -> Result<DecoratedLinkExpression, AnyError> {
        if let Some(agent_did) = context.managed_did() {
            crate::billing::check_compute_credits(agent_did)?;
        }
        let link = prefixes::expand_link(link);
        link.validate()?;
        let link_expr: LinkExpression = create_signed_link(link.normalize(), context)?.into();
        let result = self
            .add_link_expression_inner(link_expr, status, batch_id, true)
            .await?;

        if let Some(agent_did) = context.managed_did() {
            let uuid = self.uuid.clone();
            if let Err(e) = crate::billing::bill_compute(
                agent_did,
                crate::billing::get_link_write_rate(),
                "link_write",
                Some(&format!("1 link in perspective {}", uuid)),
            ) {
                log::warn!("Call exceeded compute credits (add_link): {:?}", e);
            }
        }

        Ok(result)
    }

    pub async fn remove_link(
        &mut self,
        link_expression: LinkExpression,
        batch_id: Option<String>,
    ) -> Result<DecoratedLinkExpression, AnyError> {
        if let Some(batch_id) = batch_id {
            let mut batches = self.batch_store.write().await;
            let batch = batches
                .get_mut(&batch_id)
                .ok_or(anyhow!("Batch not found"))?;
            let diff = &mut batch.diff;

            let _handle = self.persisted.snapshot();

            // Query SPARQL store
            let decorated_link = self
                .sparql_store
                .get_link(
                    &EvalStop::none(),
                    &link_expression.data.source,
                    link_expression.data.predicate.as_deref(),
                    &link_expression.data.target,
                    &link_expression.author,
                    &link_expression.timestamp,
                )?
                .ok_or(anyhow!("Link not found"))?;

            let link_from_db = LinkExpression::from(decorated_link.clone());
            let status = decorated_link.status.clone().unwrap_or(LinkStatus::Local);
            refuse_monotonic_removal(&link_from_db, &status)?;

            diff.removals.push(link_from_db.clone());
            Ok(DecoratedLinkExpression::from((link_from_db, status)))
        } else {
            let _handle = self.persisted.snapshot();

            // Query SPARQL store
            if let Some(decorated_link) = self.sparql_store.get_link(
                &EvalStop::none(),
                &link_expression.data.source,
                link_expression.data.predicate.as_deref(),
                &link_expression.data.target,
                &link_expression.author,
                &link_expression.timestamp,
            )? {
                let link_from_db = LinkExpression::from(decorated_link.clone());
                let status = decorated_link.status.clone().unwrap_or(LinkStatus::Local);
                refuse_monotonic_removal(&link_from_db, &status)?;

                let diff = PerspectiveDiff::from_removals(vec![link_from_db.clone()]);
                let decorated_link_result =
                    DecoratedLinkExpression::from((link_from_db, status.clone()));
                let decorated_diff =
                    DecoratedPerspectiveDiff::from_removals(vec![decorated_link_result.clone()]);

                // Remove from SPARQL store (primary storage)
                self.persist_link_diff(&diff, false).await?;

                // Queue the Prolog fact update and the notification + live-query checks
                self.update_prolog_engines(decorated_diff.clone()).await;

                self.pubsub_publish_diff(&decorated_diff).await;

                if status == LinkStatus::Shared {
                    self.spawn_commit_and_handle_error(&diff);
                }

                Ok(decorated_link_result)
            } else {
                Err(anyhow!("Link not found"))
            }
        }
    }

    async fn pubsub_publish_diff(&self, decorated_diff: &DecoratedPerspectiveDiff) {
        // Every write reaches here, local or synced, so this is where a local
        // change to a flow definition queues the re-derivation that a synced
        // one gets from `diff_from_link_language`. A no-op for anything else.
        self.schedule_flow_pass_on_definition_change(decorated_diff);
        // A `FlowInstance` minted by an agent this executor acts for gets its
        // bookkeeping row now, before any pass can treat it as a catch-up
        // (#1424). Awaited, not spawned: a client's `start` is followed at
        // once by a propose whose pass must see the row.
        self.seed_minted_flow_instances(decorated_diff).await;

        // Take one snapshot of the recipients before publishing.
        let owners = super::event_recipients(&self.persisted.snapshot());

        // One event per link, to all of the owners.
        let changes = [
            (Topic::LinkAdded, &decorated_diff.additions),
            (Topic::LinkRemoved, &decorated_diff.removals),
        ];
        for (topic, links) in changes {
            for link in links {
                let payload = PerspectiveLinkEvent {
                    perspective_uuid: self.uuid.clone(),
                    link: link.clone(),
                };
                super::publish_to_owners(topic, owners.clone(), payload);
            }
        }
    }

    /// Publish one `link-updated` event, to all of the perspective's
    /// `event_recipients`, for each `(old, new)` pair, and queue the
    /// flow-definition sweep that `pubsub_publish_diff` queues for other
    /// writes (once for the whole set).
    async fn publish_link_updates(
        &self,
        updates: &[(DecoratedLinkExpression, DecoratedLinkExpression)],
    ) {
        if updates.is_empty() {
            return;
        }
        let (olds, news): (Vec<_>, Vec<_>) = updates.iter().cloned().unzip();
        self.schedule_flow_pass_on_definition_change(&DecoratedPerspectiveDiff::from(news, olds));

        // Take one snapshot of the recipients before publishing.
        let owners = super::event_recipients(&self.persisted.snapshot());

        // One event per update, to all of the owners.
        for (old_link, new_link) in updates {
            super::publish_to_owners(
                Topic::LinkUpdated,
                owners.clone(),
                PerspectiveLinkUpdatedEvent {
                    perspective_uuid: self.uuid.clone(),
                    old_link: old_link.clone(),
                    new_link: new_link.clone(),
                },
            );
        }
    }

    /// Write a link expression whose proof arrived with it — `perspective.addLinkExpression`,
    /// the SDK's snapshot import. The proof is the caller's, not one this executor created
    /// now, so the store judges the link as a peer's is (`own == false`), whichever key
    /// signed it. [`Self::add_link`] and the other signing paths go through
    /// [`Self::add_link_expression_inner`] with `own == true`.
    pub async fn add_link_expression(
        &mut self,
        link_expression: LinkExpression,
        status: LinkStatus,
        batch_id: Option<String>,
    ) -> Result<DecoratedLinkExpression, AnyError> {
        self.add_link_expression_inner(link_expression, status, batch_id, false)
            .await
    }

    /// [`Self::add_link_expression`]; `own`: the link's proof was created during the call
    /// that writes it, so the store writes it as this executor's own
    /// ([`crate::identity::check_signed_own`]).
    async fn add_link_expression_inner(
        &mut self,
        link_expression: LinkExpression,
        status: LinkStatus,
        batch_id: Option<String>,
        own: bool,
    ) -> Result<DecoratedLinkExpression, AnyError> {
        // Test seam (#981) — see `fail_add_link_after`'s doc comment. The
        // field (and this check) only exist in test builds, so this is
        // entirely compiled out in production.
        #[cfg(test)]
        match self.fail_add_link_after.load(Ordering::SeqCst) {
            0 => {
                self.fail_add_link_after.store(-1, Ordering::SeqCst);
                return Err(anyhow!(
                    "injected fault (test seam): add_link_expression failed"
                ));
            }
            n if n > 0 => {
                self.fail_add_link_after.store(n - 1, Ordering::SeqCst);
            }
            _ => {}
        }

        link_expression.data.validate()?;
        // A flow definition's rule this replica could not read back is
        // refused here, not stored and refused at every edge (#1144).
        check_consensus_rule_links([&link_expression.data])?;
        if let Some(batch_id) = batch_id {
            let mut batches = self.batch_store.write().await;
            let batch = batches
                .get_mut(&batch_id)
                .ok_or(anyhow!("Batch not found"))?;
            let diff = &mut batch.diff;

            let mut link_expr = link_expression.clone();
            link_expr.status = Some(status.clone());
            diff.additions.push(link_expr.clone());

            return Ok(DecoratedLinkExpression::from((
                link_expr.clone(),
                status.clone(),
            )));
        }

        // Store link in SPARQL store
        let mut stored = link_expression.clone();
        stored.status = Some(status.clone());
        let diff = PerspectiveDiff::from_additions(vec![stored]);
        let decorated_link_expression =
            DecoratedLinkExpression::from((link_expression.clone(), status.clone()));
        let mut decorated_perspective_diff =
            DecoratedPerspectiveDiff::from_additions(vec![decorated_link_expression.clone()]);

        // Write to SPARQL store (primary storage for links)
        self.persist_link_diff(&diff, own)
            .await?
            .fold_into(&mut decorated_perspective_diff);

        // The reply and the link-added event carry the judgement the store
        // wrote; `persist_link_diff` discovered the signer, so a verdict
        // computed before it can be stale.
        decorated_perspective_diff.additions =
            self.stored_judgements(decorated_perspective_diff.additions);
        let decorated_link_expression = decorated_perspective_diff
            .additions
            .first()
            .cloned()
            .unwrap_or(decorated_link_expression);

        // Queue the Prolog fact update and the notification + live-query checks
        self.update_prolog_engines(decorated_perspective_diff.clone())
            .await;

        if status == LinkStatus::Shared {
            self.spawn_commit_and_handle_error(&diff);
        }

        self.pubsub_publish_diff(&decorated_perspective_diff).await;
        Ok(decorated_link_expression)
    }

    pub async fn add_links(
        &mut self,
        links: Vec<Link>,
        status: LinkStatus,
        batch_id: Option<String>,
        context: &AgentContext,
    ) -> Result<Vec<DecoratedLinkExpression>, AnyError> {
        if let Some(agent_did) = context.managed_did() {
            crate::billing::check_compute_credits(agent_did)?;
        }
        let links: Vec<Link> = links.into_iter().map(prefixes::expand_link).collect();
        for link in &links {
            link.validate()?;
        }
        check_consensus_rule_links(&links)?;
        let anchor = crate::identity::anchor_for(&did_for_context(context)?);
        let link_expressions: Result<Vec<_>, _> = links
            .into_iter()
            .map(|l| {
                create_signed_expression_anchored(l.normalize(), context, anchor)
                    .map(LinkExpression::from)
            })
            .collect();
        let link_expressions = link_expressions?;

        if let Some(batch_id) = batch_id {
            let mut batches = self.batch_store.write().await;
            let batch = batches
                .get_mut(&batch_id)
                .ok_or(anyhow!("Batch not found"))?;
            let diff = &mut batch.diff;

            let mut decorated_expressions = Vec::new();
            for mut link_expr in link_expressions {
                link_expr.status = Some(status.clone());
                diff.additions.push(link_expr.clone());
                decorated_expressions
                    .push(DecoratedLinkExpression::from((link_expr, status.clone())));
            }

            Ok(decorated_expressions)
        } else {
            let decorated_link_expressions = link_expressions
                .clone()
                .into_iter()
                .map(|l| DecoratedLinkExpression::from((l, status.clone())))
                .collect::<Vec<DecoratedLinkExpression>>();

            let perspective_diff = PerspectiveDiff::from_additions(
                link_expressions
                    .into_iter()
                    .map(|mut l| {
                        l.status = Some(status.clone());
                        l
                    })
                    .collect(),
            );
            let mut decorated_perspective_diff =
                DecoratedPerspectiveDiff::from_additions(decorated_link_expressions.clone());

            // Write to SPARQL store (primary storage for links)
            self.persist_link_diff(&perspective_diff, true)
                .await?
                .fold_into(&mut decorated_perspective_diff);

            // The reply and the link-added event carry the judgement the store wrote.
            decorated_perspective_diff.additions =
                self.stored_judgements(decorated_perspective_diff.additions);
            let decorated_link_expressions = self.stored_judgements(decorated_link_expressions);

            self.record_write(decorated_perspective_diff.clone(), None);
            self.pubsub_publish_diff(&decorated_perspective_diff).await;

            if status == LinkStatus::Shared {
                self.spawn_commit_and_handle_error(&perspective_diff);
            }

            // Bill for link writes
            if let Some(agent_did) = context.managed_did() {
                let uuid = self.uuid.clone();
                let link_count = decorated_link_expressions.len();
                if let Err(e) = crate::billing::bill_compute(
                    agent_did,
                    link_count as f64 * crate::billing::get_link_write_rate(),
                    "link_write",
                    Some(&format!("{} links in perspective {}", link_count, uuid)),
                ) {
                    log::warn!(
                        "Call exceeded compute credits (add_links, count={}): {:?}",
                        link_count,
                        e
                    );
                }
            }

            Ok(decorated_link_expressions)
        }
    }

    pub async fn link_mutations(
        &mut self,
        mutations: LinkMutations,
        status: LinkStatus,
        context: &AgentContext,
    ) -> Result<DecoratedPerspectiveDiff, AnyError> {
        if !mutations.additions.is_empty() {
            if let Some(agent_did) = context.managed_did() {
                crate::billing::check_compute_credits(agent_did)?;
            }
        }
        let addition_links: Vec<Link> = mutations
            .additions
            .into_iter()
            .map(|input| prefixes::expand_link(Link::from(input)))
            .collect();
        for link in &addition_links {
            link.validate()?;
        }
        check_consensus_rule_links(&addition_links)?;
        let anchor = crate::identity::anchor_for(&did_for_context(context)?);
        let additions = addition_links
            .into_iter()
            .map(|l| create_signed_expression_anchored(l.normalize(), context, anchor))
            .map(|r| r.map(LinkExpression::from))
            .collect::<Result<Vec<LinkExpression>, AnyError>>()?;
        // `status` applies to the additions. A removal keeps the status of the
        // link as stored, so removing a Local link never reaches the link
        // language, and it commits the stored expression, as `remove_link`
        // does. A removal that matches no stored link is dropped, as
        // `remove_links` drops it: nothing is removed, so nothing is
        // persisted, published, committed or returned. The lookup is exact on
        // author and timestamp, so a Local link sent back with its timestamp
        // spelled differently must not go out under the call's status.
        let removals: Vec<LinkExpression> = mutations
            .removals
            .into_iter()
            .map(|removal| {
                let link = LinkExpression::try_from(removal)?;
                let stored = self.sparql_store.get_link(
                    &EvalStop::none(),
                    &link.data.source,
                    link.data.predicate.as_deref(),
                    &link.data.target,
                    &link.author,
                    &link.timestamp,
                )?;
                if stored.is_none() {
                    // Not held, so dropped below; under a monotonic predicate
                    // the call's status decides, and Shared is refused (#1176).
                    refuse_monotonic_removal(&link, &status)?;
                }
                Ok(stored.map(|stored| {
                    let link_status = stored.status.clone().unwrap_or(LinkStatus::Local);
                    let mut stored = LinkExpression::from(stored);
                    stored.status = Some(link_status);
                    stored
                }))
            })
            .collect::<Result<Vec<Option<LinkExpression>>, AnyError>>()?
            .into_iter()
            .flatten()
            .collect();
        // A held link's stored status decides (#1176): a Shared monotonic
        // link ends only as its `monotonic` table entry allows, never by a
        // removal.
        for link in &removals {
            refuse_monotonic_removal(link, link.status.as_ref().unwrap_or(&LinkStatus::Local))?;
        }
        let additions: Vec<LinkExpression> = additions
            .into_iter()
            .map(|mut l| {
                l.status = Some(status.clone());
                l
            })
            .collect();

        let store_diff = PerspectiveDiff::from(additions.clone(), removals.clone());
        let decorated = |l: LinkExpression| {
            let link_status = l.status.clone().unwrap_or(LinkStatus::Local);
            DecoratedLinkExpression::from((l, link_status))
        };
        let mut decorated_diff = DecoratedPerspectiveDiff {
            additions: additions.into_iter().map(decorated).collect(),
            removals: removals.into_iter().map(decorated).collect(),
        };

        // Write to SPARQL store (primary storage for links)
        self.persist_link_diff(&store_diff, true)
            .await?
            .fold_into(&mut decorated_diff);

        // The reply and the link-added event carry the judgement the store wrote.
        decorated_diff.additions = self.stored_judgements(decorated_diff.additions);

        self.record_write(decorated_diff.clone(), None);
        self.pubsub_publish_diff(&decorated_diff).await;

        let shared = |links: &[LinkExpression]| -> Vec<LinkExpression> {
            links
                .iter()
                .filter(|l| l.status == Some(LinkStatus::Shared))
                .cloned()
                .collect()
        };
        let shared_diff =
            PerspectiveDiff::from(shared(&store_diff.additions), shared(&store_diff.removals));
        if !shared_diff.additions.is_empty() || !shared_diff.removals.is_empty() {
            self.spawn_commit_and_handle_error(&committable(&shared_diff));
            // Reset fallback sync interval when new shared links are added
            self.reset_fallback_sync_interval().await;
        }

        // Bill for additions only (removals are free)
        let additions_count = decorated_diff.additions.len();
        if additions_count > 0 {
            if let Some(agent_did) = context.managed_did() {
                let uuid = self.uuid.clone();
                if let Err(e) = crate::billing::bill_compute(
                    agent_did,
                    additions_count as f64 * crate::billing::get_link_write_rate(),
                    "link_write",
                    Some(&format!(
                        "{} additions in perspective {}",
                        additions_count, uuid
                    )),
                ) {
                    log::warn!(
                        "Call exceeded compute credits (link_mutations, additions={}): {:?}",
                        additions_count,
                        e
                    );
                }
            }
        }

        Ok(decorated_diff)
    }

    pub async fn update_link(
        &mut self,
        old_link: LinkExpression,
        new_link: Link,
        batch_id: Option<String>,
        context: &AgentContext,
    ) -> Result<DecoratedLinkExpression, AnyError> {
        if let Some(agent_did) = context.managed_did() {
            crate::billing::check_compute_credits(agent_did)?;
        }
        let handle = self.persisted.snapshot();

        // Query SPARQL store
        let decorated_link_option = self.sparql_store.get_link(
            &EvalStop::none(),
            &old_link.data.source,
            old_link.data.predicate.as_deref(),
            &old_link.data.target,
            &old_link.author,
            &old_link.timestamp,
        )?;

        let (link, link_status) = match decorated_link_option {
            Some(decorated) => {
                let status = decorated.status.clone().unwrap_or(LinkStatus::Local);
                (LinkExpression::from(decorated), status)
            }
            None => {
                return Err(AnyError::msg(format!(
                    "NH [{}] ({}) Link not found in perspective \"{}\": {:?}",
                    handle
                        .shared_url
                        .clone()
                        .unwrap_or("not-shared".to_string()),
                    handle.name.clone().unwrap_or("<no name>".to_string()),
                    handle.uuid,
                    old_link
                )))
            }
        };
        // The old link is a removal.
        refuse_monotonic_removal(&link, &link_status)?;

        let new_link = prefixes::expand_link(new_link);
        check_consensus_rule_links([&new_link])?;
        let new_link_expression =
            LinkExpression::from(create_signed_link(new_link.normalize(), context)?);

        // Both links keep the stored status. The old one is the stored link:
        // the caller's `old_link` may carry no status, which reads as Shared.
        let mut stored_new = new_link_expression.clone();
        stored_new.status = Some(link_status.clone());
        let mut stored_old = link.clone();
        stored_old.status = Some(link_status.clone());

        if let Some(batch_id) = batch_id {
            let mut batches = self.batch_store.write().await;
            let batch = batches
                .get_mut(&batch_id)
                .ok_or(anyhow!("Batch not found"))?;

            batch.diff.removals.push(stored_old.clone());
            batch.diff.additions.push(stored_new.clone());
            batch.updates.push((stored_old, stored_new.clone()));

            Ok(DecoratedLinkExpression::from((stored_new, link_status)))
        } else {
            let diff = PerspectiveDiff::from(vec![stored_new], vec![stored_old]);
            let decorated_new_link_expression =
                DecoratedLinkExpression::from((new_link_expression.clone(), link_status.clone()));
            let decorated_old_link =
                DecoratedLinkExpression::from((old_link.clone(), link_status.clone()));
            let mut decorated_diff = DecoratedPerspectiveDiff::from(
                vec![decorated_new_link_expression.clone()],
                vec![decorated_old_link.clone()],
            );

            // Write to SPARQL store (primary storage for links)
            self.persist_link_diff(&diff, true)
                .await?
                .fold_into(&mut decorated_diff);

            // The reply and the link-updated event carry the judgement the
            // store wrote; `persist_link_diff` discovered the signer, so a
            // verdict computed before it can be stale.
            decorated_diff.additions = self.stored_judgements(decorated_diff.additions);
            let decorated_new_link_expression = decorated_diff
                .additions
                .first()
                .cloned()
                .unwrap_or(decorated_new_link_expression);

            // Queue the Prolog fact update and the notification + live-query checks
            self.update_prolog_engines(decorated_diff).await;

            self.publish_link_updates(&[(
                decorated_old_link,
                decorated_new_link_expression.clone(),
            )])
            .await;

            if link_status == LinkStatus::Shared {
                self.spawn_commit_and_handle_error(&diff);
            }

            // Bill for the replacement link (1 addition; removal is free)
            if let Some(agent_did) = context.managed_did() {
                if let Err(e) = crate::billing::bill_compute(
                    agent_did,
                    crate::billing::get_link_write_rate(),
                    "link_write",
                    Some(&format!("1 link update in perspective {}", handle.uuid)),
                ) {
                    log::warn!("Call exceeded compute credits (update_link): {:?}", e);
                }
            }

            Ok(decorated_new_link_expression)
        }
    }

    pub async fn remove_links(
        &mut self,
        link_expressions: Vec<LinkExpression>,
        batch_id: Option<String>,
    ) -> Result<Vec<DecoratedLinkExpression>, AnyError> {
        let _handle = self.persisted.snapshot();

        // Filter to only existing links and collect their statuses
        let mut existing_links = Vec::new();
        for link in link_expressions {
            // Query SPARQL store
            if let Some(decorated_link) = self.sparql_store.get_link(
                &EvalStop::none(),
                &link.data.source,
                link.data.predicate.as_deref(),
                &link.data.target,
                &link.author,
                &link.timestamp,
            )? {
                let link_from_db = LinkExpression::from(decorated_link.clone());
                let status = decorated_link.status.clone().unwrap_or(LinkStatus::Local);
                existing_links.push((link_from_db, status));
            }
        }

        // Skip if no links found
        if existing_links.is_empty() {
            return Ok(Vec::new());
        }
        // All or nothing: one refused link fails the whole call.
        for (link, status) in &existing_links {
            refuse_monotonic_removal(link, status)?;
        }

        if let Some(batch_id) = batch_id {
            let mut batches = self.batch_store.write().await;
            let batch = batches
                .get_mut(&batch_id)
                .ok_or(anyhow!("Batch not found"))?;
            let diff = &mut batch.diff;

            let decorated_links: Vec<_> = existing_links
                .iter()
                .map(|(link, status)| {
                    diff.removals.push(link.clone());
                    DecoratedLinkExpression::from((link.clone(), status.clone()))
                })
                .collect();

            Ok(decorated_links)
        } else {
            // Split into links and statuses
            let (links, statuses): (Vec<_>, Vec<_>) = existing_links.into_iter().unzip();
            let persist_diff = PerspectiveDiff::from_removals(links.clone());

            // Create decorated versions
            let decorated_links: Vec<DecoratedLinkExpression> = links
                .into_iter()
                .zip(statuses.iter())
                .map(|(link, status)| DecoratedLinkExpression::from((link, status.clone())))
                .collect();

            let decorated_diff = DecoratedPerspectiveDiff::from_removals(decorated_links.clone());

            // Remove from SPARQL store (primary storage)
            self.persist_link_diff(&persist_diff, false).await?;

            // Queue the Prolog fact update and the notification + live-query checks
            self.update_prolog_engines(decorated_diff.clone()).await;
            self.pubsub_publish_diff(&decorated_diff).await;

            // Only commit shared links by filtering decorated_links
            let shared_links: Vec<LinkExpression> = decorated_links
                .iter()
                .filter(|link| link.status == Some(LinkStatus::Shared))
                .map(|link| link.clone().into())
                .collect();

            if !shared_links.is_empty() {
                let shared_diff = PerspectiveDiff {
                    additions: vec![],
                    removals: shared_links,
                };
                self.spawn_commit_and_handle_error(&shared_diff);
            }

            Ok(decorated_links)
        }
    }

    /// Helper function to efficiently fetch only SDNA-related links from the database
    /// This makes two targeted queries instead of fetching all links:
    /// 1. Links with source == "ad4m://self" (SDNA declarations)
    /// 2. Links with predicate == "ad4m://sdna" (SDNA code)
    async fn get_sdna_links_local(&self) -> Result<Vec<(LinkExpression, LinkStatus)>, AnyError> {
        // Query 1: Get all links from ad4m://self (SDNA declarations)
        let self_links = self.get_links_local(&LinkQuery {
            source: Some("ad4m://self".to_string()),
            ..Default::default()
        })?;

        // Query 2: Get all links with predicate ad4m://sdna (SDNA code)
        let sdna_code_links = self.get_links_local(&LinkQuery {
            predicate: Some("ad4m://sdna".to_string()),
            ..Default::default()
        })?;

        // Combine both result sets (using a HashSet to avoid duplicates)
        let mut seen = std::collections::HashSet::new();
        let mut all_sdna_links = Vec::new();

        for link in self_links.into_iter().chain(sdna_code_links) {
            let key = (
                link.0.data.source.clone(),
                link.0.data.predicate.clone(),
                link.0.data.target.clone(),
                link.0.author.clone(),
                link.0.timestamp.clone(),
                link.1.clone(), // Include LinkStatus
            );
            if seen.insert(key) {
                all_sdna_links.push(link);
            }
        }

        Ok(all_sdna_links)
    }

    /// Query the SPARQL store for matching links, returning the decorated form
    /// already cached in the store. Does NOT re-verify signatures — the
    /// `proof.valid` flag was set on insert and persisted into RocksDB.
    ///
    /// Use this from query paths that just need to surface the link data.
    /// Internal call sites that need the bare `LinkExpression` (e.g. to feed
    /// Prolog) should use [`Self::get_links_local`] which unwraps for them.
    fn get_links_local_decorated(
        &self,
        stop: &EvalStop,
        query: &LinkQuery,
    ) -> Result<Vec<DecoratedLinkExpression>, AnyError> {
        let from_date = query.from_date.as_ref().map(|d| {
            let dt: chrono::DateTime<chrono::Utc> = d.clone().into();
            dt.to_rfc3339()
        });
        let until_date = query.until_date.as_ref().map(|d| {
            let dt: chrono::DateTime<chrono::Utc> = d.clone().into();
            dt.to_rfc3339()
        });

        self.sparql_store.query_links(
            stop,
            query.source.as_deref(),
            query.predicate.as_deref(),
            query.target.as_deref(),
            from_date.as_deref(),
            until_date.as_deref(),
            None, // limit is applied after sorting in get_links()
        )
    }

    fn get_links_local(
        &self,
        query: &LinkQuery,
    ) -> Result<Vec<(LinkExpression, LinkStatus)>, AnyError> {
        self.get_links_local_stopped(&EvalStop::none(), query)
    }

    fn get_links_local_stopped(
        &self,
        stop: &EvalStop,
        query: &LinkQuery,
    ) -> Result<Vec<(LinkExpression, LinkStatus)>, AnyError> {
        // Unwrap the decorated form into the (LinkExpression, LinkStatus)
        // tuple format the legacy in-process callers (SDNA, Prolog facts)
        // expect. No re-verification — we trust the stored `valid` flag.
        let decorated_links = self.get_links_local_decorated(stop, query)?;
        Ok(decorated_links
            .into_iter()
            .map(|decorated| {
                let status = decorated.status.clone().unwrap_or(LinkStatus::Shared);
                let link_expr = LinkExpression {
                    author: decorated.author,
                    timestamp: decorated.timestamp,
                    data: decorated.data,
                    proof: decorated.proof.plain(),
                    status: Some(status.clone()),
                };
                (link_expr, status)
            })
            .collect())
    }

    /// Every stored link that matches `q`, whatever its verdict, each with its verdict.
    /// Readers inside the executor use it and test `proof.valid` where a link must count.
    pub async fn get_links(&self, q: &LinkQuery) -> Result<Vec<DecoratedLinkExpression>, AnyError> {
        self.get_links_stopped(&EvalStop::none(), q).await
    }

    /// [`Self::get_links`] under `stop`: the store reads end when the call's
    /// gate fires (deadline, cancel, or the call's future dropped).
    pub async fn get_links_stopped(
        &self,
        stop: &EvalStop,
        q: &LinkQuery,
    ) -> Result<Vec<DecoratedLinkExpression>, AnyError> {
        self.links(stop, q, false).await
    }

    /// The display read behind `perspective.queryLinks` and `perspective.snapshot`: as
    /// [`Self::get_links`], without the links whose verdict is `invalid` (`cantCheck` and
    /// `flagged` links are returned, with their verdict). With `q.include_unverified ==
    /// Some(true)` it returns the invalid links too, as [`Self::get_links`] does.
    pub async fn get_links_shown(
        &self,
        q: &LinkQuery,
    ) -> Result<Vec<DecoratedLinkExpression>, AnyError> {
        self.get_links_shown_stopped(&EvalStop::none(), q).await
    }

    /// [`Self::get_links_shown`] under `stop`, as [`Self::get_links_stopped`] is to
    /// [`Self::get_links`].
    pub async fn get_links_shown_stopped(
        &self,
        stop: &EvalStop,
        q: &LinkQuery,
    ) -> Result<Vec<DecoratedLinkExpression>, AnyError> {
        let shown_only = q.include_unverified != Some(true);
        self.links(stop, q, shown_only).await
    }

    async fn links(
        &self,
        stop: &EvalStop,
        q: &LinkQuery,
        shown_only: bool,
    ) -> Result<Vec<DecoratedLinkExpression>, AnyError> {
        let mut reverse = false;
        let mut query = q.clone();
        // A query names links by the same short forms as a write.
        for term in [&mut query.source, &mut query.predicate, &mut query.target]
            .into_iter()
            .flatten()
        {
            *term = prefixes::expand(term).into_owned();
        }

        if let Some(until_date) = query.until_date.as_ref() {
            if let Some(from_date) = query.from_date.as_ref() {
                let chrono_from_date: chrono::DateTime<chrono::Utc> = from_date.clone().into();
                let chrono_until_date: chrono::DateTime<chrono::Utc> = until_date.clone().into();
                if chrono_from_date > chrono_until_date {
                    reverse = true;
                    query.from_date.clone_from(&q.until_date);
                    query.until_date.clone_from(&q.from_date);
                }
            }
        }

        // When the caller supplies a `limit`, push it down into the store via
        // a bounded top-N heap. This keeps memory at O(limit) regardless of
        // how many links match — the previous materialise-sort-truncate path
        // allocated the full Vec even for a 10-item page, which on large
        // perspectives was a substantial regression in the same hot path this
        // PR is trying to shrink.
        //
        // Otherwise (no limit) fall back to the in-memory sort path. We still
        // pull the decorated form directly from the store so we don't pay the
        // triple-materialisation tax described below.
        if let Some(limit) = query.limit {
            let from_date = query.from_date.as_ref().map(|d| {
                let dt: chrono::DateTime<chrono::Utc> = d.clone().into();
                dt.to_rfc3339()
            });
            let until_date = query.until_date.as_ref().map(|d| {
                let dt: chrono::DateTime<chrono::Utc> = d.clone().into();
                dt.to_rfc3339()
            });
            use super::sparql_store::SparqlStore;
            let page = if shown_only {
                SparqlStore::query_shown_links_top_n_by_timestamp
            } else {
                SparqlStore::query_links_top_n_by_timestamp
            };
            return page(
                &self.sparql_store,
                stop,
                query.source.as_deref(),
                query.predicate.as_deref(),
                query.target.as_deref(),
                from_date.as_deref(),
                until_date.as_deref(),
                limit as usize,
                reverse,
            );
        }

        // No limit: pull the already-decorated form from the SPARQL store and
        // sort in-place. Previously this path materialised Vec<...> three
        // times: once as DecoratedLinkExpression in get_links_local_decorated,
        // again as Vec<(LinkExpression, LinkStatus)> in get_links_local
        // (unwrap), and a third time after sort by re-wrapping each pair via
        // `DecoratedLinkExpression::from((link, status))` — which re-runs
        // Ed25519 signature verification per link. For a 10K-link result
        // that's ~30K extra small allocations + 10K crypto ops every call.
        // The wind-tunnel S9 query path was the dominant remaining source of
        // RSS growth; this collapses it to a single Vec.
        let mut links = self.get_links_local_decorated(stop, &query)?;
        if shown_only {
            links.retain(super::sparql_store::shown);
        }

        links.sort_by(|a, b| {
            let a_time = DateTime::parse_from_rfc3339(&a.timestamp).unwrap_or_default();
            let b_time = DateTime::parse_from_rfc3339(&b.timestamp).unwrap_or_default();
            if reverse {
                b_time.cmp(&a_time)
            } else {
                a_time.cmp(&b_time)
            }
        });

        Ok(links)
    }

    async fn ensure_prolog_engine_pool(&self) -> Result<(), AnyError> {
        // Prolog engine pools are only used in Pooled mode
        if PROLOG_MODE != PrologMode::Pooled {
            return Ok(());
        }

        // Get service reference and perspective data BEFORE acquiring write lock
        let service = get_prolog_service().await;
        let (uuid, owner_did, neighbourhood_author) = {
            let persisted = self.persisted.snapshot();
            let uuid = persisted.uuid.clone();
            let owner_did = persisted.get_primary_owner();
            let neighbourhood_author = persisted.neighbourhood.as_ref().map(|n| n.author.clone());
            (uuid, owner_did, neighbourhood_author)
        };

        // Check if initialization is needed WITHOUT holding any locks
        if !service.has_perspective_pool(uuid.clone()).await
            || !service
                .has_perspective_pool(notification_pool_name(&uuid))
                .await
        {
            // Get all links BEFORE acquiring write lock to avoid deadlock
            let all_links = self.get_links(&LinkQuery::default()).await?;

            // NOW take write lock after all async operations that might need locks are done
            let _guard = self.prolog_update_mutex.write().await;

            // Check if pool exists under the write lock
            if !service.has_perspective_pool(uuid.clone()).await {
                let pool_size = if all_links.len() > FILTERING_THRESHOLD {
                    Some(DEFAULT_POOL_SIZE_WITH_FILTERING)
                } else {
                    Some(DEFAULT_POOL_SIZE)
                };
                // Create and initialize new pool
                service
                    .ensure_perspective_pool(uuid.clone(), pool_size)
                    .await?;
                service
                    .update_perspective_links(
                        uuid.clone(),
                        "facts".to_string(),
                        all_links.clone(),
                        neighbourhood_author.clone(),
                        owner_did.clone(),
                    )
                    .await?;
            }

            let notification_pool = format!("notification_{}", uuid);

            if !service
                .has_perspective_pool(notification_pool.clone())
                .await
            {
                // Create and initialize new pool
                service
                    .ensure_perspective_pool(notification_pool.clone(), Some(1))
                    .await?;
                service
                    .update_perspective_links(
                        notification_pool,
                        "facts".to_string(),
                        all_links,
                        neighbourhood_author,
                        owner_did,
                    )
                    .await?;
            }
        }

        Ok(())
    }

    /// Get the appropriate prolog pool ID for the given context
    fn get_pool_id_for_context(&self, perspective_uuid: &str, context: &AgentContext) -> String {
        match context.managed_did() {
            Some(agent_did) => {
                // Managed agent's pool: "uuid_agent_did"
                format!("{}_{}", perspective_uuid, agent_did)
            }
            None => {
                // Main agent pool: just the uuid
                perspective_uuid.to_string()
            }
        }
    }

    /// Common helper for executing prolog queries with configurable pool, lock, and executor
    async fn prolog_query_helper<F, Fut>(
        &self,
        query: String,
        use_lock: bool,
        pool_provider: impl FnOnce(&String) -> String,
        executor: F,
    ) -> Result<QueryResolution, AnyError>
    where
        F: FnOnce(Arc<PrologService>, String, String) -> Fut,
        Fut: Future<Output = Result<Result<QueryResolution, String>, AnyError>> + Send,
    {
        let total_start = crate::rt::time::Instant::now();
        log::trace!(
            "🧠🧠 Prolog query starting: {} (chars: {})",
            query.chars().take(100).collect::<String>(),
            query.len()
        );

        let ensure_start = crate::rt::time::Instant::now();
        self.ensure_prolog_engine_pool().await?;
        log::trace!("🧠🔧 Engine pool ensured in {:?}", ensure_start.elapsed());

        let uuid = self.uuid.clone();

        let service_start = crate::rt::time::Instant::now();
        let service = get_prolog_service().await;
        log::trace!("🧠📞 Service retrieved in {:?}", service_start.elapsed());

        let pool_name = pool_provider(&uuid);

        let query = if !query.ends_with('.') {
            query + "."
        } else {
            query
        };

        // Only acquire the prolog read lock in Pooled mode where write locks
        // are taken during fact updates. In other modes, no writes happen so
        // the lock would only add contention without providing synchronization.
        let lock_start = crate::rt::time::Instant::now();
        let _read_lock = if use_lock && PROLOG_MODE == PrologMode::Pooled {
            log::trace!("🧠🔒 Waiting for prolog_update_mutex read lock...");
            let guard = self.prolog_update_mutex.read().await;
            log::trace!(
                "🧠✅ Acquired prolog_update_mutex read lock in {:?}",
                lock_start.elapsed()
            );
            Some(guard)
        } else {
            None
        };

        // Execute query with periodic logging and timeout handling
        log::trace!("🧠⏳ Starting query execution...");
        let execute_start = crate::rt::time::Instant::now();

        // Spawn a task that logs every 10 seconds while the query is running
        let query_for_logging = query.clone();
        let execute_start_for_logging = execute_start;
        let logging_handle = crate::rt::spawn(async move {
            let mut interval = crate::rt::time::interval(std::time::Duration::from_secs(10));
            interval.tick().await;
            loop {
                interval.tick().await;
                let elapsed = execute_start_for_logging.elapsed();
                log::warn!(
                    "🧠⏰ Prolog query still running after {:?}. Query:\n{}",
                    elapsed,
                    query_for_logging
                );
            }
        });

        // Execute query with a 60-second timeout
        let timeout_duration = std::time::Duration::from_secs(60);
        let service = Arc::new(service);
        let query_clone = query.clone();
        let result_future = executor(service, pool_name, query_clone);
        let result_with_timeout = crate::rt::time::timeout(timeout_duration, result_future).await;

        // Cancel the logging task since query completed or timed out
        logging_handle.abort();

        let result: Result<Result<QueryResolution, String>, AnyError> = match result_with_timeout {
            Ok(r) => {
                log::trace!(
                    "🧠✅ Query execution succeeded in {:?}",
                    execute_start.elapsed()
                );
                r
            }
            Err(_) => {
                log::error!(
                    "🧠⏱️💥 Prolog query timed out after {:?} (60s limit)\nQuery was: {}",
                    execute_start.elapsed(),
                    query
                );
                return Err(anyhow!(
                    "Prolog query execution timed out after 60 seconds. Query: {}",
                    query
                ));
            }
        };

        let match_result = match result {
            Err(e) => {
                log::error!(
                    "🧠💥 Prolog query failed after {:?}: {:?}\nQuery was: {}",
                    execute_start.elapsed(),
                    e,
                    query
                );
                Err(anyhow!(e))
            }
            Ok(resolution) => resolution.map_err(|e| {
                log::error!(
                    "🧠💥 Prolog query resolution error after {:?}: {}\nQuery was: {}",
                    execute_start.elapsed(),
                    e,
                    query
                );
                anyhow!(e)
            }),
        };

        // Log result count and total time
        if let Ok(ref resolution) = match_result {
            let result_count = match resolution {
                QueryResolution::Matches(matches) => matches.len(),
                QueryResolution::True => 1,
                QueryResolution::False => 0,
            };
            log::trace!(
                "🧠🧠🧠 Prolog query:\n{}\n==>> Result count: {}",
                query,
                result_count
            );
        }
        log::trace!("🧠⏱️ TOTAL query time: {:?}", total_start.elapsed());

        match_result
    }

    // Executes a Prolog query against the perspective's main pool
    // locks the prolog_update_mutex
    // uses run_query_smart
    // pub async fn prolog_query(&self, query: String) -> Result<QueryResolution, AnyError> {
    //     self.prolog_query_helper(
    //         query,
    //         true,
    //         |uuid| uuid.clone(),
    //         |service, pool, q| async move { service.run_query_smart(pool, q).await },
    //     )
    //     .await
    // }

    /// Helper to mark the Prolog engine as dirty (needs update before next query)
    /// Only applies to Simple mode
    /// Note: SdnaOnly mode doesn't use dirty flag - it compares SDNA links directly to avoid rebuilding on non-SDNA changes
    async fn mark_prolog_engine_dirty(&self) {
        if PROLOG_MODE == PrologMode::Simple {
            let perspective_uuid = self.uuid.clone();
            get_prolog_service()
                .await
                .mark_dirty(&perspective_uuid)
                .await;
        }
    }

    /// Combined helper: spawns Prolog facts update AND marks query engine as dirty
    /// This is the common pattern throughout the codebase
    async fn update_prolog_engines(&self, diff: DecoratedPerspectiveDiff) {
        // Pooled-mode facts update, then notification and live-query checks
        // (spawned task)
        self.record_write(diff, None);

        // Mark query engine dirty for lazy update on next query
        self.mark_prolog_engine_dirty().await;
    }

    /// Helper for Simple/SdnaOnly modes: extracts perspective metadata, fetches appropriate links,
    /// and calls the appropriate service method
    async fn execute_simple_mode_query(
        &self,
        query: String,
        context: &AgentContext,
    ) -> Result<QueryResolution, AnyError> {
        let service = get_prolog_service().await;

        // Extract perspective metadata (same for Simple and SdnaOnly)
        let (perspective_uuid, neighbourhood_author) = {
            let persisted_guard = self.persisted.snapshot();
            (
                persisted_guard.uuid.clone(),
                persisted_guard
                    .neighbourhood
                    .as_ref()
                    .map(|n| n.author.clone()),
            )
        };

        // Override owner_did with current user's DID if context is provided (for multi-user prolog isolation)
        let user_did = did_for_context(context)?;

        // Fetch links based on mode
        let mut links: Vec<DecoratedLinkExpression> = match PROLOG_MODE {
            PrologMode::Simple => {
                // Get all links for Simple mode. Use the decorated form
                // directly — re-running signature verification per link was
                // hot in the wind tunnel.
                self.get_links_local_decorated(&EvalStop::none(), &LinkQuery::default())?
            }
            PrologMode::SdnaOnly => {
                // Get only SDNA links for SdnaOnly mode (efficient query)
                self.get_sdna_links_local()
                    .await?
                    .into_iter()
                    .map(|(link, status)| DecoratedLinkExpression::from((link, status)))
                    .collect()
            }
            _ => Vec::new(), // Should never reach here given the callers
        };

        // Filter to only show SDNA links created by this user
        links.retain(|link| {
            // Keep SDNA links only if authored by this user
            link.data.source == "ad4m://self"
                && (link.author == user_did || Some(&link.author) == neighbourhood_author.as_ref())
                || link.data.predicate.as_deref() == Some("ad4m://sdna")
                    && (link.author == user_did
                        || Some(&link.author) == neighbourhood_author.as_ref())
                || (link.data.source != "ad4m://self"
                    && link.data.predicate.as_deref() != Some("ad4m://sdna"))
        });

        let result = service
            .run_query_simple(
                &perspective_uuid,
                query,
                &links,
                neighbourhood_author,
                Some(user_did),
            )
            .await;

        result.map_err(|e| anyhow!("{}", e))
    }

    /// Executes a Prolog query with user context - uses context-specific pool
    /// locks the prolog_update_mutex
    /// uses run_query_smart
    pub async fn prolog_query_with_context(
        &self,
        query: String,
        context: &AgentContext,
    ) -> Result<QueryResolution, AnyError> {
        match PROLOG_MODE {
            PrologMode::Simple | PrologMode::SdnaOnly => {
                self.execute_simple_mode_query(query, context).await
            }
            PrologMode::Pooled => {
                // Pooled mode: Use the old pool-based approach
                let perspective_uuid = self.uuid.clone();

                // Ensure the user-specific pool exists
                self.ensure_prolog_engine_pool_for_context(context).await?;

                self.prolog_query_helper(
                    query,
                    true,
                    |_uuid| self.get_pool_id_for_context(&perspective_uuid, context),
                    |service, pool, q| async move { service.run_query_smart(pool, q).await },
                )
                .await
            }
            PrologMode::Disabled => {
                // Return empty matches instead of False/Error to allow SHACL-based SDNA to work
                Ok(QueryResolution::Matches(vec![]))
            }
        }
    }

    /// Executes a Prolog query directly on the SDNA pool for maximum performance
    ///
    /// This bypasses all smart routing logic and goes directly to the SDNA pool.
    /// Use this for subject class queries during create_subject flow for best performance.
    /// Only use this for queries that you KNOW should be handled by the SDNA pool.
    ///
    /// does not lock the prolog_update_mutex
    /// uses run_query_sdna
    pub async fn prolog_query_sdna(&self, query: String) -> Result<QueryResolution, AnyError> {
        match PROLOG_MODE {
            PrologMode::Simple => {
                // In Simple mode, route to Simple engine which has SDNA facts
                let service = get_prolog_service().await;
                let (perspective_uuid, owner_did, neighbourhood_author) = {
                    let persisted_guard = self.persisted.snapshot();
                    let perspective_uuid = persisted_guard.uuid.clone();
                    let owner_did = persisted_guard.get_primary_owner();
                    let neighbourhood_author = persisted_guard
                        .neighbourhood
                        .as_ref()
                        .map(|n| n.author.clone());
                    (perspective_uuid, owner_did, neighbourhood_author)
                };

                // Get links for SDNA fact generation
                let links =
                    self.get_links_local_decorated(&EvalStop::none(), &LinkQuery::default())?;

                service
                    .run_query_simple(
                        &perspective_uuid,
                        query,
                        &links,
                        neighbourhood_author,
                        owner_did,
                    )
                    .await
                    .map_err(|e| anyhow!("{}", e))
            }
            PrologMode::SdnaOnly => {
                // In SdnaOnly mode, route to Simple engine with only SDNA links
                let service = get_prolog_service().await;
                let (perspective_uuid, owner_did, neighbourhood_author) = {
                    let persisted_guard = self.persisted.snapshot();
                    let perspective_uuid = persisted_guard.uuid.clone();
                    let owner_did = persisted_guard.get_primary_owner();
                    let neighbourhood_author = persisted_guard
                        .neighbourhood
                        .as_ref()
                        .map(|n| n.author.clone());
                    (perspective_uuid, owner_did, neighbourhood_author)
                };

                // Get only SDNA-related links from database (efficient query)
                let links = self
                    .get_sdna_links_local()
                    .await?
                    .into_iter()
                    .map(|(link, status)| DecoratedLinkExpression::from((link, status)))
                    .collect::<Vec<_>>();

                service
                    .run_query_simple(
                        &perspective_uuid,
                        query,
                        &links,
                        neighbourhood_author,
                        owner_did,
                    )
                    .await
                    .map_err(|e| anyhow!("{}", e))
            }
            PrologMode::Pooled => {
                // In pooled mode, use dedicated SDNA pool
                self.prolog_query_helper(
                    query,
                    false,
                    |uuid| uuid.clone(),
                    |service, pool, q| async move { service.run_query_sdna(pool, q).await },
                )
                .await
            }
            PrologMode::Disabled => Ok(QueryResolution::Matches(vec![])),
        }
    }

    /// Executes a Prolog query directly on the SDNA pool with user context
    /// This ensures the SDNA pool has the correct owner_did for SDNA fact filtering
    ///
    /// does not lock the prolog_update_mutex
    /// uses run_query_sdna
    pub async fn prolog_query_sdna_with_context(
        &self,
        query: String,
        context: &AgentContext,
    ) -> Result<QueryResolution, AnyError> {
        match PROLOG_MODE {
            PrologMode::Simple => {
                // In Simple mode, route to Simple engine (no per-context pools)
                // IMPORTANT: Use context user's DID as owner_did so their SDNA links are included
                let service = get_prolog_service().await;
                let (perspective_uuid, neighbourhood_author) = {
                    let persisted_guard = self.persisted.snapshot();
                    let perspective_uuid = persisted_guard.uuid.clone();
                    let neighbourhood_author = persisted_guard
                        .neighbourhood
                        .as_ref()
                        .map(|n| n.author.clone());
                    (perspective_uuid, neighbourhood_author)
                };

                // Use context DID as owner_did for SDNA filtering
                let owner_did = Some(if let Some(agent_did) = context.managed_did() {
                    agent_did.to_string()
                } else {
                    crate::agent::AgentService::with_global_instance(|service| {
                        service.did.clone().unwrap_or_default()
                    })
                });

                // Get links for SDNA fact generation
                let links =
                    self.get_links_local_decorated(&EvalStop::none(), &LinkQuery::default())?;

                service
                    .run_query_simple(
                        &perspective_uuid,
                        query,
                        &links,
                        neighbourhood_author,
                        owner_did,
                    )
                    .await
                    .map_err(|e| anyhow!("{}", e))
            }
            PrologMode::SdnaOnly => {
                // In SdnaOnly mode, route to Simple engine (no per-context pools), only SDNA links
                // IMPORTANT: Use context user's DID as owner_did so their SDNA links are included
                let service = get_prolog_service().await;
                let (perspective_uuid, neighbourhood_author) = {
                    let persisted_guard = self.persisted.snapshot();
                    let perspective_uuid = persisted_guard.uuid.clone();
                    let neighbourhood_author = persisted_guard
                        .neighbourhood
                        .as_ref()
                        .map(|n| n.author.clone());
                    (perspective_uuid, neighbourhood_author)
                };

                // Use context DID as owner_did for SDNA filtering
                let owner_did = Some(if let Some(agent_did) = context.managed_did() {
                    agent_did.to_string()
                } else {
                    crate::agent::AgentService::with_global_instance(|service| {
                        service.did.clone().unwrap_or_default()
                    })
                });

                // Get only SDNA-related links from database (efficient query)
                let links = self
                    .get_sdna_links_local()
                    .await?
                    .into_iter()
                    .map(|(link, status)| DecoratedLinkExpression::from((link, status)))
                    .collect::<Vec<_>>();

                service
                    .run_query_simple(
                        &perspective_uuid,
                        query,
                        &links,
                        neighbourhood_author,
                        owner_did,
                    )
                    .await
                    .map_err(|e| anyhow!("{}", e))
            }
            PrologMode::Pooled => {
                // In pooled mode, use per-context SDNA pool
                let perspective_uuid = self.uuid.clone();

                // Ensure the user-specific pool exists
                self.ensure_prolog_engine_pool_for_context(context).await?;

                self.prolog_query_helper(
                    query,
                    false,
                    |_uuid| self.get_pool_id_for_context(&perspective_uuid, context),
                    |service, pool, q| async move { service.run_query_sdna(pool, q).await },
                )
                .await
            }
            PrologMode::Disabled => Ok(QueryResolution::Matches(vec![])),
        }
    }

    /// Ensure prolog engine pool exists for the given context with correct owner_did
    pub async fn ensure_prolog_engine_pool_for_context(
        &self,
        context: &AgentContext,
    ) -> Result<(), AnyError> {
        // Prolog engine pools are only used in Pooled mode
        if PROLOG_MODE != PrologMode::Pooled {
            return Ok(());
        }

        let (perspective_uuid, neighbourhood_author) = {
            let persisted_guard = self.persisted.snapshot();
            let neighbourhood_author = persisted_guard
                .neighbourhood
                .as_ref()
                .map(|n| n.author.clone());
            (persisted_guard.uuid.clone(), neighbourhood_author)
        };

        let pool_id = self.get_pool_id_for_context(&perspective_uuid, context);
        let owner_did = if let Some(agent_did) = context.managed_did() {
            agent_did.to_string()
        } else {
            crate::agent::AgentService::with_global_instance(|service| {
                service.did.clone().unwrap_or_default()
            })
        };

        // Ensure pool exists
        let service = get_prolog_service().await;
        service
            .ensure_perspective_pool(pool_id.clone(), None)
            .await?;

        // Initialize user pool with correct neighbourhood author for SDNA governance
        // This ensures users can see SDNA from both themselves and the neighbourhood creator
        let links = self.get_links(&crate::types::LinkQuery::default()).await?;

        service
            .update_perspective_links(
                pool_id,
                "facts".to_string(),  // module_name
                links,                // already DecoratedLinkExpression
                neighbourhood_author, // neighbourhood_author for SDNA governance
                Some(owner_did),      // owner_did for SDNA
            )
            .await?;

        Ok(())
    }

    /// Executes a Prolog query against the notification pool
    /// does not lock the prolog_update_mutex
    /// uses run_query_smart
    pub async fn prolog_query_notification(
        &self,
        query: String,
    ) -> Result<QueryResolution, AnyError> {
        self.prolog_query_helper(
            query,
            false,
            |uuid| notification_pool_name(uuid),
            |service, pool, q| async move { service.run_query_smart(pool, q).await },
        )
        .await
    }

    /// Execute a SPARQL query against this perspective's Oxigraph store.
    /// This is the generic `perspective.querySparql` entrypoint — the query
    /// text is caller-supplied, so it uses `query_arbitrary` rather than
    /// `query` (no wire-format re-encoding of coincidentally-named
    /// `?target`/`?t` bindings; see `SparqlStore::query_arbitrary`).
    pub fn sparql_query(&self, query: String) -> Result<String, anyhow::Error> {
        self.sparql_query_stopped(&EvalStop::none(), &query)
    }

    /// [`Self::sparql_query`] under `stop`: the evaluation ends when the
    /// call's gate fires — its deadline passing, `request.cancel`, the
    /// connection closing, or the call's future being dropped.
    pub fn sparql_query_stopped(
        &self,
        stop: &EvalStop,
        query: &str,
    ) -> Result<String, anyhow::Error> {
        self.sparql_store.query_arbitrary(stop, query)
    }

    /// Resolve each URI to every subject class it is an instance of, most
    /// specific first.
    ///
    /// The missing counterpart of `is_subject_instance`, which answers the same
    /// question one class at a time. Callers wanting the class of an arbitrary
    /// URI had to loop over every registered class asking that yes/no question —
    /// one round trip per class, per URI. This answers a whole batch in two
    /// queries.
    ///
    /// Membership is structural and therefore not exclusive — an instance
    /// conforms to its parent classes too — so the answer is a list, ordered
    /// most specific first. A caller that can only act on one takes the first.
    ///
    /// URIs that match no registered class are simply absent from the map.
    pub fn subject_classes_of(
        &self,
        uris: &[String],
    ) -> Result<std::collections::HashMap<String, Vec<String>>, AnyError> {
        self.subject_classes_of_stopped(&EvalStop::none(), uris)
    }

    /// [`Self::subject_classes_of`] under `stop` — every store evaluation
    /// the classification makes ends when the call's gate fires.
    pub fn subject_classes_of_stopped(
        &self,
        _stop: &EvalStop,
        uris: &[String],
    ) -> Result<std::collections::HashMap<String, Vec<String>>, AnyError> {
        let resolver = self.shape_resolver();
        Ok(super::subject_classes_of::indexed_subject_classes_of(
            &self.sparql_store,
            &resolver,
            uris,
        ))
    }

    /// Cancellation-aware async variant of [`Self::sparql_query`].
    ///
    /// Runs the evaluation on a blocking thread under `stop`: when its gate
    /// fires (deadline, `request.cancel`, the connection closing, or the
    /// caller's future dropped) the Oxigraph token cancels the evaluation
    /// itself, and its error says which way it stopped.
    pub async fn sparql_query_cancellable(
        &self,
        stop: EvalStop,
        query: String,
    ) -> Result<String, anyhow::Error> {
        self.sparql_store.query_cancellable(&stop, &query).await
    }

    /// The ordering strategy declared for `(source, predicate)`, if any.
    ///
    /// Resolved by asking which classes this source is an instance of and
    /// reading their shapes. Membership is not exclusive, so every conforming
    /// class is scanned, most specific first, and the first declaration for this
    /// predicate wins. Specificity still decides when several classes declare a
    /// strategy — including the case where they disagree, which at least makes
    /// the answer deterministic.
    ///
    /// Asking only the most specific class would make a declaration on a less
    /// specific one invisible to the writer while the reader still honoured it:
    /// [`hydration`](super::model_query::hydration) resolves ordering from
    /// whatever shape the query came through. The setter would then write no
    /// entries for a read that expects them, and the collection would fall back
    /// to link timestamps — which, now that the diff deliberately preserves
    /// them, no longer follow the assigned array. Overlapping classes over
    /// shared links is ordinary social-DNA reuse, so that is a reachable way to
    /// reintroduce exactly the scramble this feature exists to prevent.
    ///
    /// Classification counts the batch's staged links as well as the store's,
    /// because a subject is *created* inside a batch: the constructor actions
    /// that write its class flags and the setter that populates its collection
    /// are staged together, and the store sees neither until commit. Asking the
    /// store alone would answer "no class" for every ordered collection created
    /// and populated in one save — which is the ordinary create path, and would
    /// leave it with no ordering entries at all.
    ///
    /// Answering `None` — because the source is not a subject instance, or no
    /// conforming class declares anything — is the ordinary case.
    async fn ordering_strategy_for(
        &self,
        source: &str,
        predicate: &str,
        batch_id: Option<&str>,
    ) -> Option<String> {
        // Most links are not ordered. Classifying the source and loading its
        // shapes to discover that is the expensive part, and it used to run
        // on every `addLink`. A predicate no installed class orders can be
        // answered from the cached set. A predicate some class orders still
        // classifies: the declaration may belong to a class this source is
        // not. A set that could not be built is not treated as "nothing is
        // ordered" — that would skip a write.
        match self.ordered_predicate_set() {
            Ok(Some(set)) if !set.contains(predicate) => return None,
            Ok(Some(_)) => {}
            Ok(None) => {
                log::warn!("ordering: ordered-predicate set was not kept; classifying anyway");
            }
            Err(e) => {
                log::warn!("ordering: could not list ordered predicates, classifying anyway: {e}");
            }
        }
        let pending = self.staged_triples_for(source, batch_id).await;
        let resolver = self.shape_resolver();
        let classes = super::subject_classes_of::subject_classes_of_with_pending(
            &EvalStop::none(),
            &self.sparql_store,
            &resolver,
            &[source.to_string()],
            &pending,
        )
        .ok()?;
        for class_name in classes.get(source)? {
            let Ok(shape) = self.get_shape(class_name) else {
                continue;
            };
            let declared = shape
                .properties
                .iter()
                .find(|p| p.predicate == predicate && p.ordering.is_some())
                .and_then(|p| p.ordering.clone());
            if declared.is_some() {
                return declared;
            }
        }
        None
    }

    /// The `(source, predicate, target)` triples an open batch has staged for
    /// `source`, for classifying a subject that does not exist in the store yet.
    ///
    /// Empty without a batch, which is every caller outside a transaction.
    async fn staged_triples_for(
        &self,
        source: &str,
        batch_id: Option<&str>,
    ) -> Vec<(String, String, String)> {
        let Some(bid) = batch_id else {
            return Vec::new();
        };
        let batches = self.batch_store.read().await;
        let Some(batch) = batches.get(bid) else {
            return Vec::new();
        };
        batch
            .diff
            .additions
            .iter()
            .filter(|l| l.data.source == source)
            .filter_map(|l| {
                l.data
                    .predicate
                    .as_ref()
                    .map(|p| (l.data.source.clone(), p.clone(), l.data.target.clone()))
            })
            .collect()
    }

    /// Fold a batch's own pending work into a set of persisted links.
    ///
    /// [`Self::get_links`] reads the store, while a batched [`Self::add_links`]
    /// or [`Self::remove_link`] writes only into the batch — so inside an
    /// uncommitted batch the store still shows a collection as it stood before
    /// the batch began. Anything that *diffs* a collection has to see the
    /// batch's staged work too, or a second `save()` on the same relation in the
    /// same batch computes its delta against stale membership and re-stages what
    /// the first one already added. The ORM supports exactly that sequence: it
    /// re-snapshots after a batched save so later saves diff against it.
    ///
    /// Returns `persisted` untouched when there is no batch, which is every
    /// caller outside a transaction.
    async fn links_including_batch(
        &self,
        persisted: Vec<DecoratedLinkExpression>,
        source: &str,
        predicate: Option<&str>,
        batch_id: Option<&str>,
    ) -> Vec<DecoratedLinkExpression> {
        let Some(bid) = batch_id else {
            return persisted;
        };
        let batches = self.batch_store.read().await;
        let Some(batch) = batches.get(bid) else {
            return persisted;
        };

        let relevant = |l: &Link| {
            l.source == source
                && match predicate {
                    Some(p) => l.predicate.as_deref() == Some(p),
                    None => true,
                }
        };

        // A target this batch has removed is gone, even though the store still
        // has it. A target it has also staged again is not: the new expression
        // replaces the one in `removals`. Remove A, add A, add D — D's append
        // has to see A. Skipping every addition whose target was removed drops
        // that replacement, D lands after C, and the read comes back
        // `[b, c, d, a]`. A target that was only removed stays out.
        let removed: std::collections::HashSet<&str> = batch
            .diff
            .removals
            .iter()
            .filter(|e| relevant(&e.data))
            .map(|e| e.data.target.as_str())
            .collect();

        let mut out: Vec<DecoratedLinkExpression> = persisted
            .into_iter()
            .filter(|l| !removed.contains(l.data.target.as_str()))
            .collect();
        // A persisted link hides a staged addition for its target only when it
        // counts — the same cut the collection diff below applies. A stored
        // link whose verdict does not count cannot stand in for the member the
        // batch already set: hiding the staged link would leave the target
        // looking unset to the next save in this batch, and it would be staged
        // a second time.
        let mut seen: std::collections::HashSet<String> = out
            .iter()
            .filter(|l| l.proof.valid == Some(true))
            .map(|l| l.data.target.clone())
            .collect();

        for expr in batch.diff.additions.iter().filter(|e| relevant(&e.data)) {
            if !seen.insert(expr.data.target.clone()) {
                continue;
            }
            let status = expr.status.clone().unwrap_or_default();
            out.push(DecoratedLinkExpression::from((expr.clone(), status)));
        }
        out
    }

    /// Write the ordering entries that turn the collection's current order into
    /// the desired one. With `appended`, `desired` only names the members to put after the
    /// current order.
    ///
    /// Additive only: entries are never removed, and a removal writes nothing at
    /// all — dropping the data link is the whole deletion, because the ordering
    /// entries are position hints over a membership set the data links define.
    #[allow(clippy::too_many_arguments)]
    async fn apply_collection_ordering(
        &mut self,
        source: &str,
        predicate: &str,
        current_members: &[(String, String)],
        desired: &[String],
        appended: bool,
        status: LinkStatus,
        batch_id: Option<String>,
        context: &AgentContext,
    ) -> Result<(), AnyError> {
        let strategy_name = match self
            .ordering_strategy_for(source, predicate, batch_id.as_deref())
            .await
        {
            Some(s) => s,
            None => return Ok(()),
        };
        let strategy = match crate::perspectives::ordering::create_strategy(&strategy_name) {
            Ok(s) => s,
            Err(e) => {
                log::warn!("ordering: {e}");
                return Ok(());
            }
        };

        let persisted_order_links = self
            .get_links(&LinkQuery {
                source: Some(source.to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                target: None,
                from_date: None,
                until_date: None,
                limit: None,
                include_unverified: None,
            })
            .await?;
        // Entries this batch has already staged count as prior ordering: without
        // them a second save in the batch sees no entries at all and takes the
        // `generate_full` branch, restating the whole chain.
        let existing_order_links = self
            .links_including_batch(
                persisted_order_links,
                source,
                Some(crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE),
                batch_id.as_deref(),
            )
            .await;
        let targets: Vec<String> = existing_order_links
            .iter()
            .map(|l| l.data.target.clone())
            .collect();
        let current_entries =
            crate::perspectives::ordering::parse_ordering_entries(&targets, predicate);

        let agent_did = crate::agent::did();
        // Same stamp as `collection_append_link`. An append that lands on an
        // existing millisecond writes `t+1`; a setter that still stamps `t`
        // loses to that entry, and reversing two members cycles.
        let now_ms = crate::perspectives::ordering::ordering_timestamp_ms(
            chrono::Utc::now().timestamp_millis().max(0) as u64,
            &current_entries,
        );

        let entries = if current_entries.is_empty() {
            // No prior ordering: the first save on an ordered collection, or one
            // that was unordered until its SHACL said otherwise.
            strategy.generate_full(desired, predicate, &agent_did, now_ms)
        } else {
            // An append keeps the order the entries give the members now (not the order the
            // links were listed in) and puts the members that are new after it.
            let appended_order: Vec<String>;
            let desired = if appended {
                appended_order = order_appended::appended_order(
                    strategy.as_ref(),
                    current_members,
                    &current_entries,
                    desired,
                );
                appended_order.as_slice()
            } else {
                desired
            };
            strategy
                .diff(
                    &current_entries,
                    current_members,
                    desired,
                    predicate,
                    &agent_did,
                    now_ms,
                )
                .add
        };

        if entries.is_empty() {
            return Ok(());
        }

        let links: Vec<Link> = entries
            .iter()
            .filter_map(
                |entry| match crate::perspectives::ordering::encode_ordering_entry(entry) {
                    Ok(target) => Some(Link {
                        source: source.to_string(),
                        predicate: Some(
                            crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                        ),
                        target,
                    }),
                    Err(e) => {
                        log::warn!("ordering: could not encode entry: {e}");
                        None
                    }
                },
            )
            .collect();

        if !links.is_empty() {
            self.add_links(links, status, batch_id, context).await?;
        }
        Ok(())
    }

    /// Ordering links that place `item` at the end of the ordered collection
    /// `source --predicate-->`. Empty when that predicate is not ordered, or
    /// when `item` is already last and every neighbour already says so.
    ///
    /// For `addLink`, which appends one member and has no array to diff. The
    /// tail is the chain reconstructed *without* `item`: an item that is
    /// already last would otherwise become its own predecessor. A Shared
    /// append leaves out a member whose links are all Local, because peers
    /// receive the entry and never a Local member. A member that also has a
    /// Shared link stays. A Local append still uses every member.
    ///
    /// Every member with no entry gets one, then `item`. A pointer whose
    /// `after` is a raw member is not reachable from the head, so an append
    /// that only names that member hangs off an address the head cannot
    /// reach. An item that already has an entry is moved by the same diff:
    /// one new "item after the tail" entry leaves the neighbour that used to
    /// follow the item pointing at it, and those two pointers cycle.
    async fn collection_append_link(
        &mut self,
        source: &str,
        predicate: &str,
        item: &str,
        batch_id: Option<&str>,
        status: &LinkStatus,
    ) -> Result<Vec<Link>, AnyError> {
        let strategy_name = match self
            .ordering_strategy_for(source, predicate, batch_id)
            .await
        {
            Some(s) => s,
            None => return Ok(Vec::new()),
        };
        let strategy = match crate::perspectives::ordering::create_strategy(&strategy_name) {
            Ok(s) => s,
            Err(e) => {
                log::warn!("ordering: {e}");
                return Ok(Vec::new());
            }
        };

        // A stored link whose verdict does not count is not a member. Drop
        // those before merging the batch, so a staged link stays even when
        // its in-memory judgement is not valid yet.
        let persisted_members: Vec<_> = self
            .get_links(&LinkQuery {
                source: Some(source.to_string()),
                predicate: Some(predicate.to_string()),
                target: None,
                from_date: None,
                until_date: None,
                limit: None,
                include_unverified: None,
            })
            .await?
            .into_iter()
            .filter(|link| link.counts())
            .collect();
        let members = self
            .links_including_batch(persisted_members, source, Some(predicate), batch_id)
            .await;
        // `false`: the persisted links above already count, and a staged
        // link must still vote even when its judgement is not valid yet.
        let not_local = member_not_local(&members, false);
        let mut current_members: Vec<(String, String)> = Vec::new();
        let mut seen: std::collections::HashSet<String> = std::collections::HashSet::new();
        for link in &members {
            if link.data.target == item {
                continue;
            }
            // Peers never receive a member whose links are all Local, so a
            // Shared append must not name one as `after`. A target that also
            // has a Shared link stays. The timestamp is the first link's.
            if !ordering_target_in_chain(status, not_local.get(&link.data.target).copied()) {
                continue;
            }
            if seen.insert(link.data.target.clone()) {
                current_members.push((link.data.target.clone(), link.timestamp.clone()));
            }
        }

        let persisted_order_links: Vec<_> = self
            .get_links(&LinkQuery {
                source: Some(source.to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                target: None,
                from_date: None,
                until_date: None,
                limit: None,
                include_unverified: None,
            })
            .await?
            .into_iter()
            .filter(|link| link.counts())
            .collect();
        let existing_order_links = self
            .links_including_batch(
                persisted_order_links,
                source,
                Some(crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE),
                batch_id,
            )
            .await;
        let targets: Vec<String> = existing_order_links
            .iter()
            .map(|l| l.data.target.clone())
            .collect();
        let current_entries =
            crate::perspectives::ordering::parse_ordering_entries(&targets, predicate);

        // `seq` restarts at 0 on every call, and an equal pid is tie-broken
        // on `after`. That tie can keep the old pointer, so the neighbour
        // rewrite never lands and the cycle stays. The stamp is one
        // millisecond past every entry already stored — the same rule the
        // setter uses, so a setter in this millisecond cannot lose to an
        // append that was itself bumped.
        let now_ms = crate::perspectives::ordering::ordering_timestamp_ms(
            chrono::Utc::now().timestamp_millis().max(0) as u64,
            &current_entries,
        );
        let agent_did = crate::agent::did();
        // A member with no entry is not reachable from the head, so an append
        // that only names it as `after` is not reachable either. `diff` writes
        // an entry for every such member, in link-timestamp order then id,
        // after the chain that already exists, and then one for `item`. That
        // walk is O(members) once: afterwards every member has an entry, and
        // only a relation that was not ordered before pays it.
        let mut desired = strategy.reconstruct(&current_members, &current_entries);
        desired.push(item.to_string());
        let entries = strategy
            .diff(
                &current_entries,
                &current_members,
                &desired,
                predicate,
                &agent_did,
                now_ms,
            )
            .add;

        let links = entries
            .iter()
            .filter_map(
                |entry| match crate::perspectives::ordering::encode_ordering_entry(entry) {
                    Ok(target) => Some(Link {
                        source: source.to_string(),
                        predicate: Some(
                            crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                        ),
                        target,
                    }),
                    Err(e) => {
                        log::warn!("ordering: could not encode entry: {e}");
                        None
                    }
                },
            )
            .collect();
        Ok(links)
    }

    /// Execute a model query — the executor-side replacement for
    /// SPARQL-build → hydrate → JS-filter → JS-sort → JS-paginate.
    ///
    /// If the perspective is joined to a neighbourhood and `class_name`'s
    /// SHACL has not yet synced from a remote peer, waits up to
    /// [`MODEL_QUERY_SHAPE_WAIT`] before erroring so cross-peer callers
    /// can query classes registered by another peer without racing
    /// p-diff-sync (see [`get_shape_or_wait`]). The same budget, not a
    /// fresh one, covers the classes the query's `include`s hydrate.
    pub async fn model_query(
        &self,
        class_name: &str,
        query_json: &str,
    ) -> Result<String, anyhow::Error> {
        let classes = super::model_query::QueryClasses::One(class_name.to_string());
        self.model_query_classes(&classes, query_json).await
    }

    /// [`Self::model_query`] over one class or a union of classes (#1238).
    pub async fn model_query_classes(
        &self,
        classes: &super::model_query::QueryClasses,
        query_json: &str,
    ) -> Result<String, anyhow::Error> {
        self.model_query_classes_stopped(&EvalStop::none(), classes, query_json)
            .await
    }

    /// [`Self::model_query_classes`] under `stop`: `stop` ends this call's
    /// wait; the run itself is the runner's (see `runner.rs`).
    pub async fn model_query_classes_stopped(
        &self,
        stop: &EvalStop,
        classes: &super::model_query::QueryClasses,
        query_json: &str,
    ) -> Result<String, anyhow::Error> {
        self.run_model_query(stop, classes, query_json, MODEL_QUERY_SHAPE_WAIT)
            .await
    }

    /// [`Self::model_query`] with the shape-wait budget as a parameter, so
    /// tests can exercise its expiry without waiting the production 20 s.
    #[cfg(test)]
    async fn model_query_within(
        &self,
        class_name: &str,
        query_json: &str,
        shape_wait: Duration,
    ) -> Result<String, anyhow::Error> {
        let classes = super::model_query::QueryClasses::One(class_name.to_string());
        self.run_model_query(&EvalStop::none(), &classes, query_json, shape_wait)
            .await
    }

    /// [`Self::model_query_within`] over one class or a union of classes
    /// (#1238, [`super::model_query::execute_union_query`]). Every class the
    /// union names is waited for under the one budget, as an included class is.
    pub(super) async fn model_query_classes_within(
        &self,
        stop: &EvalStop,
        classes: &super::model_query::QueryClasses,
        query_json: &str,
        shape_wait: Duration,
    ) -> Result<String, anyhow::Error> {
        let mut query_input: super::model_query::ModelQueryInput = serde_json::from_str(query_json)
            .map_err(|e| anyhow::anyhow!("Failed to parse model query: {}", e))?;

        // A malformed `after` fails the same way however the query would have
        // been answered: the empty results below (a hard-wired class nothing
        // wrote yet, a producedByFlow filter nothing passes) must not take an
        // unparseable cursor for a last page.
        if let Some(after) = query_input.after.as_deref() {
            if !after.is_empty() {
                super::model_query::KeysetCursor::decode(after)?;
            }
        }

        // `where.producedByFlow` is resolved here, not in the pipeline: it
        // needs the perspective (receipts, flow catalogue) and signature
        // verification, neither of which SPARQL or the post-hydration filter
        // has. Extracted BEFORE the query runs and turned into an id
        // constraint the store applies ahead of `limit`/`offset` — so a page
        // of N is N *valid* outputs, never N rows later thinned. Malformed or
        // mis-placed filters error rather than silently admit everything.
        let produced_by_flow = super::model_query::take_produced_by_flow(&mut query_input)
            .map_err(anyhow::Error::msg)?;

        // Cross-peer safety: on a shared perspective we may be asked about
        // a class whose SHACL hasn't synced yet. Poll briefly rather than
        // fail immediately. One budget covers the whole query: the classes
        // its includes reach get whatever this wait leaves (see the retry
        // around `execute_model_query` below).
        let deadline = Instant::now() + shape_wait;
        // A hard-wired class not stored here has no instances here: the
        // executor registers it before writing the first (`ensure_before_write`
        // and its own write paths). It reads as nothing, at once, and the read
        // writes nothing.
        let unstored_hardwired = classes
            .names()
            .iter()
            .map(|name| super::hardwired_class::unstored(self, name).map(|c| c.is_some()))
            .collect::<Result<Vec<bool>, _>>()?;
        let classes = &match classes {
            super::model_query::QueryClasses::Union(names) => {
                super::model_query::QueryClasses::Union(
                    names
                        .iter()
                        .zip(&unstored_hardwired)
                        .filter(|(_, unstored)| !**unstored)
                        .map(|(name, _)| name.clone())
                        .collect(),
                )
            }
            one => one.clone(),
        };
        if unstored_hardwired.iter().all(|u| *u) {
            // The empty answer still fails what the query would be refused
            // for without a shape: a union's `after` rules, or one class's
            // unsupported cursor.
            refuse_before_empty_model_answer(classes, &query_input)?;
            return serde_json::to_string(&super::model_query::ModelQueryResult {
                instances: vec![],
                total_count: query_input.count.unwrap_or(false).then_some(0),
                next_cursor: None,
            })
            .map_err(|e| anyhow::anyhow!("Failed to serialize model query result: {}", e));
        }
        for class_name in classes.names() {
            // A built-in abstract class is not stored (#1446).
            if super::model_query::builtin_classes::builtin(class_name).is_some() {
                continue;
            }
            let remaining = deadline.saturating_duration_since(Instant::now());
            self.get_shape_or_wait(stop, class_name, remaining).await?;
        }
        // An abstract class (#1435) reads the concrete classes that have its
        // names, each through its view; none of them is an empty result.
        let targets = self.read_targets(classes, &query_input)?;
        if let Some(edges) = &targets.containment {
            super::model_query::containment::set_containment(&mut query_input, edges);
        }
        self.resolve_container_children(stop, classes, &mut query_input)
            .await?;
        let named = classes;
        let classes = &targets.classes;
        // The early answers below — no class resolved, a `producedByFlow`
        // filter nothing passes — skip the pipeline, so they make its
        // shape-free refusals themselves, the same way.
        refuse_before_empty_model_answer(classes, &query_input)?;
        if classes.names().is_empty() {
            return serde_json::to_string(&super::model_query::ModelQueryResult {
                instances: vec![],
                total_count: query_input.count.unwrap_or(false).then_some(0),
                next_cursor: None,
            })
            .map_err(|e| anyhow::anyhow!("Failed to serialize model query result: {}", e));
        }
        // A built-in's own rows (`Container`) are read through its view.
        let shapes = classes
            .names()
            .iter()
            .map(|class_name| match targets.views.get(class_name) {
                Some(view) => Ok((class_name.clone(), view.clone())),
                None => Ok((class_name.clone(), self.get_shape(class_name)?)),
            })
            .collect::<Result<Vec<_>, AnyError>>()?;
        let resolver = self.shape_resolver();

        if let Some(filter) = produced_by_flow {
            // Inside this run's slot and under its stop: see `runner::InRun`.
            let outputs = runner::InRun {
                perspective: self,
                stop,
                shape_wait,
            };
            let valid = super::flow_instance::produced::flow_valid_outputs_reading(
                stop,
                self,
                &outputs,
                &filter.flow,
                filter.state.as_deref(),
            )
            .await?;
            // Only outputs committed as a queried class pass; see
            // `output_matches_class` for why conformance alone is not enough.
            let allowed: std::collections::BTreeSet<String> = valid
                .into_iter()
                .filter(|v| {
                    let resolved = self
                        .get_shape(&v.output.class_name)
                        .ok()
                        .map(|s| s.target_class.clone());
                    shapes.iter().any(|(class_name, shape)| {
                        super::flow_instance::produced::output_matches_class(
                            &v.output,
                            resolved.as_deref(),
                            class_name,
                            &shape.target_class,
                        )
                    })
                })
                .map(|v| v.output.id)
                .collect();
            if !super::model_query::constrain_ids(&mut query_input, allowed)
                .map_err(anyhow::Error::msg)?
            {
                // No valid output survives; answer directly rather than
                // handing the store an empty VALUES block.
                return serde_json::to_string(&super::model_query::ModelQueryResult {
                    instances: vec![],
                    total_count: query_input.count.unwrap_or(false).then_some(0),
                    next_cursor: None,
                })
                .map_err(|e| anyhow::anyhow!("Failed to serialize model query result: {}", e));
            }
        }

        // Include recursion resolves each target class through the plain,
        // non-waiting resolver and fails on the first one not stored. A peer
        // can hold the queried class's SHACL before an included one's (#909),
        // so on a miss wait for that class with what is left of the budget
        // and run the query again. Classes are only ever waited for when a
        // hydration actually needs them. That holds only while the resolver
        // call sites that drop a missing shape (`.ok()` / `None`) keep doing
        // so: dotted `where`/`order` keys in `model_query/query.rs`,
        // projections, `links.rs` and polymorphic includes. Switch one to `?`
        // and its `MissingShape` reaches this loop, so that path waits too.
        // Each class is waited for at most once: a class that
        // goes missing again after its wait succeeded fails the query rather
        // than looping. Local-only perspectives fail at once, as before —
        // `get_shape_or_wait` does not wait there.
        let mut waited_for: HashSet<String> = HashSet::new();
        let result = loop {
            let run = match classes {
                super::model_query::QueryClasses::One(_) => {
                    super::model_query::execute_model_query_stopped(
                        stop,
                        &self.sparql_store,
                        shapes[0].1.as_ref(),
                        &query_input,
                        &resolver,
                    )
                    .await
                }
                super::model_query::QueryClasses::Union(names) => {
                    super::model_query::execute_union_query_with_views(
                        stop,
                        &self.sparql_store,
                        names,
                        &query_input,
                        &resolver,
                        &targets.views,
                    )
                    .await
                }
            };
            let err = match run {
                Ok(result) => break result,
                Err(err) => err,
            };
            let Some(missing) = err.downcast_ref::<super::model_query::MissingShape>() else {
                return Err(err);
            };
            if !waited_for.insert(missing.class_name.clone()) {
                return Err(err);
            }
            let remaining = deadline.saturating_duration_since(Instant::now());
            self.get_shape_or_wait(stop, &missing.class_name, remaining)
                .await?;
        };
        let mut result = result;
        self.finish_container_rows(stop, named, &query_input, &mut result)
            .await?;

        serde_json::to_string(&result)
            .map_err(|e| anyhow::anyhow!("Failed to serialize model query result: {}", e))
    }

    /// Evaluate property getters for a batch of instances in-process.
    ///
    /// Returns a JSON string of `{ instanceId: { prop: value, ... } }`.
    pub fn evaluate_getters(
        &self,
        class_name: &str,
        instance_ids: &[String],
        property_names: Option<&[String]>,
    ) -> Result<String, anyhow::Error> {
        self.evaluate_getters_stopped(&EvalStop::none(), class_name, instance_ids, property_names)
    }

    /// [`Self::evaluate_getters`] under `stop`.
    pub fn evaluate_getters_stopped(
        &self,
        stop: &EvalStop,
        class_name: &str,
        instance_ids: &[String],
        property_names: Option<&[String]>,
    ) -> Result<String, anyhow::Error> {
        let shape = self.get_shape(class_name)?;
        let result = super::model_query::evaluate_getters_batch(
            stop,
            &self.sparql_store,
            shape.as_ref(),
            instance_ids,
            property_names,
        )?;

        serde_json::to_string(&result)
            .map_err(|e| anyhow::anyhow!("Failed to serialize evaluate_getters result: {}", e))
    }

    /// Returns what `ad4m://retracted` tombstones did on the way in
    /// (`monotonic::RetractionEffects`); callers that publish the diff fold
    /// it in so subscribers see what the store holds.
    /// `own`: every addition of `diff` was signed by this executor during the
    /// call that writes it, so the store writes them as its own
    /// ([`crate::identity::check_signed_own`]). `false` for a diff whose
    /// additions arrived already signed (a caller-supplied proof, an import):
    /// they are judged as a peer's links are, whichever key signed them.
    pub(crate) async fn persist_link_diff(
        &self,
        diff: &PerspectiveDiff,
        own: bool,
    ) -> Result<super::monotonic::RetractionEffects, AnyError> {
        // The store judges each link from the key map without I/O: fill it for the
        // signers first (the key index and their logs, through the agent language).
        let _signers = crate::identity::prepare_link_signers(&diff.additions).await;
        let _persisting = self
            .persist_lock
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        self.write_link_diff(diff, own)
    }

    /// The store write of [`Self::persist_link_diff`], for a caller that holds `persist_lock`
    /// and has filled the key map for the signers of `diff`
    /// ([`crate::identity::prepare_link_signers`]). `own` as it takes it.
    fn write_link_diff(
        &self,
        diff: &PerspectiveDiff,
        own: bool,
    ) -> Result<super::monotonic::RetractionEffects, AnyError> {
        // IMPORTANT: Process removals BEFORE additions!
        // The remove_link function matches by source/predicate/target (not unique ID).
        // If we add first and remove second, we'd delete the newly added links too.
        //
        // Takes `PerspectiveDiff` (`LinkExpression`), not the decorated form.
        // The verdict is a read view; the store writes from the signed expression
        // and computes the verdict itself. Callers decorate *after* persist for
        // pubsub/prolog, rather than decorating and converting back here.

        let effects = self.retraction_effects(&diff.additions)?;
        let removals: Vec<LinkExpression> = diff
            .removals
            .iter()
            .cloned()
            .chain(effects.retracted.iter().cloned().map(LinkExpression::from))
            .collect();
        let additions: Vec<LinkExpression> = diff
            .additions
            .iter()
            .filter(|a| !effects.covers(a))
            .cloned()
            .collect();

        // One store transaction for the whole diff: readers see all of it or
        // none of it, and a write the store refuses (a link in its metadata
        // vocabulary, a storage error) fails the call with nothing written.
        // Every caller publishes and commits the diff only after this returns
        // `Ok`, so it must not report or send links the store does not hold. A
        // peer's diff takes `persist_remote_diff`, which keeps the links it
        // can write.
        //
        // A class's SHACL written or removed by any path (`register_shapes`, a raw
        // link write, a sync, an import) can change which classes are abstract,
        // their aliases, which classes an abstract class reads (#1435) and which
        // class a bare name reads (the least IRI of that name). So a write that
        // touches a shape own link drops every cached shape and what is derived
        // from them, here, right after the store write and before any await: a
        // caller cancelled later cannot leave the write committed and the cache
        // stale.
        let touches = touches_shape(
            removals
                .iter()
                .chain(additions.iter())
                .map(|link| &link.data),
        );
        // Only the links the write changed count: a link added again, or removed when the
        // store did not hold it, does not.
        let (added, removed) = self
            .sparql_store
            .apply_diff(&removals, &additions, own)?
            .counts;
        if touches {
            self.clear_shape_cache();
        }
        crate::metrics::record_link_writes(&self.metrics, added, removed);

        // EXPERIMENT: removed per-write flush. The fix-branch added a flush
        // call here to reclaim memtable memory, but flushing on EVERY single
        // addLink creates one tiny SST file per write. Each SST file carries
        // in-memory metadata (block cache + bloom filter + table cache entry),
        // so 1 link/s writes for 5 minutes = 300 SST files = ~300 in-memory
        // metadata entries that RocksDB keeps until compaction catches up.
        // That accounts for the per-add retention seen in wind tunnel monitor
        // phase (~124 KB/link vs ~4 KB/link during a burst seed).
        //
        // RocksDB auto-flushes memtables when they reach write_buffer_size
        // (default 64 MB). For our workload (max ~16 KB/link), that's ~4000
        // links before an auto-flush, which is plenty. If memtable pressure
        // is a real concern in production it should be addressed via
        // configuration (smaller write_buffer_size, more memtables) or a
        // throttled background flush, not a per-write fsync.

        Ok(effects)
    }

    /// Judges the stored links of `scope` again from the key map (after filling it for their
    /// signers) and rewrites each link whose verdict or person changed; answers how many
    /// changed. `Signers` runs once per verdict change, so it pages through every link of
    /// those signers, [`RECHECK_BATCH`] at a time; `Logged` (after the identity re-check lagged)
    /// pages through every link stored with a person the same way. `CantCheck` runs every tick: one page per
    /// call, continuing after the last one, so links that stay unresolvable rotate to the
    /// back and every one is reached. The rewritten links go out as a remote diff does
    /// (`update_prolog_engines`): Prolog, notifications and subscriptions see the new verdict.
    pub async fn recheck_links(&self, scope: &super::Recheck) -> Result<usize, AnyError> {
        self.recheck_links_paged(scope, RECHECK_BATCH).await
    }

    /// [`PerspectiveInstance::recheck_links`] with pages of `page` links. Each page's rewrites
    /// go out before the next page is read ([`Self::publish_rewrites`]), so a sweep over a
    /// signer with many links holds one page at a time.
    pub(crate) async fn recheck_links_paged(
        &self,
        scope: &super::Recheck,
        page: usize,
    ) -> Result<usize, AnyError> {
        let mut changed = 0;
        // A stored person's log the cache could not read back: the sweep goes on (each link
        // keeps a `valid` it cannot re-judge), but answers `Err` at the end so it runs again.
        let mut unreadable: Option<String> = None;
        match scope {
            super::Recheck::Signers(_) | super::Recheck::Logged => {
                let signers: Vec<String> = match scope {
                    super::Recheck::Signers(signers) => signers.iter().cloned().collect(),
                    _ => Vec::new(),
                };
                self.wait_for_write_in_progress().await?;
                let mut after: Option<String> = None;
                loop {
                    let stored = match scope {
                        super::Recheck::Logged => self
                            .sparql_store
                            .links_with_person(after.as_deref(), page)?,
                        _ => {
                            self.sparql_store
                                .links_by_authors(&signers, after.as_deref(), page)?
                        }
                    };
                    let full = stored.len() == page;
                    after = stored.last().map(super::sparql_store::reifier_of);
                    if let Err(e) = read_back_logs(&stored).await {
                        unreadable.get_or_insert(e);
                    }
                    let rewrites = self.rejudge(stored).await?;
                    changed += rewrites.len();
                    self.publish_rewrites(rewrites).await;
                    if !full {
                        break;
                    }
                }
            }
            super::Recheck::CantCheck => {
                let mut cursor = self.recheck_cursor.lock().await;
                let stored = self.sparql_store.links_with_verdict(
                    &LinkVerdict::CantCheck,
                    cursor.as_deref(),
                    page,
                )?;
                *cursor = match stored.last() {
                    Some(last) if stored.len() == page => {
                        Some(super::sparql_store::reifier_of(last))
                    }
                    _ => None,
                };
                drop(cursor);
                if let Err(e) = read_back_logs(&stored).await {
                    unreadable.get_or_insert(e);
                }
                let rewrites = self.rejudge(stored).await?;
                changed += rewrites.len();
                self.publish_rewrites(rewrites).await;
            }
        }
        match unreadable {
            Some(e) => Err(anyhow::anyhow!(
                "re-check incomplete after {changed} rewrites: {e}"
            )),
            None => Ok(changed),
        }
    }

    /// Sends out links a re-check rewrote, each as `(old, new)`, as an update is: Prolog gets
    /// the old link as a removal and the new one as an addition (a pooled engine that only
    /// asserted the new one would hold both verdicts), each owner a `link-updated` event, and
    /// the flow vocabulary a consensus pass (a vote that now counts can complete a quorum).
    async fn publish_rewrites(
        &self,
        rewrites: Vec<(DecoratedLinkExpression, DecoratedLinkExpression)>,
    ) {
        if rewrites.is_empty() {
            return;
        }
        if touches_shape(
            rewrites
                .iter()
                .flat_map(|(old, new)| [&old.data, &new.data]),
        ) {
            self.clear_shape_cache();
        }
        let diff = rewrite_diff(&rewrites);
        self.update_prolog_engines(diff.clone()).await;
        self.schedule_flow_consensus_pass(&diff);
        let handle = self.persisted.snapshot();
        let recipients = super::event_recipients(&handle);
        for (old_link, new_link) in rewrites {
            super::publish_to_owners(
                Topic::LinkUpdated,
                recipients.clone(),
                PerspectiveLinkUpdatedEvent {
                    perspective_uuid: handle.uuid.clone(),
                    old_link,
                    new_link,
                },
            );
        }
    }

    /// Judges `stored` links again and rewrites each whose verdict or person changed;
    /// answers each rewritten link as `(as it was, as now stored)`. The rewrite holds
    /// `persist_lock` and first reads the link back: one a write removed (or rewrote) since
    /// the page was read is left as that write left it, not put back. The caller reads the
    /// stored people's logs back first ([`read_back_logs`]).
    async fn rejudge(
        &self,
        stored: Vec<DecoratedLinkExpression>,
    ) -> Result<Vec<(DecoratedLinkExpression, DecoratedLinkExpression)>, AnyError> {
        if stored.is_empty() {
            return Ok(vec![]);
        }
        let links: Vec<LinkExpression> = stored.iter().cloned().map(LinkExpression::from).collect();
        // Held until the last link below is judged.
        let _signers = crate::identity::prepare_link_signers(&links).await;
        let _persisting = self
            .persist_lock
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        let mut rewritten = Vec::new();
        for (before, link) in stored.into_iter().zip(&links) {
            // A link this store already counted was here before the revocation reached the
            // key map: the one order the executor knows. The store judges the same way.
            let entered = (before.verdict == Some(LinkVerdict::Valid)).then_some(false);
            let received_at = self.sparql_store.received_at(link)?;
            let now = link.check_entered(entered, received_at);
            if before.verdict.as_ref() == Some(&now.verdict) && before.person == now.person {
                continue;
            }
            // A link that counts stays counted while its signer's log is not known: no
            // `cantCheck` over a stored `valid`, and so no event for it. The store keeps it too.
            if !crate::identity::verdict::replaces(before.verdict.as_ref(), &now.verdict) {
                continue;
            }
            let held = self
                .sparql_store
                .query_links(
                    &EvalStop::none(),
                    Some(&link.data.source),
                    link.data.predicate.as_deref(),
                    Some(&link.data.target),
                    None,
                    None,
                    None,
                )?
                .into_iter()
                .any(|held| {
                    held.author == before.author
                        && held.timestamp == before.timestamp
                        && held.proof.signature == before.proof.signature
                        && held.verdict == before.verdict
                        && held.person == before.person
                });
            if !held {
                continue;
            }
            self.sparql_store.rejudge_link(link)?;
            let counts = now.verdict.counts();
            let mut after = before.clone();
            after.proof.valid = Some(counts);
            after.proof.invalid = Some(!counts);
            after.verdict = Some(now.verdict);
            after.person = now.person;
            rewritten.push((before, after));
        }
        Ok(rewritten)
    }

    /// Record the links of a diff into `changed_predicates`. A link without a
    /// predicate makes it `CheckAll` (check everything).
    async fn record_changed_predicates(&self, diff: &DecoratedPerspectiveDiff) {
        let mut changed = self.changed_predicates.lock().await;

        // If already CheckAll, it's sticky — nothing to do
        if matches!(*changed, ChangedPredicates::CheckAll) {
            return;
        }

        // Collect the diff's links; a predicate-less one means check everything.
        let writes =
            subscription_triggers::writes_of(diff.additions.iter().chain(diff.removals.iter()));

        let Some(writes) = writes else {
            *changed = ChangedPredicates::CheckAll;
            return;
        };
        match &mut *changed {
            ChangedPredicates::NoneRecorded => {
                *changed = ChangedPredicates::Specific(writes);
            }
            ChangedPredicates::Specific(existing) => existing.extend(writes),
            ChangedPredicates::CheckAll => unreachable!(),
        }
    }

    /// Record a write for the subscription and notification checks: queue a
    /// notification check, note the diff's predicates and flag the subscription
    /// check, then signal `completion_sender`. In Pooled Prolog mode it also
    /// brings the engine's facts up to date first.
    fn record_write(
        &self,
        diff: DecoratedPerspectiveDiff,
        completion_sender: Option<tokio::sync::oneshot::Sender<()>>,
    ) {
        let self_clone = self.clone();

        crate::rt::spawn(async move {
            // In Disabled, Simple, or SdnaOnly mode, just trigger subscription checks
            // (Pooled mode prolog updates don't apply - run_query_all only works in Pooled mode)
            if PROLOG_MODE == PrologMode::Disabled
                || PROLOG_MODE == PrologMode::Simple
                || PROLOG_MODE == PrologMode::SdnaOnly
            {
                // Trigger notification and subscription checks
                self_clone.request_notification_check();
                self_clone.record_changed_predicates(&diff).await;
                self_clone
                    .trigger_subscription_check
                    .store(true, Ordering::Release);

                // NOTE: pubsub_publish_diff is NOT called here.
                // The synchronous caller (add_link_expression / link_mutations /
                // diff_from_link_language) already published the same diff to
                // link-added/-removed/-updated *before* spawning us.
                // Republishing here delivered every link event TWICE to every
                // WS subscriber (confirmed 2.0× delivery ratio in wind-tunnel
                // S9) which doubled broadcast cost and was a UI/subscription
                // re-evaluation footgun. Subscription re-evaluation is already
                // gated by `trigger_subscription_check` + changed_predicates.

                if let Some(sender) = completion_sender {
                    let _ = sender.send(());
                }
                return;
            }

            // Pooled mode: original full update logic
            //let spawn_start = std::time::Instant::now();
            //log::info!("🔧 PROLOG UPDATE: Starting prolog facts update task - {} add, {} rem",
            //    diff.additions.len(), diff.removals.len());

            //let ensure_pool_start = std::time::Instant::now();
            if let Err(e) = self_clone.ensure_prolog_engine_pool().await {
                log::error!("Error spawning Prolog engine pool: {:?}", e);
                if let Some(sender) = completion_sender {
                    let _ = sender.send(());
                }
                return;
            }
            //log::info!("🔧 PROLOG UPDATE: Engine pool ensured in {:?}", ensure_pool_start.elapsed());

            let uuid = self_clone.uuid.clone();

            //let analysis_start = std::time::Instant::now();
            let fact_rebuild_needed = !diff.removals.is_empty()
                || diff.additions.iter().any(|link| is_sdna_link(&link.data));
            //log::info!("🔧 PROLOG UPDATE: Analysis completed in {:?} - rebuild_needed: {}",
            //    analysis_start.elapsed(), fact_rebuild_needed);

            //let mutex_wait_start = std::time::Instant::now();
            //log::info!("🔧 PROLOG UPDATE: Waiting for prolog_update_mutex...");

            let did_update = if !fact_rebuild_needed {
                //log::info!("🔧 PROLOG UPDATE: Using FAST ASSERTION path");
                // For additions only, use assertions - acquire lock only during prolog operations
                //let assertions_start = std::time::Instant::now();
                let mut assertions: Vec<String> = Vec::new();
                for addition in &diff.additions {
                    assertions.push(generic_link_fact("assert_link_and_triple", addition));
                }
                //log::info!("🔧 PROLOG UPDATE: Built {} assertions in {:?}",
                //    assertions.len(), assertions_start.elapsed());

                //let service_start = std::time::Instant::now();
                let service = get_prolog_service().await;
                //log::info!("🔧 PROLOG UPDATE: Got prolog service in {:?}", service_start.elapsed());

                // Acquire write lock only for the prolog operation
                let _write_guard = self_clone.prolog_update_mutex.write().await;
                //log::info!("🔧 PROLOG UPDATE: Acquired prolog_update_mutex after {:?}", mutex_wait_start.elapsed());

                let query_start = crate::rt::time::Instant::now();
                let query = format!("{}.", assertions.join(","));
                //log::info!("🔧 PROLOG UPDATE: Running assertion query: {} chars", query.len());

                let service_clone = service.clone();
                let uuid_clone = uuid.clone();
                let query_clone = query.clone();
                crate::rt::spawn(async move {
                    if let Err(e) = service_clone
                        .run_query_all(notification_pool_name(&uuid_clone), query_clone)
                        .await
                    {
                        log::error!(
                            "Failed to update notification pool for perspective {}: {:?}",
                            uuid_clone,
                            e
                        );
                    }
                });

                match service.run_query_all(uuid, query).await {
                    Ok(()) => {
                        //log::info!("🔧 PROLOG UPDATE: Assertion query completed successfully in {:?}", query_start.elapsed());
                        true
                    }
                    Err(e) => {
                        log::error!(
                            "Error while running assertion query to update Prolog engine facts (took {:?}): {:?}", 
                            query_start.elapsed(), e
                        );
                        false
                    }
                }
            } else {
                //log::info!("🔧 PROLOG UPDATE: Using FULL REBUILD path");
                // For fact rebuild, acquire write lock for the entire operation
                let _write_guard = self_clone.prolog_update_mutex.write().await;
                //log::info!("🔧 PROLOG UPDATE: Acquired prolog_update_mutex after {:?}", mutex_wait_start.elapsed());

                let rebuild_start = crate::rt::time::Instant::now();
                match self_clone.update_prolog_engine_facts().await {
                    Ok(()) => {
                        log::trace!(
                            "🔧 PROLOG UPDATE: Full rebuild completed successfully in {:?}",
                            rebuild_start.elapsed()
                        );
                        true
                    }
                    Err(e) => {
                        log::error!(
                            "Error while updating Prolog engine facts (took {:?}): {:?}",
                            rebuild_start.elapsed(),
                            e
                        );
                        false
                    }
                }
            };

            if did_update {
                self_clone.record_changed_predicates(&diff).await;

                // NOTE: pubsub_publish_diff is NOT called here (Pooled mode).
                // Same reason as the Disabled/Simple/SdnaOnly branch above —
                // the synchronous caller already published this diff once.
                // Subscription re-evaluation runs from the trigger flags below.

                // Trigger notification and subscription checks after prolog facts are updated
                self_clone.request_notification_check();
                self_clone
                    .trigger_subscription_check
                    .store(true, Ordering::Release);
            }

            //log::info!("🔧 PROLOG UPDATE: Total prolog update task took {:?}", spawn_start.elapsed());

            // Signal completion through the oneshot channel if provided
            if let Some(sender) = completion_sender {
                let _ = sender.send(());
            }
        });
    }

    pub(crate) async fn calc_notification_trigger_matches(
        &self,
    ) -> Result<BTreeMap<Notification, Vec<serde_json::Value>>, AnyError> {
        let uuid = self.uuid.clone();

        let handle = self.persisted.snapshot();
        // No agent, no owner: nothing fires.
        let Some(main_agent_did) = AgentService::with_global_instance(|a| a.did.clone()) else {
            return Ok(BTreeMap::new());
        };
        let notifications = notifications_to_fire(
            crate::db_backend::db_backend().get_notifications()?,
            &handle,
            &main_agent_did,
        );
        //log::info!("🔔 NOTIFICATIONS: Found {} notifications for perspective {}", notifications.len(), uuid);

        //log::info!("🔔 NOTIFICATIONS: All triggers:\n{}", notifications.iter()
        //    .map(|n| n.trigger.clone())
        //    .collect::<Vec<String>>()
        //    .join("\n"));
        let mut result_map = BTreeMap::new();
        // Notifications with the same trigger share one query result.
        let mut trigger_cache: HashMap<String, Vec<serde_json::Value>> = HashMap::new();

        for n in notifications {
            //log::info!("🔔 NOTIFICATIONS: Processing notification for perspective {}: {}", uuid, n.trigger);
            let cache_key = n.trigger.clone();
            if let Some(cached_matches) = trigger_cache.get(&cache_key) {
                //log::info!("🔔 NOTIFICATIONS: Using cached matches for notification for perspective {}: {}", uuid, n.trigger);
                result_map.insert(n.clone(), cached_matches.clone());
            } else {
                //let query_start = std::time::Instant::now();
                //log::info!("🔔 NOTIFICATIONS: not cached - Querying notification for perspective {}", uuid);
                // One failing trigger must not silence the other notifications.
                let res = {
                    let query = n.trigger.clone();
                    let result_json = self.sparql_store.query(&EvalStop::none(), &query);
                    match result_json {
                        Ok(json) => serde_json::from_str::<Vec<serde_json::Value>>(&json)
                            .map_err(|e| anyhow::anyhow!(e)),
                        Err(e) => Err(e),
                    }
                };
                match res {
                    Ok(matches) => {
                        trigger_cache.insert(cache_key, matches.clone());
                        result_map.insert(n.clone(), matches);
                    }
                    Err(e) => {
                        log::error!(
                            "Failed to query notification for owner {} in perspective {}: {:?}. Query: {}. Skipping this notification.",
                            n.owner_did,
                            uuid,
                            e,
                            n.trigger
                        );
                        // Skip this notification but continue processing others
                    }
                }
                //log::info!("🔔 NOTIFICATIONS: Querying notification: {} - took {:?}", n.trigger, query_start.elapsed());
            }
        }

        Ok(result_map)
    }

    async fn notification_trigger_snapshot(
        &self,
    ) -> BTreeMap<Notification, Vec<serde_json::Value>> {
        self.calc_notification_trigger_matches()
            .await
            .unwrap_or_else(|e| {
                log::error!("Error trying to render notification matches: {:?}", e);
                BTreeMap::new()
            })
    }

    fn subtract_before_notification_matches(
        before: &BTreeMap<Notification, Vec<serde_json::Value>>,
        after: &BTreeMap<Notification, Vec<serde_json::Value>>,
    ) -> BTreeMap<Notification, Vec<serde_json::Value>> {
        after
            .iter()
            .filter_map(|(notification, after_matches)| {
                let new_matches: Vec<serde_json::Value> =
                    if let Some(before_matches) = before.get(notification) {
                        // Find matches that exist in "after" but not in "before"
                        after_matches
                            .iter()
                            .filter(|after_match| {
                                !before_matches
                                    .iter()
                                    .any(|before_match| before_match == *after_match)
                            })
                            .cloned()
                            .collect()
                    } else {
                        // No previous matches, so all current matches are new
                        after_matches.clone()
                    };

                if new_matches.is_empty() {
                    None
                } else {
                    Some((notification.clone(), new_matches))
                }
            })
            .collect()
    }

    pub(crate) async fn publish_notification_matches(
        uuid: String,
        match_map: BTreeMap<Notification, Vec<serde_json::Value>>,
    ) {
        for (notification, matches) in match_map {
            if !matches.is_empty() {
                // Convert matches to JSON string
                let trigger_match =
                    serde_json::to_string(&matches).unwrap_or_else(|_| "[]".to_string());

                let payload = NotificationTriggeredEvent {
                    perspective_uuid: uuid.clone(),
                    notification: TriggeredNotification {
                        notification: notification.view(),
                        perspective_id: uuid.clone(),
                        trigger_match,
                    },
                };

                let message = serde_json::to_string(&payload).unwrap();

                // The trigger matches and the webhook secret are the owner's: only the
                // notification owner's sessions receive it, not the perspective's co-owners.
                let owner = Audience::Dids(vec![notification.owner_did.clone()]);
                get_global_pubsub().await.publish_event(Event::new(
                    Topic::RuntimeNotificationTriggered,
                    owner,
                    &payload,
                ));

                if url::Url::parse(&notification.webhook_url).is_ok() {
                    log::info!(
                        "Notification webhook - posting to {:?}",
                        notification.webhook_url
                    );
                    let client = reqwest::Client::new();
                    let res = client
                        .post(&notification.webhook_url)
                        // The webhook is the credential's one receiver.
                        .bearer_auth(notification.webhook_auth.expose())
                        .header("Content-Type", "application/json")
                        .body(message.clone())
                        .send()
                        .await;
                    // Response body can be large / contain PII — debug only.
                    log::debug!("🪝 notification webhook response: {:?}", res);
                }
            }
        }
    }

    async fn update_prolog_engine_facts(&self) -> Result<(), AnyError> {
        // Get all required data before making service calls
        let (uuid, owner_did) = {
            let persisted_guard = self.persisted.snapshot();
            (
                persisted_guard.uuid.clone(),
                persisted_guard.get_primary_owner(),
            )
        };

        let all_links = self.get_links(&LinkQuery::default()).await?;

        let neighbourhood_author = {
            let persisted_guard = self.persisted.snapshot();
            persisted_guard
                .neighbourhood
                .as_ref()
                .map(|n| n.author.clone())
        };

        let service = get_prolog_service().await;
        service
            .update_perspective_links(
                uuid.clone(),
                "facts".to_string(),
                all_links.clone(),
                neighbourhood_author.clone(),
                owner_did.clone(),
            )
            .await?;
        let service_clone = service.clone();
        crate::rt::spawn(async move {
            let _ = service_clone
                .update_perspective_links(
                    notification_pool_name(&uuid),
                    "facts".to_string(),
                    all_links,
                    neighbourhood_author,
                    owner_did,
                )
                .await;
        });
        Ok(())
    }

    async fn no_link_language_error(&self) -> AnyError {
        let (uuid, state) = {
            let handle = self.persisted.snapshot();
            (handle.uuid.clone(), handle.state.clone())
        };
        anyhow!(
            "Perspective {} has no link language installed. State is: {:?}",
            uuid,
            state
        )
    }

    pub async fn others(&self) -> Result<Vec<String>, AnyError> {
        let link_language_clone = self.link_language.read().await.clone();
        let mut all_others = if let Some(mut link_language) = link_language_clone {
            link_language.others().await?
        } else {
            return Err(self.no_link_language_error().await);
        };

        // Add all perspective owners (which includes local managed users)
        let handle = self.persisted.snapshot();
        if let Some(owners) = &handle.owners {
            log::debug!("🔍 others() - Perspective owners: {:?}", owners);

            for owner_did in owners {
                if !all_others.contains(owner_did) {
                    log::debug!("✅ others() - Adding owner to others list: {}", owner_did);
                    all_others.push(owner_did.clone());
                }
            }
        }

        log::debug!("🔍 others() - Final others list: {:?}", all_others);
        Ok(all_others)
    }

    pub async fn has_telepresence_adapter(&self) -> bool {
        let link_language_clone = self.link_language.read().await.clone();
        if let Some(mut link_language) = link_language_clone {
            match link_language.has_telepresence_adapter().await {
                Ok(result) => result,
                Err(e) => {
                    log::error!("Error calling has_telepresence_adapter: {:?}", e);
                    false
                }
            }
        } else {
            false
        }
    }

    pub async fn online_agents(&self) -> Result<Vec<OnlineAgent>, AnyError> {
        // Remote peers via the link language's telepresence adapter (when one is
        // present — i.e. a real multi-executor neighbourhood). The language
        // runtime serves one call at a time, so the call is time-boxed: a
        // slow or stuck language call must not stall the roster. On timeout
        // or error the answer is that error: the remote agents are unknown,
        // and the co-located users alone would read as a roster without
        // them (`MeshManager.setRoster` drops every peer it does not list).
        let link_language_clone = self.link_language.read().await.clone();
        let has_link_language = link_language_clone.is_some();
        let remote = match link_language_clone {
            Some(mut link_language) => {
                match crate::rt::time::timeout(
                    ONLINE_AGENTS_LANGUAGE_TIMEOUT,
                    link_language.get_online_agents(),
                )
                .await
                {
                    Ok(result) => result,
                    Err(_) => Err(anyhow!(
                        "get_online_agents did not answer within {:?}",
                        ONLINE_AGENTS_LANGUAGE_TIMEOUT
                    )),
                }
            }
            None => Ok(Vec::new()),
        };
        // A remote multi-user node publishes its agents' statuses as one bundle;
        // `unpack` turns it back into one verified entry per agent.
        let mut agents: Vec<OnlineAgent> = match remote {
            Ok(remote_agents) => {
                let agents = hosted_status::unpack(remote_agents);
                if let Some(url) = self.persisted.load().shared_url.clone() {
                    for agent in &agents {
                        crate::sfu::config_store::saw_member(&url, &agent.did);
                    }
                }
                agents
            }
            Err(e) => {
                log::warn!(
                    "online_agents: the link-language call failed or timed out ({e}); the roster is unknown"
                );
                return Err(e);
            }
        };

        // Co-located multi-tenancy users: a neighbourhood's locally-managed
        // participants are "online" when they've hit any authed API within the
        // last-seen window — no Holochain round-trip needed. Mirrors
        // `send_signal`'s local re-routing so telepresence is transparent across
        // the multi-tenancy (one executor) vs. multi-executor boundary. This is
        // the presence source the auto-processor's `elect_author` reads. Their
        // status is the one each set here (see `hosted_status`), or empty.
        let handle = self.persisted.snapshot();
        if let Some(neighbourhood) = &handle.shared_url {
            let owners: Vec<String> = handle.owners.clone().unwrap_or_default();
            if !owners.is_empty() {
                for did in Self::recently_active_users() {
                    if owners.contains(&did) && !agents.iter().any(|a| a.did == did) {
                        let status =
                            hosted_status::status_of(neighbourhood, &did).unwrap_or_default();
                        agents.push(OnlineAgent { did, status });
                    }
                }
            }
        }

        // Stay strictly additive: preserve the historical "no telepresence
        // source" error whenever there's no link language AND we found no
        // locally-online managed users. Callers (notably the auto-processor
        // watcher) rely on that error to fall through to their claim-based path
        // rather than reading an empty set as "everyone is offline". A link
        // language that answered an empty set is a genuine "nobody online" and
        // stays `Ok(vec![])`.
        if agents.is_empty() && !has_link_language {
            return Err(self.no_link_language_error().await);
        }

        Ok(agents)
    }

    /// DIDs of managed users who are online by [`crate::presence::is_online`]:
    /// the same predicate and window as the supervisor that runs their loops,
    /// so a user is never "running" there yet absent from election here (#1070).
    fn recently_active_users() -> Vec<String> {
        let now = chrono::Utc::now().timestamp();
        crate::db_backend::db_backend()
            .list_users()
            .unwrap_or_default()
            .into_iter()
            .filter(|user| crate::presence::is_online(user.last_seen, now))
            .map(|user| user.did)
            .collect()
    }

    /// The online status `did` last set in this neighbourhood on this
    /// executor, if any.
    pub async fn online_status_of(&self, did: &str) -> Option<PerspectiveExpression> {
        let neighbourhood = self.persisted.load().shared_url.clone()?;
        hosted_status::status_of(&neighbourhood, did)
    }

    /// Set `status` as its author's online status in this neighbourhood.
    ///
    /// The link language holds one status for this whole node, shared by every
    /// user here who joined the neighbourhood. So the status is recorded per
    /// agent first, and the link language gets what [`hosted_status::to_publish`]
    /// builds from all of them (signed as `context`, the agent setting it).
    pub async fn set_online_status(
        &self,
        status: PerspectiveExpression,
        context: &AgentContext,
    ) -> Result<(), AnyError> {
        let link_language_clone = self.link_language.read().await.clone();
        let Some(mut link_language) = link_language_clone else {
            return Err(self.no_link_language_error().await);
        };
        let shared_url = self.persisted.load().shared_url.clone();
        let Some(neighbourhood) = shared_url else {
            return link_language.set_online_status(status).await;
        };
        hosted_status::record(&neighbourhood, &status);
        let main_agent_did = did_for_context(&AgentContext::main_agent())?;
        let active = Self::recently_active_users();
        let published = hosted_status::to_publish(
            &neighbourhood,
            &status,
            &main_agent_did,
            |did| did == main_agent_did || active.iter().any(|a| a == did),
            context,
        )?;
        link_language.set_online_status(published).await
    }

    pub async fn send_signal(
        &self,
        remote_agent_did: String,
        payload: PerspectiveExpression,
    ) -> Result<(), AnyError> {
        log::debug!(
            "🔔 SEND SIGNAL: Sending signal to remote agent {}",
            remote_agent_did
        );

        // A neighbourhood's owners are this executor's agents that joined it (or the main
        // agent for an unowned perspective): a signal to one of them is delivered here.
        let handle = self.persisted.snapshot();
        if handle.shared_url.is_some()
            && super::event_recipients(&handle).contains(&remote_agent_did)
        {
            log::debug!(
                "Routing signal locally to {} in neighbourhood {:?}",
                remote_agent_did,
                handle.shared_url
            );
            let mut signal = payload;
            signal.verify_own_signatures();
            super::publish_telepresence_signal(handle, signal, Some(remote_agent_did));
            return Ok(());
        }

        log::debug!(
            "🔔 SEND SIGNAL: Not a local user in this neighbourhood, sending through link language"
        );

        // If not a local user in this neighbourhood, send through link language
        let link_language_clone = self.link_language.read().await.clone();
        if let Some(mut link_language) = link_language_clone {
            log::debug!("🔔 SEND SIGNAL: Sending signal through link language");
            link_language.send_signal(remote_agent_did, payload).await
        } else {
            Err(self.no_link_language_error().await)
        }
    }

    pub async fn send_broadcast(
        &self,
        payload: PerspectiveExpression,
        loopback: bool,
    ) -> Result<(), AnyError> {
        // Phases for `[call-diag] event=broadcast.slow` (`call_diag::phase`).
        let mut mark = crate::rt::time::Instant::now();
        let mut phase = |name: &'static str| {
            let now = crate::rt::time::Instant::now();
            crate::call_diag::phase(name, now - mark);
            mark = now;
        };
        let current_perspective_handle = self.persisted.snapshot();
        phase("handle_snapshot");

        if loopback {
            // send back to all clients through neighbourhood signal subscription
            let mut payload_clone = payload.clone();
            payload_clone.verify_own_signatures();
            let self_clone = self.clone();
            crate::rt::spawn(async move {
                self_clone
                    .telepresence_signal_from_link_language(payload_clone, None)
                    .await;
            });
        }

        // Route the broadcast to every local agent that owns the neighbourhood (its
        // `event_recipients`), each copy naming that agent. The sender's own agent gets it
        // too, the main agent like any managed agent: its other clients (devices) must hear
        // it, and a client drops its own messages. With `loopback` every owner gets it twice.
        if current_perspective_handle.shared_url.is_some() {
            let mut signal = payload.clone();
            signal.verify_own_signatures();
            for recipient in super::event_recipients(&current_perspective_handle) {
                super::publish_telepresence_signal(
                    current_perspective_handle.clone(),
                    signal.clone(),
                    Some(recipient),
                );
            }
        }
        phase("local_delivery");

        // Remote members get the broadcast through the link language, off
        // this RPC's critical path: the language runtime serves one call at
        // a time, and a slow call there must not hold — or fail — a
        // broadcast. The send is queued and drained in the background, or
        // skipped when every member is local; only a full queue fails here.
        let link_language_clone = self.link_language.read().await.clone();
        phase("link_language_lock");
        if let Some(link_language) = link_language_clone {
            let queued = self.broadcast_remotely(
                link_language,
                payload,
                current_perspective_handle.shared_url.as_deref(),
            );
            phase("language");
            queued
        } else {
            Err(self.no_link_language_error().await)
        }
    }

    /// Tell the link language this executor's owners, after a join added one.
    /// Reads them itself: a list the caller read could be older than one
    /// another registration has already sent.
    pub async fn update_local_agents(&self) {
        let link_language_clone = self.link_language.read().await.clone();
        if let Some(mut link_language) = link_language_clone {
            self.register_local_agents(&mut link_language, None).await;
        } else {
            log::warn!("Cannot update local agents: link language not initialized");
        }
    }

    pub async fn execute_commands(
        &mut self,
        commands: Vec<Command>,
        expression: String,
        parameters: Vec<Parameter>,
        batch_id: Option<String>,
        context: &AgentContext,
    ) -> Result<(), AnyError> {
        //let execute_start = std::time::Instant::now();
        //log::info!("⚙️ EXECUTE COMMANDS: Starting execution of {} commands for expression '{}', batch_id: {:?}",
        //    commands.len(), expression, batch_id);

        // Language interactions are made by `interaction_commands` before a
        // command list gets here. Refuse one before any command of the list
        // writes (or stages) a link.
        if commands.iter().any(|c| c.action == Action::Interact) {
            return Err(anyhow!(
                "an interaction command cannot run through executeCommands: write the instance \
                 through its class instead"
            ));
        }

        let jsvalue_to_string = |value: &Value| -> String {
            match value {
                serde_json::Value::String(s) => s.clone(),
                _ => value.to_string(),
            }
        };

        let replace_this = |input: Option<String>| -> Option<String> {
            if Some(String::from("this")) == input {
                Some(expression.clone())
            } else {
                input
            }
        };

        // Single-pass substitution.
        //
        // The previous implementation did a sequential `String::replace`
        // for each parameter in order, which cascaded: a replacement's
        // output could contain another parameter's name and get
        // re-substituted in the next iteration, silently corrupting data
        // whenever a user-provided value happened to match a later
        // parameter name. It was also order-dependent for parameters
        // whose names were prefixes of each other.
        //
        // Instead, scan the input once left-to-right. At each position,
        // try each parameter name (longest first, so that e.g. "foo_bar"
        // wins over "foo" when both exist) and if one matches, emit its
        // value and skip past the name without re-scanning the emitted
        // text. Otherwise advance one UTF-8 character.
        let mut sorted_params: Vec<&Parameter> = parameters.iter().collect();
        sorted_params.sort_by_key(|p| std::cmp::Reverse(p.name.len()));
        let replace_parameters = |input: Option<String>| -> Option<String> {
            let input = input?;
            if sorted_params.is_empty() {
                return Some(input);
            }
            let mut output = String::with_capacity(input.len());
            let bytes = input.as_bytes();
            let mut i = 0;
            while i < bytes.len() {
                let mut matched = false;
                for p in &sorted_params {
                    if p.name.is_empty() {
                        continue;
                    }
                    let name_bytes = p.name.as_bytes();
                    if bytes[i..].starts_with(name_bytes) {
                        output.push_str(&jsvalue_to_string(&p.value));
                        i += name_bytes.len();
                        matched = true;
                        break;
                    }
                }
                if !matched {
                    let ch_len = input[i..].chars().next().map(|c| c.len_utf8()).unwrap_or(1);
                    output.push_str(&input[i..i + ch_len]);
                    i += ch_len;
                }
            }
            Some(output)
        };

        for command in commands.iter() {
            //let command_start = std::time::Instant::now();
            //log::info!("⚙️ EXECUTE COMMANDS: Processing command {}/{}: {:?}", i + 1, commands.len(), command.action);

            let source = replace_this(replace_parameters(command.source.clone()))
                .ok_or_else(|| anyhow!("Source cannot be None"))?;
            let predicate = replace_this(replace_parameters(command.predicate.clone()));
            let target = (replace_parameters(command.target.clone()))
                .ok_or_else(|| anyhow!("Target cannot be None"))?;
            let local = command.local.unwrap_or(false);
            let status = if local {
                LinkStatus::Local
            } else {
                LinkStatus::Shared
            };

            match command.action {
                Action::Interact => {
                    // Refused before the loop.
                    return Err(anyhow!(
                        "internal: interaction command reached execute_commands"
                    ));
                }
                Action::AddLink => {
                    // Expand once, before the ordering entry is built. `add_link`
                    // expands again when it signs, and a short spelling
                    // (`rdfs:Class`) would otherwise be a different item from
                    // the member that gets stored.
                    let Link {
                        source,
                        predicate,
                        target,
                    } = prefixes::expand_link(Link {
                        source,
                        predicate,
                        target,
                    });
                    // `addLink` is how `addChild` writes one member. It has no
                    // array to diff, so without an entry here the member is
                    // unpositioned and a getter-backed read keeps SPARQL order.
                    // The entries are computed before any of these links are
                    // stored, from members already committed or staged in this
                    // batch, and the member link goes in with every ordering
                    // entry, under one status.
                    let order_links = match predicate.as_deref() {
                        Some(pred) => {
                            self.collection_append_link(
                                &source,
                                pred,
                                &target,
                                batch_id.as_deref(),
                                &status,
                            )
                            .await?
                        }
                        None => Vec::new(),
                    };
                    if order_links.is_empty() {
                        self.add_link(
                            Link {
                                source,
                                predicate,
                                target,
                            },
                            status,
                            batch_id.clone(),
                            context,
                        )
                        .await?;
                    } else {
                        let mut links = vec![Link {
                            source,
                            predicate,
                            target,
                        }];
                        links.extend(order_links);
                        self.add_links(links, status, batch_id.clone(), context)
                            .await?;
                    }
                }
                Action::RemoveLink => {
                    let remove_source = source.clone();
                    let remove_predicate = predicate.clone();
                    let remove_target = if target == "*" { None } else { Some(target) };
                    let link_expressions = self
                        .get_links(&LinkQuery {
                            source: Some(remove_source.clone()),
                            predicate: remove_predicate.clone(),
                            target: remove_target.clone(),
                            from_date: None,
                            until_date: None,
                            limit: None,
                            include_unverified: None,
                        })
                        .await?;
                    // A clear (`*`) read all there was; one named target read only that one.
                    if remove_target.is_none() {
                        self.record_read(
                            &batch_id,
                            &remove_source,
                            &remove_predicate,
                            &link_expressions,
                        )
                        .await;
                    }
                    for link_expression in link_expressions {
                        self.remove_link(link_expression.into(), batch_id.clone())
                            .await?;
                    }
                    // Also prune matching links from pending batch additions
                    if let Some(ref bid) = batch_id {
                        let mut batches = self.batch_store.write().await;
                        if let Some(batch) = batches.get_mut(bid) {
                            batch.diff.additions.retain(|link_expr| {
                                let source_match = link_expr.data.source == remove_source;
                                let pred_match = remove_predicate.is_none()
                                    || link_expr.data.predicate == remove_predicate;
                                let target_match = remove_target.is_none()
                                    || link_expr.data.target
                                        == remove_target.as_deref().unwrap_or("");
                                !(source_match && pred_match && target_match)
                            });
                        }
                    }
                }
                Action::SetSingleTarget => {
                    if predicate.is_none() {
                        log::error!(
                            "SetSingleTarget actions with no predicate are not allowed. Skipping."
                        );
                        continue;
                    }
                    // Remove matching persisted links
                    let link_expressions = self
                        .get_links(&LinkQuery {
                            source: Some(source.clone()),
                            predicate: predicate.clone(),
                            target: None,
                            from_date: None,
                            until_date: None,
                            limit: None,
                            include_unverified: None,
                        })
                        .await?;
                    self.record_read(&batch_id, &source, &predicate, &link_expressions)
                        .await;
                    for link_expression in link_expressions {
                        self.remove_link(link_expression.into(), batch_id.clone())
                            .await?;
                    }
                    // Also prune matching links from pending batch additions so
                    // that a previous add in the same batch doesn't survive and
                    // create a duplicate (e.g. save+update in one transaction).
                    if let Some(ref bid) = batch_id {
                        let mut batches = self.batch_store.write().await;
                        if let Some(batch) = batches.get_mut(bid) {
                            batch.diff.additions.retain(|link_expr| {
                                !(link_expr.data.source == source
                                    && link_expr.data.predicate == predicate)
                            });
                        }
                    }
                    self.add_link(
                        Link {
                            source,
                            predicate,
                            target,
                        },
                        status,
                        batch_id.clone(),
                        context,
                    )
                    .await?;
                }
                Action::CollectionSetter => {
                    // Diff, rather than delete-everything-then-re-add.
                    //
                    // The old pattern made a one-item change to a 100-item
                    // collection cost 100 removals and 101 additions, every one
                    // of them signed and synced. It also restamped every link,
                    // which is what today's ordering silently depends on — so
                    // the diff and the ordering below have to arrive together or
                    // every existing ordered collection scrambles on its next
                    // save.
                    let persisted = self
                        .get_links(&LinkQuery {
                            source: Some(source.clone()),
                            predicate: predicate.clone(),
                            target: None,
                            from_date: None,
                            until_date: None,
                            limit: None,
                            include_unverified: None,
                        })
                        .await?;
                    self.record_read(&batch_id, &source, &predicate, &persisted)
                        .await;

                    let desired: Vec<String> = parameters
                        .iter()
                        .map(|p| jsvalue_to_string(&p.value))
                        .collect();
                    let desired_set: std::collections::HashSet<&str> =
                        desired.iter().map(|s| s.as_str()).collect();

                    // Reconcile with what this batch has already staged for the
                    // relation, before staging anything more.
                    //
                    //   - an addition for a member now going away is dropped, so
                    //     a save+update in one transaction cannot leave a
                    //     duplicate behind;
                    //   - a removal for a member that is wanted again is
                    //     cancelled. `[A] → [B] → [A, B]` in one batch should
                    //     leave A's original link alone, not remove it and
                    //     re-add it under a fresh signature and timestamp —
                    //     restamping is exactly what this diff exists to stop.
                    //
                    // `already_removed` is read after that cancellation so the
                    // loop below does not stage a second removal for a member
                    // this batch has already let go: the store still lists it
                    // until commit.
                    let mut already_removed: std::collections::HashSet<String> =
                        std::collections::HashSet::new();
                    if let Some(ref bid) = batch_id {
                        let mut batches = self.batch_store.write().await;
                        if let Some(batch) = batches.get_mut(bid) {
                            let mine = |l: &Link| l.source == source && l.predicate == predicate;
                            batch.diff.additions.retain(|link_expr| {
                                !mine(&link_expr.data)
                                    || desired_set.contains(link_expr.data.target.as_str())
                            });
                            batch.diff.removals.retain(|link_expr| {
                                !mine(&link_expr.data)
                                    || !desired_set.contains(link_expr.data.target.as_str())
                            });
                            already_removed = batch
                                .diff
                                .removals
                                .iter()
                                .filter(|l| mine(&l.data))
                                .map(|l| l.data.target.clone())
                                .collect();
                        }
                    }

                    // Only a persisted link can be removed. A member that exists
                    // solely as a pending addition leaves by being pruned above,
                    // not by a removal of something the store has never seen.
                    for link in &persisted {
                        if !desired_set.contains(link.data.target.as_str())
                            && !already_removed.contains(&link.data.target)
                        {
                            self.remove_link(link.clone().into(), batch_id.clone())
                                .await?;
                        }
                    }

                    // Membership as this batch would leave it. A second save on
                    // the same relation in one batch has to see the first one's
                    // staged additions, or it re-adds every one of them — the
                    // store will not show them until commit.
                    let existing = self
                        .links_including_batch(
                            persisted,
                            &source,
                            predicate.as_deref(),
                            batch_id.as_deref(),
                        )
                        .await;

                    // What the collection holds now, with each member's earliest
                    // link timestamp — the ordering module's membership input.
                    // One pass records whether any counting link of a target is
                    // not Local. The chain check below is then O(members), and
                    // a target that has both a Local and a Shared link stays in
                    // a Shared chain. The first link still supplies the timestamp.
                    let not_local = member_not_local(&existing, true);
                    let mut current_members: Vec<(String, String)> = Vec::new();
                    let mut existing_targets: std::collections::HashSet<String> =
                        std::collections::HashSet::new();
                    for link in &existing {
                        // Membership is what a model read counts: a link whose
                        // stored verdict does not count cannot keep a member
                        // from being set. A Local link still counts here, so
                        // the setter does not write it again as Shared.
                        if link.proof.valid != Some(true) {
                            continue;
                        }
                        if !existing_targets.insert(link.data.target.clone()) {
                            continue;
                        }
                        if ordering_target_in_chain(
                            &status,
                            not_local.get(&link.data.target).copied(),
                        ) {
                            current_members
                                .push((link.data.target.clone(), link.timestamp.clone()));
                        }
                    }

                    let new_links: Vec<Link> = desired
                        .iter()
                        .filter(|t| !existing_targets.contains(*t))
                        .map(|t| Link {
                            source: source.clone(),
                            predicate: predicate.clone(),
                            target: t.clone(),
                        })
                        .collect();
                    if !new_links.is_empty() {
                        self.add_links(new_links, status.clone(), batch_id.clone(), context)
                            .await?;
                    }

                    if let Some(ref pred) = predicate {
                        // The entries carry `status`. Drop a target whose links
                        // are all Local from a Shared desired order, or the
                        // diff names it as `after`. A target with any Shared
                        // link stays. A target this write is adding is absent
                        // from the map and stays too.
                        let order_desired: Vec<String> = desired
                            .iter()
                            .filter(|target| {
                                ordering_target_in_chain(
                                    &status,
                                    not_local.get(target.as_str()).copied(),
                                )
                            })
                            .cloned()
                            .collect();
                        self.apply_collection_ordering(
                            &source,
                            pred,
                            &current_members,
                            &order_desired,
                            false,
                            status,
                            batch_id.clone(),
                            context,
                        )
                        .await?;
                    }
                }
            }

            //log::info!("⚙️ EXECUTE COMMANDS: Command {} completed in {:?}", i + 1, command_start.elapsed());
        }

        //log::info!("⚙️ EXECUTE COMMANDS: All {} commands executed in {:?}", commands.len(), execute_start.elapsed());
        Ok(())
    }

    async fn subject_class_option_to_class_name(
        &mut self,
        subject_class: SubjectClassOption,
        _context: &AgentContext,
    ) -> Result<String, AnyError> {
        //let method_start = std::time::Instant::now();
        //log::info!("🔍 SUBJECT CLASS: Starting class name resolution...");

        Ok(if let Some(class_name) = subject_class.class_name {
            class_name
        } else {
            return Err(anyhow!(
                "SubjectClassOption requires `className` to be set. Query-based lookup has been removed; resolve the class name client-side."
            ));
        })
    }

    /// Parse actions JSON from a literal target (format: "literal:string:{json}" or legacy "literal://string:{json}")
    fn parse_actions_from_literal(target: &str) -> Result<Vec<Command>, AnyError> {
        let json_str = if let Some(rest) = target.strip_prefix("literal://string:") {
            rest
        } else if let Some(rest) = target.strip_prefix("literal:string:") {
            rest
        } else {
            return Err(anyhow!("Invalid literal format: {}", target));
        };
        // Decode URL-encoded characters if present
        let decoded = urlencoding::decode(json_str)
            .map(|s| s.to_string())
            .unwrap_or_else(|_| json_str.to_string());
        serde_json::from_str(&decoded)
            .map_err(|e| anyhow!("Failed to parse actions JSON: {} - input: {}", e, decoded))
    }

    /// Get actions from SHACL links for a shape-level predicate (constructor/destructor)
    async fn get_shape_actions_from_shacl(
        &self,
        class_name: &str,
        predicate: &str,
    ) -> Result<Option<Vec<Command>>, AnyError> {
        let Some(class) = find_class(&self.sparql_store, class_name)? else {
            return Ok(None);
        };
        self.first_target(&class.shape_uri, predicate)?
            .map(|target| Self::parse_actions_from_literal(&target))
            .transpose()
    }

    /// The least target of `source`'s links with `predicate`: one answer
    /// whatever order the store yields them in.
    fn first_target(&self, source: &str, predicate: &str) -> Result<Option<String>, AnyError> {
        Ok(self
            .sparql_store
            .query_links(
                &EvalStop::none(),
                Some(source),
                Some(predicate),
                None,
                None,
                None,
                None,
            )?
            .into_iter()
            // Only a link that counts defines an action — the same
            // `proof.valid == Some(true)` cut every schema reader makes. A
            // definition link a peer sent whose verdict does not count must
            // not decide what an authorised write runs.
            .filter(|l| l.counts())
            .map(|l| l.data.target)
            .min())
    }

    /// The shape node of `class_name`'s property `property`: the one its
    /// shape lists under `http://www.w3.org/ns/shacl#property` with that name.
    fn property_node(&self, class_name: &str, property: &str) -> Result<Option<String>, AnyError> {
        let Some(class) = find_class(&self.sparql_store, class_name)? else {
            return Ok(None);
        };
        Ok(self
            .sparql_store
            .query_links(
                &EvalStop::none(),
                Some(&class.shape_uri),
                Some("http://www.w3.org/ns/shacl#property"),
                None,
                None,
                None,
                None,
            )?
            .into_iter()
            .filter(|l| l.counts())
            .map(|l| l.data.target)
            .filter(|node| property_node_name(&class.target_class, node) == property)
            .min())
    }

    /// Get actions from SHACL links for a property-level predicate (setter/adder/remover)
    async fn get_property_actions_from_shacl(
        &self,
        class_name: &str,
        property: &str,
        predicate: &str,
    ) -> Result<Option<Vec<Command>>, AnyError> {
        let Some(node) = self.property_node(class_name, property)? else {
            return Ok(None);
        };
        self.first_target(&node, predicate)?
            .map(|target| Self::parse_actions_from_literal(&target))
            .transpose()
    }

    /// Get the resolve language address (`ad4m://resolveLanguage`) for a property.
    ///
    /// This is the sole selector of storage mode:
    ///   - `None`             → deterministic typed literal (POS-index
    ///     fast path — the default for a plain
    ///     `@Property()`).
    ///   - `Some("literal")`  → signed envelope on the built-in literal
    ///     language (per-value provenance, e.g.
    ///     Flux message bodies).
    ///   - `Some(<addr>)`     → `expression_create` on that custom
    ///     language.
    pub async fn get_resolve_language_from_shacl(
        &self,
        class_name: &str,
        property: &str,
    ) -> Result<Option<String>, AnyError> {
        // Property metadata counts only when its link does — `first_target`
        // and `property_node` make the same cut as the action readers above.
        let Some(node) = self.property_node(class_name, property)? else {
            return Ok(None);
        };
        if let Some(target) = self.first_target(&node, "ad4m://resolveLanguage")? {
            // Extract value from literal:string:{value} or legacy literal://string:{value}
            let encoded_value = if let Some(rest) = target.strip_prefix("literal://string:") {
                rest
            } else if let Some(rest) = target.strip_prefix("literal:string:") {
                rest
            } else {
                return Ok(Some(target.clone()));
            };
            let decoded = urlencoding::decode(encoded_value)
                .map_err(|e| anyhow!("Failed to decode resolve language value: {}", e))?;
            return Ok(Some(decoded.to_string()));
        }

        Ok(None)
    }

    async fn get_constructor_actions(&self, class_name: &str) -> Result<Vec<Command>, AnyError> {
        self.get_shape_actions_from_shacl(class_name, "ad4m://constructor")
            .await?
            .ok_or(anyhow!(
                "No SHACL constructor found for class: {}. Ensure the class has SHACL definitions.",
                class_name
            ))
    }

    /// The actions that set `property`: its `ad4m://setter`, else, for a relation or
    /// collection whose adder only appends links, a `collectionSetter` on each predicate the
    /// adder appends to (the SDK's relation decorators declare an adder and a remover, never a
    /// setter). A property that is neither has none.
    pub(crate) async fn get_property_setter_actions(
        &self,
        class_name: &str,
        property: &str,
    ) -> Result<Option<Vec<Command>>, AnyError> {
        self.actions_for(class_name, property, abstract_classes::Op::Set, true)
            .await
    }

    pub async fn resolve_property_value(
        &self,
        class_name: &str,
        property: &str,
        value: &serde_json::Value,
        context: &AgentContext,
    ) -> Result<String, AnyError> {
        let resolve_language = self
            .get_resolve_language_from_shacl(class_name, property)
            .await?;

        // Storage mode derives entirely from `resolveLanguage`:
        //   - unset            → deterministic typed literal (fast path)
        //   - Some("literal")  → signed envelope on the literal language
        //   - Some(<addr>)     → expression_create on that custom language
        if let Some(lang) = resolve_language.as_deref() {
            if lang != "literal" {
                let controller = crate::languages::LanguageController::global_instance();
                let agent_context = context.clone();
                return match controller
                    .expression_create(lang, value.clone(), &agent_context)
                    .await
                {
                    Ok(url) => Ok(url),
                    Err(e) => {
                        log::warn!("Failed to create expression on {}: {}", lang, e);
                        Ok(value.to_string())
                    }
                };
            }
        }

        // Literal-language storage. The property explicitly opts into the
        // signed-envelope path via `resolveLanguage:"literal"` (per-value
        // provenance, e.g. Flux message bodies); otherwise (resolveLanguage
        // unset) the value is stored as a deterministic literal: IRI.
        let envelope = resolve_language.as_deref() == Some("literal");

        if envelope {
            let controller = crate::languages::LanguageController::global_instance();
            let agent_context = context.clone();
            match controller
                .expression_create("literal", value.clone(), &agent_context)
                .await
            {
                Ok(url) => Ok(url),
                Err(e) => {
                    log::warn!("Failed to create expression on literal: {}", e);
                    Err(anyhow!("Failed to create literal expression: {}", e))
                }
            }
        } else {
            let uri = match value {
                serde_json::Value::String(s) => {
                    // If the value is already a well-formed absolute IRI, store it as a
                    // raw NamedNode target. Otherwise wrap it in a `literal:string:*`
                    // URI so link targets are always valid IRIs and stay round-trippable
                    // through the query side. The predicate is shared with
                    // `model_query::utils::looks_like_absolute_iri` — see
                    // `is_safe_iri_target` for why they MUST agree.
                    if is_safe_iri_target(s) {
                        s.clone()
                    } else {
                        Literal::from_string(s.clone())
                            .to_url()
                            .map_err(|e| anyhow!("Failed to encode string as literal URI: {}", e))?
                    }
                }
                serde_json::Value::Number(n) => {
                    if let Some(f) = n.as_f64() {
                        Literal::from_number(f)
                            .to_url()
                            .map_err(|e| anyhow!("Failed to encode number as literal URI: {}", e))?
                    } else {
                        Literal::from_string(value.to_string())
                            .to_url()
                            .map_err(|e| anyhow!("Failed to encode number as literal URI: {}", e))?
                    }
                }
                // Booleans become deterministic `literal:boolean:` IRIs, matching
                // the TS `valueToLiteralIri` / `Literal` encoding. The storage
                // layer turns these into typed `xsd:boolean` terms for indexed
                // WHERE matching, and the read path decodes them back to a JSON
                // bool. The Rust `Literal` helper has no boolean variant, so we
                // format the wire form directly.
                serde_json::Value::Bool(b) => format!("literal:boolean:{b}"),
                // Objects / arrays become deterministic `literal:json:` IRIs so
                // they round-trip back to JSON values rather than being stored
                // as raw `value.to_string()` targets (which the storage layer
                // would keep as opaque NamedNode IRIs and read back as strings).
                serde_json::Value::Array(_) | serde_json::Value::Object(_) => {
                    Literal::from_json(value.clone())
                        .to_url()
                        .map_err(|e| anyhow!("Failed to encode JSON as literal URI: {}", e))?
                }
                serde_json::Value::Null => value.to_string(),
            };
            Ok(uri)
        }
    }

    /// Mint a new instance of a subject class at `expression_address`: runs
    /// the class's `ad4m://constructor` actions merged with the
    /// `ad4m://setter` actions for every property in `initial_values`.
    ///
    /// Value encoding per property:
    ///   - scalars (string / number / bool) become deterministic typed
    ///     literals, unless the property opts into a `resolveLanguage`
    ///     (see [`Self::resolve_property_value`]);
    ///   - a JSON **array on a collection property** — one whose setter
    ///     actions are all `addLink` — is expanded into one setter run per
    ///     element, landing as N links in the same batch;
    ///   - any other array or object is stored as a single `literal:json:`
    ///     value (a scalar property may legitimately hold a JSON blob).
    ///
    /// Properties with no declared setter are skipped with a warning.
    ///
    /// The class-side half of a create, behind `instances::create`: it runs after that
    /// function has validated the values. Call [`super::instances::create`] instead.
    pub(crate) async fn create_subject_raw(
        &mut self,
        subject_class: SubjectClassOption,
        expression_address: String,
        initial_values: Option<serde_json::Value>,
        batch_id: Option<String>,
        context: &AgentContext,
    ) -> Result<Option<String>, AnyError> {
        //let create_start = std::time::Instant::now();
        //log::info!("🎯 CREATE SUBJECT: Starting create_subject for expression '{}' - batch_id: {:?}",
        //    expression_address, batch_id);

        //let class_name_start = std::time::Instant::now();
        let class_name = self
            .subject_class_option_to_class_name(subject_class, context)
            .await?;
        //log::info!("🎯 CREATE SUBJECT: Got class name '{}' in {:?}", class_name, class_name_start.elapsed());
        self.refuse_abstract_create(&class_name)?;
        // A hard-wired class (a flow run, an auto-processor) is the
        // executor's to register: the first instance written registers it.
        super::hardwired_class::ensure_before_write(self, &class_name, context).await?;

        //let constructor_start = std::time::Instant::now();
        let mut commands = self.get_constructor_actions(&class_name).await?;
        //log::info!("🎯 CREATE SUBJECT: Got {} constructor actions in {:?}",
        //    commands.len(), constructor_start.elapsed());
        // A constructor that is a language interaction mints the record
        // there; its answer names the instance (design §3.3).
        if commands.iter().any(|c| c.action == Action::Interact) {
            return self
                .create_through_language_interaction(
                    &class_name,
                    commands,
                    initial_values,
                    batch_id,
                    context,
                )
                .await;
        }
        // Each `collectionSetter`, run after the merged commands with the
        // members as its parameters (as in `update_subject`).
        let mut collection_runs = Vec::new();
        let mut interaction_groups: BTreeMap<
            (String, String),
            interaction_commands::LanguageInteractionGroup,
        > = BTreeMap::new();

        // Handle initial values if provided
        if let Some(serde_json::Value::Object(obj)) = initial_values {
            //log::info!("🎯 CREATE SUBJECT: Processing initial values...");

            {
                let mut link_setters = Vec::new();
                for (prop, value) in obj.iter() {
                    //let prop_start = std::time::Instant::now();
                    if let Some(setter_commands) =
                        self.get_property_setter_actions(&class_name, prop).await?
                    {
                        // An `interact` setter is invoked, not written — as in
                        // `update_subject`, grouped per interaction and
                        // run before the constructor's links.
                        let where_ = format!("{class_name}.{prop}");
                        let (interact_commands, setter_commands) =
                            Self::partition_actions(setter_commands, &where_)?;
                        for command in &interact_commands {
                            let mut one = serde_json::Map::new();
                            one.insert(prop.clone(), value.clone());
                            Self::group_language_interaction(
                                &mut interaction_groups,
                                command,
                                Some(&expression_address),
                                one,
                                &where_,
                            )?;
                        }
                        link_setters.push((prop, setter_commands, value));
                    } else {
                        /*
                           A value was supplied for a property with no `ad4m://setter`, and until now
                           that was silently dropped.

                           Silent is the wrong default here: from the caller's side the write
                           succeeds — the instance is minted, every other property lands, no error is
                           returned — and the omission only surfaces much later as whatever reads the
                           instance back deciding it is malformed. Tracing one of those means working
                           backwards from a reader to a writer that never complained.

                           Warn rather than fail, because dropping an unknown key is legitimate: a
                           caller may pass a superset of what a class declares. What is not
                           legitimate is doing it without saying so.
                        */
                        log::warn!(
                            "create_subject: class `{}` declares no setter for property `{}` — \
                             the supplied value was NOT written",
                            class_name,
                            prop
                        );
                    }
                }
                if !interaction_groups.is_empty() {
                    Self::check_language_interaction_admission(batch_id.as_deref())?;
                }
                for (prop, setter_commands, value) in link_setters {
                    let (collection, setter_commands): (Vec<_>, Vec<_>) = setter_commands
                        .into_iter()
                        .partition(|c| c.action == Action::CollectionSetter);
                    if !collection.is_empty() {
                        collection_runs.extend(
                            self.collection_setter_runs(
                                &class_name,
                                prop,
                                collection,
                                value,
                                context,
                            )
                            .await?,
                        );
                    }
                    if setter_commands.is_empty() {
                        continue;
                    }
                    // An array value on a collection whose setter actions are all
                    // `addLink` is a collection write: one setter execution per
                    // element, accumulating N links. Everywhere else an array
                    // stays a single `literal:json:` value (a scalar property may
                    // legitimately hold a JSON blob): expanding over a
                    // `setSingleTarget` setter would run last-element-wins and
                    // silently drop the rest, and over an `addLink` setter of a
                    // single-valued property it would write more than one value.
                    let expand_collection = matches!(value, serde_json::Value::Array(_))
                        && self
                            .get_shape(&class_name)?
                            .properties
                            .iter()
                            .any(|p| p.name == *prop && p.is_collection)
                        && setter_commands.iter().all(|c| c.action == Action::AddLink);
                    let elements: Vec<serde_json::Value> = match (expand_collection, value) {
                        (true, serde_json::Value::Array(items)) => items.clone(),
                        _ => vec![value.clone()],
                    };

                    for (idx, element) in elements.iter().enumerate() {
                        let target_value = self
                            .resolve_property_value(&class_name, prop, element, context)
                            .await?;

                        //log::info!("🎯 CREATE SUBJECT: Property '{}' setter resolved in {:?}",
                        //    prop, prop_start.elapsed());

                        // Compare predicates between setter and constructor commands.
                        // Only the first element may overwrite a constructor
                        // placeholder; every further collection element must append,
                        // or they would all collapse onto the same command.
                        for setter_cmd in setter_commands.iter() {
                            let mut overwritten = false;
                            if idx == 0 {
                                if let Some(setter_pred) = &setter_cmd.predicate {
                                    for cmd in commands.iter_mut() {
                                        if let Some(pred) = &cmd.predicate {
                                            if pred == setter_pred {
                                                cmd.target = Some(target_value.clone());
                                                // The constructor command survives this
                                                // merge, only its target is replaced — so
                                                // without carrying the setter's `local`
                                                // across, a property whose setter writes
                                                // Local links would be written Shared at
                                                // creation and Local on every later
                                                // update: the same property with two
                                                // different statuses depending on when it
                                                // was written. The setter is the
                                                // authority for how its own predicate is
                                                // stored.
                                                if setter_cmd.local.is_some() {
                                                    cmd.local = setter_cmd.local;
                                                }
                                                overwritten = true;
                                                break;
                                            }
                                        }
                                    }
                                }
                            }
                            if !overwritten {
                                commands.push(Command {
                                    target: Some(target_value.clone()),
                                    ..setter_cmd.clone()
                                });
                            }
                        }
                    }
                }
            }
        }

        //let execute_start = std::time::Instant::now();
        //log::info!("🎯 CREATE SUBJECT: Executing {} commands...", commands.len());
        // The interactions run before the constructor's links, outside any batch.
        let interactions: Vec<interaction_commands::LanguageInteractionRun> = interaction_groups
            .into_values()
            .map(interaction_commands::LanguageInteractionGroup::into_run)
            .collect();
        self.run_interaction_commands(&interactions, batch_id.as_deref(), context)
            .await?;
        // Execute the merged commands, then each collection setter
        let mut runs = vec![abstract_classes::Run {
            commands,
            parameters: vec![],
        }];
        runs.extend(collection_runs);
        self.execute_runs(runs, expression_address, batch_id, context)
            .await?;

        //log::info!("🎯 CREATE SUBJECT: Commands executed in {:?}", execute_start.elapsed());
        //log::info!("🎯 CREATE SUBJECT: Total create_subject took {:?}", create_start.elapsed());

        Ok(None)
    }

    /// Patch property values on an instance that already exists: runs the
    /// class's `ad4m://setter` actions for the given properties **without** the
    /// constructor.
    ///
    /// This is [`Self::create_subject`] minus the class-minting half. Per
    /// property the write is byte-for-byte what `create_subject` would do —
    /// same setter commands, same `resolve_property_value` encoding, so a
    /// `setSingleTarget` setter still replaces that predicate's current target
    /// — but the constructor's type-flag link is left untouched, since the
    /// instance is already of that class. Use it to refine an existing node
    /// (rename, fill a missing field) rather than mint a duplicate.
    ///
    /// Properties with no declared setter are skipped, exactly as in
    /// `create_subject_raw`. An empty/absent value set is a no-op.
    ///
    /// The class-side half of an update, behind `instances::update`: it runs after that
    /// function has validated the values. Call [`super::instances::update`] instead.
    pub(crate) async fn update_subject_raw(
        &mut self,
        subject_class: SubjectClassOption,
        expression_address: String,
        values: serde_json::Value,
        batch_id: Option<String>,
        context: &AgentContext,
    ) -> Result<(), AnyError> {
        self.update_subject_staged(
            subject_class,
            expression_address,
            values,
            &Staged::none(),
            batch_id,
            context,
        )
        .await
    }

    /// [`Self::update_subject_raw`] in a `perspective.mutate` call: through an abstract class,
    /// the record's classes are those the store shows with `staged` applied (what the call's
    /// earlier ops created and deleted).
    pub(crate) async fn update_subject_staged(
        &mut self,
        subject_class: SubjectClassOption,
        expression_address: String,
        values: serde_json::Value,
        staged: &Staged,
        batch_id: Option<String>,
        context: &AgentContext,
    ) -> Result<(), AnyError> {
        let class_name = self
            .subject_class_option_to_class_name(subject_class, context)
            .await?;
        // Through an abstract class (#1435): each of the record's classes it
        // reads writes the value with its own setter.
        if self.is_abstract_class(&class_name)? {
            let write = self
                .update_through_abstract(
                    &class_name,
                    &expression_address,
                    &values,
                    staged,
                    batch_id.as_deref(),
                    context,
                )
                .await?;
            // Its interactions run before the link runs, outside any batch.
            self.run_interaction_commands(&write.interactions, batch_id.as_deref(), context)
                .await?;
            return self
                .execute_runs(write.runs, expression_address, batch_id, context)
                .await;
        }

        let mut commands: Vec<Command> = Vec::new();
        let mut runs = Vec::new();
        if let serde_json::Value::Object(obj) = values {
            // An `interact` setter is invoked, not written: split every property's
            // list into interaction commands and link actions first. The
            // interactions run before any link run and outside any batch, so they
            // are collected here and the link setters resolved after.
            let mut interaction_groups: BTreeMap<
                (String, String),
                interaction_commands::LanguageInteractionGroup,
            > = BTreeMap::new();
            let mut link_setters: Vec<(&String, Vec<Command>, &serde_json::Value)> = Vec::new();
            for (prop, value) in obj.iter() {
                let Some(setter_commands) =
                    self.get_property_setter_actions(&class_name, prop).await?
                else {
                    // Same silent drop as `create_subject`, same reason for saying so out loud —
                    // see the comment there. A class whose collection has no setter loses every
                    // supplied member here without a word.
                    log::warn!(
                        "update_subject: class `{}` declares no setter for property `{}` — \
                         the supplied value was NOT written",
                        class_name,
                        prop
                    );
                    continue;
                };
                let where_ = format!("{class_name}.{prop}");
                let (interact_commands, setter_commands) =
                    Self::partition_actions(setter_commands, &where_)?;
                for command in &interact_commands {
                    let mut one = serde_json::Map::new();
                    one.insert(prop.clone(), value.clone());
                    Self::group_language_interaction(
                        &mut interaction_groups,
                        command,
                        Some(&expression_address),
                        one,
                        &where_,
                    )?;
                }
                if !setter_commands.is_empty() {
                    link_setters.push((prop, setter_commands, value));
                }
            }
            let interactions: Vec<interaction_commands::LanguageInteractionRun> =
                interaction_groups
                    .into_values()
                    .map(interaction_commands::LanguageInteractionGroup::into_run)
                    .collect();
            self.run_interaction_commands(&interactions, batch_id.as_deref(), context)
                .await?;
            for (prop, setter_commands, value) in link_setters {
                // A `collectionSetter` sets the members as its parameters, in
                // a run of its own: with none it would set `[]`.
                let (collection, setter): (Vec<_>, Vec<_>) = setter_commands
                    .into_iter()
                    .partition(|c| c.action == Action::CollectionSetter);
                commands.extend(
                    self.setter_commands(&class_name, prop, &setter, value, context)
                        .await?,
                );
                if !collection.is_empty() {
                    runs.extend(
                        self.collection_setter_runs(&class_name, prop, collection, value, context)
                            .await?,
                    );
                }
            }
        }

        if !commands.is_empty() {
            runs.insert(
                0,
                abstract_classes::Run {
                    commands,
                    parameters: vec![],
                },
            );
        }
        if runs.is_empty() {
            return Ok(());
        }
        self.execute_runs(runs, expression_address, batch_id, context)
            .await
    }

    /// The commands `setter` runs to write `value` to `prop` of `class_name`.
    /// An array on an all-`addLink` setter of a collection replaces the
    /// members, removing those stored (and staged) and appending one link per
    /// element; any other array stays a single `literal:json:` value, which
    /// an all-`addLink` setter of a single-valued property replaces the same way.
    ///
    /// `null` and `""` clear the property instead: a `removeLink` with target
    /// `*` per predicate the setter writes, which removes every stored link
    /// there and prunes what the batch staged for it. A required property
    /// (`http://www.w3.org/ns/shacl#minCount` >= 1) refuses.
    async fn setter_commands(
        &self,
        class_name: &str,
        prop: &str,
        setter: &[Command],
        value: &serde_json::Value,
        context: &AgentContext,
    ) -> Result<Vec<Command>, AnyError> {
        if value.is_null() || value.as_str() == Some("") {
            let required = self
                .get_shape(class_name)?
                .properties
                .iter()
                .any(|p| p.name == prop && p.is_required);
            if required {
                return Err(anyhow!(
                    "Property `{prop}` of class `{class_name}` is required and cannot be cleared"
                ));
            }
            let mut cleared: Vec<Command> = Vec::new();
            for setter_cmd in setter {
                if !cleared
                    .iter()
                    .any(|c| c.predicate == setter_cmd.predicate && c.source == setter_cmd.source)
                {
                    cleared.push(Command {
                        target: Some("*".to_string()),
                        local: None,
                        action: Action::RemoveLink,
                        ..setter_cmd.clone()
                    });
                }
            }
            return Ok(cleared);
        }
        // An array is the members of a collection; on a single-valued property it is one value.
        let is_collection = self
            .get_shape(class_name)?
            .properties
            .iter()
            .any(|p| p.name == prop && p.is_collection);
        let expand_collection = is_collection
            && matches!(value, serde_json::Value::Array(_))
            && setter.iter().all(|c| c.action == Action::AddLink);
        let elements: Vec<serde_json::Value> = match (expand_collection, value) {
            (true, serde_json::Value::Array(items)) => items.clone(),
            _ => vec![value.clone()],
        };
        let mut commands = Vec::new();
        // Setting replaces: what an appending setter writes to is emptied first (in the
        // batch's effective graph), then the new members go in, in the order given. A
        // single-valued property replaces its one value the same way, so `maxCount: 1` holds
        // even when the setter only adds a link.
        if expand_collection
            || (!is_collection && setter.iter().all(|c| c.action == Action::AddLink))
        {
            for setter_cmd in setter {
                if !commands.iter().any(|c: &Command| {
                    c.predicate == setter_cmd.predicate && c.source == setter_cmd.source
                }) {
                    commands.push(Command {
                        target: Some("*".to_string()),
                        local: None,
                        action: Action::RemoveLink,
                        ..setter_cmd.clone()
                    });
                }
            }
        }
        for element in &elements {
            let target_value = self
                .resolve_property_value(class_name, prop, element, context)
                .await?;
            for setter_cmd in setter {
                commands.push(Command {
                    target: Some(target_value.clone()),
                    ..setter_cmd.clone()
                });
            }
        }
        Ok(commands)
    }

    pub async fn get_subject_data(
        &mut self,
        subject_class: SubjectClassOption,
        base_expression: String,
        context: &AgentContext,
    ) -> Result<String, AnyError> {
        let mut object: HashMap<String, String> = HashMap::new();

        // Get author and timestamp from the first link mentioning base as source
        let base_query = LinkQuery {
            source: Some(base_expression.clone()),
            ..Default::default()
        };
        let base_links = self.get_links(&base_query).await?;
        let first_link = base_links
            .first()
            .ok_or_else(|| anyhow!("No links found for base expression: {}", base_expression))?;
        object.insert(
            String::from("author"),
            format!("\"{}\"", first_link.author.clone()),
        );
        object.insert(
            String::from("timestamp"),
            format!("\"{}\"", first_link.timestamp.clone()),
        );

        let class_name = self
            .subject_class_option_to_class_name(subject_class, context)
            .await?;
        let result = self
            .prolog_query_with_context(
                format!(
                    "subject_class(\"{}\", C), instance(C, \"{}\").",
                    class_name, base_expression
                ),
                context,
            )
            .await?;

        if let QueryResolution::False = result {
            log::error!(
                "No instance found for class: {} with id: {}",
                class_name,
                base_expression
            );
            return Err(anyhow!(
                "No instance found for class: {} with id: {}",
                class_name,
                base_expression
            ));
        }

        let properties_result = self
            .prolog_query_with_context(
                format!(
                    r#"subject_class("{}", C), property(C, Property)."#,
                    class_name
                ),
                context,
            )
            .await?;
        let properties: Vec<String> =
            prolog_get_all_string_bindings(&properties_result, "Property");

        for p in &properties {
            let property_values_result = self
                .prolog_query_with_context(
                    format!(
                        r#"subject_class("{}", C), property_getter(C, "{}", "{}", Value)"#,
                        class_name, base_expression, p
                    ),
                    context,
                )
                .await?;
            if let Some(property_value) = prolog_get_first_binding(&property_values_result, "Value")
            {
                let result = self
                    .prolog_query_with_context(
                        format!(
                            r#"subject_class("{}", C), property_resolve(C, "{}")"#,
                            class_name, p
                        ),
                        context,
                    )
                    .await?;
                //println!("resolve query result for {}: {:?}", p, result);
                let resolve_expression_uri = QueryResolution::False != result;
                //println!("resolve_expression_uri for {}: {:?}", p, resolve_expression_uri);
                let value = if resolve_expression_uri {
                    match &property_value {
                        scryer_prolog::Term::String(s) => {
                            let controller =
                                crate::languages::LanguageController::global_instance();
                            if let Ok((lang_address, expression_address)) =
                                crate::languages::LanguageController::parse_expr_url(s)
                            {
                                match controller
                                    .get_expression(&lang_address, &expression_address)
                                    .await
                                {
                                    Ok(Some(expr_json)) => {
                                        let rendered = crate::helpers::build_expression_rendered(
                                            &expr_json,
                                            &lang_address,
                                        );
                                        rendered.data
                                    }
                                    _ => prolog_value_to_json_string(property_value.clone()),
                                }
                            } else {
                                prolog_value_to_json_string(property_value.clone())
                            }
                        }
                        _x => prolog_value_to_json_string(property_value.clone()),
                    }
                } else {
                    prolog_value_to_json_string(property_value.clone())
                };
                object.insert(p.clone(), value);
            } else {
                //log::error!("Couldn't get a property value for class: `{}`, property: `{}`, base: `{}`\nProlog query result was: {:?}", class_name, p, base_expression, property_values_result);
                object.insert(p.clone(), "null".to_string());
            };
        }

        let collections_results = self
            .prolog_query_with_context(
                format!(
                    r#"subject_class("{}", C), collection(C, Collection)"#,
                    class_name
                ),
                context,
            )
            .await?;
        let collections: Vec<String> =
            prolog_get_all_string_bindings(&collections_results, "Collection");

        for c in collections {
            let collection_values_result = self
                .prolog_query_with_context(
                    format!(
                        r#"subject_class("{}", C), collection_getter(C, "{}", "{}", Value)"#,
                        class_name, base_expression, c
                    ),
                    context,
                )
                .await?;
            if let Some(collection_value) =
                prolog_get_first_binding(&collection_values_result, "Value")
            {
                object.insert(c.clone(), prolog_value_to_json_string(collection_value));
            } else {
                //log::error!("Couldn't get a collection value for class: `{}`, collection: `{}`, base: `{}`\nProlog query result was: {:?}", class_name, c, base_expression, collection_values_result);
                object.insert(c.clone(), "[]".to_string());
            }
        }

        let stringified = object
            .into_iter()
            .map(|(k, v)| format!(r#""{}": {}"#, k, v))
            .collect::<Vec<String>>()
            .join(", ");

        Ok(format!("{{ {} }}", stringified))
    }

    /// Subscribe to a SPARQL query under `subscription_id` (the client's) for
    /// the RPC connection `connection_id`, as `subscriber` (a managed agent's
    /// DID, `None` for the main agent). Returns the subscription id and the
    /// revision and result the reply carries (see `open_subscription`, which
    /// refuses an id already in use); every change after that is published as
    /// a delta update (`send_delta_update`). Each call makes a new
    /// subscription, so every subscriber counts revisions from 0. A query that
    /// is not SPARQL fails with [`PROLOG_LIVE_QUERY_UNSUPPORTED`].
    pub async fn subscribe_and_query(
        &self,
        stop: &EvalStop,
        query: String,
        subscription_id: String,
        connection_id: String,
        subscriber: Option<String>,
    ) -> Result<(String, u64, String), AnyError> {
        if !is_sparql_query(&query) {
            return Err(anyhow!(PROLOG_LIVE_QUERY_UNSUPPORTED));
        }
        let subscribed_query = SubscribedQuery::new(query.clone(), connection_id, subscriber);
        let first_result = async { self.sparql_query_stopped(stop, &query) };
        self.open_subscription(subscription_id, subscribed_query, first_result)
            .await
    }

    /// Subscribe to model query changes. Builds trigger SPARQL from the model shape,
    /// registers a subscription, and runs the initial model query — all in one call.
    /// When link changes match the trigger predicates, `execute_model_query` is
    /// re-run in Rust and the change is pushed to the client as a delta
    /// update. Each call makes a new subscription under `subscription_id`, the
    /// client's (see `open_subscription`).
    ///
    /// `classes` is one class or a union (#1238). A union is one subscription:
    /// it re-runs when a diff touches the trigger set of any class it names.
    /// A query that sends `after` fails with
    /// [`MODEL_SUBSCRIPTION_CURSOR_UNSUPPORTED`].
    pub async fn model_subscribe_and_query(
        &self,
        stop: &EvalStop,
        classes: super::model_query::QueryClasses,
        query_json: String,
        subscription_id: String,
        connection_id: String,
        subscriber: Option<String>,
    ) -> Result<(String, u64, String), AnyError> {
        if model_query_sends_cursor(&query_json) {
            return Err(anyhow!(MODEL_SUBSCRIPTION_CURSOR_UNSUPPORTED));
        }
        // An abstract class (#1435) is watched through the classes it reads
        // now; `refresh_abstract_subscriptions` resolves it again when the
        // installed shapes change. The generation is read first, so a change
        // that lands while resolving is seen.
        let generation = self.shapes_generation();
        let targets = self.trigger_targets(&classes, &query_json);
        // No result yet: `open_subscription` points the trigger at the
        // nodes of the first result when it stores it.
        let trigger = self.build_model_trigger_for(&targets, &query_json, "");
        let abstract_read = Self::abstract_read(&targets, generation);

        let subscribed_query = SubscribedQuery {
            // Model subscriptions re-run through `trigger`, never through
            // this text or a predicate set; the JSON is kept so the memory
            // estimate still sees the query.
            query: query_json.clone(),
            last_result: String::new(),
            predicates: HashSet::new(),
            model_query_params: Some(ModelSubscriptionParams {
                classes: classes.clone(),
                abstract_read,
                query_json: query_json.clone(),
                trigger,
            }),
            revision: 0,
            connection: connection_id,
            subscriber,
        };
        let first_result =
            self.run_model_query(stop, &classes, &query_json, MODEL_QUERY_SHAPE_WAIT);
        self.open_subscription(subscription_id, subscribed_query, first_result)
            .await
    }

    async fn check_subscribed_queries(&self, changed_predicates: ChangedPredicates) {
        // First, so the queries collected below carry the new class lists.
        let reresolved = self.refresh_abstract_subscriptions().await;

        // SPARQL subscriptions' re-checks, run on the re-check slots here, and
        // the model subscriptions', whose runs take a slot themselves.
        type RecheckOutcome = Option<(Vec<String>, String)>;
        let mut query_futures: Vec<future::BoxFuture<'static, RecheckOutcome>> = Vec::new();
        let mut model_futures: Vec<future::BoxFuture<'static, RecheckOutcome>> = Vec::new();

        // Collect only the minimal data needed: ID, query string, predicates,
        // and model_query_params (if this is a model subscription).
        // DON'T clone the potentially huge last_result string
        let queries = {
            let queries = self.subscribed_queries.lock().await;
            queries
                .iter()
                .map(|(id, query)| {
                    (
                        id.clone(),
                        query.query.clone(),
                        query.predicates.clone(),
                        query.model_query_params.clone(),
                    )
                })
                .collect::<Vec<_>>()
        };

        // Store reads the model triggers make, shared by every subscription.
        let mut trigger_lookups = subscription_triggers::StoreLookups::new(&self.sparql_store);
        // The subscriptions to re-run, grouped by what they evaluate.
        let mut groups: Vec<(Vec<String>, String, Option<ModelSubscriptionParams>)> = Vec::new();
        let mut evaluations: HashMap<String, usize> = HashMap::new();

        // Create futures for each query check
        for (id, query_string, sub_predicates, model_params) in queries {
            if reresolved.contains(&id) {
                // A subscription over an abstract class resolved again this
                // pass: what it reads moved, so it runs whatever was written.
            }
            // Model subscriptions match each written link against their
            // trigger (see `subscription_triggers`), not the predicate alone.
            else if let (Some(params), ChangedPredicates::Specific(ref writes)) =
                (&model_params, &changed_predicates)
            {
                if !params.trigger.matches(writes, &mut trigger_lookups) {
                    log::debug!(
                        "⏭️ Skipping model subscription {} — no write matches it",
                        id
                    );
                    continue;
                }
            }
            // Skip subscription if its predicates don't overlap with changed predicates
            // sub_predicates empty => always check (variable predicate in query)
            // ChangedPredicates::CheckAll => always check (couldn't determine changed predicates)
            // ChangedPredicates::NoneRecorded => should not happen here, but skip if it does
            else if !sub_predicates.is_empty() {
                if let ChangedPredicates::Specific(ref writes) = changed_predicates {
                    let changed = &writes.predicates;
                    if sub_predicates.is_disjoint(changed) {
                        log::debug!(
                            "⏭️ Skipping subscription {} — predicates {:?} disjoint from changed {:?}",
                            id, sub_predicates, changed
                        );
                        continue; // No overlap — skip this subscription
                    }
                } else if matches!(changed_predicates, ChangedPredicates::NoneRecorded) {
                    continue;
                }
            } else if matches!(changed_predicates, ChangedPredicates::NoneRecorded) {
                continue;
            }

            #[cfg(test)]
            subscription_triggers::reruns::note(&id);

            // Identical queries give identical results, whoever subscribed, so
            // each one runs once and its result goes to every subscription
            // holding it. A client that retried a slow subscribe and left the
            // earlier ones behind then costs one evaluation, not one per retry.
            let key = subscriptions::evaluation_key(&query_string, model_params.as_ref());
            match evaluations.get(&key) {
                Some(&i) => groups[i].0.push(id),
                None => {
                    evaluations.insert(key, groups.len());
                    groups.push((vec![id], query_string, model_params));
                }
            }
        }

        for (ids, query_string, model_params) in groups {
            // Each future returns Option<(ids, new_result)> instead of locking individually.
            // This avoids a lock convoy where N futures all contend on subscribed_queries.
            let self_clone = self.clone();
            if let Some(params) = model_params {
                // Model subscriptions run through the runner, which puts the
                // run on a blocking slot itself and shares it with identical
                // runs in flight. With no shape wait: every subscription on
                // the perspective is re-checked in the one pass below, so a
                // wait here for one subscription's unsynced class would hold
                // back every other subscription's update. A class still
                // missing fails this pass at once and is retried on the next
                // one. The run has its own deadline: one slow subscription is
                // skipped for this pass, it does not kill the subscription or
                // hold back the others.
                model_futures.push(Box::pin(async move {
                    match self_clone
                        .run_model_query(
                            &EvalStop::none(),
                            &params.classes,
                            &params.query_json,
                            Duration::ZERO,
                        )
                        .await
                    {
                        Ok(result) => Some((ids, result)),
                        Err(e) => {
                            // A deadline or cancel is expected under load and
                            // retried next pass; anything else is a warning.
                            if crate::perspectives::sparql_store::is_stop_error(&e) {
                                log::debug!(
                                    "🔗 🧠 model-based subscription query stopped (subscriptions {:?}): {}",
                                    ids,
                                    e
                                );
                            } else {
                                log::warn!(
                                    "⚠️ 🔗 🧠 model-based subscription query failed (subscriptions {:?}): {}",
                                    ids,
                                    e
                                );
                            }
                            None
                        }
                    }
                }));
                continue;
            }
            // A re-check runs under its own deadline gate: one slow
            // subscription's eval stops there and is skipped for this
            // pass. The gate drops with the future, so an eval still
            // stopping is still ended.
            query_futures.push(Box::pin(async move {
                #[cfg(test)]
                subscriptions::evaluations::note(&self_clone.uuid);
                let gate = crate::perspectives::sparql_store::EvalGate::request(
                    crate::perspectives::sparql_store::query_deadline(),
                    None,
                );
                match self_clone.sparql_query_stopped(&gate.stop(), &query_string) {
                    Ok(result) => Some((ids, result)),
                    Err(e) => {
                        if crate::perspectives::sparql_store::is_stop_error(&e) {
                            log::debug!(
                                "🔗 🔎 SPARQL subscription query stopped (subscriptions {:?}): {}",
                                ids,
                                e
                            );
                        } else {
                            log::warn!(
                                "⚠️ 🔗 🔎 SPARQL subscription query failed (subscriptions {:?}): {}",
                                ids,
                                e
                            );
                        }
                        None
                    }
                }
            }));
        }

        // Run the re-checks off the async workers, a bounded number at once
        // across the executor (the store reads are blocking). No lock is
        // held meanwhile. Each subscription runs at most once per pass and
        // passes run one after another, so the results compared below are
        // the newest.
        // Every re-check of the pass, the model ones run by the runner too.
        self.metrics.subscription_rechecks.fetch_add(
            (query_futures.len() + model_futures.len()) as u64,
            Ordering::Relaxed,
        );
        let (results, model_results) = future::join(
            subscriptions::run_rechecks(query_futures, &subscriptions::RECHECK_SLOTS),
            future::join_all(model_futures),
        )
        .await;
        let results = results.into_iter().chain(model_results);

        // Single lock acquisition to compare and update all results
        let mut delta_updates = Vec::new();
        {
            let mut queries = self.subscribed_queries.lock().await;
            let results = results
                .into_iter()
                .flatten()
                .flat_map(|(ids, result)| ids.into_iter().map(move |id| (id, result.clone())));
            for (id, result_string) in results {
                if let Some(stored_query) = queries.get_mut(&id) {
                    if result_string != stored_query.last_result {
                        log::debug!(
                            "📤 🔗 subscription {} result changed (old_len={}, new_len={})",
                            id,
                            stored_query.last_result.len(),
                            result_string.len()
                        );
                        stored_query.revision += 1;
                        // Watch the nodes of the new result (#1237).
                        if let Some(params) = stored_query.model_query_params.as_mut() {
                            params.trigger = params.trigger.with_result(&result_string);
                        }
                        let old =
                            std::mem::replace(&mut stored_query.last_result, result_string.clone());
                        let delta = subscriptions::result_delta(
                            &old,
                            &result_string,
                            stored_query.model_query_params.is_some(),
                        );
                        delta_updates.push((
                            id,
                            stored_query.connection.clone(),
                            stored_query.subscriber.clone(),
                            stored_query.revision,
                            delta,
                        ));
                    } else {
                        log::trace!(
                            "📭 🔗 subscription {} result unchanged (len={})",
                            id,
                            result_string.len()
                        );
                    }
                }
            }
        }

        // Send updates outside the lock
        for (id, connection, subscriber, revision, delta) in delta_updates {
            self.send_delta_update(id, connection, subscriber, revision, delta)
                .await;
        }
    }

    async fn subscribed_queries_loop(&self) {
        // Live queries are SPARQL or model queries: the loop runs whatever
        // the Prolog mode, since none of them use a Prolog engine.

        let mut log_counter = 0;
        const LOG_INTERVAL: u32 = 300; // Log every ~60 seconds (300 * 200ms)

        // Debounce window for batching rapid link changes into a single
        // subscription dispatch. A single Ad4mModel.save() can produce
        // multiple link inserts (one per property/flag); without a wide
        // enough window the dispatch can fire on a partial-state read
        // — e.g. seeing the `name` link but not yet the `status` link a
        // status="active" filter relies on — and the subsequent re-fetch
        // reflects only part of the just-saved model. Back-to-back saves
        // amplify this into a missed-update race that surfaces as a stuck
        // `lastCall.args[0].results.length` in paginate-subscribe tests.
        // 250ms is still imperceptible to UI consumers and absorbs both
        // the multi-link-per-save and the rapid-saves-in-a-row cases.
        const BATCH_WINDOW_MS: u64 = 250;

        while !self.is_teardown.load(Ordering::Acquire) {
            // Check trigger without holding lock during the operation
            let should_check = self.trigger_subscription_check.load(Ordering::Acquire);

            if should_check {
                // Batch debounce: wait a short window for more changes to accumulate
                sleep(Duration::from_millis(BATCH_WINDOW_MS)).await;

                // Atomically reset trigger AFTER the sleep, so we catch any
                // triggers that arrived during the debounce window.
                self.trigger_subscription_check
                    .swap(false, Ordering::AcqRel);
                let changed_preds = std::mem::replace(
                    &mut *self.changed_predicates.lock().await,
                    ChangedPredicates::NoneRecorded,
                );

                log::debug!(
                    "🔔 🔗 subscription check triggered for perspective {} with changed_preds: {:?}",
                    self.uuid,
                    changed_preds
                );
                self.check_subscribed_queries(changed_preds).await;
            }

            // Periodic subscription logging
            log_counter += 1;
            if log_counter >= LOG_INTERVAL {
                log_counter = 0;
                let queries = self.subscribed_queries.lock().await;

                if !queries.is_empty() {
                    // Heartbeat only — every ~60s per perspective. Kept at
                    // debug to avoid steady-state noise; a subscription
                    // register/dispose event is emitted at info instead.
                    log::debug!(
                        "📊 🔗 subscriptions [{}]: {} active",
                        self.uuid,
                        queries.len()
                    );
                    // Ids only: a model subscription's query is its JSON, whose `where`
                    // values may be private.
                    for id in queries.keys() {
                        log::debug!("   - 🔗 [{}]", id);
                    }
                }
            }

            sleep(Duration::from_millis(QUERY_SUBSCRIPTION_CHECK_INTERVAL)).await;
        }
    }

    async fn fallback_sync_loop(&self) {
        let uuid = self.uuid.clone();
        log::debug!("Starting fallback sync loop for perspective {}", uuid);

        while !self.is_teardown.load(Ordering::Acquire) {
            // Check if we should run the fallback sync (avoid holding multiple locks)
            let should_run = {
                // Check perspective state first
                let is_synced_neighbourhood = {
                    let handle = self.persisted.snapshot();
                    let result =
                        handle.state == PerspectiveState::Synced && handle.neighbourhood.is_some();
                    drop(handle);
                    result
                };

                if !is_synced_neighbourhood {
                    false
                } else {
                    // Check link language availability
                    let link_lang_available = {
                        let link_lang = self.link_language.read().await;
                        let result = link_lang.is_some();
                        drop(link_lang); // Release lock immediately
                        result
                    };

                    if !link_lang_available || self.has_queued_diffs() {
                        // While the queue drains, it sends its own links. A
                        // pass then would ask the language about every link
                        // sent so far and hold `share_links_mutex`, which the
                        // queue needs for each commit. The first check that
                        // finds the queue empty runs the pass.
                        false
                    } else {
                        // Check timing conditions
                        let last_success = *self.last_successful_fallback_sync.lock().await;
                        let current_interval = *self.fallback_sync_interval.lock().await;

                        // Only run if we haven't had a successful sync recently or it's been a while
                        last_success.is_none() || last_success.unwrap().elapsed() > current_interval
                    }
                }
            };

            if should_run {
                log::debug!("Running fallback sync for perspective {}", uuid);
                let success = self.ensure_public_links_are_shared().await;

                if success {
                    // Update last successful sync time and increase interval
                    {
                        *self.last_successful_fallback_sync.lock().await =
                            Some(crate::rt::time::TimerInstant::now());
                        *self.fallback_sync_interval.lock().await = Duration::from_secs(300);
                    }
                    log::debug!("Fallback sync successful for perspective {}, increasing interval to 5 minutes", uuid);
                } else {
                    // Exponential backoff capped at 5 minutes. Previously
                    // this path reset the interval to 30s, meaning an
                    // unreachable link language would be called every 30
                    // seconds forever, even after repeated timeouts.
                    let mut guard = self.fallback_sync_interval.lock().await;
                    let doubled = guard.saturating_mul(2);
                    let capped = std::cmp::min(doubled, Duration::from_secs(300));
                    *guard = std::cmp::max(capped, Duration::from_secs(30));
                    log::warn!(
                        "Fallback sync failed for perspective {}, backing off to {:?}",
                        uuid,
                        *guard
                    );
                }
            }

            // Sleep in short slices so teardown is observed promptly even
            // when the backoff interval is several minutes.
            let sleep_interval = *self.fallback_sync_interval.lock().await;
            let mut remaining = sleep_interval;
            let slice = Duration::from_secs(1);
            while remaining > Duration::from_millis(0) {
                if self.is_teardown.load(Ordering::Acquire) {
                    log::debug!("Fallback sync loop ended for perspective {}", uuid);
                    return;
                }
                let step = std::cmp::min(slice, remaining);
                sleep(step).await;
                remaining = remaining.saturating_sub(step);
            }
        }

        log::debug!("Fallback sync loop ended for perspective {}", uuid);
    }

    /// Auto-processor watch loop.
    ///
    /// One instance per perspective, joined into `start_background_tasks`
    /// (and one per online managed user, from
    /// `managed_user_auto_processor_supervisor`). It ticks every
    /// `AUTO_PROCESSOR_TICK_MS` while turns are pending and the executor has
    /// an LLM to run them. While idle, or while turns wait for a model
    /// (`TickOutcome::NoModel`: nothing is drained), it sleeps until the
    /// perspective's store takes a write (a link added or removed, by anyone:
    /// local, a link language, the pass itself), waits `AUTO_PROCESSOR_TICK_MS` more so a burst of writes makes one
    /// tick, and ticks. A write-woken tick also waits out the idle back-off
    /// since the last tick that read the store (doubling from
    /// `AUTO_PROCESSOR_TICK_MS` to `AUTO_PROCESSOR_IDLE_TICK_MAX_MS`, see
    /// [`next_tick_delay_ms`](crate::perspectives::auto_processor::watcher::next_tick_delay_ms)),
    /// so a store busy with writes that add no turn is read no more often
    /// than the poll this replaced. With no write it ticks after
    /// [`idle_wait_ms`](crate::perspectives::auto_processor::watcher::idle_wait_ms)
    /// (60 s, or when a deferral ends). A tick reuses the store reads of the
    /// one before while no write landed in between (`TickReads`), so an idle
    /// perspective costs no query at all, and after writes that only added
    /// links it reads only the turns they add (`delta_read`). Each tick:
    ///   1. Load every `AutoProcessorConfig` declared on this perspective's
    ///      shared graph (`load_processors`). Zero configs = no-op tick.
    ///   2. Per config, run its `source_scope_query` to gather the current
    ///      transcript (`?speaker` `?text` `?timestamp`), drop turns older
    ///      than `source_window_ms` when set, hash each remaining turn, and
    ///      skip IDs already in this processor's `InterpretationRun.sources`
    ///      (windowed by `ran_at` only when `source_window_ms` is set).
    ///   3. Per config, `drain_ready_batch(cfg, now_ms)` — if a batch is ready
    ///      (i.e. `debounce_ms` elapsed since the last `record_item`), run
    ///      `run_one_pass` in-line. `Won` writes `processor` + `sources` on the
    ///      new run node (the durable cursor). `BackedOff` holds the ids back
    ///      locally for `claim_ttl_ms` — the winner's sources are what really
    ///      retire them, but they only arrive once links sync, and re-racing
    ///      the claim every debounce window until then is pure churn.
    ///      `ShapesMissing` and `EmptyTranscript` do not write sources, so the
    ///      ids are retried once the shape or transcript lands.
    ///
    /// The trigger only decides *when* a tick runs; the `ProcessingClaim`
    /// (P-A) is the double-processing guard, not the trigger latency.
    /// `context` is the agent this executor runs passes as — production passes
    /// the main agent; a multi-user test spawns one loop per managed user so the
    /// `ProcessingClaim` election runs across distinct DIDs on one executor.
    pub(crate) async fn auto_processor_watch_loop(&self, context: AgentContext) {
        use crate::perspectives::auto_processor::watcher::{
            idle_wait_ms, model_readiness, next_tick_delay_ms, wait_for_tick, TickOutcome, WaitEnd,
            WatcherState, AUTO_PROCESSOR_TICK_MS,
        };
        use crate::rt::time::{SystemTime, UNIX_EPOCH};

        let uuid = self.uuid.clone();
        let mut watcher = WatcherState::new();
        let mut writes = self.sparql_store.watch_writes();
        // The first pass runs after one base tick, whatever the store does.
        let mut wait = Some(AUTO_PROCESSOR_TICK_MS);
        // The last tick that found the store changed, so it read it, and its
        // generation. A write-woken idle tick runs no sooner than `idle_floor_ms`
        // after it: writes that add no turn must not make the loop read the
        // store more often than the idle back-off did.
        let mut last_read: Option<(u64, crate::rt::time::TimerInstant)> = None;
        let mut idle_floor_ms = AUTO_PROCESSOR_TICK_MS;
        // After a `NoModel` tick the idle wait also ends when a model may have
        // become available, so a model configured while turns wait is used at
        // once rather than after the next write or the idle fallback.
        let mut models = model_readiness().await;
        let mut waiting_for_model = false;

        loop {
            let end = match wait {
                Some(ms) => wait_for_tick(&self.is_teardown, ms, None, None).await,
                None => {
                    let now_ms = chrono::Utc::now().timestamp_millis();
                    let ms = idle_wait_ms(&watcher, now_ms);
                    let models = models.as_mut().filter(|_| waiting_for_model);
                    match wait_for_tick(&self.is_teardown, ms, Some(&mut writes), models).await {
                        // Let the rest of a burst of writes land first, and
                        // keep the back-off since the last read.
                        WaitEnd::Write => {
                            let since_read = last_read
                                .map(|(_, at)| at.elapsed().as_millis() as u64)
                                .unwrap_or(u64::MAX);
                            let floor = idle_floor_ms.saturating_sub(since_read);
                            wait_for_tick(
                                &self.is_teardown,
                                floor.max(AUTO_PROCESSOR_TICK_MS),
                                None,
                                None,
                            )
                            .await
                        }
                        other => other,
                    }
                }
            };
            if end == WaitEnd::Teardown {
                break;
            }
            // Writes up to here are seen by this tick; one landing during it
            // (the pass's own, or a peer's) wakes the next.
            let generation = *writes.borrow_and_update();
            if last_read.is_none_or(|(g, _)| g != generation) {
                last_read = Some((generation, crate::rt::time::TimerInstant::now()));
            }
            let now_ms = match SystemTime::now().duration_since(UNIX_EPOCH) {
                Ok(d) => d.as_millis() as i64,
                Err(_) => continue, // clock before epoch — skip tick
            };
            // A readiness change from here on wakes the next wait.
            if let Some(rx) = models.as_mut() {
                rx.borrow_and_update();
            }
            let outcome = self
                .run_auto_processor_tick(&mut watcher, now_ms, &context)
                .await;
            waiting_for_model = outcome == TickOutcome::NoModel;
            if waiting_for_model && models.is_none() {
                models = model_readiness().await;
            }
            let polls = outcome.polls_at_base_rate();
            wait = polls.then_some(AUTO_PROCESSOR_TICK_MS);
            idle_floor_ms = next_tick_delay_ms(idle_floor_ms, polls);
        }

        log::debug!("auto_processor_watch_loop ended for perspective {}", uuid);
    }

    /// One tick of the auto-processor watch loop, factored out so tests can
    /// drive the processor deterministically (feed a `now_ms`, no 500ms sleeps)
    /// and observe it purely through the [`events`](crate::perspectives::auto_processor::events)
    /// signals — exercising the exact production path the background loop runs,
    /// with no manual interpretation or transcript wrangling.
    ///
    /// Loads every declared `AutoProcessorConfig`, records new-since-processed
    /// transcript turns into `watcher` (gather minus this processor's
    /// `InterpretationRun.sources`, optionally windowed), then drains and runs
    /// any ready batch. The config, transcript and cursor reads are kept in
    /// `watcher` and reused while the store's write generation is unchanged;
    /// after writes that only added links the kept transcript is brought up
    /// to date with a read of what they add (`TickReads::merge_transcript`).
    /// The windows and deferrals are applied at `now_ms` either way.
    ///
    /// `context` is the agent this executor runs the pass as — the production
    /// loop passes the main agent; a multi-user test passes each managed user's
    /// context so the `ProcessingClaim` election runs across distinct DIDs
    /// (proving two users on one executor don't double-process).
    ///
    /// Returns [`TickOutcome::Pending`] when a declared processor had turns
    /// pending after recording, i.e. the loop must keep polling at the base
    /// rate (#1072). It is sampled before draining, so a drained batch that is
    /// retried (stand-down, awaiting author, missing shapes, pass error) keeps
    /// the base rate: the next tick re-records it. `Idle` when no processor is
    /// declared or every gathered turn was already processed or deferred. If
    /// loading the processors fails, any queued turn counts. A per-config
    /// query failure records nothing for that config, so a failing scope
    /// query backs off instead of logging a warning twice a second.
    /// `NoModel` when turns are pending but the executor has no LLM: nothing
    /// is drained, and the loop backs off as if idle (#1682).
    ///
    /// [`TickOutcome::Pending`]: crate::perspectives::auto_processor::watcher::TickOutcome
    pub(crate) async fn run_auto_processor_tick(
        &self,
        watcher: &mut crate::perspectives::auto_processor::watcher::WatcherState,
        now_ms: i64,
        context: &AgentContext,
    ) -> crate::perspectives::auto_processor::watcher::TickOutcome {
        use crate::perspectives::auto_processor::{
            config::load_processors,
            cursor::{load_processed_sources, processed_ids_in_window, turn_in_source_window},
            delta_read::{delta_query, DeltaRead},
            events::{emit, AutoProcessorEvent, AutoProcessorStep},
            watcher::{
                model_available, run_one_pass, CachedTurn, PassOutcome, PendingTurn, TickOutcome,
            },
        };

        let uuid = self.uuid.clone();
        // Read before any query, so a write during one makes the next tick read again.
        let generation = self.sparql_store.write_generation();
        let configs = match watcher.reads.configs(generation) {
            Some(cs) => cs,
            None => match load_processors(self).await {
                Ok(cs) => watcher.reads.set_configs(generation, cs),
                Err(e) => {
                    log::warn!(
                        "auto_processor_tick [{}]: load_processors failed: {e:#}",
                        uuid
                    );
                    return if watcher.has_pending() {
                        TickOutcome::Pending
                    } else {
                        TickOutcome::Idle
                    };
                }
            },
        };
        if configs.is_empty() {
            return TickOutcome::Idle;
        }

        // 1. Record new-since-last-processed turns per config (payload kept).
        for cfg in configs.iter() {
            let processed_rows = match watcher.reads.processed(&cfg.processor_id, generation) {
                Some(rows) => rows,
                None => match load_processed_sources(self, &cfg.processor_id).await {
                    Ok(rows) => watcher
                        .reads
                        .set_processed(&cfg.processor_id, generation, rows),
                    Err(e) => {
                        log::warn!(
                            "auto_processor `{}` [{}]: load_processed_source_ids failed: {e:#}",
                            cfg.processor_id,
                            uuid
                        );
                        continue;
                    }
                },
            };
            let processed = processed_ids_in_window(&processed_rows, now_ms, cfg.source_window_ms);
            // Inside the window and not consumed: may be queued (unless deferred).
            let queueable = |id: &str, timestamp: &str| {
                cfg.source_window_ms
                    .is_none_or(|w| turn_in_source_window(timestamp, now_ms, w))
                    && !processed.contains(id)
            };
            // Turns queued at an earlier tick (kept while no model was set,
            // or past a batch cap) are checked again: a run may have consumed
            // them since, or they may have left the window.
            watcher.retain_pending(&cfg.processor_id, |t| queueable(&t.id, &t.timestamp));
            // A kept read is reused unless a turn it keeps without text has
            // become queueable (its run aged out of the window).
            let kept = watcher.reads.transcript(cfg).filter(|(_, turns)| {
                !turns.iter().any(|t| {
                    matches!(t, CachedTurn::Consumed { .. }) && queueable(t.id(), t.timestamp())
                })
            });
            // After writes that only added links, read what they can add to
            // the kept read (late turns with old timestamps included, see
            // `delta_read`). Anything else (no kept read, a removal
            // since, a log that no longer reaches back, a scope query a delta
            // cannot follow) reads the whole transcript.
            let delta = match &kept {
                Some((kept_at, _)) if *kept_at == generation => None,
                Some((kept_at, _)) => self
                    .sparql_store
                    .additions_since(*kept_at, generation)
                    .map(|added| delta_query(&cfg.source_scope_query, &added))
                    .filter(|d| *d != DeltaRead::Full),
                None => None,
            };
            let transcript = match (kept, delta) {
                (Some((kept_at, turns)), _) if kept_at == generation => turns,
                (kept, Some(delta)) => {
                    // Release the kept copy, so the merge can take it over.
                    drop(kept);
                    let gained = match delta {
                        DeltaRead::Query(query) => {
                            crate::perspectives::interpretation::gather_transcript_sparql(
                                self, &query,
                            )
                            .await
                        }
                        _ => Ok(Vec::new()),
                    };
                    match gained {
                        Ok(t) => watcher.reads.merge_transcript(
                            cfg,
                            generation,
                            t.iter().map(PendingTurn::from_transcript).collect(),
                            queueable,
                        ),
                        Err(e) => {
                            log::warn!(
                                "auto_processor `{}` [{}]: reading the turns added since the last \
                                 tick failed: {e:#}",
                                cfg.processor_id,
                                uuid
                            );
                            continue;
                        }
                    }
                }
                _ => match crate::perspectives::interpretation::gather_transcript_sparql(
                    self,
                    &cfg.source_scope_query,
                )
                .await
                {
                    Ok(t) => watcher.reads.set_transcript(
                        cfg,
                        generation,
                        t.iter().map(PendingTurn::from_transcript).collect(),
                        queueable,
                    ),
                    Err(e) => {
                        log::warn!(
                            "auto_processor `{}` [{}]: gather_transcript_sparql failed: {e:#}",
                            cfg.processor_id,
                            uuid
                        );
                        continue;
                    }
                },
            };
            for turn in transcript.iter() {
                // A turn kept without text was not queueable at this tick's `now_ms` (checked above).
                let CachedTurn::Full(pending) = turn else {
                    continue;
                };
                if !queueable(&pending.id, &pending.timestamp)
                    || watcher.is_deferred(&cfg.processor_id, &pending.id, now_ms)
                {
                    continue;
                }
                watcher.record_item(&cfg.processor_id, pending.clone(), now_ms);
            }
        }

        let had_pending = watcher.has_pending_for(configs.iter().map(|c| c.processor_id.as_str()));
        if !had_pending {
            return TickOutcome::Idle;
        }
        // Every pass prompts the default LLM. Without one, a drained batch
        // would be claimed and fail, and the loop would retry it twice a
        // second for as long as the executor has no model. Leave the turns
        // queued instead (their debounce clocks keep running, so they drain
        // on the first tick that finds a model) and let the loop back off.
        if !model_available().await {
            if !watcher.waiting_for_model {
                log::info!(
                    "auto_processor [{uuid}]: turns are waiting but no LLM is configured; \
                     backing off until a tick finds one"
                );
                watcher.waiting_for_model = true;
            }
            return TickOutcome::NoModel;
        }
        if watcher.waiting_for_model {
            log::info!("auto_processor [{uuid}]: an LLM is configured; processing resumes");
            watcher.waiting_for_model = false;
        }

        // 2. Drain + run a pass per config.
        for cfg in configs.iter() {
            let Some(batch) = watcher.drain_ready_batch(cfg, now_ms) else {
                continue;
            };
            // Hoisted above the `BatchReady` emit so that signal can carry the batch key too.
            // It is the first event of a pass, so a consumer that could not key it would have to
            // buffer everything until the pass's second event told it what row to open.
            let item_ids: Vec<String> = batch.iter().map(|t| t.id.clone()).collect();
            let batch_id = crate::perspectives::auto_processor::claim::batch_key(&item_ids);
            // Signal the batch is ready before the pass runs, so listeners
            // (tests, the WS layer) can await "processing started". Tagged with
            // the acting agent like every signal `run_one_pass` emits: the WS
            // layer delivers an untagged event to admin sessions only.
            let mut ready =
                AutoProcessorEvent::new(&uuid, &cfg.processor_id, AutoProcessorStep::BatchReady)
                    .with_items(&item_ids)
                    .with_batch_key(&batch_id);
            if let Ok(me) = did_for_context(context) {
                ready = ready.with_agent_did(&me);
            }
            emit(ready).await;
            let mut perspective_clone = self.clone();
            // Stall-fallback: if this batch has been standing down for its online
            // elected author past `claim_ttl_ms`, escalate past election straight
            // to the claim (the min-DID claim still prevents doubles among peers
            // that escalate together).
            let escalate = watcher.should_escalate(&batch_id, now_ms, cfg.claim_ttl_ms);
            let settle_ms = crate::perspectives::auto_processor::claim::claim_settle_ms(self).await;
            let outcome = match run_one_pass(
                &mut perspective_clone,
                cfg,
                &batch,
                now_ms,
                context,
                escalate,
                settle_ms,
            )
            .await
            {
                Ok(o) => o,
                Err(e) => {
                    log::warn!(
                        "auto_processor `{}` [{}]: run_one_pass errored (batch len={}): {e:#}",
                        cfg.processor_id,
                        uuid,
                        batch.len()
                    );
                    continue;
                }
            };
            match outcome {
                PassOutcome::Won { .. } => {
                    // Sources are on the new InterpretationRun; next tick's
                    // cursor SPARQL skips these ids. Clear any stall clock.
                    watcher.clear_standdown(&batch_id);
                }
                PassOutcome::BackedOff { .. } => {
                    // The winner's `sources` are the durable record, but they
                    // only reach us once their links sync. Hold the ids back
                    // until the claim would have expired so we neither re-race
                    // the batch every debounce window nor lose it if the
                    // winner crashes before writing.
                    watcher.defer_turns(&cfg.processor_id, &item_ids, now_ms, cfg.claim_ttl_ms);
                    watcher.clear_standdown(&batch_id);
                }
                PassOutcome::NotCandidate { .. } => {
                    // Stood down for an *online* elected author. Start/continue
                    // the stall clock so a persistently-inactive elected author
                    // eventually trips the escalation above. Not marked processed
                    // — retried next tick (the author acts, or we escalate).
                    watcher.note_standdown(batch_id, now_ms);
                }
                PassOutcome::AwaitingAuthor
                | PassOutcome::ShapesMissing { .. }
                | PassOutcome::EmptyTranscript => {
                    // Do NOT mark processed, and do NOT accrue stall time:
                    // AwaitingAuthor is "no participant online at all" (the
                    // wait-for-a-participant policy, not a stalled author); the
                    // others are transient config/transcript states.
                }
            }
        }
        TickOutcome::Pending
    }

    /// Reset the fallback sync interval to 30 seconds when new links are added
    /// This ensures that new links get synced quickly
    async fn reset_fallback_sync_interval(&self) {
        *self.fallback_sync_interval.lock().await = Duration::from_secs(30);
        let uuid = self.uuid.clone();
        log::debug!(
            "Reset fallback sync interval to 30 seconds for perspective {}",
            uuid
        );
    }

    pub async fn create_batch(&self) -> String {
        let batch_uuid = Uuid::new_v4().to_string();

        let mut batches = self.batch_store.write().await;

        // Clean up any abandoned batches older than BATCH_TIMEOUT_SECS
        let now = Instant::now();
        let before = batches.len();
        batches.retain(|_id, batch| {
            now.duration_since(batch.created_at).as_secs() < BATCH_TIMEOUT_SECS
        });
        let removed = before - batches.len();
        if removed > 0 {
            log::info!(
                "Cleaned up {} abandoned batch(es) older than {}s",
                removed,
                BATCH_TIMEOUT_SECS
            );
        }

        batches.insert(
            batch_uuid.clone(),
            TimestampedBatch {
                diff: PerspectiveDiff {
                    additions: Vec::new(),
                    removals: Vec::new(),
                },
                updates: Vec::new(),
                reads: Vec::new(),
                created_at: now,
            },
        );
        batch_uuid
    }

    /// Drop a pending batch from the in-memory store without committing it.
    /// Returns `true` if the batch was present, `false` if it had already been
    /// consumed (e.g. by a successful `commit_batch`) or timed out. Callers
    /// that abandon a batch mid-build (a `create_subject` in a loop failing)
    /// should call this so the batch does not linger for `BATCH_TIMEOUT_SECS`
    /// waiting on the next `create_batch` sweep to prune it.
    pub async fn discard_batch(&self, batch_uuid: &str) -> bool {
        self.batch_store.write().await.remove(batch_uuid).is_some()
    }

    pub async fn commit_batch(
        &mut self,
        batch_uuid: String,
        context: &AgentContext,
    ) -> Result<DecoratedPerspectiveDiff, AnyError> {
        self.commit_batch_if(batch_uuid, context, &[]).await
    }
}

pub fn prolog_result(result: String) -> Value {
    let v: Value = serde_json::from_str(&result).unwrap();
    match v {
        Value::String(string) => {
            if string == "true" {
                Value::Bool(true)
            } else if string == "false" {
                Value::Bool(false)
            } else {
                Value::String(string)
            }
        }
        _ => v,
    }
}

/// Whether a member may sit in the ordering chain of a write that stores
/// its entries as `write_status`.
///
/// `not_local` is whether any counting link of that target is not Local.
/// A Shared entry is committed to peers. A target whose links are all Local
/// is not, so naming it as `after` hangs the shared chain off an address
/// those peers never store. A target that also has a Shared link stays.
/// Absent means the target is new in this write, and it stays in.
/// A Local write stays on this executor and may chain on every member.
fn ordering_target_in_chain(write_status: &LinkStatus, not_local: Option<bool>) -> bool {
    *write_status != LinkStatus::Shared || not_local.unwrap_or(true)
}

/// For each target, whether any of its links is not Local.
///
/// `require_counts` drops links whose verdict does not count. The setter
/// passes the store's full list and asks for that. An append has already
/// dropped non-counting persisted links and must keep a staged link whose
/// in-memory judgement is not valid yet, so it passes `false`.
fn member_not_local(
    links: &[DecoratedLinkExpression],
    require_counts: bool,
) -> HashMap<String, bool> {
    let mut out = HashMap::new();
    for link in links {
        if require_counts && !link.counts() {
            continue;
        }
        let not_local = link.status.as_ref() != Some(&LinkStatus::Local);
        out.entry(link.data.target.clone())
            .and_modify(|flag| *flag |= not_local)
            .or_insert(not_local);
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::create_signed_expression;
    use crate::agent::signatures::TestSigner;
    use crate::agent::AgentService;
    use crate::db::Ad4mDb;
    use crate::perspectives::perspective_instance::PerspectiveHandle;
    use crate::prolog_service::init_prolog_service;
    use crate::test_utils::setup_wallet;
    use crate::types::PerspectiveState;
    use fake::{Fake, Faker};
    use uuid::Uuid;

    /// A class registered but not built — as a failed background build
    /// leaves it — gets a new build when its *cached* shape is asked for
    /// again, not only when the shape is first loaded.
    #[test]
    fn a_cached_shape_retries_its_index_build() {
        use crate::perspectives::scope_index::test_support::message_shape;
        use crate::perspectives::scope_index::Readiness;
        use crate::perspectives::sparql_store::SparqlStore;

        let store = SparqlStore::new(None).unwrap();
        let cache = std::sync::RwLock::new(std::collections::HashMap::new());
        let resolver = PerspectiveShapeResolver {
            cache: &cache,
            store: &store,
        };
        let shape = Arc::new(message_shape());
        let (rule, _) = store.scope_index_register(&shape).unwrap().unwrap();
        cache.write().unwrap().insert("Message".to_string(), shape);
        resolver.get_shape("Message").unwrap();
        let start = std::time::Instant::now();
        while store.scope_index_readiness(&rule) != Readiness::Ready {
            assert!(
                start.elapsed() < std::time::Duration::from_secs(10),
                "the cached shape did not restart the class's index build"
            );
            std::thread::sleep(std::time::Duration::from_millis(10));
        }
    }

    /// `online_agents` reports co-located managed users with the same
    /// predicate and window as the auto-processor supervisor (#1070): a user
    /// whose `last_seen` is inside `MANAGED_USER_ONLINE_WINDOW_S` is present for
    /// author election, one just outside it is not. Before #1070 this reader
    /// kept its own 300 s window, so a user whose loop the supervisor was
    /// still running could be missing from election.
    #[tokio::test]
    async fn online_agents_uses_the_managed_user_online_window() {
        use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
        use crate::presence::MANAGED_USER_ONLINE_WINDOW_S;

        let (perspective, _shapes, _ctx) = setup_perspective_no_llm(&[]).await;
        let now = chrono::Utc::now().timestamp();
        // 5 s either side of the boundary absorbs the clock read inside
        // `online_agents`.
        let users = [
            ("presence-fresh@test", "did:key:presence-fresh", now),
            (
                "presence-inside@test",
                "did:key:presence-inside",
                now - MANAGED_USER_ONLINE_WINDOW_S + 5,
            ),
            (
                "presence-outside@test",
                "did:key:presence-outside",
                now - MANAGED_USER_ONLINE_WINDOW_S - 5,
            ),
        ];
        let mut rows: Vec<serde_json::Value> = users
            .iter()
            .map(|(email, did, last_seen)| {
                serde_json::json!({
                    "email": email, "did": did, "password_hash": "x", "last_seen": last_seen,
                })
            })
            .collect();
        // A billing import replaces the whole history and refuses a snapshot
        // that names no existing user: carry each user the shared database
        // holds (another test may have seeded one).
        Ad4mDb::with_global_instance(|db| {
            rows.extend(db.list_users().unwrap().iter().map(|u| {
                serde_json::json!({
                    "email": u.email, "did": u.did,
                    "last_seen": u.last_seen,
                })
            }));
            db.import_from_json(
                serde_json::json!({ "users": rows, "unyt_settlements": [] }),
                None,
            )
        })
        .expect("seed users");
        perspective
            .persisted
            .update(|h| {
                h.shared_url = Some("test://neighbourhood".into());
                h.owners = Some(users.iter().map(|(_, did, _)| did.to_string()).collect());
            })
            .await;

        let mut online: Vec<String> = perspective
            .online_agents()
            .await
            .map(|agents| agents.into_iter().map(|a| a.did).collect())
            .unwrap_or_default();
        online.sort();
        assert_eq!(
            online,
            vec![
                "did:key:presence-fresh".to_string(),
                "did:key:presence-inside".to_string()
            ],
            "online_agents must use the supervisor's {MANAGED_USER_ONLINE_WINDOW_S}s window"
        );
    }

    async fn setup() -> PerspectiveInstance {
        setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();

        // Initialize agent and prolog services for tests
        AgentService::init_global_test_instance();
        init_prolog_service().await;

        let uuid = Uuid::new_v4().to_string();

        let instance = PerspectiveInstance::new(
            PerspectiveHandle {
                uuid,
                name: Some("Test Perspective".to_string()),
                shared_url: None,
                neighbourhood: None,
                state: PerspectiveState::Private,
                owners: None,
            },
            None,
        );

        // Ensure prolog engine pool is initialized
        instance
            .ensure_prolog_engine_pool()
            .await
            .expect("Failed to initialize prolog engine pool");

        instance
    }

    // ── Background loops wake on events ──────────────────────────────
    //
    // On tokio's paused clock: a fixed poll would need its interval to pass
    // (5 s before), so a bound far below it tells the two apart.

    /// A registered, private perspective, as `add_perspective` leaves one,
    /// without starting its other loops or the Prolog engine.
    fn private_perspective() -> PerspectiveInstance {
        setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();
        AgentService::init_global_test_instance();
        let instance = PerspectiveInstance::new(
            PerspectiveHandle {
                uuid: Uuid::new_v4().to_string(),
                name: Some("wakes".to_string()),
                shared_url: None,
                neighbourhood: None,
                state: PerspectiveState::Private,
                owners: None,
            },
            None,
        );
        crate::perspectives::register_perspective(instance.uuid.clone(), instance.clone());
        instance
    }

    /// A neighbourhood on a link language this executor has never loaded, in
    /// `state`: `NeighbourhoodCreationInitiated` as a publish writes it,
    /// `NeighbourhoodJoinInitiated` as a join does.
    async fn set_neighbourhood(instance: &PerspectiveInstance, state: PerspectiveState) {
        update_perspective_with(&instance.uuid, |h| {
            h.shared_url = Some(format!("neighbourhood://{}", Uuid::new_v4()));
            h.neighbourhood = Some(crate::types::DecoratedNeighbourhoodExpression {
                data: crate::types::domain::Neighbourhood {
                    link_language: format!("QmNotLoaded{}", Uuid::new_v4().simple()),
                    ..Default::default()
                },
                ..Default::default()
            });
            h.state = state;
        })
        .await
        .unwrap();
    }

    async fn state_of(instance: &PerspectiveInstance) -> PerspectiveState {
        instance.persisted.load().state.clone()
    }

    #[tokio::test(start_paused = true)]
    async fn a_new_neighbourhood_wakes_the_link_language_loop_at_once() {
        let instance = private_perspective();
        let looping = instance.clone();
        let task = tokio::spawn(async move { looping.ensure_link_language().await });

        // A private perspective waits: nothing happens however long it waits.
        // Not a multiple of any poll interval, so a poll cannot coincide.
        sleep(Duration::from_millis(61_700)).await;
        assert_eq!(state_of(&instance).await, PerspectiveState::Private);

        // The install fails (nothing serves the language), and says so at
        // once rather than on the next tick. As a join: a publish keeps its
        // state through a failed install.
        set_neighbourhood(&instance, PerspectiveState::NeighbourhoodJoinInitiated).await;
        tokio::time::timeout(Duration::from_millis(200), async {
            while state_of(&instance).await != PerspectiveState::LinkLanguageFailedToInstall {
                // A timer, so the paused clock advances while this waits.
                sleep(Duration::from_millis(1)).await;
            }
        })
        .await
        .expect("the new neighbourhood did not wake the link language loop");

        instance.teardown_background_tasks().await;
        task.await.unwrap();
        crate::perspectives::unregister_perspective(&instance.uuid);
    }

    #[tokio::test(start_paused = true)]
    async fn a_failing_install_retries_with_backoff() {
        // As `add_perspective` does: the loop runs before the neighbourhood.
        let instance = private_perspective();
        let looping = instance.clone();
        let task = tokio::spawn(async move { looping.ensure_link_language().await });
        sleep(Duration::from_secs(1)).await;
        set_neighbourhood(&instance, PerspectiveState::NeighbourhoodJoinInitiated).await;

        // Each retry sets the failed state again; clear it to count attempts.
        let attempts_within = |window: Duration| {
            let instance = instance.clone();
            async move {
                let deadline = Instant::now() + window;
                let mut attempts = 0;
                while Instant::now() < deadline {
                    if state_of(&instance).await == PerspectiveState::LinkLanguageFailedToInstall {
                        attempts += 1;
                        instance
                            .persisted
                            .update(|h| h.state = PerspectiveState::NeighbourhoodJoinInitiated)
                            .await;
                    }
                    sleep(Duration::from_millis(10)).await;
                }
                attempts
            }
        };
        // 0, 0.5, 1.5, 3.5 s: four attempts in the first 4 s, not one per 5 s.
        assert_eq!(attempts_within(Duration::from_millis(4_000)).await, 4);
        // Then 7.5, 15.5, 31.5 s, and every 30 s (the cap) to 301.5 s.
        assert_eq!(attempts_within(Duration::from_secs(300)).await, 12);
        // A new link language starts the backoff afresh, not 30 s on.
        set_neighbourhood(&instance, PerspectiveState::NeighbourhoodJoinInitiated).await;
        assert_eq!(attempts_within(Duration::from_millis(4_000)).await, 4);

        instance.teardown_background_tasks().await;
        task.await.unwrap();
        crate::perspectives::unregister_perspective(&instance.uuid);
    }

    /// Links the creator wrote before the link language attached are queued
    /// even when the first install fails and the executor restarts before the
    /// attach: the failed install leaves the state at
    /// `NeighbourhoodCreationInitiated`, and the instance loaded from the
    /// database reads it there.
    #[tokio::test(start_paused = true)]
    async fn the_publish_push_survives_a_failed_first_install_and_a_restart() {
        let mut instance = private_perspective();
        let db = crate::db_backend::db_backend();
        db.add_perspective(&instance.persisted.snapshot()).unwrap();
        let link = instance
            .add_link(
                create_link(),
                LinkStatus::Shared,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap();
        let looping = instance.clone();
        let task = tokio::spawn(async move { looping.ensure_link_language().await });
        set_neighbourhood(&instance, PerspectiveState::NeighbourhoodCreationInitiated).await;
        let address = instance
            .persisted
            .load()
            .neighbourhood
            .clone()
            .unwrap()
            .data
            .link_language;

        // The first install fails: nothing serves the language yet. The paused
        // clock moves only when the loop is idle, in its retry wait.
        sleep(Duration::from_millis(200)).await;
        assert_eq!(
            state_of(&instance).await,
            PerspectiveState::NeighbourhoodCreationInitiated,
            "the failed install moved the state"
        );
        instance.teardown_background_tasks().await;
        task.await.unwrap();
        crate::perspectives::unregister_perspective(&instance.uuid);

        // The commit of the link, with no link language yet, queued it.
        // Clear that, so only the attach's queueing of the shared links can
        // put it back.
        let (_, ids) = db.get_pending_diffs(&instance.uuid, None).unwrap();
        db.clear_pending_diffs(&instance.uuid, ids).unwrap();

        // The restart: a new instance over the stored handle. The links are
        // on disk in an executor, in memory here, so the store is handed over.
        let handle = db
            .get_all_perspectives()
            .unwrap()
            .into_iter()
            .find(|h| h.uuid == instance.uuid)
            .unwrap();
        let mut restarted = PerspectiveInstance::new(handle, None);
        restarted.sparql_store = instance.sparql_store.clone();
        crate::perspectives::register_perspective(restarted.uuid.clone(), restarted.clone());

        // Now the language is up; the attach queues the shared links, where
        // the pending-diffs loop sends them.
        let (tx, mut requests) = tokio::sync::mpsc::unbounded_channel();
        LanguageController::global_instance()
            .set_runtime_for_test(
                &address,
                Some(
                    crate::languages::language_runtime_handle::LanguageRuntimeHandle::from_channel(
                        address.clone(),
                        tx,
                    ),
                ),
            )
            .await;
        let answering = tokio::spawn(async move {
            while let Some(request) = requests.recv().await {
                let _ = request.response_tx.send(Ok("null".to_string()));
            }
        });
        tokio::time::timeout(Duration::from_secs(5), restarted.ensure_link_language())
            .await
            .expect("the link language did not attach");

        let (queued, _) = crate::db_backend::db_backend()
            .get_pending_diffs(&instance.uuid, None)
            .unwrap();
        assert!(
            queued.additions.iter().any(|l| l.data == link.data),
            "the creator's pre-attach link was not pushed"
        );

        assert_eq!(
            state_of(&restarted).await,
            PerspectiveState::LinkLanguageInstalledButNotSynced
        );

        LanguageController::global_instance()
            .set_runtime_for_test(&address, None)
            .await;
        answering.abort();
        restarted.teardown_background_tasks().await;
        crate::perspectives::unregister_perspective(&restarted.uuid);
    }

    #[tokio::test(start_paused = true)]
    async fn teardown_ends_waiting_loops_at_once() {
        let instance = private_perspective();
        let (a, b, c) = (instance.clone(), instance.clone(), instance.clone());
        let tasks = [
            tokio::spawn(async move { a.ensure_link_language().await }),
            tokio::spawn(async move { b.nh_sync_loop().await }),
            tokio::spawn(async move { c.notification_check_loop().await }),
        ];
        sleep(Duration::from_secs(10)).await;

        instance.teardown_background_tasks().await;
        tokio::time::timeout(Duration::from_millis(200), async {
            for task in tasks {
                task.await.unwrap();
            }
        })
        .await
        .expect("a loop outlived teardown");
        crate::perspectives::unregister_perspective(&instance.uuid);
    }

    pub fn create_link() -> Link {
        Link {
            source: format!("https://{}.com", Faker.fake::<String>()),
            target: format!("https://{}.org", Faker.fake::<String>()),
            predicate: Some(format!("https://{}.net", Faker.fake::<String>())),
        }
    }

    /// A removal through `link_mutations` keeps the stored link's status, whatever
    /// status the call names. WS `perspective.removeLinks` (no batch) calls it
    /// with `Shared`, so removing a Local link sent that link to the link language.
    #[tokio::test]
    async fn link_mutations_removal_commits_only_shared_links() {
        let mut perspective = setup().await;
        let context = AgentContext::main_agent();
        let local = perspective
            .add_link(create_link(), LinkStatus::Local, None, &context)
            .await
            .unwrap();
        let shared = perspective
            .add_link(create_link(), LinkStatus::Shared, None, &context)
            .await
            .unwrap();

        // A neighbourhood without a link language: every commit lands in the
        // pending-diff queue, which is exactly what would reach peers.
        perspective
            .persisted
            .update(|h| h.neighbourhood = Some(DecoratedNeighbourhoodExpression::default()))
            .await;
        let uuid = perspective.uuid.clone();

        let input = |l: &DecoratedLinkExpression| {
            serde_json::from_value(serde_json::to_value(LinkExpression::from(l.clone())).unwrap())
                .unwrap()
        };
        let diff = perspective
            .link_mutations(
                LinkMutations {
                    additions: vec![],
                    removals: vec![input(&local), input(&shared)],
                },
                LinkStatus::Shared,
                &context,
            )
            .await
            .unwrap();

        let status_of = |l: &DecoratedLinkExpression| {
            diff.removals
                .iter()
                .find(|r| r.data == l.data)
                .and_then(|r| r.status.clone())
        };
        assert_eq!(status_of(&local), Some(LinkStatus::Local));
        assert_eq!(status_of(&shared), Some(LinkStatus::Shared));

        let mut pending = PerspectiveDiff::empty();
        for _ in 0..100 {
            (pending, _) = crate::db_backend::db_backend()
                .get_pending_diffs(&uuid, None)
                .unwrap();
            if !pending.removals.is_empty() {
                break;
            }
            tokio::time::sleep(std::time::Duration::from_millis(20)).await;
        }
        let committed: Vec<_> = pending.removals.iter().map(|l| l.data.clone()).collect();
        assert_eq!(
            committed,
            vec![shared.data.clone()],
            "only the Shared removal is committed"
        );
        assert!(perspective
            .get_links(&LinkQuery::default())
            .await
            .unwrap()
            .is_empty());
    }

    /// A write the store refuses fails the call, and the call writes nothing:
    /// here one of two links is in the store's metadata vocabulary (#1564).
    /// Before, `persist_link_diff` fell back to writing the links one by one,
    /// logged the refusal and returned `Ok`, so the caller reported both
    /// links added and committed the refused one to the link language.
    #[tokio::test]
    async fn a_link_the_store_refuses_fails_add_links_and_writes_nothing() {
        let mut perspective = setup().await;
        let context = AgentContext::main_agent();
        let sent = record_committed_targets(&perspective).await;

        let result = perspective
            .add_links(
                vec![create_link(), refused_link()],
                LinkStatus::Shared,
                None,
                &context,
            )
            .await;

        assert!(result.is_err(), "the refused link must fail the call");
        assert_only_the_next_write_is_stored_and_sent(&mut perspective, &sent).await;
    }

    /// The same for a batch: `commit_batch` sends nothing to the link language
    /// before the store has taken the diff.
    #[tokio::test]
    async fn a_batch_the_store_refuses_writes_and_sends_nothing() {
        let mut perspective = setup().await;
        let context = AgentContext::main_agent();
        let sent = record_committed_targets(&perspective).await;

        let batch_id = perspective.create_batch().await;
        perspective
            .add_links(
                vec![create_link(), refused_link()],
                LinkStatus::Shared,
                Some(batch_id.clone()),
                &context,
            )
            .await
            .unwrap();
        let result = perspective.commit_batch(batch_id, &context).await;

        assert!(result.is_err(), "the refused link must fail the commit");
        assert_only_the_next_write_is_stored_and_sent(&mut perspective, &sent).await;
    }

    /// A link the store refuses: its predicate is in the metadata vocabulary.
    fn refused_link() -> Link {
        Link {
            source: "ad4m://n".to_string(),
            predicate: Some("ad4m://ontology/author".to_string()),
            target: "did:key:someone".to_string(),
        }
    }

    /// Make `perspective` a neighbourhood and return the targets of the
    /// additions its link language is sent.
    async fn record_committed_targets(
        perspective: &PerspectiveInstance,
    ) -> Arc<std::sync::Mutex<Vec<String>>> {
        let sent = Arc::new(std::sync::Mutex::new(Vec::new()));
        let record = sent.clone();
        perspective
            .persisted
            .update(|h| h.neighbourhood = Some(DecoratedNeighbourhoodExpression::default()))
            .await;
        *perspective.link_language.write().await = Some(Language::with_test_commit(
            "test-link-language".to_string(),
            Arc::new(move |diff: PerspectiveDiff| {
                let targets = diff.additions.into_iter().map(|l| l.data.target);
                record.lock().unwrap().extend(targets);
                Ok(None)
            }),
        ));
        sent
    }

    /// Write one more link and wait for the link language to get it. Commits
    /// go out in order, so anything an earlier call sent has arrived by then.
    async fn assert_only_the_next_write_is_stored_and_sent(
        perspective: &mut PerspectiveInstance,
        sent: &std::sync::Mutex<Vec<String>>,
    ) {
        let next = create_link().normalize();
        perspective
            .add_link(
                next.clone(),
                LinkStatus::Shared,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap();
        tokio::time::timeout(std::time::Duration::from_secs(10), async {
            while !sent.lock().unwrap().contains(&next.target) {
                tokio::time::sleep(std::time::Duration::from_millis(10)).await;
            }
        })
        .await
        .expect("the next write reaches the link language");
        assert_eq!(*sent.lock().unwrap(), vec![next.target.clone()]);
        let stored: Vec<String> = perspective
            .get_links(&LinkQuery::default())
            .await
            .unwrap()
            .into_iter()
            .map(|l| l.data.target.clone())
            .collect();
        assert_eq!(stored, vec![next.target]);
    }

    /// A removal that matches no stored link is not committed, even when the
    /// call names `Shared`. Here a Local link comes back with its timestamp
    /// spelled differently (same instant, `+00:00` for `Z`), so the exact
    /// lookup misses it.
    #[tokio::test]
    async fn link_mutations_unmatched_removal_is_not_committed() {
        let mut perspective = setup().await;
        let context = AgentContext::main_agent();
        let local = perspective
            .add_link(create_link(), LinkStatus::Local, None, &context)
            .await
            .unwrap();
        let shared = perspective
            .add_link(create_link(), LinkStatus::Shared, None, &context)
            .await
            .unwrap();
        perspective
            .persisted
            .update(|h| h.neighbourhood = Some(DecoratedNeighbourhoodExpression::default()))
            .await;
        let uuid = perspective.uuid.clone();

        let input = |l: &DecoratedLinkExpression| -> serde_json::Value {
            serde_json::to_value(LinkExpression::from(l.clone())).unwrap()
        };
        let mut respelled = input(&local);
        let timestamp = chrono::DateTime::parse_from_rfc3339(&local.timestamp)
            .unwrap()
            .to_rfc3339_opts(chrono::SecondsFormat::Nanos, false);
        assert_ne!(timestamp, local.timestamp);
        respelled["timestamp"] = serde_json::Value::String(timestamp);

        let diff = perspective
            .link_mutations(
                LinkMutations {
                    additions: vec![],
                    removals: vec![
                        serde_json::from_value(respelled).unwrap(),
                        serde_json::from_value(input(&shared)).unwrap(),
                    ],
                },
                LinkStatus::Shared,
                &context,
            )
            .await
            .unwrap();
        // The unmatched removal removed nothing, so it is not returned either.
        let returned: Vec<_> = diff.removals.iter().map(|l| l.data.clone()).collect();
        assert_eq!(returned, vec![shared.data.clone()]);

        // The Shared removal is committed in the same diff, so once it is
        // queued the unmatched one would be too.
        let mut pending = PerspectiveDiff::empty();
        for _ in 0..100 {
            (pending, _) = crate::db_backend::db_backend()
                .get_pending_diffs(&uuid, None)
                .unwrap();
            if !pending.removals.is_empty() {
                break;
            }
            tokio::time::sleep(std::time::Duration::from_millis(20)).await;
        }
        let committed: Vec<_> = pending.removals.iter().map(|l| l.data.clone()).collect();
        assert_eq!(committed, vec![shared.data.clone()]);
        let remaining: Vec<_> = perspective
            .get_links(&LinkQuery::default())
            .await
            .unwrap()
            .into_iter()
            .map(|l| l.data)
            .collect();
        assert_eq!(remaining, vec![local.data.clone()]);
    }

    /// Two `collectionSetter` runs in one uncommitted batch stage each member once.
    ///
    /// The store does not show a batch's own additions until it commits, so the
    /// second run used to diff against pre-batch membership and re-stage
    /// everything the first had already added. This is an ordinary sequence, not
    /// an exotic one: the ORM re-snapshots after a batched save precisely so a
    /// later save in the same batch diffs correctly.
    #[tokio::test]
    async fn test_collection_setter_twice_in_one_batch_stages_each_member_once() {
        let mut perspective = setup().await;
        let context = AgentContext::main_agent();
        let source = "we://col/1";
        let predicate = "we://children";

        let commands: Vec<Command> = serde_json::from_value(serde_json::json!([{
            "source": "this",
            "predicate": predicate,
            "target": "value",
            "action": "collectionSetter"
        }]))
        .unwrap();

        let params = |targets: &[&str]| -> Vec<Parameter> {
            serde_json::from_value(serde_json::json!(targets
                .iter()
                .map(|t| serde_json::json!({ "name": "value", "value": t }))
                .collect::<Vec<_>>()))
            .unwrap()
        };

        let batch_id = perspective.create_batch().await;

        perspective
            .execute_commands(
                commands.clone(),
                source.to_string(),
                params(&["we://a", "we://b"]),
                Some(batch_id.clone()),
                &context,
            )
            .await
            .unwrap();

        perspective
            .execute_commands(
                commands.clone(),
                source.to_string(),
                params(&["we://a", "we://b", "we://c"]),
                Some(batch_id.clone()),
                &context,
            )
            .await
            .unwrap();

        let batches = perspective.batch_store.read().await;
        let batch = batches.get(&batch_id).expect("batch is still open");
        let mut staged: Vec<&str> = batch
            .diff
            .additions
            .iter()
            .filter(|l| l.data.source == source && l.data.predicate.as_deref() == Some(predicate))
            .map(|l| l.data.target.as_str())
            .collect();
        staged.sort();

        assert_eq!(
            staged,
            vec!["we://a", "we://b", "we://c"],
            "each member staged exactly once — before the batch-aware read the \
             second run re-added a and b, which the store could not yet see"
        );
    }

    /// A collection set in the same batch that creates its instance still gets
    /// ordering entries.
    ///
    /// This is the create path: `save()` on a new instance opens one batch,
    /// runs the constructor actions that write the class's flag links, sets the
    /// relations, and commits. The strategy lookup classifies the source, and
    /// classification reads the store — where those flag links do not exist
    /// yet.
    #[tokio::test]
    async fn test_ordered_collection_created_in_one_batch_gets_entries() {
        let mut perspective = setup().await;
        let context = AgentContext::main_agent();
        let source = "we://col/5";
        let predicate = "we://children";

        let shacl = r#"{
            "target_class": "we://Collection",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://collection",
                  "min_count": 1, "max_count": 1 },
                { "path": "we://children", "name": "children", "ordering": "linkedList" }
            ]
        }"#;
        perspective
            .register_shape_json(shacl, &context)
            .await
            .expect("register the shape");

        // One batch: write the flag link that makes this URI an instance, then
        // set the ordered collection — exactly what `save()` does on create.
        let commands: Vec<Command> = serde_json::from_value(serde_json::json!([
            { "source": "this", "predicate": "we://flag", "target": "we://collection",
              "action": "addLink" },
        ]))
        .unwrap();
        let setter: Vec<Command> = serde_json::from_value(serde_json::json!([
            { "source": "this", "predicate": predicate, "target": "value",
              "action": "collectionSetter" },
        ]))
        .unwrap();

        let batch_id = perspective.create_batch().await;
        perspective
            .execute_commands(
                commands,
                source.to_string(),
                vec![],
                Some(batch_id.clone()),
                &context,
            )
            .await
            .unwrap();

        let params: Vec<Parameter> = serde_json::from_value(serde_json::json!([
            { "name": "value", "value": "we://x/a" },
            { "name": "value", "value": "we://x/b" },
        ]))
        .unwrap();
        perspective
            .execute_commands(
                setter,
                source.to_string(),
                params,
                Some(batch_id.clone()),
                &context,
            )
            .await
            .unwrap();

        let batches = perspective.batch_store.read().await;
        let batch = batches.get(&batch_id).expect("batch is still open");
        let order_links: Vec<&str> = batch
            .diff
            .additions
            .iter()
            .filter(|l| {
                l.data.source == source
                    && l.data.predicate.as_deref()
                        == Some(crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE)
            })
            .map(|l| l.data.target.as_str())
            .collect();

        assert!(
            !order_links.is_empty(),
            "an ordered collection created in one batch gets its entries — the \
             flag link that classifies the source is staged in the same batch, \
             not yet in the store"
        );
    }

    /// An ordering declaration survives registration and comes back off the
    /// stored shape.
    ///
    /// This is the boundary the ordering feature actually crosses in
    /// production: `@Model` classes register through `Ad4mModel.register`,
    /// which ships `SHACLShape.toJSON()` to `register_shapes`, which turns it
    /// into links via `shape_links` — and `load_shape` reads the strategy
    /// back only from the `ad4m://ordering` link that produces. Both halves of
    /// the feature hang off `ShapeProperty::ordering`: the setter writes no
    /// entries without it, and hydration never reorders. Every other test for
    /// this feature builds its shape from JSON directly, so none of them touch
    /// this path.
    #[tokio::test]
    async fn test_ordering_declaration_survives_sdna_registration() {
        let mut perspective = setup().await;
        let shacl = r#"{
            "target_class": "we://Collection",
            "properties": [
                { "path": "we://name", "name": "name", "datatype": "http://www.w3.org/2001/XMLSchema#string",
                  "min_count": 1, "max_count": 1, "resolve_language": "literal" },
                { "path": "we://children", "name": "children", "ordering": "linkedList" },
                { "path": "we://tags", "name": "tags" }
            ]
        }"#;

        perspective
            .register_shape_json(shacl, &AgentContext::main_agent())
            .await
            .expect("register the shape");

        let shape = perspective.get_shape("Collection").expect("shape");
        let children = shape
            .properties
            .iter()
            .find(|p| p.name == "children")
            .expect("children property is in the stored shape");

        assert_eq!(
            children.ordering.as_deref(),
            Some("linkedList"),
            "the ordering declaration reached the store and came back — without \
             it both the setter and hydration silently do nothing"
        );

        let tags = shape
            .properties
            .iter()
            .find(|p| p.name == "tags")
            .expect("tags property is in the stored shape");
        assert_eq!(
            tags.ordering, None,
            "a relation that declares no ordering stays unordered"
        );
    }

    /// Drive `collectionSetter` once per desired set, all in one batch, and
    /// report what the batch holds for `(source, predicate)` at the end.
    ///
    /// `persist` is seeded outside any batch, so the store really holds it.
    async fn staged_after_batched_sets(
        source: &str,
        predicate: &str,
        persist: &[&str],
        sets: &[&[&str]],
    ) -> (Vec<String>, Vec<String>) {
        let mut perspective = setup().await;
        let context = AgentContext::main_agent();

        for target in persist {
            perspective
                .add_link(
                    Link {
                        source: source.to_string(),
                        predicate: Some(predicate.to_string()),
                        target: target.to_string(),
                    },
                    LinkStatus::Shared,
                    None,
                    &context,
                )
                .await
                .unwrap();
        }

        let commands: Vec<Command> = serde_json::from_value(serde_json::json!([{
            "source": "this",
            "predicate": predicate,
            "target": "value",
            "action": "collectionSetter"
        }]))
        .unwrap();

        let batch_id = perspective.create_batch().await;
        for targets in sets {
            let params: Vec<Parameter> = serde_json::from_value(serde_json::json!(targets
                .iter()
                .map(|t| serde_json::json!({ "name": "value", "value": t }))
                .collect::<Vec<_>>()))
            .unwrap();
            perspective
                .execute_commands(
                    commands.clone(),
                    source.to_string(),
                    params,
                    Some(batch_id.clone()),
                    &context,
                )
                .await
                .unwrap();
        }

        let batches = perspective.batch_store.read().await;
        let batch = batches.get(&batch_id).expect("batch is still open");
        let mine = |l: &LinkExpression| {
            l.data.source == source && l.data.predicate.as_deref() == Some(predicate)
        };
        let mut additions: Vec<String> = batch
            .diff
            .additions
            .iter()
            .filter(|l| mine(l))
            .map(|l| l.data.target.clone())
            .collect();
        let mut removals: Vec<String> = batch
            .diff
            .removals
            .iter()
            .filter(|l| mine(l))
            .map(|l| l.data.target.clone())
            .collect();
        additions.sort();
        removals.sort();
        (additions, removals)
    }

    /// `[A] → [B] → [B, C]` in one batch stages A's removal once, not twice.
    ///
    /// The store still lists A until the batch commits, so the second setter
    /// sees it as present-and-unwanted and would stage the same removal again.
    #[tokio::test]
    async fn test_collection_setter_in_batch_stages_a_removal_once() {
        let (additions, removals) = staged_after_batched_sets(
            "we://col/3",
            "we://children",
            &["we://a"],
            &[&["we://b"], &["we://b", "we://c"]],
        )
        .await;

        assert_eq!(removals, vec!["we://a"], "A is staged for removal once");
        assert_eq!(additions, vec!["we://b", "we://c"]);
    }

    /// `[A] → [B] → [A, B]` in one batch leaves A's original link alone.
    ///
    /// A is dropped and then wanted back before the batch commits. Cancelling
    /// the staged removal keeps the link that is already there; without that it
    /// is removed and re-added under a fresh signature and timestamp, which is
    /// the restamping this diff exists to stop.
    #[tokio::test]
    async fn test_collection_setter_in_batch_cancels_a_reinstated_removal() {
        let (additions, removals) = staged_after_batched_sets(
            "we://col/4",
            "we://children",
            &["we://a"],
            &[&["we://b"], &["we://a", "we://b"]],
        )
        .await;

        assert!(
            removals.is_empty(),
            "A is wanted again, so its staged removal is cancelled: {removals:?}"
        );
        assert_eq!(
            additions,
            vec!["we://b"],
            "only B is staged — A's existing link is untouched, not re-added"
        );
    }

    /// `[A] → [B] → [A]` in one batch nets to nothing staged at all.
    ///
    /// The end state matches the start state, so the batch should carry no
    /// operations for the relation. Getting there needs both reconciliations to
    /// compose: B's addition pruned because it is no longer desired, and A's
    /// removal cancelled because it is desired again. Either one alone leaves
    /// the batch writing a change that undoes itself.
    #[tokio::test]
    async fn test_collection_setter_in_batch_nets_a_round_trip_to_nothing() {
        let (additions, removals) = staged_after_batched_sets(
            "we://col/6",
            "we://children",
            &["we://a"],
            &[&["we://b"], &["we://a"]],
        )
        .await;

        assert!(
            additions.is_empty() && removals.is_empty(),
            "the collection ends where it started, so nothing is staged — \
             additions {additions:?}, removals {removals:?}"
        );
    }

    /// A member the batch has already removed is not reported as still present.
    #[tokio::test]
    async fn test_collection_setter_in_batch_drops_a_removed_member() {
        let mut perspective = setup().await;
        let context = AgentContext::main_agent();
        let source = "we://col/2";
        let predicate = "we://children";

        // Persist a member outside any batch, so the store really holds it.
        perspective
            .add_link(
                Link {
                    source: source.to_string(),
                    predicate: Some(predicate.to_string()),
                    target: "we://a".to_string(),
                },
                LinkStatus::Shared,
                None,
                &context,
            )
            .await
            .unwrap();

        let commands: Vec<Command> = serde_json::from_value(serde_json::json!([{
            "source": "this",
            "predicate": predicate,
            "target": "value",
            "action": "collectionSetter"
        }]))
        .unwrap();

        let batch_id = perspective.create_batch().await;

        // Set the collection to just `b`: `a` is persisted and unwanted, so it
        // is removed within the batch.
        let params: Vec<Parameter> =
            serde_json::from_value(serde_json::json!([{ "name": "value", "value": "we://b" }]))
                .unwrap();
        perspective
            .execute_commands(
                commands.clone(),
                source.to_string(),
                params,
                Some(batch_id.clone()),
                &context,
            )
            .await
            .unwrap();

        let batches = perspective.batch_store.read().await;
        let batch = batches.get(&batch_id).expect("batch is still open");
        let removed: Vec<&str> = batch
            .diff
            .removals
            .iter()
            .filter(|l| l.data.source == source && l.data.predicate.as_deref() == Some(predicate))
            .map(|l| l.data.target.as_str())
            .collect();
        assert_eq!(
            removed,
            vec!["we://a"],
            "the persisted member is removed once"
        );

        let staged: Vec<&str> = batch
            .diff
            .additions
            .iter()
            .filter(|l| l.data.source == source && l.data.predicate.as_deref() == Some(predicate))
            .map(|l| l.data.target.as_str())
            .collect();
        assert_eq!(staged, vec!["we://b"], "only the new member is staged");
    }

    #[tokio::test]
    async fn test_context_aware_prolog_pools() {
        let perspective = setup().await;

        // Test main agent context
        let main_context = crate::agent::AgentContext::main_agent();
        let main_pool_id = perspective.get_pool_id_for_context("test-uuid", &main_context);
        assert_eq!(main_pool_id, "test-uuid");

        // Test user context
        let user_context = crate::agent::AgentContext::managed("did:key:z6MkOne".to_string());
        let user_pool_id = perspective.get_pool_id_for_context("test-uuid", &user_context);
        assert_eq!(user_pool_id, "test-uuid_did:key:z6MkOne");

        // Test different users get different pools
        let user2_context = crate::agent::AgentContext::managed("did:key:z6MkTwo".to_string());
        let user2_pool_id = perspective.get_pool_id_for_context("test-uuid", &user2_context);
        assert_eq!(user2_pool_id, "test-uuid_did:key:z6MkTwo");

        // Verify they're all different
        assert_ne!(main_pool_id, user_pool_id);
        assert_ne!(user_pool_id, user2_pool_id);
        assert_ne!(main_pool_id, user2_pool_id);

        println!("✅ Context-aware prolog pool selection tests passed");
    }

    #[tokio::test]
    async fn test_get_all_links_after_adding_five() {
        let mut perspective = setup().await;
        let mut all_links = Vec::new();

        for _ in 0..5 {
            let link = create_link();
            let expression = perspective
                .add_link(
                    link.clone(),
                    LinkStatus::Local,
                    None,
                    &AgentContext::main_agent(),
                )
                .await
                .unwrap();
            all_links.push(expression);
        }

        let query = LinkQuery::default();
        let mut links = perspective.get_links(&query).await.unwrap();
        assert_eq!(links.len(), 5);
        let mut all_links_sorted = all_links.clone();
        let cmp = |a: &DecoratedLinkExpression, b: &DecoratedLinkExpression| {
            let at = chrono::DateTime::parse_from_rfc3339(&a.timestamp).unwrap();
            let bt = chrono::DateTime::parse_from_rfc3339(&b.timestamp).unwrap();
            at.cmp(&bt)
                .then(a.data.source.cmp(&b.data.source))
                .then(a.data.predicate.cmp(&b.data.predicate))
                .then(a.data.target.cmp(&b.data.target))
                .then(a.author.cmp(&b.author))
        };
        links.sort_by(cmp);
        all_links_sorted.sort_by(cmp);
        assert_eq!(links, all_links_sorted);
    }

    #[tokio::test]
    async fn discard_batch_removes_pending_batch_and_is_idempotent() {
        let mut perspective = setup().await;
        let ctx = AgentContext::main_agent();

        let batch_id = perspective.create_batch().await;

        // First discard: batch is present, removed, returns true.
        assert!(
            perspective.discard_batch(&batch_id).await,
            "first discard should report the batch was present"
        );

        // Second discard on the same id: already gone, returns false.
        assert!(
            !perspective.discard_batch(&batch_id).await,
            "second discard should be a no-op"
        );

        // commit_batch on a discarded id must now fail with the well-known
        // \"No batch found\" error — proves the batch was really pruned.
        let err = perspective
            .commit_batch(batch_id.clone(), &ctx)
            .await
            .expect_err("commit_batch after discard must fail");
        assert!(
            format!("{err}").to_lowercase().contains("no batch found"),
            "unexpected commit_batch error after discard: {err}"
        );

        // Discarding an id that never existed is a no-op, not a panic.
        assert!(
            !perspective.discard_batch("does-not-exist").await,
            "discarding an unknown id should return false without panicking"
        );
    }

    #[tokio::test]
    async fn test_get_links_by_source() {
        let mut perspective = setup().await;
        let mut all_links = Vec::new();
        let source = "ad4m://self";

        for i in 0..5 {
            let mut link = create_link();
            if i % 2 == 0 {
                link.source = source.to_string();
            }

            let expression = perspective
                .add_link(
                    link.clone(),
                    LinkStatus::Shared,
                    None,
                    &AgentContext::main_agent(),
                )
                .await
                .unwrap();
            all_links.push(expression);
        }

        let query = LinkQuery {
            source: Some(source.to_string()),
            ..Default::default()
        };
        let mut links = perspective.get_links(&query).await.unwrap();
        let mut expected_links: Vec<_> = all_links
            .into_iter()
            .filter(|expr| expr.data.source == source)
            .collect();
        assert_eq!(links.len(), expected_links.len());
        let cmp = |a: &DecoratedLinkExpression, b: &DecoratedLinkExpression| {
            let at = chrono::DateTime::parse_from_rfc3339(&a.timestamp).unwrap();
            let bt = chrono::DateTime::parse_from_rfc3339(&b.timestamp).unwrap();
            at.cmp(&bt)
                .then(a.data.predicate.cmp(&b.data.predicate))
                .then(a.data.target.cmp(&b.data.target))
                .then(a.author.cmp(&b.author))
        };
        links.sort_by(cmp);
        expected_links.sort_by(cmp);
        assert_eq!(links, expected_links);
    }

    #[tokio::test]
    async fn test_remove_link() {
        let mut perspective = setup().await;
        let link = create_link();
        let status = LinkStatus::Local;

        // Add a link to the perspective
        let expression = perspective
            .add_link(link.clone(), status, None, &AgentContext::main_agent())
            .await
            .unwrap();

        // Ensure the link is present
        let query = LinkQuery::default();
        let links_before_removal = perspective.get_links(&query).await.unwrap();
        assert!(links_before_removal.contains(&expression));

        // Remove the link from the perspective
        perspective
            .remove_link(expression.clone().into(), None)
            .await
            .unwrap();

        // Ensure the link is no longer present
        let links_after_removal = perspective.get_links(&query).await.unwrap();
        assert!(!links_after_removal.contains(&expression));
    }

    /// A link that could not be checked takes its verdict once the signer's log reaches its
    /// anchor, and a display read drops it when that verdict is `invalid`.
    #[tokio::test]
    async fn a_recheck_rewrites_the_verdict_once_the_log_reaches_the_anchor() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use crate::identity::verdict::InvalidReason;
        use ad4m_identity_core::build::Signer;

        let perspective = setup().await;
        let mut log = TestLog::new(91);
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 0,
            },
        );

        // The device signs anchored at seq 1, which the cached log does not reach yet.
        let key = log.device.key();
        let data = create_link().normalize();
        let timestamp = chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
        let bytes = crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, 1).unwrap();
        let link = LinkExpression {
            author: format!("did:key:{key}"),
            timestamp,
            data,
            proof: ExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature: hex::encode(log.device.sign(&bytes)),
                anchor: Some(1),
            },
            status: Some(LinkStatus::Shared),
        };
        perspective.sparql_store.add_link(&link).unwrap();
        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        assert_eq!(stored[0].verdict, Some(LinkVerdict::CantCheck));
        assert_eq!(
            perspective
                .get_links_shown(&LinkQuery::default())
                .await
                .unwrap()
                .len(),
            1,
            "a display read shows a link that cannot be checked"
        );
        assert_eq!(
            perspective
                .recheck_links(&crate::perspectives::Recheck::CantCheck)
                .await
                .unwrap(),
            0,
            "nothing changed yet"
        );

        // The log reaches seq 1 with a revocation of that device.
        log.revoke_d1();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 1,
            },
        );
        assert_eq!(
            perspective
                .recheck_links(&crate::perspectives::Recheck::CantCheck)
                .await
                .unwrap(),
            1
        );
        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        assert_eq!(
            stored[0].verdict,
            Some(LinkVerdict::Invalid(InvalidReason::Revoked))
        );
        assert!(perspective
            .get_links_shown(&LinkQuery::default())
            .await
            .unwrap()
            .is_empty());
        let limited = LinkQuery {
            limit: Some(10),
            ..Default::default()
        };
        assert!(perspective
            .get_links_shown(&limited)
            .await
            .unwrap()
            .is_empty());
        assert_eq!(
            perspective.get_links(&limited).await.unwrap().len(),
            1,
            "the link stays stored"
        );
        let signers = std::collections::BTreeSet::from([link.author.clone()]);
        assert_eq!(
            perspective
                .recheck_links(&crate::perspectives::Recheck::Signers(signers))
                .await
                .unwrap(),
            0,
            "a re-check is idempotent"
        );
        map.forget(&log.scid());
    }

    /// A link the store counted before its key's revocation stays counted after it: the store
    /// held it first, the one order the executor knows. A link by the revoked key that arrives
    /// after the revocation is stored `flagged` and speaks for nobody, whether it names an
    /// anchor before the revocation or none: whoever holds the key could have signed it today.
    #[tokio::test]
    async fn a_link_counted_before_a_revocation_stays_counted_and_a_later_one_is_flagged() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use ad4m_identity_core::build::Signer;

        let perspective = setup().await;
        let mut log = TestLog::new(92);
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 0,
            },
        );
        // The store confirmed that head just now.
        map.note_confirmed(&log.scid(), chrono::Utc::now().timestamp() as u64);
        let person = ad4m_identity_core::did_of(&log.scid());
        let device = log.device.clone();
        let key = device.key();
        let signed = |anchor: Option<u64>| {
            let data = create_link().normalize();
            let now = chrono::Utc::now();
            let timestamp = now.to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
            let bytes = match anchor {
                Some(anchor) => {
                    crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, anchor)
                        .unwrap()
                }
                None => crate::agent::signatures::hash_data_and_timestamp(&data, &now),
            };
            LinkExpression {
                author: format!("did:key:{key}"),
                timestamp,
                data,
                proof: ExpressionProof {
                    key: format!("did:key:{key}#{key}"),
                    signature: hex::encode(device.sign(&bytes)),
                    anchor,
                },
                status: Some(LinkStatus::Shared),
            }
        };

        let before = signed(Some(0));
        perspective.sparql_store.add_link(&before).unwrap();
        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        assert_eq!(stored[0].verdict, Some(LinkVerdict::Valid));
        assert_eq!(stored[0].person.as_deref(), Some(person.as_str()));

        // The device is revoked at seq 1, and the re-check for its key runs.
        log.revoke_d1();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 1,
            },
        );
        let signers = std::collections::BTreeSet::from([before.author.clone()]);
        assert_eq!(
            perspective
                .recheck_links(&crate::perspectives::Recheck::Signers(signers.clone()))
                .await
                .unwrap(),
            0,
            "the link the store counted before the revocation stays counted"
        );
        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        assert_eq!(stored[0].verdict, Some(LinkVerdict::Valid));
        assert_eq!(stored[0].person.as_deref(), Some(person.as_str()));

        // Whoever holds the revoked key signs again: anchored before the revocation, and
        // with no anchor at all.
        let later = [signed(Some(0)), signed(None)];
        for link in &later {
            perspective.sparql_store.add_link(link).unwrap();
        }
        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        let verdict_of = |link: &LinkExpression| {
            stored
                .iter()
                .find(|s| s.proof.signature == link.proof.signature)
                .map(|s| (s.verdict.clone(), s.person.clone()))
                .expect("stored")
        };
        assert_eq!(
            verdict_of(&before),
            (Some(LinkVerdict::Valid), Some(person.clone()))
        );
        for link in &later {
            assert_eq!(
                verdict_of(link),
                (Some(LinkVerdict::Flagged), None),
                "anchor {:?}",
                link.proof.anchor
            );
        }
        // A logic read counts the first link only; a display read shows all three.
        let counted = perspective
            .get_links(&LinkQuery::default())
            .await
            .unwrap()
            .into_iter()
            .filter(|l| l.proof.valid == Some(true))
            .count();
        assert_eq!(counted, 1);
        assert_eq!(
            perspective
                .get_links_shown(&LinkQuery::default())
                .await
                .unwrap()
                .len(),
            3
        );
        assert_eq!(
            perspective
                .recheck_links(&crate::perspectives::Recheck::Signers(signers))
                .await
                .unwrap(),
            0,
            "a re-check is idempotent"
        );
        map.forget(&log.scid());
    }

    /// A link the store counts, written again while its signer's log is not in the key map,
    /// keeps its place: after a later revocation the re-check still counts it. The control
    /// (no second write) shows the same end state.
    #[tokio::test]
    async fn a_counted_link_written_again_while_its_log_is_unknown_keeps_its_place() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use ad4m_identity_core::build::Signer;

        let mut seen = Vec::new();
        for (seed, replay) in [(110u8, false), (111u8, true)] {
            let perspective = setup().await;
            let mut log = TestLog::new(seed);
            let map = global_key_map();
            map.publish(
                &log.scid(),
                TrustedLog {
                    state: log.chain().state().clone(),
                    trusted: 0,
                },
            );
            map.note_confirmed(&log.scid(), chrono::Utc::now().timestamp() as u64);
            let device = log.device.clone();
            let key = device.key();
            let data = create_link().normalize();
            let timestamp = chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
            let bytes =
                crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, 0).unwrap();
            let link = LinkExpression {
                author: format!("did:key:{key}"),
                timestamp,
                data,
                proof: ExpressionProof {
                    key: format!("did:key:{key}#{key}"),
                    signature: hex::encode(device.sign(&bytes)),
                    anchor: Some(0),
                },
                status: Some(LinkStatus::Shared),
            };
            assert_eq!(
                perspective.sparql_store.add_remote_link(&link).unwrap(),
                crate::perspectives::sparql_store::RemoteWrite::Changed
            );
            let stored = perspective
                .sparql_store
                .get_all_links(&EvalStop::none())
                .unwrap();
            assert_eq!(stored[0].verdict, Some(LinkVerdict::Valid));

            let mut after_replay = None;
            if replay {
                // The log leaves the key map (a restart before the held logs load, an
                // eviction), and the same link arrives again.
                map.forget(&log.scid());
                let _ = perspective.sparql_store.add_remote_link(&link).unwrap();
                let stored = perspective
                    .sparql_store
                    .get_all_links(&EvalStop::none())
                    .unwrap();
                assert_eq!(stored.len(), 1);
                after_replay = stored[0].verdict.clone();
            }

            // The log comes back with the device revoked at seq 1; both re-checks run.
            log.revoke_d1();
            map.publish(
                &log.scid(),
                TrustedLog {
                    state: log.chain().state().clone(),
                    trusted: 1,
                },
            );
            map.note_confirmed(&log.scid(), chrono::Utc::now().timestamp() as u64);
            let signers = std::collections::BTreeSet::from([link.author.clone()]);
            perspective
                .recheck_links(&crate::perspectives::Recheck::Signers(signers))
                .await
                .unwrap();
            perspective
                .recheck_links(&crate::perspectives::Recheck::CantCheck)
                .await
                .unwrap();
            let stored = perspective
                .sparql_store
                .get_all_links(&EvalStop::none())
                .unwrap();
            seen.push((replay, after_replay, stored[0].verdict.clone()));
            map.forget(&log.scid());
        }
        assert_eq!(seen[0].2, Some(LinkVerdict::Valid), "control");
        assert_eq!(seen[1].1, Some(LinkVerdict::Valid), "after the replay");
        assert_eq!(seen[1].2, Some(LinkVerdict::Valid), "after the revocation");
    }

    /// A re-check while the signer's log is not in the key map leaves a counted link as it is:
    /// no `cantCheck` is stored over its `valid`, and no rewrite goes out for it. Once the log
    /// is back with the key revoked, the link still counts: it was here first.
    #[tokio::test]
    async fn a_recheck_while_the_log_is_unknown_keeps_a_counted_link_counted() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use ad4m_identity_core::build::Signer;

        let perspective = setup().await;
        let mut log = TestLog::new(112);
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 0,
            },
        );
        map.note_confirmed(&log.scid(), chrono::Utc::now().timestamp() as u64);
        let person = ad4m_identity_core::did_of(&log.scid());
        let device = log.device.clone();
        let key = device.key();
        let data = create_link().normalize();
        let timestamp = chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
        let bytes = crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, 0).unwrap();
        let link = LinkExpression {
            author: format!("did:key:{key}"),
            timestamp,
            data,
            proof: ExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature: hex::encode(device.sign(&bytes)),
                anchor: Some(0),
            },
            status: Some(LinkStatus::Shared),
        };
        assert_eq!(
            perspective.sparql_store.add_remote_link(&link).unwrap(),
            crate::perspectives::sparql_store::RemoteWrite::Changed
        );

        // The log leaves the key map (an eviction, a reset) and the re-check for the key runs.
        map.forget(&log.scid());
        let signers = std::collections::BTreeSet::from([link.author.clone()]);
        assert_eq!(
            perspective
                .recheck_links(&crate::perspectives::Recheck::Signers(signers.clone()))
                .await
                .unwrap(),
            0,
            "no rewrite of a counted link to cantCheck"
        );
        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        assert_eq!(stored[0].verdict, Some(LinkVerdict::Valid));
        assert_eq!(stored[0].person.as_deref(), Some(person.as_str()));

        // The log comes back with the device revoked at seq 1.
        log.revoke_d1();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 1,
            },
        );
        map.note_confirmed(&log.scid(), chrono::Utc::now().timestamp() as u64);
        perspective
            .recheck_links(&crate::perspectives::Recheck::Signers(signers))
            .await
            .unwrap();
        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        assert_eq!(stored[0].verdict, Some(LinkVerdict::Valid));
        map.forget(&log.scid());
    }

    /// A link that arrives while the signer's cached head is older than `ADMIT_FRESHNESS` is
    /// not counted, whatever its anchor: the store may hold a revocation the cache missed. Once
    /// a refresh brings that revocation, the re-check for the key flags the stored links.
    #[tokio::test]
    async fn a_link_on_a_stale_head_is_not_counted_and_the_revocation_flags_it() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use crate::identity::resolver::ADMIT_FRESHNESS;
        use ad4m_identity_core::build::Signer;

        let perspective = setup().await;
        let mut log = TestLog::new(97);
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 0,
            },
        );
        let now = chrono::Utc::now().timestamp() as u64;
        map.note_confirmed(&log.scid(), now - ADMIT_FRESHNESS - 10);
        let device = log.device.clone();
        let key = device.key();
        let signed = |anchor: Option<u64>| {
            let data = create_link().normalize();
            let now = chrono::Utc::now();
            let timestamp = now.to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
            let bytes = match anchor {
                Some(anchor) => {
                    crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, anchor)
                        .unwrap()
                }
                None => crate::agent::signatures::hash_data_and_timestamp(&data, &now),
            };
            LinkExpression {
                author: format!("did:key:{key}"),
                timestamp,
                data,
                proof: ExpressionProof {
                    key: format!("did:key:{key}#{key}"),
                    signature: hex::encode(device.sign(&bytes)),
                    anchor,
                },
                status: Some(LinkStatus::Shared),
            }
        };

        // The key is revoked in the store, but the cache still holds the head before it. The
        // links come from a peer: a link this executor writes itself is exempt (see below).
        let links = [signed(Some(0)), signed(None)];
        for link in &links {
            assert_eq!(
                perspective.sparql_store.add_remote_link(link).unwrap(),
                crate::perspectives::sparql_store::RemoteWrite::Changed
            );
        }
        for stored in perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap()
        {
            assert_eq!(stored.verdict, Some(LinkVerdict::CantCheck));
            assert_eq!(stored.person, None);
        }
        assert!(perspective
            .get_links(&LinkQuery::default())
            .await
            .unwrap()
            .iter()
            .all(|l| l.proof.valid != Some(true)));

        // A refresh brings the revocation; the re-check for the key flags both links.
        log.revoke_d1();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 1,
            },
        );
        map.note_confirmed(&log.scid(), now);
        let signers = std::collections::BTreeSet::from([links[0].author.clone()]);
        assert_eq!(
            perspective
                .recheck_links(&crate::perspectives::Recheck::Signers(signers))
                .await
                .unwrap(),
            2
        );
        for stored in perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap()
        {
            assert_eq!(stored.verdict, Some(LinkVerdict::Flagged));
            assert_eq!(stored.person, None);
            assert_ne!(stored.proof.valid, Some(true));
        }
        // Nothing on the tick or the lag recovery changes them: they wait for the space's
        // order (identity slice 3.B).
        for scope in [
            crate::perspectives::Recheck::CantCheck,
            crate::perspectives::Recheck::Logged,
        ] {
            assert_eq!(perspective.recheck_links(&scope).await.unwrap(), 0);
        }
        for stored in perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap()
        {
            assert_eq!(stored.verdict, Some(LinkVerdict::Flagged));
        }
        map.forget(&log.scid());
    }

    /// This executor's own device key, copied off the machine and revoked in the store while
    /// the cache still holds the head before it: a link that key signs and that a peer sends
    /// is checked as any other and waits for a fresh head (`cantCheck`); a link this executor
    /// writes itself on the same stale head counts, since it signs it now. The exemption is
    /// the write path's, not the key's.
    #[tokio::test]
    async fn a_remote_link_by_this_executors_own_key_waits_for_a_fresh_head_too() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use crate::identity::resolver::ADMIT_FRESHNESS;
        use ad4m_identity_core::build::Signer;

        let perspective = setup().await;
        let log = TestLog::new(98);
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 0,
            },
        );
        let now = chrono::Utc::now().timestamp() as u64;
        map.note_confirmed(&log.scid(), now - ADMIT_FRESHNESS - 10);
        let device = log.device.clone();
        let key = device.key();
        let signed = |target: &str| {
            let mut data = create_link().normalize();
            data.target = target.to_string();
            let now = chrono::Utc::now();
            let timestamp = now.to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
            let bytes =
                crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, 0).unwrap();
            LinkExpression {
                author: format!("did:key:{key}"),
                timestamp,
                data,
                proof: ExpressionProof {
                    key: format!("did:key:{key}#{key}"),
                    signature: hex::encode(device.sign(&bytes)),
                    anchor: Some(0),
                },
                status: Some(LinkStatus::Shared),
            }
        };
        // The key is a managed user's agent on this executor.
        Ad4mDb::with_global_instance(|db| {
            db.add_user(&format!("did:key:{key}"), Some("own@test"), Some("pw"))
        })
        .unwrap();
        let mine = signed("mine");
        let theirs = signed("theirs");
        perspective.sparql_store.add_link(&mine).unwrap();
        assert_eq!(
            perspective.sparql_store.add_remote_link(&theirs).unwrap(),
            crate::perspectives::sparql_store::RemoteWrite::Changed
        );
        let verdict_of = |target: &str| {
            perspective
                .sparql_store
                .get_all_links(&EvalStop::none())
                .unwrap()
                .into_iter()
                .find(|l| l.data.target == target)
                .map(|l| (l.verdict, l.person))
                .unwrap()
        };
        assert_eq!(
            verdict_of("mine"),
            (
                Some(LinkVerdict::Valid),
                Some(ad4m_identity_core::did_of(&log.scid()))
            ),
            "written here: counts on the stale head"
        );
        assert_eq!(
            verdict_of("theirs"),
            (Some(LinkVerdict::CantCheck), None),
            "from a peer: waits for a fresh head, own key or not"
        );
        map.forget(&log.scid());
    }

    /// `addLinkExpression` writes what the caller hands it, already signed, so it is judged
    /// as a peer's link whatever key signed it. A local caller with write access hands it a
    /// link signed by a foreign key (revoked in the store, the cache on the head before): it
    /// waits for a fresh head (`cantCheck`), as it would from a peer. So does a link signed
    /// by a managed user's key — the exemption belongs to a proof this executor creates
    /// during the call (`add_link` and the paths through it), not to a key it holds.
    #[tokio::test]
    async fn a_foreign_link_written_locally_waits_for_a_fresh_head() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use crate::identity::resolver::ADMIT_FRESHNESS;
        use ad4m_identity_core::build::Signer;

        let mut perspective = setup().await;
        let map = global_key_map();
        let now = chrono::Utc::now().timestamp() as u64;
        let stale = |log: &TestLog| {
            map.publish(
                &log.scid(),
                TrustedLog {
                    state: log.chain().state().clone(),
                    trusted: 0,
                },
            );
            map.note_confirmed(&log.scid(), now - ADMIT_FRESHNESS - 10);
        };
        let signed = |log: &TestLog, target: &str| {
            let key = log.device.key();
            let mut data = create_link().normalize();
            data.target = target.to_string();
            let timestamp = chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
            let bytes =
                crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, 0).unwrap();
            LinkExpression {
                author: format!("did:key:{key}"),
                timestamp,
                data,
                proof: ExpressionProof {
                    key: format!("did:key:{key}#{key}"),
                    signature: hex::encode(log.device.sign(&bytes)),
                    anchor: Some(0),
                },
                status: Some(LinkStatus::Local),
            }
        };
        let foreign = TestLog::new(95);
        let own = TestLog::new(96);
        stale(&foreign);
        stale(&own);
        Ad4mDb::with_global_instance(|db| {
            db.add_user(
                &format!("did:key:{}", own.device.key()),
                Some("own96@test"),
                Some("pw"),
            )
        })
        .unwrap();

        let theirs = perspective
            .add_link_expression(signed(&foreign, "theirs"), LinkStatus::Local, None)
            .await
            .unwrap();
        let mine = perspective
            .add_link_expression(signed(&own, "mine"), LinkStatus::Local, None)
            .await
            .unwrap();
        let stored = |target: &str| {
            perspective
                .sparql_store
                .get_all_links(&EvalStop::none())
                .unwrap()
                .into_iter()
                .find(|l| l.data.target == target)
                .map(|l| (l.verdict, l.person))
                .unwrap()
        };
        assert_eq!(
            stored("theirs"),
            (Some(LinkVerdict::CantCheck), None),
            "a foreign key's link, written locally: {theirs:?}"
        );
        assert_eq!(
            stored("mine"),
            (Some(LinkVerdict::CantCheck), None),
            "this executor's agent's key, but the proof is the caller's: {mine:?}"
        );
        map.forget(&foreign.scid());
        map.forget(&own.scid());
    }

    /// `perspective.addLinkExpression` takes a proof the caller supplied, so what it writes is
    /// judged as a peer's link: the fresh-head exemption belongs to a proof this executor
    /// creates during the call, not to a key it holds. A link signed elsewhere by this
    /// executor's own device key (copied off the machine), handed in through
    /// `add_link_expression` while the signer's cached head is older than `ADMIT_FRESHNESS`,
    /// is stored `cantCheck`; the same identity's link this executor signs now through
    /// `add_link` still counts.
    #[tokio::test]
    async fn a_supplied_link_by_this_executors_key_waits_for_a_fresh_head() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use crate::identity::resolver::ADMIT_FRESHNESS;
        use ad4m_identity_core::build::Signer;

        let mut perspective = setup().await;

        // The test identity's device `d1` is this executor's own key: the main agent's
        // wallet secret, as a copy of the key off the machine would hold it.
        let secret = crate::wallet::wallet_backend()
            .get_secret_key(crate::wallet::KEY_NAME_MAIN)
            .expect("the test wallet holds the main key");
        let device = ed25519_dalek::SigningKey::from_bytes(
            &secret[..32]
                .try_into()
                .expect("the wallet holds a 32-byte ed25519 secret"),
        );
        let log = TestLog::with_device(93, device);
        assert_eq!(
            format!("did:key:{}", log.device.key()),
            crate::agent::did(),
            "the test identity's device is this executor's key"
        );
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 0,
            },
        );
        // The store confirmed that head longer than ADMIT_FRESHNESS ago.
        let now = chrono::Utc::now().timestamp() as u64;
        map.note_confirmed(&log.scid(), now - ADMIT_FRESHNESS - 10);

        // Signed elsewhere by the copied key: the shape `create_signed_expression_anchored`
        // produces, but the proof arrives with the link — the caller supplied it.
        let key = log.device.key();
        let data = {
            let mut data = create_link().normalize();
            data.target = "supplied".to_string();
            data
        };
        let timestamp = chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
        let bytes = crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, 0).unwrap();
        let supplied = LinkExpression {
            author: format!("did:key:{key}"),
            timestamp,
            data: data.clone(),
            proof: ExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature: hex::encode(log.device.sign(&bytes)),
                anchor: Some(0),
            },
            status: Some(LinkStatus::Local),
        };
        perspective
            .add_link_expression(supplied, LinkStatus::Local, None)
            .await
            .unwrap();

        // Signed here: `add_link` creates the proof during the call, so the link keeps the
        // local write's exemption.
        perspective
            .add_link(
                Link {
                    source: data.source.clone(),
                    predicate: data.predicate.clone(),
                    target: "own".to_string(),
                },
                LinkStatus::Local,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap();

        let stored = |target: &str| {
            perspective
                .sparql_store
                .get_all_links(&EvalStop::none())
                .unwrap()
                .into_iter()
                .find(|l| l.data.target == target)
                .unwrap_or_else(|| panic!("no stored link with target {target}"))
        };
        let supplied = stored("supplied");
        assert_eq!(
            supplied.verdict,
            Some(LinkVerdict::CantCheck),
            "the caller-supplied proof waits for a fresh head"
        );
        assert_eq!(supplied.person, None);
        assert_ne!(supplied.proof.valid, Some(true), "it does not count");
        let own = stored("own");
        assert_eq!(
            (own.verdict.clone(), own.person.clone()),
            (
                Some(LinkVerdict::Valid),
                Some(ad4m_identity_core::did_of(&log.scid()))
            ),
            "the link this executor signs counts on the stale head"
        );
        assert_eq!(own.proof.valid, Some(true));
        map.forget(&log.scid());
    }

    /// The reply and the link-added event carry the judgement the store
    /// wrote, not a verdict computed before signer discovery: a link one of
    /// this executor's agents signs is checked as its own when stored
    /// (`valid` + person on a stale head), while a plain `check_signed` —
    /// what the decoration ran before `persist_link_diff` filled the key
    /// map — still reports `cantCheck` with no person.
    #[tokio::test]
    async fn add_link_expression_returns_the_stored_judgement() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use crate::identity::resolver::ADMIT_FRESHNESS;

        let mut perspective = setup().await;

        // The signer's log lists this executor's own key, so `add_link` signs
        // for it: the store checks the link as this executor's own write.
        let secret = crate::wallet::wallet_backend()
            .get_secret_key(crate::wallet::KEY_NAME_MAIN)
            .expect("the test wallet holds the main key");
        let device = ed25519_dalek::SigningKey::from_bytes(
            &secret[..32]
                .try_into()
                .expect("the wallet holds a 32-byte ed25519 secret"),
        );
        let log = TestLog::with_device(103, device);
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 0,
            },
        );
        let now = chrono::Utc::now().timestamp() as u64;
        map.note_confirmed(&log.scid(), now - ADMIT_FRESHNESS - 10);

        let reply = perspective
            .add_link(
                create_link(),
                LinkStatus::Local,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap();
        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        assert_eq!(stored.len(), 1);
        assert_eq!(
            stored[0].verdict,
            Some(LinkVerdict::Valid),
            "the local write counts on the stale head"
        );
        assert_eq!(
            reply.verdict, stored[0].verdict,
            "the reply reports the stored judgement"
        );
        assert_eq!(reply.person, stored[0].person);
        assert_eq!(reply.proof.valid, stored[0].proof.valid);
        // A plain `check_signed` — what the decoration ran before
        // `persist_link_diff` filled the key map — still reports `cantCheck`
        // with no person: the stored judgement is the write path's.
        let checked = LinkExpression::from(reply.clone()).check();
        assert_eq!(checked.verdict, LinkVerdict::CantCheck);
        assert_eq!(checked.person, None);
        map.forget(&log.scid());
    }

    /// `update_link` reads back the judgement the store wrote, as every
    /// other write path does through `stored_judgements`: on a stale head
    /// the reply and the `link-updated` event carry the `valid` + person
    /// the store wrote, not the `cantCheck` the decoration computed before
    /// `persist_link_diff` ran signer discovery.
    #[tokio::test]
    async fn update_link_returns_the_stored_judgement() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use crate::identity::resolver::ADMIT_FRESHNESS;

        let mut perspective = setup().await;

        // The signer's log lists this executor's own key, so `update_link`
        // signs for it: the store checks the link as this executor's own
        // write (`valid` + person), while the head is stale for anything
        // judged as a peer's.
        let secret = crate::wallet::wallet_backend()
            .get_secret_key(crate::wallet::KEY_NAME_MAIN)
            .expect("the test wallet holds the main key");
        let device = ed25519_dalek::SigningKey::from_bytes(
            &secret[..32]
                .try_into()
                .expect("the wallet holds a 32-byte ed25519 secret"),
        );
        let log = TestLog::with_device(104, device);
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 0,
            },
        );
        let now = chrono::Utc::now().timestamp() as u64;
        map.note_confirmed(&log.scid(), now - ADMIT_FRESHNESS - 10);

        let context = AgentContext::main_agent();
        let added = perspective
            .add_link(create_link(), LinkStatus::Local, None, &context)
            .await
            .unwrap();
        let mut new_link = create_link();
        new_link.target = "t://updated".to_string();
        let updated = perspective
            .update_link(LinkExpression::from(added), new_link, None, &context)
            .await
            .unwrap();

        let stored = perspective
            .sparql_store
            .get_link(
                &EvalStop::none(),
                &updated.data.source,
                updated.data.predicate.as_deref(),
                &updated.data.target,
                &updated.author,
                &updated.timestamp,
            )
            .unwrap()
            .expect("the updated link is stored");
        assert_eq!(
            stored.verdict,
            Some(LinkVerdict::Valid),
            "the local write counts on the stale head"
        );
        assert_eq!(
            updated.verdict, stored.verdict,
            "the reply reports the stored judgement"
        );
        assert_eq!(updated.person, stored.person);
        assert_eq!(updated.proof.valid, stored.proof.valid);
        map.forget(&log.scid());
    }

    /// The batch path reads the judgement back too: an update committed in a
    /// batch, on a stale head the commit's own signer preparation refreshes,
    /// publishes a `link-updated` event whose new link carries the verdict the
    /// store wrote (`valid`), not the `cantCheck` it was decorated with before
    /// `prepare_link_signers` ran.
    ///
    /// Red while the batch reads back only the additions: the event's new link
    /// keeps `cantCheck`.
    #[tokio::test]
    async fn commit_batch_publishes_the_stored_judgement_of_an_updated_link() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use crate::identity::resolver::ADMIT_FRESHNESS;

        let mut perspective = setup().await;
        let secret = crate::wallet::wallet_backend()
            .get_secret_key(crate::wallet::KEY_NAME_MAIN)
            .expect("the test wallet holds the main key");
        let device = ed25519_dalek::SigningKey::from_bytes(
            &secret[..32]
                .try_into()
                .expect("the wallet holds a 32-byte ed25519 secret"),
        );
        let log = TestLog::with_device(105, device);
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 0,
            },
        );
        let now = chrono::Utc::now().timestamp() as u64;
        map.note_confirmed(&log.scid(), now - ADMIT_FRESHNESS - 10);

        let context = AgentContext::main_agent();
        let old: LinkExpression = perspective
            .add_link(create_link(), LinkStatus::Local, None, &context)
            .await
            .unwrap()
            .into();
        let mut new_link = create_link();
        new_link.target = "t://batch-updated".to_string();
        let batch_id = perspective.create_batch().await;
        perspective
            .update_link(old, new_link.clone(), Some(batch_id.clone()), &context)
            .await
            .unwrap();
        let mut rx = crate::pubsub::get_global_pubsub().await.subscribe_events();
        perspective.commit_batch(batch_id, &context).await.unwrap();

        let uuid = perspective.uuid.clone();
        let mut newest = None;
        while let Ok(event) = rx.try_recv() {
            if event.topic == Topic::LinkUpdated
                && event.perspective.as_deref() == Some(uuid.as_str())
            {
                newest = Some(event.payload.clone());
            }
        }
        let event = newest.expect("the batch published a link-updated event");
        assert_eq!(event["newLink"]["data"]["target"], new_link.target.as_str());
        let stored = perspective
            .get_links(&LinkQuery {
                source: Some(new_link.source.clone()),
                target: Some(new_link.target.clone()),
                ..Default::default()
            })
            .await
            .unwrap();
        assert_eq!(stored[0].verdict, Some(LinkVerdict::Valid));
        assert_eq!(
            event["newLink"]["verdict"],
            serde_json::to_value(&stored[0].verdict).unwrap(),
            "the event reports the stored judgement"
        );
        map.forget(&log.scid());
    }

    /// Membership is reconciled the way a model query reads it: a member
    /// whose only stored link does not count is set anew, not kept. Here the
    /// member's one link is forged, so the store judges it `invalid`.
    #[tokio::test]
    async fn test_collection_setter_readds_a_member_whose_only_link_does_not_count() {
        let mut perspective = setup().await;
        let context = AgentContext::main_agent();
        let source = "we://col/invalid-member";
        let predicate = "we://children";
        let member = "we://m";

        let signer = TestSigner::generate();
        let mut forged: LinkExpression = signer
            .sign(
                Link {
                    source: source.to_string(),
                    predicate: Some(predicate.to_string()),
                    target: member.to_string(),
                }
                .normalize(),
            )
            .into();
        forged.proof.signature = "ab".repeat(64);
        forged.status = Some(LinkStatus::Shared);
        perspective.sparql_store.add_link(&forged).unwrap();
        assert!(perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap()
            .iter()
            .all(|l| l.proof.valid != Some(true)));

        let commands: Vec<Command> = serde_json::from_value(serde_json::json!([{
            "source": "this",
            "predicate": predicate,
            "target": "value",
            "action": "collectionSetter"
        }]))
        .unwrap();
        let params: Vec<Parameter> = serde_json::from_value(serde_json::json!([
            { "name": "value", "value": member }
        ]))
        .unwrap();
        perspective
            .execute_commands(commands, source.to_string(), params, None, &context)
            .await
            .unwrap();

        let links = perspective.get_links(&LinkQuery::default()).await.unwrap();
        assert!(
            links
                .iter()
                .any(|l| l.data.target == member && l.proof.valid == Some(true)),
            "the member must be set by a link that counts"
        );
    }

    /// The batched partner of
    /// `test_collection_setter_readds_a_member_whose_only_link_does_not_count`:
    /// a non-counting persisted link must not hide the counting link the
    /// first batched save staged. If it did, the second save in the same
    /// batch would diff against a membership that still looks empty and
    /// stage the member again — and the commit would write two links.
    #[tokio::test]
    async fn test_collection_setter_in_batch_stages_one_counting_link_for_a_member_whose_only_link_does_not_count(
    ) {
        let mut perspective = setup().await;
        let context = AgentContext::main_agent();
        let source = "we://col/invalid-member-batched";
        let predicate = "we://children";
        let member = "we://m";

        let signer = TestSigner::generate();
        let mut forged: LinkExpression = signer
            .sign(
                Link {
                    source: source.to_string(),
                    predicate: Some(predicate.to_string()),
                    target: member.to_string(),
                }
                .normalize(),
            )
            .into();
        forged.proof.signature = "ab".repeat(64);
        forged.status = Some(LinkStatus::Shared);
        perspective.sparql_store.add_link(&forged).unwrap();

        let commands: Vec<Command> = serde_json::from_value(serde_json::json!([{
            "source": "this",
            "predicate": predicate,
            "target": "value",
            "action": "collectionSetter"
        }]))
        .unwrap();
        let params = || -> Vec<Parameter> {
            serde_json::from_value(serde_json::json!([
                { "name": "value", "value": member }
            ]))
            .unwrap()
        };

        let batch_id = perspective.create_batch().await;
        for _ in 0..2 {
            perspective
                .execute_commands(
                    commands.clone(),
                    source.to_string(),
                    params(),
                    Some(batch_id.clone()),
                    &context,
                )
                .await
                .unwrap();
        }
        {
            let batches = perspective.batch_store.read().await;
            let batch = batches.get(&batch_id).expect("batch is still open");
            let staged = batch
                .diff
                .additions
                .iter()
                .filter(|l| {
                    l.data.source == source
                        && l.data.predicate.as_deref() == Some(predicate)
                        && l.data.target == member
                })
                .count();
            assert_eq!(
                staged, 1,
                "the second save must not stage the member again — its first \
                 staged link was hidden by the persisted one that does not count"
            );
        }
        perspective.commit_batch(batch_id, &context).await.unwrap();

        let counting: Vec<_> = perspective
            .get_links(&LinkQuery {
                source: Some(source.to_string()),
                predicate: Some(predicate.to_string()),
                ..Default::default()
            })
            .await
            .unwrap()
            .into_iter()
            .filter(|l| l.data.target == member && l.proof.valid == Some(true))
            .collect();
        assert_eq!(
            counting.len(),
            1,
            "the member gets exactly one counting link however many saves the batch runs"
        );
    }

    /// A minimal class for the verdict tests: a constructor and one scalar
    /// property (`title`) declared `local: true` with a setter — so every
    /// kind of definition link exists to corrupt: `http://www.w3.org/1999/02/22-rdf-syntax-ns#type`, `ad4m://shape`,
    /// `http://www.w3.org/ns/shacl#path`, `ad4m://setter`, `ad4m://constructor`, `ad4m://local`.
    const VERDICT_SDNA: &str = r#"{
      "target_class": "ns://Verdicted",
      "constructor_actions": [
        {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"ns://Verdicted"}
      ],
      "properties": [
        {"path":"ns://title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,"local":true,
         "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://title","target":"value"}]}
      ]
    }"#;

    /// Write `class`'s SHACL into the perspective's store link by link, as
    /// `add_sdna` emits them, signed by `signer` — except the
    /// (source-suffix, predicate) pairs named in `not_counting`, whose
    /// signatures are corrupted after signing: the store keeps them and
    /// judges them `invalid`, so nothing may let them decide the schema.
    /// Peers send schema this way; `signer` is a second identity so the
    /// links are not this executor's own writes.
    fn store_shacl_links(
        perspective: &PerspectiveInstance,
        class: &str,
        sdna: &str,
        not_counting: &[(&str, &str)],
        signer: &TestSigner,
    ) {
        let sdna = sdna.replace("Verdicted", class);
        for l in crate::perspectives::shacl_parser::parse_shacl_to_links(&sdna, class).unwrap() {
            let mut le = LinkExpression::from(signer.sign(l.normalize()));
            if not_counting.iter().any(|(suffix, predicate)| {
                le.data.source.ends_with(suffix) && le.data.predicate.as_deref() == Some(predicate)
            }) {
                le.proof.signature = "ab".repeat(64);
            }
            le.status = Some(LinkStatus::Shared);
            perspective.sparql_store.add_link(&le).unwrap();
        }
    }

    /// A class's schema reads only the links that count — the same
    /// `proof.valid == Some(true)` cut a model query makes on the reifier.
    /// A `http://www.w3.org/1999/02/22-rdf-syntax-ns#type` or `ad4m://shape` link that does not count registers
    /// nothing: `get_shape` answers `MissingShape` and the class listing
    /// does not name it, exactly as if the definition had never arrived.
    #[tokio::test]
    async fn a_class_whose_type_or_shape_link_does_not_count_has_no_shape() {
        let perspective = setup().await;
        let signer = TestSigner::generate();
        store_shacl_links(
            &perspective,
            "Typed",
            VERDICT_SDNA,
            &[(
                "ns://Typed",
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            )],
            &signer,
        );
        store_shacl_links(
            &perspective,
            "Shaped",
            VERDICT_SDNA,
            &[("ns://Shaped", "ad4m://shape")],
            &signer,
        );
        store_shacl_links(&perspective, "Counted", VERDICT_SDNA, &[], &signer);

        for class in ["Typed", "Shaped"] {
            assert!(
                perspective.get_shape(class).is_err(),
                "{class}: a definition link that does not count must leave the class unloaded"
            );
        }
        assert!(
            perspective.get_shape("Counted").is_ok(),
            "the counting control loads"
        );

        let names = crate::perspectives::subject_classes_of::all_subject_class_names(
            &EvalStop::none(),
            &perspective.sparql_store,
        )
        .unwrap();
        assert!(
            !names.iter().any(|n| n == "Typed"),
            "a type link that does not count registers no class: {names:?}"
        );
        assert!(
            names.iter().any(|n| n == "Counted"),
            "the counting control is listed: {names:?}"
        );
    }

    /// The shape registry reads the same cut: a class or shape whose links
    /// do not count is absent from `class_names`, `class_keys` and `shapes`,
    /// as `get_shape` already has it.
    #[tokio::test]
    async fn the_shape_registry_lists_only_classes_whose_links_count() {
        let perspective = setup().await;
        let signer = TestSigner::generate();
        store_shacl_links(
            &perspective,
            "Typed",
            VERDICT_SDNA,
            &[(
                "ns://Typed",
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            )],
            &signer,
        );
        store_shacl_links(
            &perspective,
            "Shaped",
            VERDICT_SDNA,
            &[("ns://Shaped", "ad4m://shape")],
            &signer,
        );
        store_shacl_links(&perspective, "Counted", VERDICT_SDNA, &[], &signer);

        assert_eq!(
            perspective.class_names().unwrap(),
            ["Counted"],
            "Typed and Shaped have a definition link that does not count"
        );
        assert_eq!(perspective.class_keys().unwrap(), ["Counted"]);
        let shapes = perspective.shapes(None).unwrap();
        let names: Vec<&str> = shapes.iter().map(|s| s.name.as_str()).collect();
        assert_eq!(names, ["Counted"]);
    }

    /// `http://www.w3.org/ns/shacl#path` is a required join in the shape read: the property drops
    /// out of the shape when the only link asserting it does not count. The
    /// OPTIONAL fields are cut the same way — an `ad4m://local` that does
    /// not count leaves the property Shared.
    #[tokio::test]
    async fn a_property_whose_path_or_local_link_does_not_count_drops_from_the_shape() {
        let perspective = setup().await;
        let signer = TestSigner::generate();
        store_shacl_links(
            &perspective,
            "Pathed",
            VERDICT_SDNA,
            &[("Pathed.title", "http://www.w3.org/ns/shacl#path")],
            &signer,
        );
        store_shacl_links(
            &perspective,
            "Localled",
            VERDICT_SDNA,
            &[("Localled.title", "ad4m://local")],
            &signer,
        );
        store_shacl_links(&perspective, "Counted", VERDICT_SDNA, &[], &signer);

        let pathed = perspective
            .get_shape("Pathed")
            .expect("the rest of the shape counts, so it loads");
        assert!(
            !pathed.properties.iter().any(|p| p.name == "title"),
            "a property whose only http://www.w3.org/ns/shacl#path does not count is no property: {:?}",
            pathed
                .properties
                .iter()
                .map(|p| &p.name)
                .collect::<Vec<_>>()
        );

        let localled = perspective.get_shape("Localled").expect("shape");
        let title = localled
            .properties
            .iter()
            .find(|p| p.name == "title")
            .expect("the property itself still counts");
        assert!(
            !title.local,
            "an ad4m://local that does not count must not make the property local"
        );

        let counted = perspective.get_shape("Counted").expect("shape");
        let title = counted
            .properties
            .iter()
            .find(|p| p.name == "title")
            .expect("control property");
        assert!(title.local, "the counting control reads local: {title:?}");
    }

    /// A property whose only `ad4m://setter` does not count is read as
    /// having no setter — a write skips it exactly as it skips an
    /// undeclared property; a definition link that does not count must not
    /// run an action.
    #[tokio::test]
    async fn a_property_whose_only_setter_does_not_count_has_no_setter() {
        let perspective = setup().await;
        let signer = TestSigner::generate();
        store_shacl_links(
            &perspective,
            "Setterless",
            VERDICT_SDNA,
            &[("Setterless.title", "ad4m://setter")],
            &signer,
        );
        store_shacl_links(&perspective, "Counted", VERDICT_SDNA, &[], &signer);

        assert!(
            perspective
                .get_property_setter_actions("Setterless", "title")
                .await
                .unwrap()
                .is_none(),
            "a setter whose only link does not count is no setter"
        );
        assert!(
            perspective
                .get_property_setter_actions("Counted", "title")
                .await
                .unwrap()
                .is_some(),
            "the counting control has its setter"
        );
    }

    /// The class-level partner of the setter test: an `ad4m://constructor`
    /// that does not count reads as absent, so `create_subject` fails with
    /// the same "No SHACL constructor" error an unregistered class gets.
    #[tokio::test]
    async fn a_constructor_that_does_not_count_is_no_constructor() {
        let mut perspective = setup().await;
        let signer = TestSigner::generate();
        store_shacl_links(
            &perspective,
            "Ctorless",
            VERDICT_SDNA,
            &[("CtorlessShape", "ad4m://constructor")],
            &signer,
        );
        store_shacl_links(&perspective, "Counted", VERDICT_SDNA, &[], &signer);

        let err = perspective
            .get_constructor_actions("Ctorless")
            .await
            .unwrap_err();
        assert!(err.to_string().contains("No SHACL constructor"), "{err}");
        let err = perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Ctorless".to_string()),
                    query: None,
                },
                "ns://i/ctorless".to_string(),
                None,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap_err();
        assert!(err.to_string().contains("No SHACL constructor"), "{err}");
        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Counted".to_string()),
                    query: None,
                },
                "ns://i/counted".to_string(),
                None,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect("the counting control's constructor runs");
    }

    /// A definition link that comes to count is picked up: SHACL that
    /// arrived `cantCheck` registers nothing, the re-check that finds the
    /// signer's log rewrites the verdicts and publishes them — and the
    /// shape cache must not shadow the rewrite (a class a peer registered
    /// loads the moment its links count, a later property appears with
    /// them).
    #[tokio::test]
    async fn a_definition_link_that_comes_to_count_is_picked_up_after_a_recheck() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use ad4m_identity_core::build::Signer;

        let perspective = setup().await;
        let map = global_key_map();
        // Nothing of this log is known yet, so its anchored links land
        // `cantCheck`: signed and well-formed, but unverifiable here.
        let log = TestLog::new(94);
        let key = log.device.key();
        let sign = |l: Link| {
            let data = l.normalize();
            let timestamp = chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
            let bytes =
                crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, 0).unwrap();
            LinkExpression {
                author: format!("did:key:{key}"),
                timestamp,
                data,
                proof: ExpressionProof {
                    key: format!("did:key:{key}#{key}"),
                    signature: hex::encode(log.device.sign(&bytes)),
                    anchor: Some(0),
                },
                status: Some(LinkStatus::Shared),
            }
        };
        let sdna = VERDICT_SDNA.replace("Verdicted", "Delayed");
        for l in crate::perspectives::shacl_parser::parse_shacl_to_links(&sdna, "Delayed").unwrap()
        {
            perspective.sparql_store.add_link(&sign(l)).unwrap();
        }
        assert!(
            perspective.get_shape("Delayed").is_err(),
            "SHACL that cannot be checked yet must not register the class"
        );

        // The signer's log arrives; the re-check turns every definition
        // link `valid` and publishes the rewrites, which flush the shape
        // cache. `note_confirmed` marks the head fresh — without it the
        // re-judgement answers `cantCheck` again (a stale head may miss a
        // revocation).
        let chain = log.chain();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: chain.state().clone(),
                trusted: chain.head().seq,
            },
        );
        map.note_confirmed(&log.scid(), chrono::Utc::now().timestamp() as u64);
        let signers = std::collections::BTreeSet::from([format!("did:key:{key}")]);
        assert!(
            perspective
                .recheck_links(&crate::perspectives::Recheck::Signers(signers))
                .await
                .unwrap()
                > 0,
            "the re-check rewrites the cantCheck links"
        );
        let shape = perspective
            .get_shape("Delayed")
            .expect("the definition counts now, so the class loads");
        assert!(
            shape.properties.iter().any(|p| p.name == "title"),
            "the freshly valid shape carries its property"
        );
        map.forget(&log.scid());
    }

    /// A valid link by a bot key of a person's log is stored with the person (the owner) and
    /// the bot mark, and both read paths (the SPARQL query and the reifier scan) return
    /// `by_bot`; a device's link of the same person carries none.
    #[tokio::test]
    async fn a_bots_link_is_stored_and_read_with_the_bot_mark() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use ad4m_identity_core::build::{add_unsigned, cosign, Signer};
        use ad4m_identity_core::{DeviceKey, KeyLife};

        let perspective = setup().await;
        let mut log = TestLog::new(93);
        let bot = ed25519_dalek::SigningKey::from_bytes(&[94; 32]);
        let chain = log.chain();
        let bot_key = DeviceKey {
            id: chain.state().next_device_id(),
            sign: bot.key(),
            enc: ad4m_identity_core::encode_x25519_multikey(&[94; 32]),
            life: KeyLife::Bot,
        };
        let mut event = add_unsigned(&chain, bot_key, "offer", "co-sig").unwrap();
        cosign(&mut event, "m0", &log.master).unwrap();
        log.events.push(event);
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 1,
            },
        );
        // The store confirmed that head just now.
        map.note_confirmed(&log.scid(), chrono::Utc::now().timestamp() as u64);
        let person = ad4m_identity_core::did_of(&log.scid());
        let signed = |signer: &ed25519_dalek::SigningKey, target: &str, anchor: u64| {
            let key = signer.key();
            let data = Link {
                source: "ad4m://bot-mark".into(),
                predicate: Some("ad4m://says".into()),
                target: target.into(),
            }
            .normalize();
            let timestamp = chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
            let bytes = crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, anchor)
                .unwrap();
            LinkExpression {
                author: format!("did:key:{key}"),
                timestamp,
                data,
                proof: ExpressionProof {
                    key: format!("did:key:{key}#{key}"),
                    signature: hex::encode(signer.sign(&bytes)),
                    anchor: Some(anchor),
                },
                status: Some(LinkStatus::Shared),
            }
        };
        let by_bot = signed(&bot, "ad4m://by-bot", 1);
        let by_device = signed(&log.device.clone(), "ad4m://by-device", 0);
        perspective.sparql_store.add_link(&by_bot).unwrap();
        perspective.sparql_store.add_link(&by_device).unwrap();

        let marks = |links: Vec<DecoratedLinkExpression>| {
            let mut marks: Vec<_> = links
                .into_iter()
                .map(|l| (l.data.target, l.verdict, l.person, l.by_bot))
                .collect();
            marks.sort_by(|a, b| a.0.cmp(&b.0));
            marks
        };
        let expected = vec![
            (
                "ad4m://by-bot".to_string(),
                Some(LinkVerdict::Valid),
                Some(person.clone()),
                Some(true),
            ),
            (
                "ad4m://by-device".to_string(),
                Some(LinkVerdict::Valid),
                Some(person.clone()),
                None,
            ),
        ];
        let queried = marks(
            perspective
                .sparql_store
                .get_all_links(&EvalStop::none())
                .unwrap(),
        );
        assert_eq!(queried, expected, "the SPARQL read");
        let scanned = marks(
            perspective
                .sparql_store
                .query_shown_links_top_n_by_timestamp(
                    &EvalStop::none(),
                    Some("ad4m://bot-mark"),
                    None,
                    None,
                    None,
                    None,
                    10,
                    false,
                )
                .unwrap(),
        );
        assert_eq!(scanned, expected, "the reifier scan");
        // The mark is a boolean, so a client's own query compares it with `true`.
        let bots = perspective
            .sparql_store
            .query(
                &EvalStop::none(),
                "SELECT ?o WHERE { ?r <ad4m://ontology/byBot> ?b ; \
                 <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> ?t . \
                 FILTER(?b = true) BIND(OBJECT(?t) AS ?o) }",
            )
            .unwrap();
        assert!(bots.contains("ad4m://by-bot"), "{bots}");
        assert!(!bots.contains("ad4m://by-device"), "{bots}");
        map.forget(&log.scid());
    }

    /// A device's link stored `valid` with its person, then its key revoked and its log evicted
    /// from the key map: what a lost change leaves behind ([`evicted_revoked_device`]).
    struct EvictedDevice {
        perspective: PerspectiveInstance,
        resolver: std::sync::Arc<crate::identity::resolver::Resolver>,
        cache: std::sync::Arc<crate::identity::cache::KelCache>,
        scid: String,
        /// The cache's database file.
        db: std::path::PathBuf,
        _dir: tempfile::TempDir,
    }

    /// The device of the log of `seed`, held in a cache at an accepted head with the key index
    /// and the store down. Its link is stored `valid` with its person; then the cache takes a
    /// revoke of the key from the start of time, and the map drops the log.
    async fn evicted_revoked_device(seed: u8) -> EvictedDevice {
        use crate::identity::cache::tests::{accept_signed, store_key, FakeStore, TestLog};
        use crate::identity::cache::{global_key_map, KelCache};
        use crate::identity::resolver::Resolver;
        use ad4m_identity_core::build::Signer;
        use std::sync::atomic::Ordering;
        use std::sync::Arc;

        let perspective = setup().await;
        let mut log = TestLog::new(seed);
        let scid = log.scid();
        let person = ad4m_identity_core::did_of(&scid);

        // The cache holds the log at an accepted head and feeds the global key map.
        let dir = tempfile::tempdir().unwrap();
        let db = dir.path().join("ad4m_db.sqlite");
        let cache = Arc::new(KelCache::open(&db, vec![store_key().multikey()]).unwrap());
        accept_signed(&cache, &log.events).await;
        let start = chrono::Utc::now().timestamp() as u64;
        let map = global_key_map();
        map.note_confirmed(&scid, start);
        cache.note_refreshed(&scid, start);

        let key = log.device.key();
        let data = create_link().normalize();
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
        assert_eq!(
            perspective.sparql_store.add_remote_link(&link).unwrap(),
            crate::perspectives::sparql_store::RemoteWrite::Changed
        );
        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        assert_eq!(stored[0].verdict, Some(LinkVerdict::Valid));
        assert_eq!(stored[0].person.as_deref(), Some(person.as_str()));

        // The revoke arrives, and the bound evicts the log before anything judges the link.
        log.revoke_d1_since(Some(0));
        accept_signed(&cache, &log.events).await;
        map.forget(&scid);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        store.key_index_down.store(true, Ordering::SeqCst);
        store.store_down.store(true, Ordering::SeqCst);
        let backend: Arc<dyn crate::identity::backend::IdentityBackend> = store.clone();
        let resolver = Arc::new(Resolver::new(cache.clone(), backend, None, false));

        EvictedDevice {
            perspective,
            resolver,
            cache,
            scid,
            db,
            _dir: dir,
        }
    }

    /// A start-up load past the key map's bound evicts logs while the change buffer overflows:
    /// the re-check's receiver lags and the change for a revoked key is lost after its log left
    /// the map. Covers the recovery's scopes, not the channel: the scopes
    /// [`crate::identity::lag_scopes`] answers must judge that key's stored links again, though
    /// no key the map lists is its key, and with the key index down (the log comes back from
    /// the cache, named by the person the stored link carries). The link turns `flagged`.
    #[tokio::test]
    async fn the_lag_scopes_judge_again_the_links_of_a_signer_the_key_map_dropped() {
        use crate::identity::cache::global_key_map;

        let device = evicted_revoked_device(150).await;
        let map = global_key_map();
        let (scopes, _) =
            crate::identity::lag_scopes(&device.cache, std::collections::BTreeSet::new(), 0).await;
        for scope in scopes {
            crate::identity::with_test_resolver(
                device.resolver.clone(),
                device.perspective.recheck_links(&scope),
            )
            .await
            .unwrap();
        }
        let stored = device
            .perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        assert_eq!(
            stored[0].verdict,
            Some(LinkVerdict::Flagged),
            "the evicted device's link is judged again"
        );
        assert_eq!(stored[0].person, None);
        map.forget(&device.scid);
    }

    /// The case `Logged` cannot reach: a link stored `valid` with no person — no log listed
    /// its signer when it was judged — whose log arrived while the change was lost to the
    /// lag, then left the map. The journaled marks still name the key and its log: the
    /// recovery reads the log back and the re-check gives the link its person.
    #[tokio::test]
    async fn the_lag_recovery_judges_again_a_valid_link_with_no_person_whose_log_left_the_map() {
        use crate::identity::cache::tests::{accept_signed, store_key, FakeStore, TestLog};
        use crate::identity::cache::{global_key_map, KelCache};
        use crate::identity::resolver::Resolver;
        use ad4m_identity_core::build::Signer;
        use std::sync::atomic::Ordering;
        use std::sync::Arc;

        let perspective = setup().await;
        let log = TestLog::new(160);
        let key = log.device.key();
        // The link is judged while no log lists the signer: `valid`, no person.
        let map = global_key_map();
        map.note_no_log(&key);
        let data = create_link().normalize();
        let at = chrono::Utc::now();
        let timestamp = at.to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
        let bytes = crate::agent::signatures::hash_data_and_timestamp(&data, &at);
        let link = LinkExpression {
            author: format!("did:key:{key}"),
            timestamp,
            data,
            proof: ExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature: hex::encode(log.device.sign(&bytes)),
                anchor: None,
            },
            status: Some(LinkStatus::Shared),
        };
        assert_eq!(
            perspective.sparql_store.add_remote_link(&link).unwrap(),
            crate::perspectives::sparql_store::RemoteWrite::Changed
        );
        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        assert_eq!(stored[0].verdict, Some(LinkVerdict::Valid));
        assert_eq!(stored[0].person, None);

        // The log arrives while its change is lost (its mark is journaled), and the bound
        // drops it before the recovery runs.
        let dir = tempfile::tempdir().unwrap();
        let db = dir.path().join("ad4m_db.sqlite");
        let cache = Arc::new(KelCache::open(&db, vec![store_key().multikey()]).unwrap());
        accept_signed(&cache, &log.events).await;
        map.forget(&log.scid());

        let store = Arc::new(FakeStore::new(log.events.clone()));
        store.key_index_down.store(true, Ordering::SeqCst);
        store.store_down.store(true, Ordering::SeqCst);
        let backend: Arc<dyn crate::identity::backend::IdentityBackend> = store.clone();
        let resolver = Arc::new(Resolver::new(cache.clone(), backend, None, false));

        let person = ad4m_identity_core::did_of(&log.scid());
        let (scopes, _) =
            crate::identity::lag_scopes(&cache, std::collections::BTreeSet::new(), 0).await;
        for scope in scopes {
            crate::identity::with_test_resolver(
                resolver.clone(),
                perspective.recheck_links(&scope),
            )
            .await
            .unwrap();
        }
        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        assert_eq!(stored[0].verdict, Some(LinkVerdict::Valid));
        assert_eq!(stored[0].person.as_deref(), Some(person.as_str()));
        map.forget(&log.scid());
    }

    /// The lag recovery's sweep of the links stored with a person reads each person's log back
    /// from the cache. When the cache cannot read it, the sweep keeps the link `valid` (never
    /// `cantCheck` over a stored `valid`) but answers failure, so `run_recheck` runs the
    /// `Logged` sweep again on its next tick; once the cache reads again, that retry judges the
    /// link by its log and turns it `flagged`.
    #[tokio::test]
    async fn a_logged_sweep_whose_log_read_back_fails_reports_failure_and_the_retry_judges_it() {
        use crate::identity::cache::global_key_map;

        let device = evicted_revoked_device(152).await;
        let map = global_key_map();
        let sweep = || {
            crate::identity::with_test_resolver(
                device.resolver.clone(),
                device
                    .perspective
                    .recheck_links(&crate::perspectives::Recheck::Logged),
            )
        };
        let stored = || {
            device
                .perspective
                .sparql_store
                .get_all_links(&EvalStop::none())
                .unwrap()
        };

        // The cache's heads table goes away under it: every read of a head fails.
        let db = rusqlite::Connection::open(&device.db).unwrap();
        db.execute_batch("ALTER TABLE identity_heads RENAME TO identity_heads_away")
            .unwrap();
        let failed = sweep().await;
        assert!(
            failed.is_err(),
            "an unreadable log leaves the sweep incomplete: {failed:?}"
        );
        assert_eq!(
            stored()[0].verdict,
            Some(LinkVerdict::Valid),
            "the stored valid stands while its log cannot be read"
        );

        // The cache recovers; the retry on the next tick judges the link by its log.
        db.execute_batch("ALTER TABLE identity_heads_away RENAME TO identity_heads")
            .unwrap();
        assert_eq!(sweep().await.unwrap(), 1);
        let stored = stored();
        assert_eq!(stored[0].verdict, Some(LinkVerdict::Flagged));
        assert_eq!(stored[0].person, None);
        map.forget(&device.scid);
    }

    /// A rewrite goes to Prolog as an update does: the old link removed and the new added, so
    /// an engine that applies diffs (pooled mode, not reachable from these tests: the mode is
    /// a constant, `Disabled`) holds one verdict per link, not both.
    #[test]
    fn a_rewrite_passes_on_as_the_old_link_removed_and_the_new_added() {
        let old = DecoratedLinkExpression::from((
            LinkExpression {
                author: "did:key:z6Mk".into(),
                timestamp: "2026-01-01T00:00:00.000Z".into(),
                data: create_link(),
                proof: ExpressionProof {
                    key: "did:key:z6Mk#z6Mk".into(),
                    signature: "00".into(),
                    anchor: None,
                },
                status: Some(LinkStatus::Shared),
            },
            LinkStatus::Shared,
        ));
        let mut new = old.clone();
        new.verdict = Some(LinkVerdict::CantCheck);
        let diff = rewrite_diff(&[(old.clone(), new.clone())]);
        assert_eq!(diff.removals, vec![old]);
        assert_eq!(diff.additions, vec![new]);
    }

    /// A link removed after a re-check read its page is not put back by the rewrite.
    #[tokio::test]
    async fn a_recheck_does_not_put_back_a_link_removed_since_its_page_was_read() {
        use crate::identity::cache::tests::TestLog;
        let perspective = setup().await;
        let log = TestLog::new(97);
        five_unchecked_links(&perspective, &log).await;
        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        let gone = LinkExpression::from(stored[0].clone());
        perspective.sparql_store.remove_link(&gone).unwrap();
        reach_seq_one(&log);
        let rewrites = perspective.rejudge(stored).await.unwrap();
        assert_eq!(rewrites.len(), 4, "the four links still stored");
        let held = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        assert_eq!(held.len(), 4);
        assert!(held
            .iter()
            .all(|l| l.proof.signature != gone.proof.signature));
        crate::identity::cache::global_key_map().forget(&log.scid());
    }

    /// Five links the cached log cannot check yet (anchored at seq 1, trusted 0), by one
    /// signer.
    async fn five_unchecked_links(
        perspective: &PerspectiveInstance,
        log: &crate::identity::cache::tests::TestLog,
    ) {
        use crate::identity::cache::{global_key_map, TrustedLog};
        use ad4m_identity_core::build::Signer;
        global_key_map().publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 0,
            },
        );
        let key = log.device.key();
        for _ in 0..5 {
            let data = create_link().normalize();
            let timestamp = chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
            let bytes =
                crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, 1).unwrap();
            let link = LinkExpression {
                author: format!("did:key:{key}"),
                timestamp,
                data,
                proof: ExpressionProof {
                    key: format!("did:key:{key}#{key}"),
                    signature: hex::encode(log.device.sign(&bytes)),
                    anchor: Some(1),
                },
                status: Some(LinkStatus::Shared),
            };
            perspective.sparql_store.add_link(&link).unwrap();
        }
        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        assert_eq!(stored.len(), 5);
        assert!(stored
            .iter()
            .all(|l| l.verdict == Some(LinkVerdict::CantCheck)));
    }

    /// The map's trusted seq of `log` reaches 1, confirmed by the store just now: the links
    /// anchored at 1 check `valid`.
    fn reach_seq_one(log: &crate::identity::cache::tests::TestLog) {
        use crate::identity::cache::{global_key_map, TrustedLog};
        global_key_map().publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 1,
            },
        );
        global_key_map().note_confirmed(&log.scid(), chrono::Utc::now().timestamp() as u64);
    }

    /// A key's verdict changes once, so its re-check pages through all of its links, more
    /// than one page holds.
    #[tokio::test]
    async fn a_signers_recheck_reaches_every_link_past_one_page() {
        use crate::identity::cache::tests::TestLog;
        let perspective = setup().await;
        let log = TestLog::new(99);
        five_unchecked_links(&perspective, &log).await;
        reach_seq_one(&log);
        let signers = std::collections::BTreeSet::from([format!(
            "did:key:{}",
            ad4m_identity_core::build::Signer::key(&log.device)
        )]);
        assert_eq!(
            perspective
                .recheck_links_paged(&crate::perspectives::Recheck::Signers(signers), 2)
                .await
                .unwrap(),
            5
        );
        assert!(perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap()
            .iter()
            .all(|l| l.verdict == Some(LinkVerdict::Valid)));
        crate::identity::cache::global_key_map().forget(&log.scid());
    }

    /// The tick's re-check of `cantCheck` links takes one page per call and continues after
    /// it: links that stay unresolvable rotate to the back instead of filling every page.
    #[tokio::test]
    async fn the_cant_check_recheck_continues_after_the_last_page() {
        use crate::identity::cache::tests::TestLog;
        use crate::perspectives::sparql_store::reifier_of;
        let perspective = setup().await;
        let log = TestLog::new(100);
        five_unchecked_links(&perspective, &log).await;
        let mut order: Vec<String> = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap()
            .iter()
            .map(reifier_of)
            .collect();
        order.sort();
        let recheck = || async {
            perspective
                .recheck_links_paged(&crate::perspectives::Recheck::CantCheck, 2)
                .await
                .unwrap()
        };
        let valid = || {
            let mut valid: Vec<String> = perspective
                .sparql_store
                .get_all_links(&EvalStop::none())
                .unwrap()
                .iter()
                .filter(|l| l.verdict == Some(LinkVerdict::Valid))
                .map(reifier_of)
                .collect();
            valid.sort();
            valid
        };

        // The first page stays unresolvable.
        assert_eq!(recheck().await, 0);
        reach_seq_one(&log);
        assert_eq!(recheck().await, 2, "the next page, not the first again");
        assert_eq!(valid(), order[2..4].to_vec());
        assert_eq!(recheck().await, 1);
        assert_eq!(valid(), order[2..5].to_vec());
        assert_eq!(recheck().await, 2, "back to the start");
        assert_eq!(valid(), order);
        assert_eq!(recheck().await, 0);
        crate::identity::cache::global_key_map().forget(&log.scid());
    }

    /// A verdict the re-check rewrites wakes the subscriptions as a link change does: a live
    /// query over counted links sees a `cantCheck` link turn `valid`.
    #[tokio::test]
    async fn a_verdict_the_recheck_rewrites_reaches_the_subscriptions() {
        use crate::identity::cache::tests::TestLog;
        let perspective = setup().await;
        let log = TestLog::new(101);
        five_unchecked_links(&perspective, &log).await;
        let watched = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap()[0]
            .clone();
        let query = format!(
            r#"SELECT ?t WHERE {{
            ?s <{predicate}> ?t .
            ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?s <{predicate}> ?t )>> .
            ?r <ad4m://ontology/linkVerdict> ?verdict .
            FILTER(?verdict = "valid")
        }}"#,
            predicate = watched.data.predicate.clone().unwrap()
        );
        let (id, _, first) = perspective
            .subscribe_and_query(
                &EvalStop::none(),
                query,
                uuid::Uuid::new_v4().to_string(),
                "c".into(),
                None,
            )
            .await
            .unwrap();
        let target = watched.data.target.clone();
        assert!(!first.contains(target.as_str()), "not counted yet: {first}");

        reach_seq_one(&log);
        let signers = std::collections::BTreeSet::from([watched.author.clone()]);
        assert_eq!(
            perspective
                .recheck_links(&crate::perspectives::Recheck::Signers(signers))
                .await
                .unwrap(),
            5
        );

        // The subscription loop runs the check when woken; run it here too, so the test
        // does not wait on its debounce.
        let deadline = tokio::time::Instant::now() + std::time::Duration::from_secs(5);
        loop {
            if perspective
                .trigger_subscription_check
                .swap(false, Ordering::SeqCst)
            {
                let changed = std::mem::replace(
                    &mut *perspective.changed_predicates.lock().await,
                    ChangedPredicates::NoneRecorded,
                );
                perspective.check_subscribed_queries(changed).await;
            }
            if perspective.subscribed_queries.lock().await[&id]
                .last_result
                .contains(target.as_str())
            {
                break;
            }
            assert!(
                tokio::time::Instant::now() < deadline,
                "the subscription never saw the link turn valid"
            );
            tokio::time::sleep(std::time::Duration::from_millis(20)).await;
        }
        crate::identity::cache::global_key_map().forget(&log.scid());
    }

    /// A display read leaves out an invalid link; with `include_unverified` it returns it,
    /// with its verdict, and the owner can remove it.
    #[tokio::test]
    async fn include_unverified_returns_an_invalid_link_and_the_owner_can_remove_it() {
        use crate::identity::verdict::InvalidReason;

        let mut perspective = setup().await;
        let signed: LinkExpression = perspective
            .add_link(
                create_link(),
                LinkStatus::Local,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap()
            .into();
        // The same proof over another target: the signature no longer holds.
        let mut forged = signed.clone();
        forged.data.target = "test://forged".to_string();
        perspective.sparql_store.add_link(&forged).unwrap();

        let forged_query = |include_unverified| LinkQuery {
            target: Some("test://forged".to_string()),
            include_unverified,
            ..Default::default()
        };
        for limit in [None, Some(10)] {
            let shown = LinkQuery {
                limit,
                ..forged_query(None)
            };
            assert!(
                perspective
                    .get_links_shown(&shown)
                    .await
                    .unwrap()
                    .is_empty(),
                "a display read leaves the invalid link out (limit {limit:?})"
            );
            let all = LinkQuery {
                limit,
                ..forged_query(Some(true))
            };
            let links = perspective.get_links_shown(&all).await.unwrap();
            assert_eq!(links.len(), 1, "limit {limit:?}");
            assert_eq!(
                links[0].verdict,
                Some(LinkVerdict::Invalid(InvalidReason::BadSignature))
            );
            assert!(!links[0].proof.valid.unwrap_or(true));
        }
        let everything = perspective
            .get_links_shown(&LinkQuery {
                include_unverified: Some(true),
                ..Default::default()
            })
            .await
            .unwrap();
        assert_eq!(everything.len(), 2, "the valid link and the invalid one");

        let invalid = perspective
            .get_links_shown(&forged_query(Some(true)))
            .await
            .unwrap();
        let removed = perspective
            .remove_links(invalid.into_iter().map(Into::into).collect(), None)
            .await
            .unwrap();
        assert_eq!(removed.len(), 1, "the owner removes the invalid link");
        assert!(perspective
            .get_links(&forged_query(None))
            .await
            .unwrap()
            .is_empty());
        assert_eq!(
            perspective
                .get_links_shown(&LinkQuery::default())
                .await
                .unwrap()
                .len(),
            1,
            "the valid link stays"
        );
    }

    #[tokio::test]
    async fn test_link_query_date_filtering() {
        let mut perspective = setup().await;
        let mut all_links = Vec::new();
        let now = chrono::Utc::now();

        // Add links with timestamps spread out by one minute intervals
        for i in 0..5 {
            let mut link = create_link();
            link.target = format!("lang://test-target {}", i);
            let mut link = create_signed_expression(link, &AgentContext::main_agent())
                .expect("Failed to create link");
            link.timestamp = (now - chrono::Duration::minutes(5)
                + chrono::Duration::minutes(i as i64))
            .to_rfc3339();
            let expression = perspective
                .add_link_expression(LinkExpression::from(link.clone()), LinkStatus::Shared, None)
                .await
                .unwrap();
            all_links.push(expression);
            println!("Added link with timestamp: {}, {:?}", link.timestamp, link);
        }

        // Query for links with a from_date set to 3 minutes in
        let from_date = (now - chrono::Duration::minutes(5) + chrono::Duration::minutes(3)).into();
        let query_with_from_date = LinkQuery {
            from_date: Some(from_date),
            ..Default::default()
        };
        //println!("Query with from_date: {:?}", query_with_from_date);
        let links_from_date = perspective.get_links(&query_with_from_date).await.unwrap();
        //println!("Links from date: {:?}", links_from_date);
        assert_eq!(links_from_date.len(), 2);

        // Query for links with an until_date set to 3 minutes in
        let until_date = (now - chrono::Duration::minutes(5) + chrono::Duration::minutes(3)).into();
        let query_with_until_date = LinkQuery {
            until_date: Some(until_date),
            ..Default::default()
        };
        let links_until_date = perspective.get_links(&query_with_until_date).await.unwrap();
        assert_eq!(links_until_date.len(), 4);

        // Query for links with both from_date and until_date set to filter a range
        let from_date = (now - chrono::Duration::minutes(4)).into();
        let until_date =
            (now - chrono::Duration::minutes(2) - chrono::Duration::seconds(30)).into();
        let query_with_date_range = LinkQuery {
            from_date: Some(from_date),
            until_date: Some(until_date),
            ..Default::default()
        };
        let links_date_range = perspective.get_links(&query_with_date_range).await.unwrap();
        assert_eq!(links_date_range.len(), 2);

        // reverse for descending order
        let from_date = (now).into();
        let until_date = (now - chrono::Duration::minutes(10)).into();

        let query_with_date_range = LinkQuery {
            from_date: Some(from_date),
            until_date: Some(until_date),
            ..Default::default()
        };

        let links_date_desc = perspective.get_links(&query_with_date_range).await.unwrap();
        assert_eq!(links_date_desc.len(), 5);
        assert_eq!(links_date_desc[0].data.target, all_links[4].data.target);
        assert_eq!(links_date_desc[1].data.target, all_links[3].data.target);
        assert_eq!(links_date_desc[2].data.target, all_links[2].data.target);
        assert_eq!(links_date_desc[3].data.target, all_links[1].data.target);
        assert_eq!(links_date_desc[4].data.target, all_links[0].data.target);

        // reverse for descending order with limit
        let from_date = (now).into();
        let until_date = (now - chrono::Duration::minutes(10)).into();

        let query_with_date_range = LinkQuery {
            from_date: Some(from_date),
            until_date: Some(until_date),
            limit: Some(3),
            ..Default::default()
        };

        let links_date_desc = perspective.get_links(&query_with_date_range).await.unwrap();
        assert_eq!(links_date_desc.len(), 3);
        links_date_desc
            .iter()
            .for_each(|l| println!("Link: {:?}", l.data.target));
        assert_eq!(links_date_desc[0].data.target, all_links[4].data.target);
        assert_eq!(links_date_desc[1].data.target, all_links[3].data.target);
        assert_eq!(links_date_desc[2].data.target, all_links[2].data.target);

        // ascending order with limit
        let from_date = (now - chrono::Duration::minutes(10)).into();
        let until_date = (now).into();

        let query_with_date_range = LinkQuery {
            from_date: Some(from_date),
            until_date: Some(until_date),
            limit: Some(3),
            ..Default::default()
        };

        let links_date_desc = perspective.get_links(&query_with_date_range).await.unwrap();
        assert_eq!(links_date_desc.len(), 3);
        links_date_desc
            .iter()
            .for_each(|l| println!("Link: {:?}", l.data.target));
        assert_eq!(links_date_desc[0].data.target, all_links[0].data.target);
        assert_eq!(links_date_desc[1].data.target, all_links[1].data.target);
        assert_eq!(links_date_desc[2].data.target, all_links[2].data.target);
    }

    // Additional tests for updateLink, removeLink, syncWithSharingAdapter, etc. would go here
    // following the same pattern as above.

    #[tokio::test]
    async fn test_batch_operations() {
        let mut perspective = setup().await;
        let link = create_link();
        let batch_id = perspective.create_batch().await;

        perspective
            .add_link(
                link.clone(),
                LinkStatus::Shared,
                Some(batch_id.clone()),
                &AgentContext::main_agent(),
            )
            .await
            .unwrap();

        let query = LinkQuery::default();
        let links = perspective.get_links(&query).await.unwrap();
        assert_eq!(links.len(), 0);

        // Commit the batch
        let diff = perspective
            .commit_batch(batch_id, &AgentContext::main_agent())
            .await
            .unwrap();
        assert_eq!(diff.additions.len(), 1);

        // Verify links are now in DB
        let links = perspective.get_links(&query).await.unwrap();
        assert_eq!(links.len(), 1);
    }

    #[tokio::test]
    async fn test_batch_update_and_remove() {
        let mut perspective = setup().await;
        let link = create_link();
        let batch_id = perspective.create_batch().await;

        // Add initial link
        perspective
            .add_link(
                link.clone(),
                LinkStatus::Shared,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap();

        let query = LinkQuery::default();
        let links = perspective.get_links(&query).await.unwrap();
        assert_eq!(links.len(), 1);
        assert_eq!(links[0].data.target, link.target);

        // Update link in batch
        let mut new_link = link.clone();
        new_link.target = "new_target".to_string();
        perspective
            .update_link(
                links[0].clone().into(),
                new_link.clone(),
                Some(batch_id.clone()),
                &AgentContext::main_agent(),
            )
            .await
            .unwrap();

        // Commit the batch
        perspective
            .commit_batch(batch_id, &AgentContext::main_agent())
            .await
            .unwrap();

        // Verify final state in DB
        let links = perspective.get_links(&query).await.unwrap();
        assert_eq!(links.len(), 1);
        assert_eq!(links[0].data.target, new_link.target);
    }

    #[tokio::test]
    async fn test_batch_multiple_operations() {
        let mut perspective = setup().await;

        // one link outside the batch, for removal
        let link0 = create_link();
        let link0_expression = perspective
            .add_link(
                link0.clone(),
                LinkStatus::Shared,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap();

        // two links in the batch
        let link1 = create_link();
        let mut link2 = link1.clone();
        link2.target = "test://target2".to_string();

        let batch_id = perspective.create_batch().await;

        // Add two links in batch
        perspective
            .add_link(
                link1.clone(),
                LinkStatus::Shared,
                Some(batch_id.clone()),
                &AgentContext::main_agent(),
            )
            .await
            .unwrap();
        perspective
            .add_link(
                link2.clone(),
                LinkStatus::Shared,
                Some(batch_id.clone()),
                &AgentContext::main_agent(),
            )
            .await
            .unwrap();
        perspective
            .remove_link(link0_expression.clone().into(), Some(batch_id.clone()))
            .await
            .unwrap();

        let query = LinkQuery::default();

        let links_before = perspective.get_links(&query).await.unwrap();
        assert_eq!(links_before.len(), 1);

        // Commit the batch
        let diff = perspective
            .commit_batch(batch_id, &AgentContext::main_agent())
            .await
            .unwrap();
        assert_eq!(diff.additions.len(), 2); // link1 and link2
        assert_eq!(diff.removals.len(), 1); // link1

        let links_after = perspective.get_links(&query).await.unwrap();
        assert_eq!(links_after.len(), 2);
    }

    #[tokio::test]
    async fn commit_batch_if_writes_nothing_once_an_expected_link_changed() {
        let mut perspective = setup().await;
        let ctx = AgentContext::main_agent();
        let link = |predicate: &str, target: &str| Link {
            source: "test://record".to_string(),
            predicate: Some(predicate.to_string()),
            target: target.to_string(),
        };
        let body = |perspective: &PerspectiveInstance| {
            perspective
                .sparql_store
                .query_links(
                    &crate::perspectives::sparql_store::EvalStop::none(),
                    Some("test://record"),
                    Some("test://body"),
                    None,
                    None,
                    None,
                    None,
                )
                .unwrap()
                .len()
        };
        perspective
            .add_link(
                link("test://version", "test://v1"),
                LinkStatus::Shared,
                None,
                &ctx,
            )
            .await
            .unwrap();

        // Another write lands between taking the expectation and committing.
        let expected = perspective
            .expect_links("test://record", "test://version")
            .unwrap();
        let batch_id = perspective.create_batch().await;
        perspective
            .add_link(
                link("test://body", "test://from-batch"),
                LinkStatus::Shared,
                Some(batch_id.clone()),
                &ctx,
            )
            .await
            .unwrap();
        perspective
            .add_link(
                link("test://version", "test://v2"),
                LinkStatus::Shared,
                None,
                &ctx,
            )
            .await
            .unwrap();
        let refused = perspective
            .commit_batch_if(batch_id, &ctx, &[expected])
            .await
            .unwrap_err();
        assert!(refused.is::<LinksChanged>(), "{refused:#}");
        assert_eq!(body(&perspective), 0, "nothing of the batch is written");

        // Taken again, the expectation holds and the batch commits.
        let expected = perspective
            .expect_links("test://record", "test://version")
            .unwrap();
        let batch_id = perspective.create_batch().await;
        perspective
            .add_link(
                link("test://body", "test://from-batch"),
                LinkStatus::Shared,
                Some(batch_id.clone()),
                &ctx,
            )
            .await
            .unwrap();
        perspective
            .commit_batch_if(batch_id, &ctx, &[expected])
            .await
            .unwrap();
        assert_eq!(body(&perspective), 1);
    }

    #[tokio::test]
    async fn test_batch_error_handling() {
        let mut perspective = setup().await;

        // Try to commit non-existent batch
        let result = perspective
            .commit_batch("non-existent".to_string(), &AgentContext::main_agent())
            .await;
        assert!(result.is_err());

        // Create a batch
        let batch_id = perspective.create_batch().await;

        // Try to remove non-existent link in batch
        let non_existent_link = LinkExpression {
            author: "test".to_string(),
            timestamp: "0".to_string(),
            data: Link {
                source: "test://non-existent".to_string(),
                predicate: Some("test://predicate".to_string()),
                target: "test://target".to_string(),
            },
            proof: Default::default(),
            status: None,
        };
        let result = perspective
            .remove_link(non_existent_link.clone(), Some(batch_id.clone()))
            .await;
        assert!(result.is_err());

        // Try to use invalid batch ID
        let result = perspective
            .add_link(
                create_link(),
                LinkStatus::Shared,
                Some("invalid".to_string()),
                &AgentContext::main_agent(),
            )
            .await;
        assert!(result.is_err());
    }

    #[tokio::test]
    async fn test_batch_with_execute_commands() {
        let mut perspective = setup().await;
        let batch_id = perspective.create_batch().await;

        // Create commands to add links
        let commands = vec![
            Command {
                source: Some("test://source1".to_string()),
                predicate: Some("test://predicate1".to_string()),
                target: Some("test://target1".to_string()),
                local: None,
                action: Action::AddLink,
            },
            Command {
                source: Some("test://source2".to_string()),
                predicate: Some("test://predicate2".to_string()),
                target: Some("test://target2".to_string()),
                local: None,
                action: Action::AddLink,
            },
        ];

        // Execute commands in batch
        perspective
            .execute_commands(
                commands,
                "test://expression".to_string(),
                vec![],
                Some(batch_id.clone()),
                &AgentContext::main_agent(),
            )
            .await
            .unwrap();

        // Verify links are not visible before commit
        let query = LinkQuery {
            source: None,
            predicate: None,
            target: None,
            from_date: None,
            until_date: None,
            limit: None,
            include_unverified: None,
        };
        let links = perspective.get_links(&query).await.unwrap();
        assert_eq!(links.len(), 0);

        // Commit batch and verify links are now visible
        let diff = perspective
            .commit_batch(batch_id, &AgentContext::main_agent())
            .await
            .unwrap();
        assert_eq!(diff.additions.len(), 2);
        assert_eq!(diff.removals.len(), 0);

        let links_after = perspective.get_links(&query).await.unwrap();
        assert_eq!(links_after.len(), 2);
    }

    /// A class whose properties are all optional has empty constructor and
    /// destructor lists. The writer must still store both links, or
    /// `create_subject` fails with "No SHACL constructor found".
    #[tokio::test]
    async fn create_subject_works_for_a_shape_with_empty_constructor() {
        let mut perspective = setup().await;
        let shacl = r#"{
            "target_class": "t://Memo",
            "properties": [{
                "path": "t://body",
                "name": "body",
                "max_count": 1,
                "setter": [{"action": "setSingleTarget", "source": "this", "predicate": "t://body", "target": "value"}]
            }],
            "constructor_actions": [],
            "destructor_actions": []
        }"#;
        let ctx = AgentContext::main_agent();
        perspective
            .register_shape_json(shacl, &ctx)
            .await
            .expect("register the shape");

        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Memo".to_string()),
                    query: None,
                },
                "t://memo/1".to_string(),
                Some(serde_json::json!({ "body": "hi" })),
                None,
                &ctx,
            )
            .await
            .expect("create_subject");

        let body = perspective
            .get_links(&LinkQuery {
                source: Some("t://memo/1".to_string()),
                predicate: Some("t://body".to_string()),
                ..Default::default()
            })
            .await
            .unwrap();
        assert_eq!(body.len(), 1);
    }

    /// The collection-expansion gate in `create_subject` / `update_subject`:
    /// a JSON array on a property whose setter actions are all `addLink`
    /// becomes one link per element, while an array on a `setSingleTarget`
    /// property keeps the single `literal:json:` encoding (a scalar property
    /// may legitimately hold a JSON blob, and expanding over
    /// `setSingleTarget` would keep only the last element).
    #[tokio::test]
    async fn create_subject_expands_arrays_only_on_add_link_setters() {
        let mut perspective = setup().await;
        let shacl = r#"{
            "node_shape_uri": "t://ItemShape",
            "target_class": "t://Item",
            "properties": [
                {
                    "path": "t://tag",
                    "name": "tags",
                    "collection": true,
                    "datatype": "http://www.w3.org/2001/XMLSchema#string",
                    "min_count": 0,
                    "writable": true,
                    "setter": [{"action": "addLink", "source": "this", "predicate": "t://tag", "target": "value"}]
                },
                {
                    "path": "t://meta",
                    "name": "meta",
                    "max_count": 1,
                    "writable": true,
                    "setter": [{"action": "setSingleTarget", "source": "this", "predicate": "t://meta", "target": "value"}]
                }
            ],
            "constructor_actions": [{"action": "addLink", "source": "this", "predicate": "t://type", "target": "t://Item"}],
            "destructor_actions": []
        }"#;
        perspective
            .register_shape_json(shacl, &AgentContext::main_agent())
            .await
            .expect("register the shape");
        let ctx = AgentContext::main_agent();

        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Item".to_string()),
                    query: None,
                },
                "t://item/1".to_string(),
                Some(serde_json::json!({
                    "tags": ["a", "b"],
                    "meta": ["x", "y"],
                })),
                None,
                &ctx,
            )
            .await
            .expect("create_subject");

        let links_for = |predicate: &str| LinkQuery {
            source: Some("t://item/1".to_string()),
            predicate: Some(predicate.to_string()),
            ..Default::default()
        };
        let lit = |s: &str| {
            Literal::from_string(s.to_string())
                .to_url()
                .expect("literal encoding")
        };

        // Collection: the array expanded into one addLink per element.
        let tag_links = perspective.get_links(&links_for("t://tag")).await.unwrap();
        let mut tag_targets: Vec<String> =
            tag_links.iter().map(|l| l.data.target.clone()).collect();
        tag_targets.sort();
        assert_eq!(
            tag_targets,
            vec![lit("a"), lit("b")],
            "array on an addLink-setter collection must become one link per element",
        );

        // Scalar: the array stayed a single literal:json: value.
        let meta_links = perspective.get_links(&links_for("t://meta")).await.unwrap();
        assert_eq!(
            meta_links.len(),
            1,
            "array on a setSingleTarget property must stay one link",
        );
        assert!(
            meta_links[0].data.target.starts_with("literal:json:"),
            "scalar array value must keep the literal:json: encoding, got {}",
            meta_links[0].data.target,
        );

        // update_subject replaces the collection: the derived setter removes the
        // old members, then adds each new element as its own link.
        perspective
            .update_subject_raw(
                SubjectClassOption {
                    class_name: Some("Item".to_string()),
                    query: None,
                },
                "t://item/1".to_string(),
                serde_json::json!({ "tags": ["c", "d"] }),
                None,
                &ctx,
            )
            .await
            .expect("update_subject");
        let tag_links = perspective.get_links(&links_for("t://tag")).await.unwrap();
        let mut tag_targets: Vec<String> =
            tag_links.iter().map(|l| l.data.target.clone()).collect();
        tag_targets.sort();
        assert_eq!(
            tag_targets,
            vec![lit("c"), lit("d")],
            "update_subject must replace the members, one link per new element",
        );
    }

    /// Hand-written `add_model` SHACL that declares `"local": true` on the
    /// property shape and NOWHERE else — no action carries the flag. This is
    /// what an agent authoring a class over MCP writes, and before the
    /// property-level flag was propagated at parse time it produced Shared
    /// links everywhere: the declaration was pure decoration.
    ///
    /// All three write paths are checked, because they reach
    /// `execute_commands` through different command sources: the constructor
    /// entry (initial value), the setter merged over that entry
    /// (`create_subject` with a value), a setter on an existing instance
    /// (`update_subject`), and the collection expansion that runs a setter
    /// once per array element.
    #[tokio::test]
    async fn declarative_local_property_writes_local_links() {
        let mut perspective = setup().await;
        let shacl = r#"{
            "target_class": "t://Cache",
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", "target": "t://Cache"},
                {"action": "addLink", "source": "this", "predicate": "t://state", "target": "literal:string:init"}
            ],
            "destructor_actions": [],
            "properties": [
                {
                    "path": "t://state", "name": "state", "datatype": "http://www.w3.org/2001/XMLSchema#string",
                    "min_count": 1, "max_count": 1, "writable": true, "local": true,
                    "setter": [{"action": "setSingleTarget", "source": "this", "predicate": "t://state", "target": "value"}]
                },
                {
                    "path": "t://mark", "name": "marks", "collection": true, "writable": true, "local": true,
                    "setter": [{"action": "addLink", "source": "this", "predicate": "t://mark", "target": "value"}]
                },
                {
                    "path": "t://title", "name": "title", "datatype": "http://www.w3.org/2001/XMLSchema#string",
                    "max_count": 1, "writable": true,
                    "setter": [{"action": "setSingleTarget", "source": "this", "predicate": "t://title", "target": "value"}]
                }
            ]
        }"#;
        let ctx = AgentContext::main_agent();
        perspective
            .register_shape_json(shacl, &ctx)
            .await
            .expect("register the shape");

        async fn status_of(
            perspective: &PerspectiveInstance,
            uri: &str,
            predicate: &str,
        ) -> Vec<LinkStatus> {
            perspective
                .get_links(&LinkQuery {
                    source: Some(uri.to_string()),
                    predicate: Some(predicate.to_string()),
                    ..Default::default()
                })
                .await
                .expect("get_links")
                .into_iter()
                .map(|l| l.status.clone().unwrap_or(LinkStatus::Shared))
                .collect()
        }

        // 1. Initial value only: the `t://state` link comes from the
        //    constructor action, which the SHACL never marked local.
        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Cache".to_string()),
                    query: None,
                },
                "t://cache/1".to_string(),
                Some(serde_json::json!({ "title": "first" })),
                None,
                &ctx,
            )
            .await
            .expect("create_subject");

        assert_eq!(
            status_of(&perspective, "t://cache/1", "t://state").await,
            vec![LinkStatus::Local],
            "the constructor's initial value for a `local: true` property must be local",
        );
        assert_eq!(
            status_of(&perspective, "t://cache/1", "t://title").await,
            vec![LinkStatus::Shared],
            "a property that declares no `local` must stay shared",
        );
        assert_eq!(
            status_of(
                &perspective,
                "t://cache/1",
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"
            )
            .await,
            vec![LinkStatus::Shared],
            "a class marker on no local property's predicate must stay shared",
        );

        // 2. Setter value supplied at creation: `create_subject` merges the
        //    setter's target INTO the constructor command, keeping that
        //    command. Same property, same instance — must be local as well,
        //    or one property ends up with two statuses depending on the call.
        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Cache".to_string()),
                    query: None,
                },
                "t://cache/2".to_string(),
                Some(serde_json::json!({ "state": "running", "marks": ["a", "b"] })),
                None,
                &ctx,
            )
            .await
            .expect("create_subject");

        assert_eq!(
            status_of(&perspective, "t://cache/2", "t://state").await,
            vec![LinkStatus::Local],
            "a setter value merged over the constructor entry must stay local",
        );
        let mark_statuses = status_of(&perspective, "t://cache/2", "t://mark").await;
        assert_eq!(mark_statuses.len(), 2, "both collection elements written");
        assert!(
            mark_statuses.iter().all(|s| *s == LinkStatus::Local),
            "every element added to a local collection must be local, got {mark_statuses:?}",
        );

        // 3. A later setter write on an existing instance.
        perspective
            .update_subject_raw(
                SubjectClassOption {
                    class_name: Some("Cache".to_string()),
                    query: None,
                },
                "t://cache/1".to_string(),
                serde_json::json!({ "state": "updated", "marks": ["c"] }),
                None,
                &ctx,
            )
            .await
            .expect("update_subject");

        let state_statuses = status_of(&perspective, "t://cache/1", "t://state").await;
        assert!(
            state_statuses.iter().all(|s| *s == LinkStatus::Local),
            "setter writes on a local property must be local, got {state_statuses:?}",
        );
        assert_eq!(
            status_of(&perspective, "t://cache/1", "t://mark").await,
            vec![LinkStatus::Local],
        );
    }

    /// The decorator path: `shacl-gen.ts` copies `local` into the
    /// setter/adder/remover actions but NOT into the constructor entries it
    /// emits for an `initial` value or a required writable property. The
    /// constructor command survives `create_subject`'s merge (only its target
    /// is replaced), so without carrying the setter's `local` across, the
    /// creation-time value lands Shared while every later write lands Local.
    ///
    /// Declared here without a property-level `local` on purpose: it isolates
    /// the merge, so this still fails if parse-time propagation is removed.
    #[tokio::test]
    async fn action_level_local_survives_the_constructor_merge() {
        let mut perspective = setup().await;
        let shacl = r#"{
            "target_class": "t://Flow",
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", "target": "t://Flow"},
                {"action": "addLink", "source": "this", "predicate": "t://current_state", "target": "literal:string:init"}
            ],
            "destructor_actions": [],
            "properties": [
                {
                    "path": "t://current_state", "name": "currentState", "datatype": "http://www.w3.org/2001/XMLSchema#string",
                    "min_count": 1, "max_count": 1, "writable": true,
                    "setter": [{"action": "setSingleTarget", "source": "this", "predicate": "t://current_state", "target": "value", "local": true}]
                }
            ]
        }"#;
        let ctx = AgentContext::main_agent();
        perspective
            .register_shape_json(shacl, &ctx)
            .await
            .expect("register the shape");

        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Flow".to_string()),
                    query: None,
                },
                "t://flow/1".to_string(),
                Some(serde_json::json!({ "currentState": "started" })),
                None,
                &ctx,
            )
            .await
            .expect("create_subject");

        let links = perspective
            .get_links(&LinkQuery {
                source: Some("t://flow/1".to_string()),
                predicate: Some("t://current_state".to_string()),
                ..Default::default()
            })
            .await
            .expect("get_links");
        assert_eq!(links.len(), 1);
        assert_eq!(
            links[0].status.clone().unwrap_or(LinkStatus::Shared),
            LinkStatus::Local,
            "the setter's `local` must survive being merged into the constructor command",
        );
    }

    // #[tokio::test]
    // async fn test_batch_with_create_subject() {
    //     let mut perspective = setup().await;
    //     let batch_id = perspective.create_batch().await;

    //     // Create a subject class option
    //     let subject_class = SubjectClassOption {
    //         class_name: Some("TestSubject".to_string()),
    //         query: None,
    //     };

    //     // Create subject in batch
    //     perspective.create_subject_raw(
    //         subject_class,
    //         "test://expression1".to_string(),
    //         None,
    //         Some(batch_id.clone())
    //     ).await.unwrap();

    //     // Verify subject links are not visible before commit
    //     let query = LinkQuery {
    //         source: Some("test://expression1".to_string()),
    //         predicate: None,
    //         target: None,
    //         from_date: None,
    //         until_date: None,
    //         limit: None,
    //     };
    //     let links = perspective.get_links(&query).await.unwrap();
    //     assert_eq!(links.len(), 0);

    //     // Commit batch and verify subject links are now visible
    //     let diff = perspective.commit_batch(batch_id).await.unwrap();
    //     assert!(diff.additions.len() > 0);
    //     assert_eq!(diff.removals.len(), 0);

    //     let links_after = perspective.get_links(&query).await.unwrap();
    //     assert!(links_after.len() > 0);
    // }

    // ============================================================================
    // DOCUMENTATION EXAMPLES TESTS
    // These tests verify query examples against the SPARQL backend
    // ============================================================================

    // ============================================================================
    // PREDICATE EXTRACTION TESTS
    // ============================================================================

    #[test]
    fn test_extract_predicates_from_sparql() {
        let predicates = extract_predicates_from_sparql(
            "SELECT ?s ?t WHERE { GRAPH ?g { ?s <flux://has_message> ?t } }",
        );
        assert!(predicates.contains("flux://has_message"));
        assert_eq!(predicates.len(), 1);
    }

    #[test]
    fn test_extract_predicates_variable_predicate() {
        // ?s ?p ?o — no fixed predicate, should return empty (always match)
        let predicates = extract_predicates_from_sparql("SELECT ?s ?p ?o WHERE { ?s ?p ?o }");
        assert!(predicates.is_empty());
    }

    #[test]
    fn test_extract_predicates_multiple() {
        let predicates = extract_predicates_from_sparql(
            "SELECT ?s ?o1 ?o2 WHERE { ?s <flux://has_message> ?o1 . ?s <flux://has_reaction> ?o2 }"
        );
        assert!(predicates.contains("flux://has_message"));
        assert!(predicates.contains("flux://has_reaction"));
        assert_eq!(predicates.len(), 2);
    }

    #[test]
    fn test_extract_predicates_uri_subject() {
        let predicates = extract_predicates_from_sparql(
            "SELECT ?o WHERE { <did:key:abc> <flux://has_name> ?o }",
        );
        assert!(predicates.contains("flux://has_name"));
        assert_eq!(predicates.len(), 1);
    }

    #[test]
    fn test_predicate_filtering_skips_unrelated() {
        // Subscription with specific predicates should be skipped when
        // changed predicates don't overlap
        let sub_predicates: HashSet<String> = ["flux://has_message".to_string()].into();
        let changed: HashSet<String> = ["flux://has_reaction".to_string()].into();
        assert!(sub_predicates.is_disjoint(&changed));
    }

    #[test]
    fn test_predicate_filtering_matches_related() {
        let sub_predicates: HashSet<String> = ["flux://has_message".to_string()].into();
        let changed: HashSet<String> = [
            "flux://has_message".to_string(),
            "flux://has_reaction".to_string(),
        ]
        .into();
        assert!(!sub_predicates.is_disjoint(&changed));
    }

    #[test]
    fn test_predicate_filtering_empty_sub_always_matches() {
        // Empty sub predicates (variable predicate query) should always match
        let sub_predicates: HashSet<String> = HashSet::new();
        let _changed: HashSet<String> = ["flux://has_reaction".to_string()].into();
        // Empty set is disjoint with everything, but our code checks !sub_predicates.is_empty() first
        assert!(sub_predicates.is_empty()); // so this subscription would NOT be skipped
    }

    #[test]
    fn test_changed_predicates_enum_check_all_is_sticky() {
        let mut state = ChangedPredicates::NoneRecorded;

        // NoneRecorded + specific → Specific
        state = match state {
            ChangedPredicates::NoneRecorded => {
                let mut writes = subscription_triggers::Writes::new();
                writes.record("s", "p1", "t");
                ChangedPredicates::Specific(writes)
            }
            other => other,
        };
        assert!(matches!(state, ChangedPredicates::Specific(_)));

        // Specific + more specific → Specific (union)
        if let ChangedPredicates::Specific(ref mut writes) = state {
            writes.record("s", "p2", "t");
        }
        if let ChangedPredicates::Specific(ref writes) = state {
            assert!(writes.predicates.contains("p1"));
            assert!(writes.predicates.contains("p2"));
        }

        // Specific + predicate-less → CheckAll
        state = ChangedPredicates::CheckAll;
        assert!(matches!(state, ChangedPredicates::CheckAll));

        // CheckAll + anything → CheckAll (sticky)
        state = match state {
            ChangedPredicates::CheckAll => ChangedPredicates::CheckAll,
            other => other,
        };
        assert!(matches!(state, ChangedPredicates::CheckAll));
    }

    #[test]
    fn test_changed_predicates_none_recorded_to_check_all() {
        // NoneRecorded + no predicates → CheckAll
        let state = ChangedPredicates::NoneRecorded;
        let has_predicate_less = true;
        let result = if has_predicate_less {
            ChangedPredicates::CheckAll
        } else {
            state
        };
        assert!(matches!(result, ChangedPredicates::CheckAll));
    }

    #[test]
    fn test_extract_predicates_mixed_fixed_and_variable() {
        // A real model SPARQL query has fixed predicates in join patterns
        // (conformance checks) AND a variable predicate in the main triple
        // pattern. Because the variable predicate matches ANY predicate,
        // the subscription must always be re-checked → empty set.
        let query = r#"
            SELECT ?source ?predicate ?target ?author ?timestamp WHERE {
                ?source <test://post_type> <test://post> .
                ?source <test://has_title> ?cfTarget_title .
                GRAPH ?linkGraph { ?source ?predicate ?target . }
                FILTER(isIRI(?source) && isIRI(?predicate))
                ?linkGraph <ad4m://ontology/author> ?author .
                ?linkGraph <ad4m://ontology/timestamp> ?timestamp .
            }
        "#;
        let predicates = extract_predicates_from_sparql(query);
        assert!(
            predicates.is_empty(),
            "Query with variable ?predicate should return empty set, got: {:?}",
            predicates
        );
    }

    #[test]
    fn test_extract_predicates_reifier_pattern_variable_predicate() {
        // RDF 1.2 reifier-based queries use `?source ?predicate ?target .`
        // outside of GRAPH patterns. The variable predicate must still be
        // detected so subscriptions always re-check.
        let query = r#"
            SELECT ?source ?predicate ?target ?author ?timestamp WHERE {
                ?source <test://post_type> <test://post> .
                ?source ?predicate ?target .
                ?_reifier <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?source ?predicate ?target )>> .
                FILTER(isIRI(?source) && isIRI(?predicate))
                ?_reifier <ad4m://ontology/author> ?author .
                ?_reifier <ad4m://ontology/timestamp> ?timestamp .
            }
        "#;
        let predicates = extract_predicates_from_sparql(query);
        assert!(
            predicates.is_empty(),
            "Reifier query with variable ?predicate should return empty set, got: {:?}",
            predicates
        );
    }

    // -----------------------------------------------------------------------
    // Shape cache: lazy load from SHACL, invalidation on re-write,
    // and explicit error for unknown classes.
    // -----------------------------------------------------------------------

    /// Minimal SHACL JSON for a single-property class.  Builds the same
    /// graph shape `shacl-gen.ts` emits in production.
    fn cache_test_shacl(class: &str, namespace: &str) -> String {
        format!(
            r#"{{
                "target_class": "{ns}{class}",
                "properties": [
                    {{ "path": "{ns}name", "name": "name", "datatype": "http://www.w3.org/2001/XMLSchema#string", "min_count": 1, "max_count": 1, "resolve_language": "literal" }}
                ]
            }}"#,
            ns = namespace,
            class = class
        )
    }

    #[tokio::test]
    async fn test_get_shape_returns_error_when_no_shacl_stored() {
        let perspective = setup().await;
        let result = perspective.get_shape("Unknown");
        assert!(result.is_err(), "missing class should error");
        let msg = result.unwrap_err().to_string();
        assert!(
            msg.contains("No SHACL shape stored for class 'Unknown'"),
            "error should name the class, got: {msg}"
        );
    }

    /// A malformed `after` fails even when the query would answer empty:
    /// `ad4m://FlowInstance` is a hard-wired class nothing wrote here, so the
    /// query returns before the pipeline's decode could run. A valid first
    /// page still answers empty — and writes nothing.
    #[tokio::test]
    async fn test_model_query_decodes_after_before_an_empty_answer() {
        use base64::Engine;
        let perspective = setup().await;
        let err = perspective
            .model_query_within(
                "ad4m://FlowInstance",
                r#"{"after":"!","limit":1}"#,
                Duration::from_secs(1),
            )
            .await
            .expect_err("a malformed cursor is an error, not an empty page");
        assert!(err.to_string().contains("Invalid `after` cursor"), "{err}");

        // And every `after` rule the pipeline refuses without a shape fails
        // the same way here: the empty result must not stand in for the
        // refusal a stored class would give.
        for (name, query) in [
            (
                "a property order",
                r#"{"after":"","limit":1,"order":{"title":"ASC"}}"#,
            ),
            ("`limit: 0`", r#"{"after":"","limit":0}"#),
            ("no `limit`", r#"{"after":""}"#),
            (
                "a non-zero `offset`",
                r#"{"after":"","limit":1,"offset":2}"#,
            ),
            ("an `include` cursor", r#"{"include":{"rel":{"after":""}}}"#),
        ] {
            let err = perspective
                .model_query_within("ad4m://FlowInstance", query, Duration::from_secs(1))
                .await
                .expect_err(&format!("{name}: refused, not an empty page"));
            assert!(err.to_string().contains("`after`"), "{name}: {err}");
        }

        // A cursor taken from a page read the other way is refused too —
        // the order's direction needs no shape to compare.
        let desc_cursor = base64::engine::general_purpose::URL_SAFE_NO_PAD
            .encode(br#"{"ts":"2026-01-01T00:00:00.000Z","id":"ns://a","desc":true}"#);
        let err = perspective
            .model_query_within(
                "ad4m://FlowInstance",
                &format!(r#"{{"after":"{desc_cursor}","limit":1,"order":{{"timestamp":"ASC"}}}}"#),
                Duration::from_secs(1),
            )
            .await
            .expect_err("a cursor from the other direction: refused");
        assert!(
            err.to_string().contains("opposite order direction"),
            "{err}"
        );

        let first = perspective
            .model_query_within(
                "ad4m://FlowInstance",
                r#"{"after":"","limit":1}"#,
                Duration::from_secs(1),
            )
            .await
            .expect("a first page of an unstored class reads empty");
        let first: serde_json::Value = serde_json::from_str(&first).unwrap();
        assert_eq!(first["instances"].as_array().unwrap().len(), 0);
        // And a well-formed cursor decodes and reads empty too.
        let cursor = base64::engine::general_purpose::URL_SAFE_NO_PAD
            .encode(br#"{"ts":"2026-01-01T00:00:00.000Z","id":"ns://a","desc":false}"#);
        let query = format!(r#"{{"after":"{cursor}","limit":1}}"#);
        perspective
            .model_query_within("ad4m://FlowInstance", &query, Duration::from_secs(1))
            .await
            .expect("a well-formed cursor decodes");
        assert!(
            perspective
                .get_links(&LinkQuery::default())
                .await
                .unwrap()
                .is_empty(),
            "the empty answers wrote nothing"
        );
    }

    // -----------------------------------------------------------------------
    // #909: an include's target-class SHACL that has not synced yet gets the
    // same bounded wait as the queried class's own.
    // -----------------------------------------------------------------------

    const NESTED_TASK_SHACL: &str = r#"{
        "target_class": "task://Task",
        "properties": [
            {"path": "task://title", "name": "title", "min_count": 1, "max_count": 1, "resolve_language": "literal"}
        ]
    }"#;

    /// A `Board` whose `tasks` relation targets `Task`, one board linked to one
    /// task, and only `Board`'s SHACL registered — the state a peer is in when
    /// the queried class has synced and the included one has not.
    async fn nested_include_fixture() -> PerspectiveInstance {
        let mut perspective = setup().await;
        add_class(&mut perspective, "Board", NESTED_BOARD_SHACL).await;
        add_shared_triples(
            &perspective,
            &[
                ("ad4m://board1", "board://name", "literal:string:Sprint1"),
                ("ad4m://task1", "task://title", "literal:string:t"),
                ("ad4m://board1", "board://has_task", "ad4m://task1"),
            ],
        );
        perspective
    }

    const NESTED_BOARD_SHACL: &str = r#"{
        "target_class": "board://Board",
        "properties": [
            {"path": "board://name", "name": "name", "min_count": 1, "max_count": 1, "resolve_language": "literal"},
            {"path": "board://has_task", "name": "tasks", "node_kind": "IRI", "relation_kind": "hasMany", "target_class_name": "Task"}
        ]
    }"#;

    async fn add_class(perspective: &mut PerspectiveInstance, name: &str, shacl: &str) {
        perspective
            .register_shape_json(shacl, &AgentContext::main_agent())
            .await
            .unwrap_or_else(|e| panic!("add {name}: {e}"));
    }

    /// Writes `triples` straight into the store as shared links, the way they
    /// land from a peer, without triggering a subscription pass.
    fn add_shared_triples(perspective: &PerspectiveInstance, triples: &[(&str, &str, &str)]) {
        let signer = TestSigner::generate();
        for (i, (s, p, t)) in triples.iter().enumerate() {
            let data = Link {
                source: s.to_string(),
                predicate: Some(p.to_string()),
                target: t.to_string(),
            };
            let ts = format!("2024-01-15T10:00:{:02}.000Z", i);
            let signed = signer.sign_at(data, ts.parse().expect("fixture timestamp"));
            let mut link = LinkExpression::from(signed);
            link.status = Some(crate::types::LinkStatus::Shared);
            perspective.sparql_store.add_link(&link).expect("add link");
        }
    }

    const NESTED_INCLUDE_QUERY: &str = r#"{"include":{"tasks":true}}"#;

    /// On a shared perspective, `Task`'s SHACL arriving while the query waits
    /// lets the include hydrate instead of failing the whole query.
    #[tokio::test]
    async fn test_model_query_waits_for_late_include_target_shape() {
        let perspective = nested_include_fixture().await;
        perspective
            .force_shape_sync_wait
            .store(true, Ordering::SeqCst);

        let mut syncing = perspective.clone();
        let late_sync = async move {
            sleep(Duration::from_millis(500)).await;
            syncing
                .register_shape_json(NESTED_TASK_SHACL, &AgentContext::main_agent())
                .await
                .expect("add Task");
        };
        let (result, ()) = tokio::join!(
            perspective.model_query_within("Board", NESTED_INCLUDE_QUERY, Duration::from_secs(10)),
            late_sync
        );

        let result: serde_json::Value =
            serde_json::from_str(&result.expect("query waits for Task's shape")).unwrap();
        let tasks = result["instances"][0]["tasks"]
            .as_array()
            .expect("tasks array");
        assert_eq!(tasks.len(), 1, "one task included: {result}");
        assert_eq!(tasks[0]["id"], "ad4m://task1", "task hydrated: {result}");
    }

    /// On a shared perspective, a target-class SHACL that never arrives fails
    /// the query with the usual message — but only once the budget is spent.
    #[tokio::test]
    async fn test_model_query_include_target_shape_errors_after_budget() {
        let perspective = nested_include_fixture().await;
        perspective
            .force_shape_sync_wait
            .store(true, Ordering::SeqCst);
        let budget = Duration::from_millis(800);

        let started = Instant::now();
        let err = perspective
            .model_query_within("Board", NESTED_INCLUDE_QUERY, budget)
            .await
            .expect_err("Task's shape never arrives");
        let elapsed = started.elapsed();

        assert!(
            err.to_string()
                .contains("No SHACL shape stored for class 'Task'"),
            "error names the missing class, got: {err}"
        );
        assert!(
            elapsed >= budget,
            "error only after the budget is spent, came after {elapsed:?}"
        );
        assert!(
            err.to_string().contains("waited"),
            "error says a wait happened, got: {err}"
        );
    }

    /// A local-only perspective has no peer to wait for: a missing target
    /// class is a caller bug and fails at once, whatever the budget.
    #[tokio::test]
    async fn test_model_query_include_target_shape_errors_at_once_when_local() {
        let perspective = nested_include_fixture().await;
        let budget = Duration::from_secs(10);

        let started = Instant::now();
        let err = perspective
            .model_query_within("Board", NESTED_INCLUDE_QUERY, budget)
            .await
            .expect_err("Task is not registered");
        let elapsed = started.elapsed();

        assert!(
            err.to_string()
                .contains("No SHACL shape stored for class 'Task'"),
            "error names the missing class, got: {err}"
        );
        assert!(
            elapsed < Duration::from_secs(2),
            "local-only must not wait, took {elapsed:?}"
        );
        assert!(
            !err.to_string().contains("waited"),
            "no wait happened, so the error must not claim one: {err}"
        );
    }

    const TASK_WITH_COMMENTS_SHACL: &str = r#"{
        "target_class": "task://Task",
        "properties": [
            {"path": "task://title", "name": "title", "min_count": 1, "max_count": 1, "resolve_language": "literal"},
            {"path": "task://has_comment", "name": "comments", "node_kind": "IRI", "relation_kind": "hasMany", "target_class_name": "Comment"}
        ]
    }"#;

    const TWO_LEVEL_INCLUDE_QUERY: &str = r#"{"include":{"tasks":{"include":{"comments":true}}}}"#;

    /// Budget for the shared-budget tests. A class that lands late does so
    /// at 0.6 × this, so one shared budget ends at 1.0 × and a fresh one
    /// per wait at 1.6 × — far enough apart to tell without flaking.
    const SHARED_BUDGET: Duration = Duration::from_secs(2);

    /// Asserts a query that waited for two classes ended by one budget's
    /// deadline, not two, and failed on the class that never arrived.
    fn assert_one_budget_spent(err: &AnyError, elapsed: Duration, never_arrives: &str) {
        let msg = err.to_string();
        assert!(
            msg.contains(&format!(
                "No SHACL shape stored for class '{never_arrives}'"
            )),
            "fails on the class that never arrives, got: {msg}"
        );
        assert!(
            msg.contains("waited"),
            "error says a wait happened, got: {msg}"
        );
        assert!(
            elapsed >= SHARED_BUDGET,
            "the budget is used in full before failing, came after {elapsed:?}"
        );
        assert!(
            elapsed < SHARED_BUDGET.mul_f32(1.4),
            "two waits share one budget of {SHARED_BUDGET:?}, but the query took {elapsed:?}"
        );
    }

    /// Two missing include targets, `Board → Task → Comment`: `Task` lands
    /// part-way through the budget, `Comment` never does. The wait for
    /// `Comment` gets only what `Task`'s wait left, not a fresh budget.
    #[tokio::test]
    async fn test_model_query_include_waits_share_one_budget() {
        let perspective = nested_include_fixture().await;
        add_shared_triples(
            &perspective,
            &[
                ("ad4m://comment1", "comment://body", "literal:string:c"),
                ("ad4m://task1", "task://has_comment", "ad4m://comment1"),
            ],
        );
        perspective
            .force_shape_sync_wait
            .store(true, Ordering::SeqCst);

        let mut syncing = perspective.clone();
        let late_task = async move {
            sleep(SHARED_BUDGET.mul_f32(0.6)).await;
            add_class(&mut syncing, "Task", TASK_WITH_COMMENTS_SHACL).await;
        };
        let started = Instant::now();
        let (result, ()) = tokio::join!(
            perspective.model_query_within("Board", TWO_LEVEL_INCLUDE_QUERY, SHARED_BUDGET),
            late_task
        );
        let elapsed = started.elapsed();

        let err = result.expect_err("Comment's shape never arrives");
        assert_one_budget_spent(&err, elapsed, "Comment");
    }

    /// The queried class itself lands part-way through the budget and its
    /// include target never does. The include's wait draws on the deadline
    /// set before the top-level wait, not on one restarted after it.
    #[tokio::test]
    async fn test_model_query_top_level_and_include_waits_share_one_budget() {
        let perspective = setup().await;
        add_shared_triples(
            &perspective,
            &[
                ("ad4m://board1", "board://name", "literal:string:Sprint1"),
                ("ad4m://task1", "task://title", "literal:string:t"),
                ("ad4m://board1", "board://has_task", "ad4m://task1"),
            ],
        );
        perspective
            .force_shape_sync_wait
            .store(true, Ordering::SeqCst);

        let mut syncing = perspective.clone();
        let late_board = async move {
            sleep(SHARED_BUDGET.mul_f32(0.6)).await;
            add_class(&mut syncing, "Board", NESTED_BOARD_SHACL).await;
        };
        let started = Instant::now();
        let (result, ()) = tokio::join!(
            perspective.model_query_within("Board", NESTED_INCLUDE_QUERY, SHARED_BUDGET),
            late_board
        );
        let elapsed = started.elapsed();

        let err = result.expect_err("Task's shape never arrives");
        assert_one_budget_spent(&err, elapsed, "Task");
    }

    /// Subscription re-checks run in one pass, so a model
    /// subscription waiting for an include target that never syncs must not
    /// hold back another subscription's update on the same perspective.
    #[tokio::test(flavor = "multi_thread")]
    async fn test_subscription_recheck_does_not_wait_for_missing_include_shape() {
        let mut perspective = setup().await;
        add_class(&mut perspective, "Board", NESTED_BOARD_SHACL).await;
        add_shared_triples(
            &perspective,
            &[("ad4m://board1", "board://name", "literal:string:Sprint1")],
        );
        perspective
            .force_shape_sync_wait
            .store(true, Ordering::SeqCst);

        // No board has tasks yet, so hydration does not need `Task`.
        let (board_sub, _, _) = perspective
            .model_subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                "Board".into(),
                NESTED_INCLUDE_QUERY.into(),
                uuid::Uuid::new_v4().to_string(),
                "c".into(),
                None,
            )
            .await
            .expect("subscribe to Board");
        let (other_sub, _, _) = perspective
            .subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                "SELECT ?s ?o WHERE { ?s <ns://title> ?o . }".into(),
                uuid::Uuid::new_v4().to_string(),
                "c".into(),
                None,
            )
            .await
            .expect("subscribe to titles");

        // A task syncs in under the board, but `Task`'s SHACL never does;
        // an unrelated link for the other subscription lands alongside.
        add_shared_triples(
            &perspective,
            &[
                ("ad4m://task1", "task://title", "literal:string:t"),
                ("ad4m://board1", "board://has_task", "ad4m://task1"),
                ("ns://thing/1", "ns://title", "literal:string:hello"),
            ],
        );

        let started = Instant::now();
        perspective
            .check_subscribed_queries(ChangedPredicates::CheckAll)
            .await;
        let elapsed = started.elapsed();

        assert!(
            elapsed < Duration::from_secs(5),
            "the pass waited {elapsed:?} for Task's shape (budget {MODEL_QUERY_SHAPE_WAIT:?})"
        );
        let queries = perspective.subscribed_queries.lock().await;
        assert!(
            queries[&other_sub].last_result.contains("ns://thing/1"),
            "the other subscription is updated in the same pass, got: {}",
            queries[&other_sub].last_result
        );
        assert!(
            !queries[&board_sub].last_result.contains("ad4m://task1"),
            "the Board subscription skips this pass, got: {}",
            queries[&board_sub].last_result
        );
    }

    #[tokio::test]
    async fn test_shape_cache_returns_same_arc_on_second_call() {
        let mut perspective = setup().await;
        let shacl = cache_test_shacl("Recipe", "ns://");
        perspective
            .register_shape_json(&shacl, &AgentContext::main_agent())
            .await
            .expect("register the shape");
        let first = perspective.get_shape("Recipe").expect("first lookup");
        let second = perspective.get_shape("Recipe").expect("second lookup");
        assert!(
            Arc::ptr_eq(&first, &second),
            "cache should return the same Arc on a hit"
        );
        assert_eq!(first.target_class, "ns://Recipe");
    }

    /// Registering a changed shape replaces the cached shape at once.
    #[tokio::test]
    async fn test_register_changed_shape_replaces_cached_shape() {
        let mut perspective = setup().await;
        perspective
            .register_shape_json(
                &cache_test_shacl("Recipe", "ns://"),
                &AgentContext::main_agent(),
            )
            .await
            .expect("register");
        let first = perspective.get_shape("Recipe").expect("first lookup");
        assert_eq!(first.properties.len(), 1);

        let changed = r#"{
            "target_class": "ns://Recipe",
            "properties": [
                { "path": "ns://name", "name": "name", "datatype": "http://www.w3.org/2001/XMLSchema#string", "min_count": 1, "max_count": 1, "resolve_language": "literal" },
                { "path": "ns://serves", "name": "serves", "datatype": "http://www.w3.org/2001/XMLSchema#integer", "max_count": 1 }
            ]
        }"#;
        let result = perspective
            .register_shape_json(changed, &AgentContext::main_agent())
            .await
            .expect("re-register");
        assert_eq!(result.written, vec!["ns://Recipe".to_string()]);

        let second = perspective.get_shape("Recipe").expect("second lookup");
        assert!(!Arc::ptr_eq(&first, &second));
        let mut names: Vec<_> = second.properties.iter().map(|p| p.name.as_str()).collect();
        names.sort();
        assert_eq!(names, vec!["name", "serves"]);
    }

    /// A shape the encoder refuses must leave the store untouched (#908,
    /// #1348). Shape links are shared, so refusing only after a partial
    /// write would change the class for every peer.
    #[tokio::test]
    async fn test_refused_shape_leaves_the_store_untouched() {
        fn post_shacl(writer_datatype: Option<&str>) -> String {
            let datatype = writer_datatype
                .map(|d| format!(r#""datatype": "{d}","#))
                .unwrap_or_default();
            format!(
                r#"{{
                    "target_class": "ns://Post",
                    "properties": [
                        {{ "path": "ns://title", "name": "title", "datatype": "http://www.w3.org/2001/XMLSchema#string" }},
                        {{ "path": "ns://writer", "name": "writer", {datatype}
                           "relation_kind": "hasOne", "class": "ns://AuthorShape",
                           "target_class_name": "Author" }}
                    ]
                }}"#
            )
        }
        fn all_links(perspective: &PerspectiveInstance) -> Vec<(String, Option<String>, String)> {
            let mut links: Vec<_> = perspective
                .get_links_local(&LinkQuery::default())
                .expect("get_links_local")
                .into_iter()
                .map(|(l, _)| (l.data.source, l.data.predicate, l.data.target))
                .collect();
            links.sort();
            links
        }
        fn shape_summary(shape: &ModelShape) -> Vec<(String, Option<String>)> {
            shape
                .properties
                .iter()
                .map(|p| (p.name.clone(), p.datatype.clone()))
                .collect()
        }
        let ctx = AgentContext::main_agent();
        let mut perspective = setup().await;
        perspective
            .register_shape_json(&post_shacl(None), &ctx)
            .await
            .expect("valid registration");
        let links_before = all_links(&perspective);
        let shape_before = shape_summary(&perspective.get_shape("Post").expect("shape"));
        assert!(
            shape_before.contains(&("writer".to_string(), None)),
            "{shape_before:?}"
        );

        // Re-registering the existing class with both options.
        let err = perspective
            .register_shape_json(
                &post_shacl(Some("http://www.w3.org/2001/XMLSchema#string")),
                &ctx,
            )
            .await
            .expect_err("both datatype and class must be refused");
        assert!(err.to_string().contains("datatype"), "{err}");
        assert_eq!(all_links(&perspective), links_before, "re-registration");
        // Re-read from the store, not the cache.
        perspective.clear_shape_cache();
        assert_eq!(
            shape_summary(&perspective.get_shape("Post").expect("original shape")),
            shape_before
        );

        // First registration of a new class, alone and inside a batch where
        // a valid entry comes first: nothing of either may be written.
        perspective
            .register_shape_json(
                &post_shacl(Some("http://www.w3.org/2001/XMLSchema#string"))
                    .replace("ns://Post", "ns://Draft"),
                &ctx,
            )
            .await
            .expect_err("first registration");
        assert_eq!(all_links(&perspective), links_before, "first registration");
        perspective
            .register_shapes(
                [
                    post_shacl(None).replace("ns://Post", "ns://Note"),
                    post_shacl(Some("http://www.w3.org/2001/XMLSchema#string")),
                ]
                .iter()
                .map(|json| serde_json::from_str(json).expect("shape JSON"))
                .collect(),
                &ctx,
            )
            .await
            .expect_err("batch");
        assert_eq!(all_links(&perspective), links_before, "batch");
    }

    #[tokio::test]
    async fn test_where_compiled_getter_on_relation() {
        let mut perspective = setup().await;
        // Mirrors `Ad4mModel — Where-Clause Relation Filtering` integration test:
        // TaskBoard.activeTasks uses a where-compiled getter to filter by status.
        let task_shacl = r#"{
            "target_class": "task://Task",
            "properties": [
                {"path": "task://type", "name": "type", "has_value": "task://task", "min_count": 1, "max_count": 1},
                {"path": "task://title", "name": "title", "min_count": 1, "max_count": 1, "resolve_language": "literal"},
                {"path": "task://status", "name": "status", "min_count": 1, "max_count": 1, "resolve_language": "literal"}
            ]
        }"#;
        let board_shacl = r#"{
            "target_class": "board://TaskBoard",
            "properties": [
                {"path": "board://name", "name": "name", "max_count": 1, "resolve_language": "literal"},
                {
                    "path": "board://has_task",
                    "name": "activeTasks",
                    "node_kind": "IRI",
                    "relation_kind": "hasMany",
                    "target_class_name": "Task",
                    "getter": "SELECT ?target WHERE { <Base> <board://has_task> ?target . ?target <task://status> ?_wc0 . FILTER(STR(?_wc0) = \"active\" || STR(?_wc0) = \"literal:string:active\") }",
                    "where_filter": {"status": "active"},
                    "where_predicates": {"status": "task://status"}
                },
                {
                    "path": "board://has_task",
                    "name": "allTasks",
                    "node_kind": "IRI",
                    "relation_kind": "hasMany",
                    "target_class_name": "Task",
                    "getter": "SELECT ?target WHERE { <Base> <board://has_task> ?target . ?target <task://type> <task://task> . ?target <task://title> ?_v0 . ?target <task://status> ?_v1 . }"
                }
            ]
        }"#;
        perspective
            .register_shape_json(task_shacl, &AgentContext::main_agent())
            .await
            .expect("add Task");
        perspective
            .register_shape_json(board_shacl, &AgentContext::main_agent())
            .await
            .expect("add TaskBoard");

        // IDs used in subject position must be real IRIs — typed-literal
        // storage strips `literal:string:` wrappers from object position, so
        // a value used as both subject and target wouldn't round-trip.
        let board = "ad4m://test_board";
        let active1 = "ad4m://active1";
        let active2 = "ad4m://active2";
        let done1 = "ad4m://done1";
        let signed_active = "literal:string:active";
        let signed_done = "literal:string:done";
        let signed_title = "literal:string:t";
        let triples: Vec<(&str, &str, &str)> = vec![
            // Board name
            (board, "board://name", "literal:string:Sprint1"),
            // Tasks: type flag + title + status
            (active1, "task://type", "task://task"),
            (active1, "task://title", signed_title),
            (active1, "task://status", signed_active),
            (active2, "task://type", "task://task"),
            (active2, "task://title", signed_title),
            (active2, "task://status", signed_active),
            (done1, "task://type", "task://task"),
            (done1, "task://title", signed_title),
            (done1, "task://status", signed_done),
            // Board → tasks
            (board, "board://has_task", active1),
            (board, "board://has_task", active2),
            (board, "board://has_task", done1),
        ];
        let signer = TestSigner::generate();
        for (i, (s, p, t)) in triples.iter().enumerate() {
            let ts = format!("2024-01-15T10:00:{:02}.000Z", i);
            let data = Link {
                source: s.to_string(),
                predicate: Some(p.to_string()),
                target: t.to_string(),
            };
            let signed = signer.sign_at(data, ts.parse().expect("fixture timestamp"));
            let mut link = LinkExpression::from(signed);
            link.status = Some(crate::types::LinkStatus::Shared);
            perspective.sparql_store.add_link(&link).expect("add link");
        }

        let query_json = format!(
            r#"{{"where":{{"id":"{}"}},"limit":1,"deepQuery":true}}"#,
            board
        );
        let result_json = perspective
            .model_query("TaskBoard", &query_json)
            .await
            .expect("model_query");
        let result: serde_json::Value = serde_json::from_str(&result_json).expect("parse result");
        let instances = result["instances"].as_array().expect("instances array");
        assert_eq!(instances.len(), 1, "should find the board");
        let active = instances[0]["activeTasks"]
            .as_array()
            .expect("activeTasks array");
        assert_eq!(
            active.len(),
            2,
            "where-getter should narrow to 2 active tasks"
        );
        let all = instances[0]["allTasks"].as_array().expect("allTasks array");
        assert_eq!(all.len(), 3, "conformance getter should keep all 3 tasks");
    }

    #[tokio::test]
    async fn test_model_query_fires_property_getter() {
        let mut perspective = setup().await;
        // Exact JSON produced by SHACLShape.toJSON() for the BlogPost
        // fixture in tests/js/tests/prolog-and-literals.test.ts.
        let shacl = r#"{
            "node_shape_uri": "blog://BlogPostShape",
            "target_class": "blog://BlogPost",
            "properties": [
                {
                    "path": "blog://title",
                    "name": "title",
                    "datatype": "http://www.w3.org/2001/XMLSchema#string",
                    "max_count": 1,
                    "writable": true,
                    "resolve_language": "literal",
                    "setter": [{"action": "setSingleTarget", "source": "this", "predicate": "blog://title", "target": "value"}]
                },
                {
                    "path": "blog://parent",
                    "name": "parentPost",
                    "max_count": 1,
                    "writable": true,
                    "setter": [{"action": "setSingleTarget", "source": "this", "predicate": "blog://parent", "target": "value"}],
                    "getter": "SELECT ?target WHERE { <Base> <blog://reply_to> ?target . } LIMIT 1"
                },
                {
                    "path": "ad4m://getter/BlogPost/tags",
                    "name": "tags",
                    "node_kind": "IRI",
                    "getter": "SELECT ?target WHERE { <Base> <blog://tagged_with> ?target . }",
                    "relation_kind": "hasMany"
                }
            ],
            "constructor_actions": [],
            "destructor_actions": []
        }"#;
        perspective
            .register_shape_json(shacl, &AgentContext::main_agent())
            .await
            .expect("register the shape");

        let post_root = "literal:string:test_post_root";
        let parent_root = "literal:string:test_parent_root";

        // Title link makes the post a BlogPost instance (structural conformance)
        let signer = TestSigner::generate();
        for (i, (src, pred, tgt)) in [
            (post_root, "blog://title", "literal:string:my_post"),
            (parent_root, "blog://title", "literal:string:my_parent"),
            (post_root, "blog://reply_to", parent_root),
        ]
        .iter()
        .enumerate()
        {
            let ts = format!("2024-01-15T10:00:{:02}.000Z", i);
            let data = Link {
                source: src.to_string(),
                predicate: Some(pred.to_string()),
                target: tgt.to_string(),
            };
            let signed = signer.sign_at(data, ts.parse().expect("fixture timestamp"));
            let mut link = LinkExpression::from(signed);
            link.status = Some(crate::types::LinkStatus::Shared);
            perspective.sparql_store.add_link(&link).expect("add_link");
        }

        let query_json = format!(
            r#"{{"where":{{"id":"{}"}},"limit":1,"deepQuery":true}}"#,
            post_root
        );
        let result_json = perspective
            .model_query("BlogPost", &query_json)
            .await
            .expect("model_query");
        let result: serde_json::Value = serde_json::from_str(&result_json).expect("parse result");
        let instances = result["instances"].as_array().expect("instances array");
        assert_eq!(instances.len(), 1, "should find the post");
        let parent_value = instances[0]["parentPost"].as_str();
        assert_eq!(
            parent_value,
            Some(parent_root),
            "getter should populate parentPost"
        );
    }

    #[tokio::test]
    async fn test_property_getter_survives_registration() {
        let mut perspective = setup().await;
        let shacl = r#"{
            "target_class": "blog://BlogPost",
            "properties": [
                {
                    "path": "blog://title",
                    "name": "title",
                    "datatype": "http://www.w3.org/2001/XMLSchema#string",
                    "max_count": 1,
                    "resolve_language": "literal"
                },
                {
                    "path": "blog://parent",
                    "name": "parentPost",
                    "max_count": 1,
                    "getter": "SELECT ?target WHERE { <Base> <blog://reply_to> ?target . } LIMIT 1"
                }
            ]
        }"#;
        perspective
            .register_shape_json(shacl, &AgentContext::main_agent())
            .await
            .expect("register the shape");

        let shape = perspective.get_shape("BlogPost").expect("shape");
        let parent = shape
            .properties
            .iter()
            .find(|p| p.name == "parentPost")
            .expect("parentPost property");
        assert_eq!(
            parent.getter.as_deref(),
            Some("SELECT ?target WHERE { <Base> <blog://reply_to> ?target . } LIMIT 1"),
            "getter must survive registerShapes → SHACL store → load_shape round trip"
        );
    }

    #[tokio::test]
    async fn test_model_query_resolves_shape_through_cache() {
        let mut perspective = setup().await;
        let shacl = cache_test_shacl("Recipe", "ns://");
        perspective
            .register_shape_json(&shacl, &AgentContext::main_agent())
            .await
            .expect("register the shape");

        // First query warms the cache (load_shape fires once).
        let result_json = perspective
            .model_query("Recipe", "{}")
            .await
            .expect("first query");
        assert!(result_json.contains("\"instances\""));

        // Subsequent queries hit the cache and resolve to the same Arc as
        // get_shape would have returned.
        let warm = perspective.get_shape("Recipe").expect("warm shape");
        let warm_again = perspective.get_shape("Recipe").expect("warm shape again");
        assert!(Arc::ptr_eq(&warm, &warm_again));
    }

    // ── Regression tests for PR #829 follow-up ──

    /// Regression: `commit_batch()` must publish `link-added` (and
    /// the corresponding removed/updated topics) so WebSocket subscribers see
    /// batched diffs. The single-mutation paths publish synchronously before
    /// spawning prolog, and `record_write` deliberately skips
    /// publishing to avoid double-delivery on those paths — so without an
    /// explicit publish in `commit_batch`, batched diffs silently never reach
    /// WS subscribers. Asserts a message lands on the topic within 2s of the
    /// commit returning.
    #[tokio::test]
    async fn test_commit_batch_publishes_link_added_event() {
        let mut perspective = setup().await;
        let link = create_link();
        let batch_id = perspective.create_batch().await;

        // Add a Shared addition into the batch (Shared so it lands on the
        // link-added topic — see `pubsub_publish_diff`).
        perspective
            .add_link(
                link.clone(),
                LinkStatus::Shared,
                Some(batch_id.clone()),
                &AgentContext::main_agent(),
            )
            .await
            .unwrap();

        // Subscribe BEFORE committing. The global PubSub uses tokio broadcast
        // channels; subscribers only see messages sent after they subscribe.
        let pubsub = crate::pubsub::get_global_pubsub().await;
        let mut added_rx = pubsub.subscribe_events();

        let expected_uuid = perspective.uuid.clone();
        let diff = perspective
            .commit_batch(batch_id, &AgentContext::main_agent())
            .await
            .unwrap();
        assert_eq!(
            diff.additions.len(),
            1,
            "commit_batch should return the batched addition"
        );

        // The event channel is global, so other tests running concurrently
        // publish to it as well. Drain until we find the link-added event for
        // THIS perspective + link (or the deadline expires). Without the
        // publish call in commit_batch the loop never sees a matching event
        // and the timeout fires.
        let deadline = tokio::time::Instant::now() + std::time::Duration::from_secs(2);
        let msg = loop {
            let remaining = deadline.saturating_duration_since(tokio::time::Instant::now());
            let candidate = tokio::time::timeout(remaining, added_rx.recv())
                .await
                .expect(
                    "commit_batch() did not publish a matching link-added event \
                     within 2s — batched diffs are not reaching WS subscribers",
                )
                .expect("the event channel closed unexpectedly");
            let payload = candidate.payload.to_string();
            if candidate.topic == Topic::LinkAdded
                && candidate.perspective.as_deref() == Some(expected_uuid.as_str())
                && payload.contains(&link.target)
            {
                break payload;
            }
        };

        // Sanity-check the payload references the link we committed: a
        // PerspectiveLinkEvent with the perspective uuid + the decorated link.
        assert!(
            msg.contains(&link.target),
            "The published link-added event should reference the committed link's target ({}), got: {}",
            link.target,
            msg
        );
    }

    /// M9: a link updated inside a batch reaches subscribers as one
    /// `link-updated` event to all of the owners on commit, not as a removal
    /// plus an addition, and both links keep the stored status.
    #[tokio::test]
    async fn test_commit_batch_publishes_batched_update_as_link_updated() {
        let mut perspective = setup().await;
        let owners = vec![
            "did:test:owner-a".to_string(),
            "did:test:owner-b".to_string(),
        ];
        perspective
            .persisted
            .update(|h| h.owners = Some(owners.clone()))
            .await;
        let old: LinkExpression = perspective
            .add_link(
                create_link(),
                LinkStatus::Local,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap()
            .into();
        let new_link = create_link();

        let batch_id = perspective.create_batch().await;
        perspective
            .update_link(
                old.clone(),
                new_link.clone(),
                Some(batch_id.clone()),
                &AgentContext::main_agent(),
            )
            .await
            .unwrap();

        let pubsub = crate::pubsub::get_global_pubsub().await;
        let mut rx = pubsub.subscribe_events();

        perspective
            .commit_batch(batch_id, &AgentContext::main_agent())
            .await
            .unwrap();

        // The event channel is global: keep only this perspective's events.
        let uuid = perspective.uuid.clone();
        let mut mine = Vec::new();
        while let Ok(event) = rx.try_recv() {
            if event.perspective.as_deref() == Some(uuid.as_str()) {
                mine.push(event);
            }
        }
        let of = |topic: Topic| {
            mine.iter()
                .filter(|e| e.topic == topic)
                .cloned()
                .collect::<Vec<_>>()
        };
        assert!(of(Topic::LinkAdded).is_empty(), "no ADDED for an update");
        assert!(
            of(Topic::LinkRemoved).is_empty(),
            "no REMOVED for an update"
        );
        let updated = of(Topic::LinkUpdated);
        assert_eq!(updated.len(), 1, "one UPDATED for the update");
        match &updated[0].audience {
            crate::events::Audience::Dids(dids) => {
                let mut dids = dids.clone();
                dids.sort();
                assert_eq!(dids, owners, "the UPDATED goes to all of the owners");
            }
            _ => panic!("the UPDATED goes to the owners' DIDs"),
        }
        for event in &updated {
            let v = &event.payload;
            assert_eq!(v["oldLink"]["data"]["target"], old.data.target.as_str());
            assert_eq!(v["newLink"]["data"]["target"], new_link.target.as_str());
            assert_eq!(v["oldLink"]["status"], "LOCAL");
            assert_eq!(v["newLink"]["status"], "LOCAL");
        }

        let stored = perspective
            .get_links(&LinkQuery {
                source: Some(new_link.source.clone()),
                ..Default::default()
            })
            .await
            .unwrap();
        assert_eq!(stored.len(), 1);
        assert_eq!(stored[0].status, Some(LinkStatus::Local));
        let old_left = perspective
            .get_links(&LinkQuery {
                source: Some(old.data.source.clone()),
                ..Default::default()
            })
            .await
            .unwrap();
        assert!(old_left.is_empty(), "the old link is removed");
    }

    /// M9: a batched update reaches the link language only when its link is
    /// Shared. A Local update stays on this replica, as a non-batch one does.
    #[tokio::test]
    async fn test_commit_batch_sends_only_shared_updates_to_the_link_language() {
        let mut perspective = setup().await;
        let context = AgentContext::main_agent();
        let local: LinkExpression = perspective
            .add_link(create_link(), LinkStatus::Local, None, &context)
            .await
            .unwrap()
            .into();
        let shared: LinkExpression = perspective
            .add_link(create_link(), LinkStatus::Shared, None, &context)
            .await
            .unwrap()
            .into();

        // A neighbourhood whose link language records what it is sent.
        let sent = Arc::new(std::sync::Mutex::new(Vec::<String>::new()));
        let record = sent.clone();
        perspective
            .persisted
            .update(|h| h.neighbourhood = Some(DecoratedNeighbourhoodExpression::default()))
            .await;
        *perspective.link_language.write().await = Some(Language::with_test_commit(
            "test-link-language".to_string(),
            Arc::new(move |diff: PerspectiveDiff| {
                let mut sent = record.lock().unwrap();
                sent.extend(diff.additions.iter().map(|l| format!("+{}", l.data.target)));
                sent.extend(diff.removals.iter().map(|l| format!("-{}", l.data.target)));
                Ok(None)
            }),
        ));

        let new_local = create_link();
        let new_shared = create_link();
        let batch_id = perspective.create_batch().await;
        for (old, new) in [(&local, &new_local), (&shared, &new_shared)] {
            perspective
                .update_link(old.clone(), new.clone(), Some(batch_id.clone()), &context)
                .await
                .unwrap();
        }
        perspective.commit_batch(batch_id, &context).await.unwrap();

        // The commit is spawned: wait until the Shared update has arrived.
        // (The spawned commit of the Shared add above may land here too.)
        let shared_update = [
            format!("+{}", new_shared.target),
            format!("-{}", shared.data.target),
        ];
        let mut got = Vec::new();
        for _ in 0..100 {
            got = sent.lock().unwrap().clone();
            if shared_update.iter().all(|e| got.contains(e)) {
                break;
            }
            tokio::time::sleep(std::time::Duration::from_millis(20)).await;
        }
        assert!(
            shared_update.iter().all(|e| got.contains(e)),
            "the Shared update is sent: {got:?}"
        );
        let local_targets = [&local.data.target, &new_local.target];
        assert!(
            !got.iter()
                .any(|e| local_targets.iter().any(|t| &e[1..] == t.as_str())),
            "nothing of the Local update is sent: {got:?}"
        );
    }

    /// M9: an update whose new link later work in the batch dropped commits
    /// as a plain removal. Here `setSingleTarget` on the same source and
    /// predicate prunes the staged new link and sets a third target.
    #[tokio::test]
    async fn test_commit_batch_publishes_an_update_broken_by_set_single_target_as_a_removal() {
        let mut perspective = setup().await;
        let context = AgentContext::main_agent();
        let old: LinkExpression = perspective
            .add_link(create_link(), LinkStatus::Shared, None, &context)
            .await
            .unwrap()
            .into();
        let source = old.data.source.clone();
        let predicate = old.data.predicate.clone();
        let updated = Link {
            target: "test://updated".to_string(),
            ..old.data.clone()
        };

        let batch_id = perspective.create_batch().await;
        perspective
            .update_link(old.clone(), updated, Some(batch_id.clone()), &context)
            .await
            .unwrap();
        perspective
            .execute_commands(
                vec![Command {
                    source: Some(source.clone()),
                    predicate: predicate.clone(),
                    target: Some("test://final".to_string()),
                    local: None,
                    action: Action::SetSingleTarget,
                }],
                source.clone(),
                vec![],
                Some(batch_id.clone()),
                &context,
            )
            .await
            .unwrap();

        let pubsub = crate::pubsub::get_global_pubsub().await;
        let mut rx = pubsub.subscribe_events();
        perspective.commit_batch(batch_id, &context).await.unwrap();

        let uuid = perspective.uuid.clone();
        let mut updates = 0;
        while let Ok(event) = rx.try_recv() {
            if event.perspective.as_deref() == Some(uuid.as_str())
                && event.topic == Topic::LinkUpdated
            {
                updates += 1;
            }
        }
        assert_eq!(
            updates, 0,
            "no UPDATED for an update whose new link was dropped"
        );

        let stored: Vec<String> = perspective
            .get_links(&LinkQuery {
                source: Some(source),
                predicate,
                ..Default::default()
            })
            .await
            .unwrap()
            .into_iter()
            .map(|l| l.data.target)
            .collect();
        assert_eq!(stored, vec!["test://final".to_string()]);
    }

    /// Regression: paginated `get_links(limit=N)` must use the bounded-heap
    /// store-side top-N method, not "materialise full Vec then sort+truncate".
    /// Asserts the dedicated store method `query_links_top_n_by_timestamp`
    /// exists (compile-error catch if removed) and that `get_links(limit=N)`
    /// returns the same result as a direct call — i.e. it routes through the
    /// bounded path rather than diverging back to the unbounded sort.
    #[tokio::test]
    async fn test_get_links_with_limit_uses_bounded_top_n_path() {
        let mut perspective = setup().await;

        // Insert 50 links. With sub-millisecond `add_link` calls the
        // timestamps differ enough that sort order is stable.
        for _ in 0..50 {
            let link = create_link();
            perspective
                .add_link(link, LinkStatus::Local, None, &AgentContext::main_agent())
                .await
                .unwrap();
        }

        // Ascending (oldest-first) page of 5 via the public API.
        let q = LinkQuery {
            limit: Some(5),
            ..Default::default()
        };
        let page = perspective.get_links(&q).await.unwrap();
        assert_eq!(page.len(), 5, "limit=5 should return exactly 5 links");

        // Same query directly against the store's bounded top-N method. If
        // `get_links` no longer routes through this path, the equivalence
        // assertion below catches drift between the two implementations.
        let direct = perspective
            .sparql_store
            .query_links_top_n_by_timestamp(
                &crate::perspectives::sparql_store::EvalStop::none(),
                None,
                None,
                None,
                None,
                None,
                5,
                false,
            )
            .unwrap();
        assert_eq!(
            direct.len(),
            5,
            "query_links_top_n_by_timestamp(limit=5) should return 5 links"
        );

        // Identical results: same timestamps in the same order.
        let page_ts: Vec<&str> = page.iter().map(|l| l.timestamp.as_str()).collect();
        let direct_ts: Vec<&str> = direct.iter().map(|l| l.timestamp.as_str()).collect();
        assert_eq!(
            page_ts, direct_ts,
            "get_links(limit) must route through query_links_top_n_by_timestamp — \
             ordering drift between paths means the bounded heap is not being used"
        );

        // Sorted ascending.
        for w in page.windows(2) {
            assert!(
                w[0].timestamp <= w[1].timestamp,
                "ascending top-N should yield non-decreasing timestamps"
            );
        }
    }

    #[tokio::test]
    async fn sparql_query_cancellable_round_trip() {
        let mut perspective = setup().await;
        let link = create_link();
        perspective
            .add_link(link, LinkStatus::Local, None, &AgentContext::main_agent())
            .await
            .unwrap();

        // Uncancelled — should return JSON with at least the inserted triple.
        let result = perspective
            .sparql_query_cancellable(
                EvalStop::none(),
                "SELECT ?s ?p ?o WHERE { ?s ?p ?o }".to_string(),
            )
            .await
            .expect("non-cancelled query should succeed");
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert!(!rows.is_empty(), "expected at least one row");
    }

    #[tokio::test]
    async fn sparql_query_cancellable_pre_cancelled_errors() {
        let perspective = setup().await;
        let err = perspective
            .sparql_query_cancellable(
                EvalStop::cancelled(),
                "SELECT ?s ?p ?o WHERE { ?s ?p ?o }".to_string(),
            )
            .await
            .expect_err("pre-cancelled query should error");
        assert!(
            err.to_string().contains("query cancelled"),
            "expected cancellation marker in error, got: {}",
            err
        );
    }

    /// The first ordered-relation write in a new perspective sometimes
    /// reads back with its first two members swapped.
    ///
    /// The reported steps, repeated over fresh perspectives: install a class
    /// whose `HasMany` is `linkedList`-ordered, create a parent and three
    /// children, add the children one call at a time in the reverse of the
    /// order they were created, and read the parent with `include`. Children
    /// are `we://c/0` < `we://c/1` < `we://c/2`, added as `[2, 1, 0]`. A
    /// timestamp tie broken by target URI reads back `[1, 2, 0]`.
    #[tokio::test]
    async fn first_ordered_write_in_a_new_perspective_keeps_order() {
        setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();
        AgentService::init_global_test_instance();
        init_prolog_service().await;

        const ITERATIONS: usize = 200;
        let ctx = AgentContext::main_agent();
        let child_shacl = r#"{
            "target_class": "we://Child",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://child",
                  "min_count": 1, "max_count": 1 }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://child"}
            ]
        }"#;
        // Same declaration the TypeScript model emits: ordering on the
        // relation, a conformance getter so `include` is getter-backed, the
        // collection setter, and the predicate the ordering entries live under
        // (the instance query builds its predicate filter from declared paths).
        let parent_shacl = r#"{
            "target_class": "we://Parent",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://parent",
                  "min_count": 1, "max_count": 1 },
                { "path": "we://children", "name": "children", "collection": true,
                  "relation_kind": "hasMany", "ordering": "linkedList",
                  "target_class_name": "Child",
                  "getter": "SELECT ?target WHERE { <Base> <we://children> ?target . ?target <we://flag> <we://child> . }",
                  "setter": [{"action": "collectionSetter", "source": "this", "predicate": "we://children", "target": "value"}] },
                { "path": "ad4m://collection_order", "name": "_collectionOrder" }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://parent"}
            ]
        }"#;

        let class = |name: &str| SubjectClassOption {
            class_name: Some(name.to_string()),
            query: None,
        };
        let children = ["we://c/2", "we://c/1", "we://c/0"];
        let expected = ["we://c/2", "we://c/1", "we://c/0"];
        let same_order = |got: &[String]| {
            got.len() == expected.len() && got.iter().zip(expected).all(|(g, e)| g.as_str() == e)
        };

        let mut setter_swaps = 0usize;
        let mut setter_other = 0usize;
        let mut adder_swaps = 0usize;
        let mut adder_other = 0usize;
        let mut setter_without_entries = 0usize;
        let mut tied_first_two = 0usize;
        let mut sample = String::new();

        for i in 0..ITERATIONS {
            let mut perspective = PerspectiveInstance::new(
                PerspectiveHandle {
                    uuid: Uuid::new_v4().to_string(),
                    name: Some(format!("ordered-{i}")),
                    shared_url: None,
                    neighbourhood: None,
                    state: PerspectiveState::Private,
                    owners: None,
                },
                None,
            );
            perspective
                .register_shape_json(child_shacl, &ctx)
                .await
                .expect("register Child");
            perspective
                .register_shape_json(parent_shacl, &ctx)
                .await
                .expect("register Parent");
            for id in ["we://c/0", "we://c/1", "we://c/2"] {
                perspective
                    .create_subject_raw(class("Child"), id.to_string(), None, None, &ctx)
                    .await
                    .expect("create child");
            }

            // Path the setter takes: each call replaces the collection with the
            // array so far, in add order [2], [2, 1], [2, 1, 0].
            let setter_parent = "we://parent/set";
            perspective
                .create_subject_raw(class("Parent"), setter_parent.to_string(), None, None, &ctx)
                .await
                .expect("create setter parent");
            let mut so_far: Vec<&str> = Vec::new();
            for child in children {
                so_far.push(child);
                perspective
                    .update_subject_raw(
                        class("Parent"),
                        setter_parent.to_string(),
                        serde_json::json!({ "children": so_far }),
                        None,
                        &ctx,
                    )
                    .await
                    .expect("collectionSetter");
            }

            // Path `addChild` takes: one `addLink` per member, no array.
            let adder_parent = "we://parent/add";
            perspective
                .create_subject_raw(class("Parent"), adder_parent.to_string(), None, None, &ctx)
                .await
                .expect("create adder parent");
            for child in children {
                perspective
                    .execute_commands(
                        vec![Command {
                            source: Some("this".to_string()),
                            predicate: Some("we://children".to_string()),
                            target: Some("value".to_string()),
                            local: None,
                            action: Action::AddLink,
                        }],
                        adder_parent.to_string(),
                        vec![Parameter {
                            name: "value".to_string(),
                            value: serde_json::Value::String(child.to_string()),
                        }],
                        None,
                        &ctx,
                    )
                    .await
                    .expect("addLink");
            }

            let setter_got = {
                let query = format!(
                    r#"{{"where":{{"id":"{setter_parent}"}},"include":{{"children":true}},"deepQuery":true}}"#
                );
                let raw = perspective
                    .model_query("Parent", &query)
                    .await
                    .expect("read setter parent");
                child_ids_from_model_query(&raw)
            };
            let adder_got = {
                let query = format!(
                    r#"{{"where":{{"id":"{adder_parent}"}},"include":{{"children":true}},"deepQuery":true}}"#
                );
                let raw = perspective
                    .model_query("Parent", &query)
                    .await
                    .expect("read adder parent");
                child_ids_from_model_query(&raw)
            };

            let order_n = perspective
                .get_links(&LinkQuery {
                    source: Some(setter_parent.to_string()),
                    predicate: Some(
                        crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                    ),
                    ..Default::default()
                })
                .await
                .expect("order links")
                .len();
            if order_n == 0 {
                setter_without_entries += 1;
            }
            let member_ts = perspective
                .get_links(&LinkQuery {
                    source: Some(setter_parent.to_string()),
                    predicate: Some("we://children".to_string()),
                    ..Default::default()
                })
                .await
                .expect("member links");
            let ts_of = |id: &str| {
                member_ts
                    .iter()
                    .find(|l| l.data.target == id)
                    .map(|l| l.timestamp.clone())
                    .unwrap_or_default()
            };
            if ts_of("we://c/2") == ts_of("we://c/1") {
                tied_first_two += 1;
            }

            let tally = |got: &[String], swaps: &mut usize, other: &mut usize| {
                if same_order(got) {
                    return;
                }
                let first_two_swapped = got.len() >= 2
                    && got[0] == "we://c/1"
                    && got[1] == "we://c/2"
                    && (got.len() == 2 || got[2] == "we://c/0");
                if first_two_swapped {
                    *swaps += 1;
                } else {
                    *other += 1;
                }
            };
            tally(&setter_got, &mut setter_swaps, &mut setter_other);
            tally(&adder_got, &mut adder_swaps, &mut adder_other);

            if sample.is_empty() && (!same_order(&setter_got) || !same_order(&adder_got)) {
                sample = format!(
                    "iter {i}: setter={setter_got:?} adder={adder_got:?} order_links={order_n} ts=[{}, {}, {}]",
                    ts_of("we://c/2"),
                    ts_of("we://c/1"),
                    ts_of("we://c/0")
                );
            }
        }

        let summary = format!(
            "iterations={ITERATIONS} setter_swaps={setter_swaps} setter_other={setter_other} \
             adder_swaps={adder_swaps} adder_other={adder_other} \
             setter_without_entries={setter_without_entries} tied_first_two={tied_first_two} \
             sample={sample}"
        );
        eprintln!("{summary}");
        assert!(
            setter_swaps == 0 && setter_other == 0 && adder_swaps == 0 && adder_other == 0,
            "first ordered write read back in the wrong order: {summary}"
        );
    }

    /// Re-adding a member that still has an ordering entry must
    /// not close a cycle.
    ///
    /// Start `a` after HEAD, `b` after `a`, `c` after `b`. Remove `a`, then
    /// add `a` again. A blind append writes `a` after `c` while `b` still
    /// follows `a` and `c` still follows `b`, so the winning entries loop and
    /// nothing is reachable from the head. The read has to come back
    /// `[b, c, a]`, and every member has to be reachable from the head.
    #[tokio::test]
    async fn readding_a_removed_member_keeps_every_member_reachable_from_head() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/readd";
        create_ordered_parent(&mut perspective, parent).await;
        for child in ["we://a", "we://b", "we://c"] {
            add_ordered_member(&mut perspective, parent, child).await;
        }
        assert_eq!(
            read_ordered_children(&perspective, parent).await,
            vec!["we://a", "we://b", "we://c"],
            "the chain before the removal"
        );

        remove_ordered_member(&mut perspective, parent, "we://a").await;
        assert_eq!(
            read_ordered_children(&perspective, parent).await,
            vec!["we://b", "we://c"],
            "removing a leaves b then c, still reachable through a's old entry"
        );

        add_ordered_member(&mut perspective, parent, "we://a").await;
        assert_valid_order(&perspective, parent, &["we://b", "we://c", "we://a"]).await;
    }

    /// The same cycle, without a removal: adding a member that is already in
    /// the collection and is not the tail. `generate_append` moves it to the
    /// end by superseding its entry, and the neighbour that still points at
    /// it closes the loop.
    #[tokio::test]
    async fn adding_an_existing_non_tail_member_again_keeps_a_valid_order() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/repeat";
        create_ordered_parent(&mut perspective, parent).await;
        for child in ["we://a", "we://b", "we://c"] {
            add_ordered_member(&mut perspective, parent, child).await;
        }
        add_ordered_member(&mut perspective, parent, "we://a").await;
        assert_valid_order(&perspective, parent, &["we://b", "we://c", "we://a"]).await;
    }

    /// Remove A, add A, add D in one batch. The re-added A is a member
    /// of the batch, so D appends after A. Dropping A because its old link is
    /// still in `removals` places D after C and the read comes back
    /// `[b, c, d, a]`.
    #[tokio::test]
    async fn readded_member_in_one_batch_is_ordered_before_the_later_append() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/readd-batch";
        create_ordered_parent(&mut perspective, parent).await;
        create_ordered_child(&mut perspective, "we://d").await;
        for child in ["we://a", "we://b", "we://c"] {
            add_ordered_member(&mut perspective, parent, child).await;
        }
        assert_valid_order(&perspective, parent, &["we://a", "we://b", "we://c"]).await;

        let batch_id = perspective.create_batch().await;
        run_member_command_in_batch(
            &mut perspective,
            parent,
            "we://a",
            Action::RemoveLink,
            Some(&batch_id),
        )
        .await;
        run_member_command_in_batch(
            &mut perspective,
            parent,
            "we://a",
            Action::AddLink,
            Some(&batch_id),
        )
        .await;
        run_member_command_in_batch(
            &mut perspective,
            parent,
            "we://d",
            Action::AddLink,
            Some(&batch_id),
        )
        .await;
        perspective
            .commit_batch(batch_id, &AgentContext::main_agent())
            .await
            .expect("commit re-add batch");

        assert_valid_order(
            &perspective,
            parent,
            &["we://b", "we://c", "we://a", "we://d"],
        )
        .await;
    }

    /// The same batch, without putting A back. A removal that is not replaced
    /// stays out, and D appends after C.
    #[tokio::test]
    async fn removed_member_in_one_batch_stays_out_of_the_later_append() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/remove-batch";
        create_ordered_parent(&mut perspective, parent).await;
        create_ordered_child(&mut perspective, "we://d").await;
        for child in ["we://a", "we://b", "we://c"] {
            add_ordered_member(&mut perspective, parent, child).await;
        }

        let batch_id = perspective.create_batch().await;
        run_member_command_in_batch(
            &mut perspective,
            parent,
            "we://a",
            Action::RemoveLink,
            Some(&batch_id),
        )
        .await;
        run_member_command_in_batch(
            &mut perspective,
            parent,
            "we://d",
            Action::AddLink,
            Some(&batch_id),
        )
        .await;
        perspective
            .commit_batch(batch_id, &AgentContext::main_agent())
            .await
            .expect("commit removal batch");

        assert_valid_order(&perspective, parent, &["we://b", "we://c", "we://d"]).await;
    }

    /// `collection_append_link` stamps a save that lands on an existing
    /// entry's millisecond one millisecond later. `apply_collection_ordering`
    /// used the wall clock as it stood, so a setter could write an older pid
    /// than an append that had already been bumped to `t+1`. The older pid
    /// loses, and reversing two members leaves them pointing at each other.
    ///
    /// The planted entry is that bumped append: same position B already has,
    /// timestamp a minute ahead of the clock. The chain is still `[a, b]`
    /// until the setter asks for `[b, a]`.
    #[tokio::test]
    async fn collection_setter_beats_an_ordering_entry_stamped_ahead_of_the_clock() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/stamp";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member(&mut perspective, parent, "we://a").await;
        add_ordered_member(&mut perspective, parent, "we://b").await;
        assert_valid_order(&perspective, parent, &["we://a", "we://b"]).await;

        let future_ms =
            (chrono::Utc::now().timestamp_millis().max(0) as u64).saturating_add(60_000);
        let ahead = crate::perspectives::ordering::OrderingEntry {
            predicate: "we://children".to_string(),
            item: "we://b".to_string(),
            pid: crate::perspectives::ordering::make_pid(future_ms, 0, &crate::agent::did()),
            after: Some("we://a".to_string()),
            position: None,
        };
        let target = crate::perspectives::ordering::encode_ordering_entry(&ahead)
            .expect("encode planted entry");
        perspective
            .add_link(
                Link {
                    source: parent.to_string(),
                    predicate: Some(
                        crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                    ),
                    target,
                },
                LinkStatus::Shared,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect("plant a newer ordering entry");
        assert_valid_order(&perspective, parent, &["we://a", "we://b"]).await;

        perspective
            .update_subject_raw(
                SubjectClassOption {
                    class_name: Some("Parent".to_string()),
                    query: None,
                },
                parent.to_string(),
                serde_json::json!({ "children": ["we://b", "we://a"] }),
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect("collectionSetter reverse");

        assert_valid_order(&perspective, parent, &["we://b", "we://a"]).await;
    }

    /// An ordinary `addLink` whose predicate no shape orders must not classify
    /// the source or load shapes. Classification is the expensive part, and it
    /// used to run before anything asked whether the predicate was ordered.
    #[tokio::test]
    async fn unordered_add_link_runs_no_class_or_shape_queries() {
        let mut perspective = setup().await;
        let ctx = AgentContext::main_agent();
        // `children` is ordered, so a cache that simply stays empty would be
        // a wrong answer. `body` is not, and that is the link under test.
        let shacl = r#"{
            "target_class": "we://Note",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://note",
                  "min_count": 1, "max_count": 1 },
                { "path": "we://body", "name": "body" },
                { "path": "we://children", "name": "children", "ordering": "linkedList" }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://note"}
            ]
        }"#;
        perspective
            .register_shape_json(shacl, &ctx)
            .await
            .expect("register Note");
        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Note".to_string()),
                    query: None,
                },
                "we://note/1".to_string(),
                None,
                None,
                &ctx,
            )
            .await
            .expect("create note");

        let before = perspective.sparql_store.queries_run().len();
        perspective
            .execute_commands(
                vec![Command {
                    source: Some("this".to_string()),
                    predicate: Some("we://body".to_string()),
                    target: Some("value".to_string()),
                    local: None,
                    action: Action::AddLink,
                }],
                "we://note/1".to_string(),
                vec![Parameter {
                    name: "value".to_string(),
                    value: serde_json::Value::String("we://body/1".to_string()),
                }],
                None,
                &ctx,
            )
            .await
            .expect("unordered addLink");
        let ran = perspective.sparql_store.queries_run();
        let fresh: Vec<&str> = ran[before..].iter().map(String::as_str).collect();
        let class_or_shape: Vec<&str> = fresh
            .iter()
            .copied()
            .filter(|q| is_class_or_shape_query(q))
            .collect();
        assert!(
            class_or_shape.is_empty(),
            "unordered addLink ran {} class/shape queries (of {} new queries): {class_or_shape:#?}",
            class_or_shape.len(),
            fresh.len()
        );

        // The ordered predicate on the same class still records a position,
        // so the gate is not "skip every addLink".
        perspective
            .execute_commands(
                vec![Command {
                    source: Some("this".to_string()),
                    predicate: Some("we://children".to_string()),
                    target: Some("value".to_string()),
                    local: None,
                    action: Action::AddLink,
                }],
                "we://note/1".to_string(),
                vec![Parameter {
                    name: "value".to_string(),
                    value: serde_json::Value::String("we://kid/1".to_string()),
                }],
                None,
                &ctx,
            )
            .await
            .expect("ordered addLink");
        let order_links = perspective
            .get_links(&LinkQuery {
                source: Some("we://note/1".to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                ..Default::default()
            })
            .await
            .expect("order links");
        assert!(
            !order_links.is_empty(),
            "an ordered predicate still writes an entry after the unordered one was skipped"
        );
    }

    /// The ordered-predicate set is dropped when a shape changes. A set built
    /// while `we://items` was unordered must not keep the next `addLink` from
    /// writing an entry once the shape starts ordering it.
    #[tokio::test]
    async fn ordered_predicate_cache_notices_a_shape_that_starts_ordering() {
        let mut perspective = setup().await;
        let ctx = AgentContext::main_agent();
        let plain = r#"{
            "target_class": "we://Note",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://note",
                  "min_count": 1, "max_count": 1 },
                { "path": "we://items", "name": "items" }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://note"}
            ]
        }"#;
        let ordered = r#"{
            "target_class": "we://Note",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://note",
                  "min_count": 1, "max_count": 1 },
                { "path": "we://items", "name": "items", "ordering": "linkedList" }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://note"}
            ]
        }"#;
        perspective
            .register_shape_json(plain, &ctx)
            .await
            .expect("register unordered Note");
        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Note".to_string()),
                    query: None,
                },
                "we://note/2".to_string(),
                None,
                None,
                &ctx,
            )
            .await
            .expect("create note");
        add_link_on(&mut perspective, "we://note/2", "we://items", "we://item/1").await;
        assert!(
            collection_order_targets(&perspective, "we://note/2")
                .await
                .is_empty(),
            "we://items is not ordered yet, so the first addLink writes no entry"
        );

        perspective
            .register_shape_json(ordered, &ctx)
            .await
            .expect("register ordering on we://items");
        add_link_on(&mut perspective, "we://note/2", "we://items", "we://item/2").await;
        assert!(
            !collection_order_targets(&perspective, "we://note/2")
                .await
                .is_empty(),
            "a shape that starts ordering a predicate still gets an entry"
        );
    }

    /// A Shared append must not name a Local member as `after`.
    /// Peers receive that entry and never receive the Local link, so the
    /// shared chain would hang off an address they cannot walk.
    ///
    /// A is Shared, B is Local, C is Shared. C's entry follows A. This agent
    /// still holds all three members. B's place in the local read is the
    /// fork beside C, so the assertion only requires that B is still there
    /// and that A stays ahead of C.
    #[tokio::test]
    async fn shared_append_leaves_a_local_member_out_of_the_chain() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/shared-after-local";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member_as(&mut perspective, parent, "we://a", false).await;
        add_ordered_member_as(&mut perspective, parent, "we://b", true).await;
        assert_eq!(
            member_link_status(&perspective, parent, "we://a").await,
            Some(LinkStatus::Shared)
        );
        assert_eq!(
            member_link_status(&perspective, parent, "we://b").await,
            Some(LinkStatus::Local)
        );

        add_ordered_member_as(&mut perspective, parent, "we://c", false).await;

        let links = ordering_links_with_status(&perspective, parent).await;
        let (entry, status) = winning_order_link(&links, "we://c");
        assert_eq!(
            entry.after.as_deref(),
            Some("we://a"),
            "a Shared append follows the last Shared member"
        );
        assert_ne!(
            entry.after.as_deref(),
            Some("we://b"),
            "a Shared append must not name the Local member as after"
        );
        assert_eq!(
            status.clone(),
            Some(LinkStatus::Shared),
            "the ordering entry carries the member link's status"
        );
        assert_eq!(
            member_link_status(&perspective, parent, "we://c").await,
            Some(LinkStatus::Shared)
        );

        let read = read_ordered_children(&perspective, parent).await;
        for id in ["we://a", "we://b", "we://c"] {
            assert!(
                read.iter().any(|got| got == id),
                "this agent still reads {id}, got {read:?}"
            );
        }
        let a = read.iter().position(|got| got == "we://a").unwrap();
        let c = read.iter().position(|got| got == "we://c").unwrap();
        assert!(
            a < c,
            "the shared chain still puts A before C, got {read:?}"
        );
    }

    /// A Local append still chains on every member. A is Shared, B is Local,
    /// C is Local, and C follows B.
    #[tokio::test]
    async fn local_append_chains_on_every_member() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/local-after-local";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member_as(&mut perspective, parent, "we://a", false).await;
        add_ordered_member_as(&mut perspective, parent, "we://b", true).await;
        add_ordered_member_as(&mut perspective, parent, "we://c", true).await;

        let links = ordering_links_with_status(&perspective, parent).await;
        let (entry, status) = winning_order_link(&links, "we://c");
        assert_eq!(
            entry.after.as_deref(),
            Some("we://b"),
            "a Local append chains on the Local tail"
        );
        assert_eq!(status.clone(), Some(LinkStatus::Local));
        assert_eq!(
            member_link_status(&perspective, parent, "we://c").await,
            Some(LinkStatus::Local)
        );
        assert_valid_order(&perspective, parent, &["we://a", "we://b", "we://c"]).await;
    }

    /// The setter lists members and then writes an entry per desired item.
    /// A Shared `collectionSetter` that still names a Local member must not
    /// publish an entry whose `item` or `after` is that member. A is Shared,
    /// B is Local, and the setter adds C as Shared in `[A, B, C]`.
    #[tokio::test]
    async fn shared_setter_leaves_a_local_member_out_of_the_chain() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/setter-after-local";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member_as(&mut perspective, parent, "we://a", false).await;
        add_ordered_member_as(&mut perspective, parent, "we://b", true).await;
        assert_eq!(
            member_link_status(&perspective, parent, "we://b").await,
            Some(LinkStatus::Local)
        );

        perspective
            .update_subject_raw(
                SubjectClassOption {
                    class_name: Some("Parent".to_string()),
                    query: None,
                },
                parent.to_string(),
                serde_json::json!({ "children": ["we://a", "we://b", "we://c"] }),
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect("collectionSetter");

        let links = ordering_links_with_status(&perspective, parent).await;
        for (entry, status) in &links {
            if status == &Some(LinkStatus::Shared) {
                assert_ne!(
                    entry.item, "we://b",
                    "a Shared entry must not place B: {entry:?}"
                );
                assert_ne!(
                    entry.after.as_deref(),
                    Some("we://b"),
                    "a Shared entry must not follow B: {entry:?}"
                );
            }
        }
        let (entry, status) = winning_order_link(&links, "we://c");
        assert_eq!(
            entry.after.as_deref(),
            Some("we://a"),
            "the Shared setter follows the last Shared member"
        );
        assert_eq!(status.clone(), Some(LinkStatus::Shared));
        assert_eq!(
            member_link_status(&perspective, parent, "we://c").await,
            Some(LinkStatus::Shared)
        );
        assert_eq!(
            member_link_status(&perspective, parent, "we://b").await,
            Some(LinkStatus::Local),
            "the setter keeps B's Local data link"
        );

        let read = read_ordered_children(&perspective, parent).await;
        for id in ["we://a", "we://b", "we://c"] {
            assert!(
                read.iter().any(|got| got == id),
                "this agent still reads {id}, got {read:?}"
            );
        }
        let a = read.iter().position(|got| got == "we://a").unwrap();
        let c = read.iter().position(|got| got == "we://c").unwrap();
        assert!(
            a < c,
            "the shared chain still puts A before C, got {read:?}"
        );
    }

    /// A raw member has no ordering entry. Appending after it must put that
    /// member on the chain from the head, then the new members, or the new
    /// entries hang off an address the head cannot reach and a read falls
    /// back to timestamp order. The three member links share one timestamp,
    /// so that fallback is target order (`a`, `b`, `z`), not append order.
    #[tokio::test]
    async fn an_append_after_a_raw_member_stays_reachable_from_the_head() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/raw-then-append";
        create_ordered_parent(&mut perspective, parent).await;
        create_ordered_child(&mut perspective, "we://z").await;

        let signer = TestSigner::generate();
        let at = chrono::DateTime::parse_from_rfc3339("2026-06-01T00:00:00.000Z")
            .unwrap()
            .with_timezone(&chrono::Utc);
        store_counted_link(&perspective, &signer, parent, "we://children", "we://z", at);

        for child in ["we://b", "we://a"] {
            let order_links = perspective
                .collection_append_link(parent, "we://children", child, None, &LinkStatus::Shared)
                .await
                .unwrap_or_else(|e| panic!("append {child}: {e}"));
            store_counted_link(&perspective, &signer, parent, "we://children", child, at);
            for link in order_links {
                store_counted_link(
                    &perspective,
                    &signer,
                    parent,
                    link.predicate.as_deref().expect("ordering predicate"),
                    &link.target,
                    at,
                );
            }
        }

        let pairs = member_pairs(&perspective, parent).await;
        let stamps: std::collections::HashSet<&str> =
            pairs.iter().map(|(_, ts)| ts.as_str()).collect();
        assert_eq!(
            stamps.len(),
            1,
            "member links must share one timestamp or the fallback is time order: {pairs:?}"
        );
        let entries = ordering_entries(&perspective, parent).await;
        let strategy =
            crate::perspectives::ordering::create_strategy("linkedList").expect("linkedList");
        let reconstructed = strategy.reconstruct(&pairs, &entries);
        assert_eq!(
            reconstructed,
            vec![
                "we://z".to_string(),
                "we://b".to_string(),
                "we://a".to_string()
            ],
            "reconstruct must walk z, b, a from the head, not the equal-timestamp tie {pairs:?}"
        );
        let members = member_targets(&perspective, parent).await;
        match chain_from_head(&entries, &members) {
            Ok(order) => assert_eq!(
                order,
                vec![
                    "we://z".to_string(),
                    "we://b".to_string(),
                    "we://a".to_string()
                ]
            ),
            Err(why) => panic!("entries are not reachable from the head: {why}"),
        }
        assert_eq!(
            read_ordered_children(&perspective, parent).await,
            vec!["we://z", "we://b", "we://a"]
        );
    }

    /// A newer ordering entry whose proof does not count must not move the
    /// tail. Counting entries put B after A. A forged entry puts B after the
    /// head with a later pid. Appending C has to follow B. Following A is the
    /// forged entry winning.
    #[tokio::test]
    async fn a_non_counting_ordering_entry_does_not_steer_an_append() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/uncounted-entry";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member(&mut perspective, parent, "we://a").await;
        add_ordered_member(&mut perspective, parent, "we://b").await;
        assert_valid_order(&perspective, parent, &["we://a", "we://b"]).await;

        let future_ms =
            (chrono::Utc::now().timestamp_millis().max(0) as u64).saturating_add(120_000);
        let forged_entry = crate::perspectives::ordering::OrderingEntry {
            predicate: "we://children".to_string(),
            item: "we://b".to_string(),
            pid: crate::perspectives::ordering::make_pid(future_ms, 0, "did:key:forged"),
            after: Some(crate::perspectives::ordering::LIST_HEAD.to_string()),
            position: None,
        };
        let target = crate::perspectives::ordering::encode_ordering_entry(&forged_entry)
            .expect("encode forged entry");
        let signer = TestSigner::generate();
        let mut forged: LinkExpression = signer
            .sign(
                Link {
                    source: parent.to_string(),
                    predicate: Some(
                        crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                    ),
                    target,
                }
                .normalize(),
            )
            .into();
        forged.proof.signature = "ab".repeat(64);
        forged.status = Some(LinkStatus::Shared);
        perspective.sparql_store.add_link(&forged).unwrap();
        let stored = perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                ..Default::default()
            })
            .await
            .unwrap();
        assert!(
            stored.iter().any(|link| link.proof.valid != Some(true)),
            "the planted entry must be stored and must not count"
        );

        add_ordered_member(&mut perspective, parent, "we://c").await;
        let links = ordering_links_with_status(&perspective, parent).await;
        let (entry, _) = winning_order_link(&links, "we://c");
        assert_eq!(
            entry.after.as_deref(),
            Some("we://b"),
            "C follows the counting tail, not the forged one: {entry:?}"
        );
        assert_eq!(
            read_ordered_children(&perspective, parent).await,
            vec!["we://a", "we://b", "we://c"]
        );
    }

    /// `addLink` expands terms only when it signs. The ordering entry is built
    /// before that, so a short target (`rdfs:Class`) must already be the
    /// expanded IRI the member link will store.
    #[tokio::test]
    async fn a_short_member_spelling_orders_the_expanded_member() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/expanded-term";
        create_ordered_parent(&mut perspective, parent).await;
        let expanded = "http://www.w3.org/2000/01/rdf-schema#Class";
        add_ordered_member(&mut perspective, parent, "rdfs:Class").await;

        let entries = ordering_entries(&perspective, parent).await;
        let items: Vec<&str> = entries.iter().map(|entry| entry.item.as_str()).collect();
        assert!(
            !items.is_empty(),
            "the short target still has to record a position"
        );
        assert!(
            items.iter().all(|item| *item == expanded),
            "the entry must name the expanded member, got {items:?}"
        );
        assert!(
            member_targets(&perspective, parent)
                .await
                .iter()
                .any(|target| target == expanded),
            "the stored member link is the expanded IRI"
        );

        add_ordered_member(&mut perspective, parent, "rdfs:Class").await;
        let entries = ordering_entries(&perspective, parent).await;
        let items: Vec<&str> = entries.iter().map(|entry| entry.item.as_str()).collect();
        assert!(
            items.iter().all(|item| *item == expanded),
            "adding the short spelling again must not record a second item, got {items:?}"
        );
    }

    /// A Shared write that sees the Local link of a target first must still
    /// keep the target when that target also has a Shared link. A is Shared,
    /// B is Local and then Shared, and the setter adds C in `[A, B, C]`.
    /// C follows B.
    #[tokio::test]
    async fn a_shared_chain_keeps_a_member_that_also_has_a_local_link() {
        let mut perspective = ordered_collection_perspective().await;
        let parent = "we://parent/local-and-shared";
        create_ordered_parent(&mut perspective, parent).await;
        add_ordered_member_as(&mut perspective, parent, "we://a", false).await;
        add_ordered_member_as(&mut perspective, parent, "we://b", true).await;
        // A second write in the same millisecond, by the same author, is the
        // same stored link, so the Shared link would replace the Local one.
        // Plant it a second later, under another signer.
        let local_stamp = perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                target: Some("we://b".to_string()),
                ..Default::default()
            })
            .await
            .unwrap()
            .into_iter()
            .find(|link| link.counts() && link.status.as_ref() == Some(&LinkStatus::Local))
            .map(|link| link.timestamp)
            .expect("B's Local link");
        let shared_at = chrono::DateTime::parse_from_rfc3339(&local_stamp)
            .unwrap()
            .with_timezone(&chrono::Utc)
            + chrono::Duration::seconds(1);
        store_counted_link(
            &perspective,
            &TestSigner::generate(),
            parent,
            "we://children",
            "we://b",
            shared_at,
        );
        let member_links = perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                target: Some("we://b".to_string()),
                ..Default::default()
            })
            .await
            .unwrap();
        assert!(
            member_links
                .iter()
                .any(|link| { link.counts() && link.status.as_ref() == Some(&LinkStatus::Local) }),
            "B still has its Local link"
        );
        assert!(
            member_links
                .iter()
                .any(|link| { link.counts() && link.status.as_ref() == Some(&LinkStatus::Shared) }),
            "B also has a Shared link"
        );
        assert_eq!(
            member_links
                .iter()
                .find(|link| link.counts())
                .and_then(|link| link.status.as_ref()),
            Some(&LinkStatus::Local),
            "the earliest counting link is the Local one, which is the one a first-link check sees"
        );

        perspective
            .update_subject_raw(
                SubjectClassOption {
                    class_name: Some("Parent".to_string()),
                    query: None,
                },
                parent.to_string(),
                serde_json::json!({ "children": ["we://a", "we://b", "we://c"] }),
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect("collectionSetter");

        let links = ordering_links_with_status(&perspective, parent).await;
        let (entry, status) = winning_order_link(&links, "we://c");
        assert_eq!(
            entry.after.as_deref(),
            Some("we://b"),
            "the Shared chain keeps B, so C follows B: {entry:?}"
        );
        assert_eq!(status, Some(LinkStatus::Shared));
    }

    fn store_counted_link(
        perspective: &PerspectiveInstance,
        signer: &TestSigner,
        source: &str,
        predicate: &str,
        target: &str,
        at: chrono::DateTime<chrono::Utc>,
    ) {
        let mut link: LinkExpression = signer
            .sign_at(
                Link {
                    source: source.to_string(),
                    predicate: Some(predicate.to_string()),
                    target: target.to_string(),
                }
                .normalize(),
                at,
            )
            .into();
        link.status = Some(LinkStatus::Shared);
        perspective
            .sparql_store
            .add_link(&link)
            .unwrap_or_else(|e| panic!("store {predicate} {target}: {e}"));
    }

    async fn member_pairs(
        perspective: &PerspectiveInstance,
        parent: &str,
    ) -> Vec<(String, String)> {
        perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                ..Default::default()
            })
            .await
            .expect("member links")
            .into_iter()
            .filter(|link| link.counts())
            .map(|link| (link.data.target, link.timestamp))
            .collect()
    }

    async fn add_link_on(
        perspective: &mut PerspectiveInstance,
        source: &str,
        predicate: &str,
        target: &str,
    ) {
        perspective
            .execute_commands(
                vec![Command {
                    source: Some("this".to_string()),
                    predicate: Some(predicate.to_string()),
                    target: Some("value".to_string()),
                    local: None,
                    action: Action::AddLink,
                }],
                source.to_string(),
                vec![Parameter {
                    name: "value".to_string(),
                    value: serde_json::Value::String(target.to_string()),
                }],
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap_or_else(|e| panic!("addLink {predicate} {target} on {source}: {e}"));
    }

    async fn collection_order_targets(
        perspective: &PerspectiveInstance,
        source: &str,
    ) -> Vec<String> {
        perspective
            .get_links(&LinkQuery {
                source: Some(source.to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                ..Default::default()
            })
            .await
            .expect("order links")
            .into_iter()
            .map(|link| link.data.target)
            .collect()
    }

    fn is_class_or_shape_query(query: &str) -> bool {
        query.contains("ad4m://SubjectClass")
            || query.contains("sh://property")
            || query.contains("ad4m://shape")
            || query.contains("VALUES ?s")
    }

    async fn ordered_collection_perspective() -> PerspectiveInstance {
        let mut perspective = setup().await;
        let ctx = AgentContext::main_agent();
        let child_shacl = r#"{
            "target_class": "we://Child",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://child",
                  "min_count": 1, "max_count": 1 }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://child"}
            ]
        }"#;
        let parent_shacl = r#"{
            "target_class": "we://Parent",
            "properties": [
                { "path": "we://flag", "name": "flag", "has_value": "we://parent",
                  "min_count": 1, "max_count": 1 },
                { "path": "we://children", "name": "children", "collection": true,
                  "relation_kind": "hasMany", "ordering": "linkedList",
                  "target_class_name": "Child",
                  "getter": "SELECT ?target WHERE { <Base> <we://children> ?target . ?target <we://flag> <we://child> . }",
                  "setter": [{"action": "collectionSetter", "source": "this", "predicate": "we://children", "target": "value"}] },
                { "path": "ad4m://collection_order", "name": "_collectionOrder" }
            ],
            "constructor_actions": [
                {"action": "addLink", "source": "this", "predicate": "we://flag", "target": "we://parent"}
            ]
        }"#;
        perspective
            .register_shape_json(child_shacl, &ctx)
            .await
            .expect("register Child");
        perspective
            .register_shape_json(parent_shacl, &ctx)
            .await
            .expect("register Parent");
        for id in ["we://a", "we://b", "we://c"] {
            perspective
                .create_subject_raw(
                    SubjectClassOption {
                        class_name: Some("Child".to_string()),
                        query: None,
                    },
                    id.to_string(),
                    None,
                    None,
                    &ctx,
                )
                .await
                .expect("create child");
        }
        perspective
    }

    async fn create_ordered_parent(perspective: &mut PerspectiveInstance, id: &str) {
        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Parent".to_string()),
                    query: None,
                },
                id.to_string(),
                None,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect("create parent");
    }

    async fn create_ordered_child(perspective: &mut PerspectiveInstance, id: &str) {
        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some("Child".to_string()),
                    query: None,
                },
                id.to_string(),
                None,
                None,
                &AgentContext::main_agent(),
            )
            .await
            .expect("create child");
    }

    async fn run_member_command(
        perspective: &mut PerspectiveInstance,
        parent: &str,
        child: &str,
        action: Action,
    ) {
        run_member_command_in_batch(perspective, parent, child, action, None).await;
    }

    async fn run_member_command_in_batch(
        perspective: &mut PerspectiveInstance,
        parent: &str,
        child: &str,
        action: Action,
        batch_id: Option<&str>,
    ) {
        let what = format!("{action:?}");
        perspective
            .execute_commands(
                vec![Command {
                    source: Some("this".to_string()),
                    predicate: Some("we://children".to_string()),
                    target: Some("value".to_string()),
                    local: None,
                    action,
                }],
                parent.to_string(),
                vec![Parameter {
                    name: "value".to_string(),
                    value: serde_json::Value::String(child.to_string()),
                }],
                batch_id.map(str::to_string),
                &AgentContext::main_agent(),
            )
            .await
            .unwrap_or_else(|e| panic!("{what} {child} on {parent}: {e}"));
    }

    async fn add_ordered_member(perspective: &mut PerspectiveInstance, parent: &str, child: &str) {
        run_member_command(perspective, parent, child, Action::AddLink).await;
    }

    async fn add_ordered_member_as(
        perspective: &mut PerspectiveInstance,
        parent: &str,
        child: &str,
        local: bool,
    ) {
        let kind = if local { "local" } else { "shared" };
        perspective
            .execute_commands(
                vec![Command {
                    source: Some("this".to_string()),
                    predicate: Some("we://children".to_string()),
                    target: Some("value".to_string()),
                    local: Some(local),
                    action: Action::AddLink,
                }],
                parent.to_string(),
                vec![Parameter {
                    name: "value".to_string(),
                    value: serde_json::Value::String(child.to_string()),
                }],
                None,
                &AgentContext::main_agent(),
            )
            .await
            .unwrap_or_else(|e| panic!("{kind} addLink {child} on {parent}: {e}"));
    }

    async fn member_link_status(
        perspective: &PerspectiveInstance,
        parent: &str,
        child: &str,
    ) -> Option<LinkStatus> {
        perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                target: Some(child.to_string()),
                ..Default::default()
            })
            .await
            .expect("member link")
            .into_iter()
            .find_map(|link| link.status)
    }

    async fn ordering_links_with_status(
        perspective: &PerspectiveInstance,
        parent: &str,
    ) -> Vec<(
        crate::perspectives::ordering::OrderingEntry,
        Option<LinkStatus>,
    )> {
        perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                ..Default::default()
            })
            .await
            .expect("order links")
            .into_iter()
            .filter_map(|link| {
                let entry = crate::perspectives::ordering::parse_ordering_entries(
                    std::slice::from_ref(&link.data.target),
                    "we://children",
                )
                .into_iter()
                .next()?;
                Some((entry, link.status))
            })
            .collect()
    }

    fn winning_order_link(
        links: &[(
            crate::perspectives::ordering::OrderingEntry,
            Option<LinkStatus>,
        )],
        item: &str,
    ) -> (
        crate::perspectives::ordering::OrderingEntry,
        Option<LinkStatus>,
    ) {
        use crate::perspectives::ordering::LIST_HEAD;
        links
            .iter()
            .filter(|(entry, _)| entry.item == item)
            .max_by(|a, b| {
                let left = (a.0.pid.as_str(), a.0.after.as_deref().unwrap_or(LIST_HEAD));
                let right = (b.0.pid.as_str(), b.0.after.as_deref().unwrap_or(LIST_HEAD));
                left.cmp(&right)
            })
            .cloned()
            .unwrap_or_else(|| panic!("no ordering entry for {item}"))
    }

    async fn remove_ordered_member(
        perspective: &mut PerspectiveInstance,
        parent: &str,
        child: &str,
    ) {
        run_member_command(perspective, parent, child, Action::RemoveLink).await;
    }

    async fn read_ordered_children(perspective: &PerspectiveInstance, parent: &str) -> Vec<String> {
        let query = format!(
            r#"{{"where":{{"id":"{parent}"}},"include":{{"children":true}},"deepQuery":true}}"#
        );
        let raw = perspective
            .model_query("Parent", &query)
            .await
            .expect("read parent");
        child_ids_from_model_query(&raw)
    }

    /// The order the winning entries actually encode, or why it is not a
    /// chain from the head. A read that falls back to link order can still
    /// look right when the entries loop, so this walks the entries.
    async fn assert_valid_order(
        perspective: &PerspectiveInstance,
        parent: &str,
        expected: &[&str],
    ) {
        let read = read_ordered_children(perspective, parent).await;
        let members = member_targets(perspective, parent).await;
        let entries = ordering_entries(perspective, parent).await;
        let chain = chain_from_head(&entries, &members);
        assert_eq!(
            read.as_slice(),
            expected,
            "read order, chain {chain:?}, members {members:?}"
        );
        match chain {
            Ok(order) => assert_eq!(
                order, expected,
                "every member must be reachable from the head, with no cycle"
            ),
            Err(why) => panic!("ordering entries are not a chain from the head: {why}"),
        }
    }

    async fn member_targets(perspective: &PerspectiveInstance, parent: &str) -> Vec<String> {
        let mut targets: Vec<String> = perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some("we://children".to_string()),
                ..Default::default()
            })
            .await
            .expect("member links")
            .into_iter()
            .map(|l| l.data.target)
            .collect();
        targets.sort();
        targets.dedup();
        targets
    }

    async fn ordering_entries(
        perspective: &PerspectiveInstance,
        parent: &str,
    ) -> Vec<crate::perspectives::ordering::OrderingEntry> {
        let targets: Vec<String> = perspective
            .get_links(&LinkQuery {
                source: Some(parent.to_string()),
                predicate: Some(
                    crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE.to_string(),
                ),
                ..Default::default()
            })
            .await
            .expect("order links")
            .into_iter()
            .map(|l| l.data.target)
            .collect();
        crate::perspectives::ordering::parse_ordering_entries(&targets, "we://children")
    }

    /// Winning `after` pointer per item, then the members in the order a walk
    /// from [`LIST_HEAD`](crate::perspectives::ordering::LIST_HEAD) emits them.
    /// A cycle, or a member the walk never reaches, is an error.
    fn chain_from_head(
        entries: &[crate::perspectives::ordering::OrderingEntry],
        members: &[String],
    ) -> Result<Vec<String>, String> {
        use crate::perspectives::ordering::LIST_HEAD;
        use std::collections::{HashMap, HashSet};

        let mut best: HashMap<&str, &crate::perspectives::ordering::OrderingEntry> = HashMap::new();
        for entry in entries {
            best.entry(entry.item.as_str())
                .and_modify(|winner| {
                    let new_key = (
                        entry.pid.as_str(),
                        entry.after.as_deref().unwrap_or(LIST_HEAD),
                    );
                    let old_key = (
                        winner.pid.as_str(),
                        winner.after.as_deref().unwrap_or(LIST_HEAD),
                    );
                    if new_key > old_key {
                        *winner = entry;
                    }
                })
                .or_insert(entry);
        }
        let after: HashMap<&str, &str> = best
            .iter()
            .map(|(item, entry)| (*item, entry.after.as_deref().unwrap_or(LIST_HEAD)))
            .collect();

        // Follow predecessor pointers. Each item has one, so a loop is a cycle
        // even when the head can no longer reach it.
        let mut color: HashMap<&str, u8> = HashMap::new();
        fn visit<'a>(
            node: &'a str,
            after: &HashMap<&'a str, &'a str>,
            color: &mut HashMap<&'a str, u8>,
        ) -> bool {
            match color.get(node).copied().unwrap_or(0) {
                1 => return true,
                2 => return false,
                _ => {}
            }
            color.insert(node, 1);
            if let Some(pred) = after.get(node) {
                if *pred != LIST_HEAD && visit(pred, after, color) {
                    return true;
                }
            }
            color.insert(node, 2);
            false
        }
        for item in after.keys().copied() {
            if visit(item, &after, &mut color) {
                return Err(format!("cycle involving {item}"));
            }
        }

        let mut followers: HashMap<&str, Vec<&str>> = HashMap::new();
        for (item, pred) in &after {
            followers.entry(*pred).or_default().push(*item);
        }
        for list in followers.values_mut() {
            list.sort();
        }
        let member_set: HashSet<&str> = members.iter().map(String::as_str).collect();
        let mut order = Vec::new();
        let mut seen: HashSet<&str> = HashSet::new();
        let mut stack = vec![LIST_HEAD];
        while let Some(current) = stack.pop() {
            if !seen.insert(current) {
                return Err(format!("cycle at {current}"));
            }
            if current != LIST_HEAD && member_set.contains(current) {
                order.push(current.to_string());
            }
            if let Some(next) = followers.get(current) {
                for item in next.iter().rev() {
                    stack.push(*item);
                }
            }
        }
        let mut missing: Vec<&str> = member_set
            .iter()
            .copied()
            .filter(|member| !seen.contains(member))
            .collect();
        missing.sort();
        if !missing.is_empty() {
            return Err(format!(
                "not reachable from {LIST_HEAD}: {missing:?}; walked {order:?}"
            ));
        }
        Ok(order)
    }

    fn child_ids_from_model_query(raw: &str) -> Vec<String> {
        let parsed: serde_json::Value = serde_json::from_str(raw).expect("model_query json");
        parsed["instances"]
            .as_array()
            .and_then(|a| a.first())
            .and_then(|row| row.get("children"))
            .and_then(|v| v.as_array())
            .cloned()
            .unwrap_or_default()
            .into_iter()
            .filter_map(|v| {
                v.as_str()
                    .map(|s| s.to_string())
                    .or_else(|| v.get("id").and_then(|i| i.as_str()).map(|s| s.to_string()))
            })
            .collect()
    }
}

#[cfg(test)]
#[path = "monotonic_tests.rs"]
mod monotonic_tests;
