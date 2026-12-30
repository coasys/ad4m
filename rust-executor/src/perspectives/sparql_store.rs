use super::write_log::{AddedLink, WriteDelta, WriteLog};

pub(crate) mod current;
pub(crate) mod facts;
mod overlay;
pub mod private;
pub(crate) mod type_index;
use crate::identity::resolver::ImportSigners;
use crate::identity::verdict::{replaces, InvalidReason, LinkVerdict};
use crate::languages::literal::RFC3986_COMPONENT_ENCODE;
use crate::rt::time::Instant;
use crate::types::prefixes;
use crate::types::LinkStatus;
use crate::types::{
    DecoratedExpressionProof, DecoratedLinkExpression, ExpressionProof, Link, LinkExpression,
};
use anyhow::{anyhow, Error};
use chrono::DateTime as ChronoDateTime;
use oxigraph::model::*;
use oxigraph::sparql::{QueryResults, SparqlEvaluator};
#[cfg(not(target_arch = "wasm32"))]
use oxigraph::store::{Store, StoreOptions, Transaction};
#[cfg(target_arch = "wasm32")]
use oxigraph::store::{Store, Transaction};
use serde_json::Value;
use sha2::{Digest, Sha256};
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::ops::Deref;
use std::sync::atomic::{AtomicU64, AtomicU8, Ordering};
use std::sync::{Arc, Mutex, OnceLock};
use std::time::Duration;
use type_index::{TypeRules, RDF_TYPE};

pub(crate) use facts::timestamp_literal;
use facts::{fact_term, fact_text, signed_timestamp_annotation};

/// `StopInfo::kind`: how the evaluation carrying the stop ended, for the error
/// it reports. `0` while it may still run; written once, first writer wins.
const RUNNING: u8 = 0;
const STOP_CANCELLED: u8 = 1;
const STOP_DEADLINE: u8 = 2;

/// The wording of the two stop errors [`EvalStop::stopped_err`] builds;
/// [`is_stop_error`] recognises them by it.
const CANCELLED_MSG: &str = "query cancelled";
const DEADLINE_MSG_PREFIX: &str = "SPARQL deadline";

/// Whether `err` is what [`EvalStop::stopped_err`] reports: an eval ended by
/// its deadline or a cancel. Expected under load, not a failure to act on.
pub(crate) fn is_stop_error(err: &Error) -> bool {
    let text = err.to_string();
    text == CANCELLED_MSG || text.contains(DEADLINE_MSG_PREFIX)
}

/// Which way of stopping fired for one evaluation, and the deadline that was
/// armed (the deadline error names it). Shared by the gate that fires and the
/// evals that report.
#[derive(Debug)]
struct StopInfo {
    kind: AtomicU8,
    deadline: Duration,
}

impl StopInfo {
    /// First writer wins: a race between the deadline and a cancel reports
    /// whichever fired first.
    fn mark(&self, kind: u8) {
        let _ = self
            .kind
            .compare_exchange(RUNNING, kind, Ordering::AcqRel, Ordering::Acquire);
    }
}

/// What stops one store evaluation: the oxigraph `CancellationToken` the
/// evaluator checks while it works, plus a record of which way of stopping
/// fired so the eval's error can say — "cancelled", or "the SPARQL deadline
/// of Ns passed".
///
/// Cheap to clone: every clone shares the one token and the one record, and
/// keeps hold of the connection's running-query slot (`permit`), so a slot
/// frees only when the eval actually ends — a dropped call whose eval is
/// still stopping still holds it.
///
/// What fires it is an [`EvalGate`]: the deadline, a bridged request cancel
/// (`request.cancel`, or the connection closing — those tokens are children
/// of the connection's), or the gate's own drop when the call's future ends.
#[derive(Clone)]
pub struct EvalStop {
    token: oxigraph::sparql::CancellationToken,
    stop: Arc<StopInfo>,
    /// The slots the eval holds while it runs — the connection's
    /// running-query slot, and for a subscribe call the connection's
    /// live-query-opening slot too. Empty for internal evals (background
    /// loops, tests).
    permits: Vec<Arc<tokio::sync::OwnedSemaphorePermit>>,
    /// The client query this eval runs for (`GET /metrics`): it counts as in flight until
    /// the gate and every eval under it have ended. `None` for internal evals.
    timer: Option<Arc<crate::metrics::QueryTimer>>,
}

impl EvalStop {
    /// A stop that never fires: tests, and internal evals that bound their
    /// work some other way (migrations, startup scans, background reads).
    pub fn none() -> EvalStop {
        EvalStop {
            token: oxigraph::sparql::CancellationToken::new(),
            stop: Arc::new(StopInfo {
                kind: AtomicU8::new(RUNNING),
                deadline: Duration::ZERO,
            }),
            permits: Vec::new(),
            timer: None,
        }
    }

    /// A stop already fired as cancelled: for tests of the cancelled path.
    #[cfg(test)]
    pub(crate) fn cancelled() -> EvalStop {
        let stop = EvalStop::none();
        stop.cancel();
        stop
    }

    /// Fire this stop (and every clone) as cancelled: for tests that cancel
    /// a run part-way.
    #[cfg(test)]
    pub(crate) fn cancel(&self) {
        self.stop.mark(STOP_CANCELLED);
        self.token.cancel();
    }

    /// Whether the eval carrying this stop must end. The evaluator checks the
    /// token itself; manual scans (`for_each_matched_link`) check this.
    pub(crate) fn is_stopped(&self) -> bool {
        self.stop.kind.load(Ordering::Acquire) != RUNNING || self.token.is_cancelled()
    }

    /// Runs `fut` unless this stop fires first: the stop's error, and `fut`
    /// dropped, when it does. For awaits that do not check the stop themselves
    /// (reads of another service). The stop is polled at the watchdog's
    /// 25 ms granularity.
    pub(crate) async fn race<T>(
        &self,
        what: &str,
        fut: impl std::future::Future<Output = T>,
    ) -> Result<T, Error> {
        if let Some(err) = self.stopped_err(what) {
            return Err(err);
        }
        let until_stopped = async {
            loop {
                crate::rt::time::sleep(Duration::from_millis(25)).await;
                if let Some(err) = self.stopped_err(what) {
                    return err;
                }
            }
        };
        tokio::select! {
            out = fut => Ok(out),
            err = until_stopped => Err(err),
        }
    }

    /// The error a stopped eval reports, saying why; `None` while it may
    /// still run. `what` is what the eval was doing ("query", "link scan"),
    /// for the deadline's wording.
    pub(crate) fn stopped_err(&self, what: &str) -> Option<Error> {
        match self.stop.kind.load(Ordering::Acquire) {
            STOP_CANCELLED => Some(anyhow!("{CANCELLED_MSG}")),
            STOP_DEADLINE => Some(anyhow!(
                "{what} stopped: {DEADLINE_MSG_PREFIX} of {:?} passed",
                self.stop.deadline
            )),
            _ => None,
        }
    }
}

/// The gate one evaluation runs under. Fires its [`EvalStop`] when the
/// deadline passes, when the bridged request cancel fires (`request.cancel`,
/// or the connection closing — those tokens are children of the
/// connection's), or when the gate itself drops — the call's future ending,
/// so a caller that stops waiting still stops the eval.
///
/// One gate per call: it is not `Clone`. Keep it in the awaiting call's
/// frame and hand evals `gate.stop()`.
pub struct EvalGate {
    stop: EvalStop,
    /// Ends the watchdog when the gate drops, before the token fires.
    _watchdog: Option<Watchdog>,
}

impl EvalGate {
    /// A gate that fires `deadline` after it is made, or when `cancel`
    /// (a request's `cancel_token`) fires — whichever first.
    pub fn request(
        deadline: Duration,
        cancel: Option<tokio_util::sync::CancellationToken>,
    ) -> EvalGate {
        let stop = EvalStop {
            token: oxigraph::sparql::CancellationToken::new(),
            stop: Arc::new(StopInfo {
                kind: AtomicU8::new(RUNNING),
                deadline,
            }),
            permits: Vec::new(),
            timer: None,
        };
        let watchdog = Watchdog::arm(stop.clone(), deadline, cancel);
        EvalGate {
            stop,
            _watchdog: Some(watchdog),
        }
    }

    /// The stop evals take. Clones share the gate's token, its why-record and
    /// any held slot.
    pub fn stop(&self) -> EvalStop {
        self.stop.clone()
    }

    /// Hang one of the connection's slots on the gate: evals under it stay
    /// covered by the slot until they end.
    pub fn hold_slot(&mut self, permit: tokio::sync::OwnedSemaphorePermit) {
        self.stop.permits.push(Arc::new(permit));
    }

    /// Count the evals under the gate as one client query, until they have all ended.
    pub fn time_query(&mut self, timer: crate::metrics::QueryTimer) {
        self.stop.timer = Some(Arc::new(timer));
    }
}

impl Drop for EvalGate {
    fn drop(&mut self) {
        // The call's future ended — whatever still runs under the stop ends now.
        self.stop.stop.mark(STOP_CANCELLED);
        self.stop.token.cancel();
    }
}

/// Fires an eval's stop on its deadline or on the bridged request cancel.
/// One short thread per gate; it ends the moment the gate drops (`done`).
#[cfg(not(target_arch = "wasm32"))]
struct Watchdog {
    done: std::sync::mpsc::SyncSender<()>,
}

#[cfg(not(target_arch = "wasm32"))]
impl Watchdog {
    fn arm(
        stop: EvalStop,
        deadline: Duration,
        cancel: Option<tokio_util::sync::CancellationToken>,
    ) -> Watchdog {
        let (done, until_done) = std::sync::mpsc::sync_channel::<()>(1);
        let fire_now = stop.clone();
        let spawned = std::thread::Builder::new()
            .name("ad4m-eval-watchdog".into())
            .spawn(move || {
                let till = Instant::now() + deadline;
                loop {
                    if cancel.as_ref().is_some_and(|c| c.is_cancelled()) {
                        stop.stop.mark(STOP_CANCELLED);
                        stop.token.cancel();
                        return;
                    }
                    let now = Instant::now();
                    if now >= till {
                        stop.stop.mark(STOP_DEADLINE);
                        stop.token.cancel();
                        return;
                    }
                    // Poll the request cancel at 25ms granularity at most;
                    // the deadline ends each wait early too.
                    match until_done.recv_timeout((till - now).min(Duration::from_millis(25))) {
                        Ok(()) | Err(std::sync::mpsc::RecvTimeoutError::Disconnected) => return,
                        Err(std::sync::mpsc::RecvTimeoutError::Timeout) => {}
                    }
                }
            });
        if let Err(e) = spawned {
            // No thread left to watch the deadline. An eval with no deadline is
            // the pile-up this gate exists to prevent, so refuse it instead.
            log::error!("SPARQL eval watchdog did not start ({e}); stopping the eval");
            fire_now.stop.mark(STOP_DEADLINE);
            fire_now.token.cancel();
        }
        Watchdog { done }
    }
}

#[cfg(not(target_arch = "wasm32"))]
impl Drop for Watchdog {
    fn drop(&mut self) {
        let _ = self.done.send(());
    }
}

// The web executor has no threads: its watchdog is a task on the JS event loop.
#[cfg(target_arch = "wasm32")]
#[path = "../web/eval_watchdog.rs"]
mod eval_watchdog;
#[cfg(target_arch = "wasm32")]
use eval_watchdog::Watchdog;

/// The deadline one request-driven evaluation runs under, from the executor
/// config (`query_deadline_secs`, default 30s). 0 would fail every query, so
/// it means the default too.
pub(crate) fn query_deadline() -> Duration {
    Duration::from_secs(
        crate::config::get_global_config()
            .query_deadline_secs
            .filter(|secs| *secs > 0)
            .unwrap_or(30),
    )
}

/// The gate one `perspective.subscribe` call runs under: the deadline, the
/// request's cancel of a read, and the same query count — but not a
/// connection's running-query slot. The run itself is bounded by the
/// executor's subscription share of the run slots, so a live query opening
/// needs no per-connection bound; a page that opens its live queries first
/// would otherwise hold every slot of its own connection behind them and
/// queue the reads it is waiting on. The deadline covers the wait for a
/// share slot too — an open that is still queued when it ends answers with
/// the stop instead of taking a slot past its deadline.
pub(crate) fn subscribe_gate(
    ctx: &crate::types::domain::RequestContext,
    perspective: &crate::perspectives::perspective_instance::PerspectiveInstance,
) -> EvalGate {
    let mut gate = EvalGate::request(query_deadline(), ctx.cancel_token.clone());
    gate.time_query(crate::metrics::QueryTimer::start(
        perspective.metrics.clone(),
        ctx.session.acts_as_did().as_deref(),
    ));
    gate
}

/// The gate one WS query call runs under: [`read_gate`], and the call counts as one query of
/// `perspective` and of the caller's agent (`GET /metrics`) from the slot on, until its evals
/// have ended.
pub(crate) async fn query_gate(
    ctx: &crate::types::domain::RequestContext,
    perspective: &crate::perspectives::perspective_instance::PerspectiveInstance,
) -> EvalGate {
    let mut gate = read_gate(ctx).await;
    gate.time_query(crate::metrics::QueryTimer::start(
        perspective.metrics.clone(),
        ctx.session.acts_as_did().as_deref(),
    ));
    gate
}

/// The gate one WS read of the store runs under: the configured deadline, the request's
/// cancel (`request.cancel` + the connection closing), and one of the connection's
/// running-query slots. Waiting for the slot is part of the call, so a `request.cancel` drops
/// it here like anywhere else. The deadline starts once the slot is held: time spent queued
/// behind other evals is not the read's own. Drop the gate to stop the eval. Not a client
/// query: [`query_gate`] adds that.
pub(crate) async fn read_gate(ctx: &crate::types::domain::RequestContext) -> EvalGate {
    let mut permit = None;
    if let Some(slots) = ctx.query_slots.clone() {
        let cancelled = ctx.cancel_token.clone();
        // Waiting for a slot stays cancellable: a `request.cancel` (or the
        // connection closing) ends the wait instead of queueing behind evals
        // that are themselves stopping.
        permit = match cancelled {
            Some(token) => {
                tokio::select! {
                    p = slots.acquire_owned() => p.ok(),
                    _ = token.cancelled() => None,
                }
            }
            None => slots.acquire_owned().await.ok(),
        };
    }
    // A wait the request cancelled leaves no permit; the gate below sees the
    // fired cancel at once and stops the eval before it reads anything.
    let mut gate = EvalGate::request(query_deadline(), ctx.cancel_token.clone());
    if let Some(permit) = permit {
        gate.hold_slot(permit);
    }
    gate
}

/// `text` on one line for the `query_timing` log: a line break is written `\n` or `\r`, so
/// nothing else changes (a `#` comment keeps its end, a literal keeps its spaces). Cut at
/// 4,000 characters, on a character boundary.
pub(crate) fn one_line(text: &str) -> String {
    let mut out = String::new();
    for c in text.chars().take(4000) {
        match c {
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            c => out.push(c),
        }
    }
    out
}

/// Runs `run`, and logs its time and `text` at `debug` for the target `query_timing`, error or
/// not: `RUST_LOG=query_timing=debug`, or `log_config: {"query_timing": "debug"}`. The text is
/// formatted only when the log is on. Every SPARQL evaluation of the store goes through it.
fn timed<T>(text: &str, run: impl FnOnce() -> Result<T, Error>) -> Result<T, Error> {
    let started = log::log_enabled!(target: "query_timing", log::Level::Debug).then(Instant::now);
    let result = run();
    if let Some(started) = started {
        crate::call_diag::emit(
            log::Level::Debug,
            "query_timing",
            "store.query",
            &[
                ("ms", started.elapsed().as_millis().to_string()),
                ("len", text.len().to_string()),
                ("q", one_line(text)),
            ],
        );
    }
    result
}

/// The counter the tests use to prove a stopped evaluation actually ended —
/// incremented while an eval runs, decremented when it ends.
#[cfg(test)]
pub(crate) mod eval_count {
    use std::sync::atomic::{AtomicUsize, Ordering};

    pub(crate) static RUNNING: AtomicUsize = AtomicUsize::new(0);
    /// The most evals seen running at once — the per-connection limit test
    /// asserts it never passes the limit.
    pub(crate) static RUNNING_MAX: AtomicUsize = AtomicUsize::new(0);

    /// Counts one running eval until dropped, and records the high-water mark.
    pub(crate) struct Count;
    pub(crate) fn one() -> Count {
        let now = RUNNING.fetch_add(1, Ordering::AcqRel) + 1;
        RUNNING_MAX.fetch_max(now, Ordering::AcqRel);
        Count
    }
    impl Drop for Count {
        fn drop(&mut self) {
            RUNNING.fetch_sub(1, Ordering::AcqRel);
        }
    }
    pub(crate) fn running() -> usize {
        RUNNING.load(Ordering::Acquire)
    }

    /// Zero the counters between tests (they are process-global).
    pub(crate) fn reset() {
        RUNNING.store(0, Ordering::Release);
        RUNNING_MAX.store(0, Ordering::Release);
    }
    pub(crate) fn running_max() -> usize {
        RUNNING_MAX.load(Ordering::Acquire)
    }
}

use super::model_query::types::ModelShape;
use super::scope_index::build::{self, BuildMark, BuildProgress, BuildState};
use super::scope_index::import::{index_import, link_candidates, Candidates};
use super::scope_index::writer::{ClassRule, ScopeDelta, VerifiedDiff};
use super::scope_index::ClassId;
use super::scope_index::{Readiness, ScopeIndex, ScopeReader};

/// Scope membership and link changes from a single committed diff.
pub struct DiffResult {
    pub deltas: Vec<ScopeDelta>,
    /// (added, removed), counting changes to held links.
    pub counts: (usize, usize),
}

const ONT_AUTHOR: &str = "ad4m://ontology/author";
pub(crate) const ONT_TIMESTAMP: &str = "ad4m://ontology/timestamp";
const ONT_PROOF_KEY: &str = "ad4m://ontology/proofKey";
const ONT_PROOF_SIG: &str = "ad4m://ontology/proofSignature";
pub(crate) const ONT_PROOF_VALID: &str = "ad4m://ontology/proofValid";
/// The seq of the signer's log a link is anchored at (`proof.anchor`).
const ONT_PROOF_ANCHOR: &str = "ad4m://ontology/proofAnchor";
/// The link's verdict (`LinkVerdict::stored`). `proofValid` is `true` exactly when it is
/// `valid`.
const ONT_LINK_VERDICT: &str = "ad4m://ontology/linkVerdict";
/// The derived person of a valid link: the `did:scid` its signer's key speaks for. This
/// executor's index only; the link never carries it.
const ONT_PERSON: &str = "ad4m://ontology/person";
/// `true` when a valid link's signer is a bot key of [`ONT_PERSON`]'s log (the person is
/// the bot's owner); absent otherwise. This executor's index only, like the person.
const ONT_BY_BOT: &str = "ad4m://ontology/byBot";
/// When this executor first received a signed statement (unix ms), on its receipt node in
/// [`RECEIPTS_GRAPH`]. Set once, never changed, never removed. The judge reads it against a
/// revoke's `since`. This executor's index only; the link never carries it.
const ONT_RECEIVED_AT: &str = "ad4m://ontology/receivedAt";
/// The named graph that holds the receipts, and nothing else. Every read of links, every
/// SPARQL query and every export reads the default graph, so a receipt is never a link or an
/// annotation, and [`SparqlStore::clear`] (the wipe) leaves this graph alone.
const RECEIPTS_GRAPH: &str = "ad4m://receipts";
/// The named graph that holds the quads of the links that are not admitted (their proof does
/// not hold: a `proofValid` of false): the direct triple, the reifier and its annotations. The
/// default graph holds the admitted links only, so every read of the default graph (a model
/// query, `querySparql`, the type index, the scope index) sees admitted links by construction.
/// A handle from [`SparqlStore::with_unadmitted`] reads this graph as part of its default graph
/// ([`overlay::Overlay`]); no query reaches it by its name. A re-check that changes a link's verdict moves its quads between the
/// two graphs in the same transaction.
pub(crate) const UNADMITTED_GRAPH: &str = "ad4m://graph/unadmitted";
/// Virtual graph of a caller's dataset: the default graph of the caller's private store. A
/// pattern `GRAPH <ad4m://graph/local> { .. }` reads the links of the caller's `Local` status
/// alone.
pub(crate) const LOCAL_LINKS_GRAPH: &str = "ad4m://graph/local";

/// The graph the quads of a link live in: the default graph when its proof holds, else
/// [`UNADMITTED_GRAPH`].
fn link_graph(admitted: bool) -> GraphName {
    if admitted {
        GraphName::DefaultGraph
    } else {
        GraphName::NamedNode(NamedNode::new_unchecked(UNADMITTED_GRAPH))
    }
}

/// The two graphs links live in, admitted first.
fn link_graphs() -> [GraphNameRef<'static>; 2] {
    [
        GraphNameRef::DefaultGraph,
        GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(UNADMITTED_GRAPH)),
    ]
}
const ONT_STATUS: &str = "ad4m://ontology/status";
/// The target exactly as the link was signed, kept only when it differs from
/// what [`storage_term_to_target_string`] renders for the stored term. See
/// [`signed_target_annotation`].
const ONT_WIRE_TARGET: &str = "ad4m://ontology/wireTarget";
/// The mounted language that wrote a link (`add_mount_links`): the mount's
/// ownership ledger. Only the mount engine writes it; a link in this
/// vocabulary is refused on every write, so no caller can claim it.
const ONT_MOUNTED_BY: &str = "ad4m://ontology/mountedBy";
pub(crate) const RDF_REIFIES: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies";
/// The time exactly as the link was signed, kept only when it differs from the text the
/// stored `xsd:dateTime` reads back as. See [`facts::signed_timestamp_annotation`].
const ONT_WIRE_TIMESTAMP: &str = "ad4m://ontology/wireTimestamp";
/// The vocabulary of the facts the store writes about each link on its
/// reifier: author, timestamp, proof, verdict, status, signed target and time.
/// The terms are typed ([`facts`]).
const ONT_PREFIX: &str = "ad4m://ontology/";
/// The vocabulary of the store's own bookkeeping.
const SYSTEM_PREFIX: &str = "ad4m://system/";
/// Where the store keeps its own bookkeeping, apart from any link.
const MIGRATION_SUBJECT: &str = "ad4m://system/migration";

/// The `(source, predicate)` of each link, as the type index reads a change.
fn link_keys(links: &[LinkExpression]) -> impl Iterator<Item = (&str, &str)> {
    links.iter().map(|l| {
        (
            l.data.source.as_str(),
            l.data.predicate.as_deref().unwrap_or(""),
        )
    })
}

/// Whether a link with `predicate` would state one of the store's own facts:
/// an `rdf:reifies`, a fact about a link in the [`ONT_PREFIX`] vocabulary, or
/// bookkeeping in the [`SYSTEM_PREFIX`] vocabulary.
///
/// The store writes those facts in the same default graph as the link
/// triples, on reifier IRIs any peer can compute, so an application link in
/// that vocabulary would add an author, a time or a "true" verdict to someone
/// else's link, and its removal would delete one (#1564). The store refuses
/// such links, and reads skip such triples as metadata.
pub(crate) fn is_link_metadata(predicate: &str) -> bool {
    predicate == RDF_REIFIES
        || predicate.starts_with(ONT_PREFIX)
        || predicate.starts_with(SYSTEM_PREFIX)
}

/// Refuse a link [`is_link_metadata`] marks.
fn refuse_link_metadata(link: &LinkExpression) -> Result<(), Error> {
    let predicate = link.data.predicate.as_deref().unwrap_or("");
    if is_link_metadata(predicate) {
        return Err(anyhow!(
            "Refusing link in the store's own metadata vocabulary: {} -[{}]-> {}",
            link.data.source,
            predicate,
            link.data.target
        ));
    }
    Ok(())
}

/// Datatype of a JSON payload (an object or array, or a signed expression): the standard
/// `rdf:JSON` datatype of RDF 1.1. The lexical form is canonical JSON text.
const RDF_JSON: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#JSON";

const XSD_INTEGER: &str = "http://www.w3.org/2001/XMLSchema#integer";
const XSD_DECIMAL: &str = "http://www.w3.org/2001/XMLSchema#decimal";
const XSD_BOOLEAN: &str = "http://www.w3.org/2001/XMLSchema#boolean";
const XSD_DOUBLE: &str = "http://www.w3.org/2001/XMLSchema#double";

/// Convert a wire-format link target string to the oxigraph [`Term`] that
/// represents it in storage.
///
/// `literal:string:X`, `literal:number:N`, `literal:boolean:B`, and
/// `literal:json:J` are translated to typed RDF literals; anything else
/// (other URI schemes, raw IRIs, DIDs, plain strings used as IRIs) stays as a
/// [`NamedNode`].  Failure paths (malformed percent-encoding, unparseable
/// JSON) fall back to safe string literals rather than rejecting the input —
/// callers expect every wire value to round-trip.
pub(crate) fn target_to_storage_term(target: &str) -> Term {
    use percent_encoding::percent_decode_str;

    if let Some(body) = target.strip_prefix("literal:") {
        if let Some(rest) = body.strip_prefix("string:") {
            let decoded = percent_decode_str(rest)
                .decode_utf8()
                .map(|c| c.into_owned())
                .unwrap_or_else(|_| rest.to_string());
            return Literal::new_simple_literal(decoded).into();
        }
        if let Some(rest) = body.strip_prefix("number:") {
            // `literal_encode` emits integers without a fractional part and
            // decimals with one; preserve that distinction in the datatype.
            if rest.parse::<i64>().is_ok() {
                return Literal::new_typed_literal(rest, NamedNode::new_unchecked(XSD_INTEGER))
                    .into();
            }
            // A plain decimal keeps xsd:decimal. An exponent form (`1e3`) is no valid
            // xsd:decimal, so it is xsd:double.
            if rest.parse::<f64>().is_ok_and(f64::is_finite) {
                let datatype = if rest.contains(['e', 'E']) {
                    XSD_DOUBLE
                } else {
                    XSD_DECIMAL
                };
                return Literal::new_typed_literal(rest, NamedNode::new_unchecked(datatype)).into();
            }
            // Unparseable — fall back to a plain string literal rather than
            // polluting the integer/decimal index with junk.
            return Literal::new_simple_literal(rest).into();
        }
        if let Some(rest) = body.strip_prefix("boolean:") {
            if rest == "true" || rest == "false" {
                return Literal::new_typed_literal(rest, NamedNode::new_unchecked(XSD_BOOLEAN))
                    .into();
            }
            return Literal::new_simple_literal(rest).into();
        }
        if let Some(rest) = body.strip_prefix("json:") {
            let decoded = percent_decode_str(rest)
                .decode_utf8()
                .map(|c| c.into_owned())
                .unwrap_or_else(|_| rest.to_string());
            // Re-serialise so the stored lexical form is canonical JSON; if
            // parsing fails, keep the decoded text under xsd:string so the
            // value at least round-trips even though it's not JSON.
            if let Ok(json_val) = serde_json::from_str::<Value>(&decoded) {
                let canonical = serde_json::to_string(&json_val).unwrap_or(decoded);
                return Literal::new_typed_literal(canonical, NamedNode::new_unchecked(RDF_JSON))
                    .into();
            }
            return Literal::new_simple_literal(decoded).into();
        }
    }

    Term::NamedNode(NamedNode::new_unchecked(target))
}

/// The spelling a link target reads back with after a store round trip. A
/// `literal:` target is stored as an RDF literal and re-encoded on the way
/// out, so `literal:string:a b` reads back as `literal:string:a%20b`. For
/// comparing a written target with one read from the store.
pub(crate) fn canonical_target(target: &str) -> String {
    storage_term_to_target_string(&target_to_storage_term(target))
}

/// Whether a link target is stored as an RDF literal (`literal:string:`,
/// `:number:`, `:boolean:`, `:json:`), not as a node. A link source is always
/// stored as a node, so a triple whose object is such a literal never links
/// into a record: it is a value on its source.
pub(crate) fn stored_as_literal(target: &str) -> bool {
    matches!(target_to_storage_term(target), Term::Literal(_))
}

/// Inverse of [`target_to_storage_term`]: render a stored [`Term`] back into
/// the wire-format URL string the SDK / hydration layer expect.
///
/// Typed literals are re-encoded to their `literal:<kind>:` form so existing
/// consumers (TypeScript SDK, `parse_literal_value`) see the same shape they
/// did before the typed-literal migration.
fn storage_term_to_target_string(term: &Term) -> String {
    use percent_encoding::utf8_percent_encode;

    match term {
        Term::NamedNode(n) => n.as_str().to_string(),
        Term::Literal(l) => {
            let dt = l.datatype().as_str();
            let val = l.value();
            match dt {
                XSD_INTEGER | XSD_DECIMAL | XSD_DOUBLE => format!("literal:number:{val}"),
                XSD_BOOLEAN => format!("literal:boolean:{val}"),
                RDF_JSON => {
                    let encoded = utf8_percent_encode(val, &RFC3986_COMPONENT_ENCODE).to_string();
                    format!("literal:json:{encoded}")
                }
                _ => {
                    let encoded = utf8_percent_encode(val, &RFC3986_COMPONENT_ENCODE).to_string();
                    format!("literal:string:{encoded}")
                }
            }
        }
        Term::BlankNode(b) => format!("_:{}", b.as_str()),
        Term::Triple(_) => String::new(),
    }
}

/// The `ad4m://ontology/wireTarget` value to store for a link, if any.
///
/// [`target_to_storage_term`] is lossy for `literal:*` targets: it
/// percent-decodes `string:` and `json:` payloads and re-serialises JSON, and
/// [`storage_term_to_target_string`] renders the result back with the
/// RFC 3986 set. A target signed in any other encoding (raw text, raw JSON,
/// `-_.~` escaped, JSON whitespace) would read back as different bytes, and a
/// read-back copy would no longer verify. Keeping the signed string beside the
/// canonical term makes every link-returning read hand back what was signed,
/// while the typed literal keeps value queries and the index unchanged.
/// Canonical targets and plain IRIs need no annotation, so the common case
/// costs nothing.
fn signed_target_annotation(link: &LinkExpression, target_term: &Term) -> Option<String> {
    let rendered = storage_term_to_target_string(target_term);
    (rendered != link.data.target).then(|| link.data.target.clone())
}

/// Heap entry for bounded top-N selection. Ordered by `(dt, seq)` ascending —
/// `seq` provides a stable tiebreaker so two links with identical timestamps
/// don't collide. Used by `SPARQLStore::query_links_top_n_by_timestamp`.
struct TimestampedLink {
    dt: ChronoDateTime<chrono::FixedOffset>,
    seq: u64,
    link: DecoratedLinkExpression,
}

impl PartialEq for TimestampedLink {
    fn eq(&self, other: &Self) -> bool {
        self.dt == other.dt && self.seq == other.seq
    }
}
impl Eq for TimestampedLink {}
impl PartialOrd for TimestampedLink {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}
impl Ord for TimestampedLink {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.dt.cmp(&other.dt).then(self.seq.cmp(&other.seq))
    }
}

fn literal(val: &str) -> Literal {
    Literal::new_simple_literal(val)
}

/// `s` as a SPARQL string literal.
fn sparql_string(s: &str) -> String {
    serde_json::to_string(s).unwrap_or_else(|_| "\"\"".into())
}

/// The stored spelling of a link's status.
pub(crate) fn status_str(status: &LinkStatus) -> &'static str {
    match status {
        LinkStatus::Shared => "Shared",
        LinkStatus::Local => "Local",
    }
}

/// The inverse of [`status_str`]: `None` when the store recorded no status.
pub(crate) fn status_from_str(stored: &str) -> Option<LinkStatus> {
    match stored {
        "Shared" => Some(LinkStatus::Shared),
        "Local" => Some(LinkStatus::Local),
        _ => None,
    }
}

/// Decode a stored `proofValid` annotation into a verdict.
///
/// The store holds a *boolean*, never a third "unevaluated" state:
/// [`SparqlStore::insert_link_triples`] writes the annotation unconditionally,
/// deriving the verdict from the signature when the caller did not supply one.
/// `proof.valid` is a read view over the signature — something the executor
/// computes so a UI or a SPARQL querier does not have to roll its own crypto —
/// and a read view has no reason to record that nobody looked yet.
///
/// The empty string means the annotation is absent, which this maps to `false`.
/// Absence is not reachable from anything this store writes; it can only come
/// from hand-seeded or foreign data, so it is answered fail-closed, the same way
/// every consumer that branches on the field (`signed_by`, the `flow_evaluator`
/// revocation filter, `get_sdna_facts`) reads an unverified link. Both SPARQL
/// read paths bind `?proofValid` through `OPTIONAL` and the solution accessors
/// yield `""` for an unbound variable, so this is the shape absence arrives in.
fn decode_proof_valid(s: &str) -> bool {
    s == "true"
}

/// The verdict of a stored link: its `linkVerdict` annotation; for a link stored before
/// verdicts (none), its `proofValid`: `valid`, or `invalid` with a bad signature, the only way
/// such a link failed. [`SparqlStore::migrate_link_verdicts`] writes the same.
fn decode_verdict(verdict: &str, proof_valid: &str) -> LinkVerdict {
    LinkVerdict::from_stored(verdict).unwrap_or_else(|| {
        if decode_proof_valid(proof_valid) {
            LinkVerdict::Valid
        } else {
            LinkVerdict::Invalid(InvalidReason::BadSignature)
        }
    })
}

/// A stored link's decorated parts: the proof (with `valid` from the verdict), the verdict, the
/// person (kept only for a valid link) and the bot mark (kept only with the person).
fn decode_proof(
    key: String,
    signature: String,
    anchor: &str,
    verdict: &str,
    proof_valid: &str,
    person: &str,
    by_bot: &str,
) -> (
    DecoratedExpressionProof,
    LinkVerdict,
    Option<String>,
    Option<bool>,
) {
    let verdict = decode_verdict(verdict, proof_valid);
    let valid = verdict.counts();
    let person = (valid && !person.is_empty()).then(|| person.to_string());
    let by_bot = (person.is_some() && by_bot == "true").then_some(true);
    let proof = DecoratedExpressionProof {
        key,
        signature,
        valid: Some(valid),
        invalid: Some(!valid),
        anchor: anchor.parse().ok(),
    };
    (proof, verdict, person, by_bot)
}

/// The ADAM extension function `ad4m://fn/expression_data(?term)`: the `data` of a signed
/// expression, else the lexical form of the term as a simple literal.
///
/// It has no standard form. A property read through the `literal` language is stored as a
/// signed expression (`{author, timestamp, data, proof}`, an `rdf:JSON` literal), and `STR`
/// would return the whole envelope, so a comparison or a sort would run on the author and the
/// time. For every other typed literal (`xsd:string`, `xsd:integer`, `xsd:boolean`, ...) the
/// result equals `STR(?term)`, which a query may use instead. Mention detection depends on the
/// unwrap too.
fn expression_data_fn(args: &[Term]) -> Option<Term> {
    if args.len() != 1 {
        return None;
    }
    match &args[0] {
        Term::Literal(l) => {
            let data = expression_data(l.value(), l.datatype().as_str());
            Some(Literal::new_simple_literal(data).into())
        }
        other => Some(other.clone()),
    }
}

/// The `data` of a signed expression held in a literal: an `rdf:JSON` literal, or any text that
/// is a JSON envelope with a `data` field. Anything else is its own lexical form. A `data` that
/// is not a string is written back as JSON.
fn expression_data(raw: &str, datatype: &str) -> String {
    if datatype == RDF_JSON {
        return unwrap_envelope_or_original(raw);
    }
    try_unwrap_envelope(raw).unwrap_or_else(|| raw.to_string())
}

/// Parse `raw` as JSON; if it's an object with a `data` field, return the
/// field's string value (or a JSON re-serialisation of a non-string value).
/// Returns `None` when `raw` is not parseable JSON or has no `data` field.
fn try_unwrap_envelope(raw: &str) -> Option<String> {
    let json_val = serde_json::from_str::<Value>(raw).ok()?;
    let data = json_val.get("data")?;
    Some(match data {
        Value::String(s) => s.clone(),
        other => serde_json::to_string(other).unwrap_or_default(),
    })
}

/// As `try_unwrap_envelope`, but returns the original string when unwrapping
/// fails — used on paths that have already committed to returning *some*
/// string (e.g. after decoding `literal:json:`).
fn unwrap_envelope_or_original(raw: &str) -> String {
    try_unwrap_envelope(raw).unwrap_or_else(|| raw.to_string())
}

fn strip_html_fn(args: &[Term]) -> Option<Term> {
    if args.len() != 1 {
        return None;
    }
    let val = match &args[0] {
        Term::Literal(l) => l.value().to_string(),
        _ => return Some(args[0].clone()),
    };
    let mut result = String::with_capacity(val.len());
    let mut in_tag = false;
    for ch in val.chars() {
        match ch {
            '<' => in_tag = true,
            '>' => in_tag = false,
            _ if !in_tag => result.push(ch),
            _ => {}
        }
    }
    Some(Literal::new_simple_literal(&result).into())
}

/// Validates that a SPARQL query is read-only by parsing it with the SPARQL parser.
/// Only SELECT, ASK, CONSTRUCT, and DESCRIBE queries are accepted.
/// UPDATE operations (INSERT, DELETE, DROP, etc.) will fail to parse as a Query.
pub fn validate_readonly_query(query: &str) -> Result<(), Error> {
    let _ = prefixes::with_prefixes(SparqlEvaluator::new())
        .parse_query(query)
        .map_err(|e| {
            anyhow!(
            "Query is not valid read-only SPARQL (only SELECT/ASK/CONSTRUCT/DESCRIBE allowed): {}",
            e
        )
        })?;
    Ok(())
}

/// The proof annotations an insert writes: see [`proof_write`].
enum ProofWrite {
    /// Key, signature, anchor and `wireTarget` together, with the judgement.
    Whole,
    /// The judgement only (`proofValid`, the verdict and the person), for the
    /// proof the reifier already holds, re-checked against what the key map
    /// knows now.
    Rejudge,
    /// Only `wireTarget`, for a verified row stored before #1141.
    WireTargetOnly,
    Nothing,
}

/// Generate a deterministic reifier IRI from link data + timestamp.
fn make_reifier_iri(link: &LinkExpression) -> NamedNode {
    reifier_with_key(link).0
}

/// [`make_reifier_iri`] plus a compact dedup key: the first eight bytes of
/// the same hash the IRI encodes. The import's seen-set works on keys —
/// 12M of them stay small where 12M IRIs would not.
fn reifier_with_key(link: &LinkExpression) -> (NamedNode, u64) {
    // Hash the *normalized* storage-term form of the target, not the raw
    // wire string. `literal:json:` targets are canonicalized before storage
    // (see `target_to_storage_term`), so two callers describing the same
    // JSON value with different key order/whitespace would otherwise hash
    // to different reifier IRIs for what ends up being the identical stored
    // triple. `remove_link` recomputes this same hash from whatever
    // wire-format string the caller passes in (e.g. the hydrated form read
    // back from a query), so a mismatch here orphans the reifier metadata
    // and leaves the direct triple un-removable. Normalizing first makes
    // the hash a pure function of the stored term, independent of how the
    // caller happened to format an equivalent value. This is a no-op for
    // every other target shape (NamedNode / number / boolean round-trip
    // through `target_to_storage_term` unchanged).
    let normalized_target =
        storage_term_to_target_string(&target_to_storage_term(&link.data.target));

    let mut hasher = Sha256::new();
    hasher.update(link.author.as_bytes());
    hasher.update(link.data.source.as_bytes());
    hasher.update(link.data.predicate.as_deref().unwrap_or("").as_bytes());
    hasher.update(normalized_target.as_bytes());
    hasher.update(link.timestamp.as_bytes());
    let hash = hasher.finalize();
    let key = u64::from_be_bytes(hash[..8].try_into().unwrap());
    (
        NamedNode::new_unchecked(format!("link:{}", &hex::encode(hash)[..32])),
        key,
    )
}

/// The node of the receipt of a signed statement: a hash of the proof's key and signature,
/// each length-prefixed so no two pairs share an encoding. The signature covers the data, the
/// timestamp and the anchor, and Ed25519 is deterministic, so the pair names the statement.
fn receipt_iri(proof: &ExpressionProof) -> NamedNode {
    let mut hasher = Sha256::new();
    for part in [&proof.key, &proof.signature] {
        hasher.update((part.len() as u64).to_be_bytes());
        hasher.update(part.as_bytes());
    }
    let hash = hex::encode(hasher.finalize());
    NamedNode::new_unchecked(format!("receipt:{}", &hash[..32]))
}

/// When `tx` first received the statement `proof` signs (unix ms), if it has a receipt.
fn receipt_time(tx: &Transaction<'_>, proof: &ExpressionProof) -> Result<Option<u64>, Error> {
    let receipt = receipt_iri(proof);
    let graph = NamedNodeRef::new_unchecked(RECEIPTS_GRAPH);
    for quad in tx.quads_for_pattern(
        Some(receipt.as_ref().into()),
        Some(NamedNodeRef::new_unchecked(ONT_RECEIVED_AT)),
        None,
        Some(GraphNameRef::NamedNode(graph)),
    ) {
        if let Term::Literal(l) = quad?.object {
            return Ok(l.value().parse().ok());
        }
    }
    Ok(None)
}

/// The receipt time of `link`'s proof in `tx`. A proof whose signature holds and has no
/// receipt gets one now (`now`, unix ms); it is never rewritten, and nothing removes it, so a
/// removal and a re-add keep the first time. A proof whose signature does not hold gets none:
/// the time of a forgery is not the time of the statement.
fn receive(
    tx: &mut Transaction<'_>,
    link: &LinkExpression,
    now: u64,
) -> Result<Option<u64>, Error> {
    if let Some(held) = receipt_time(tx, &link.proof)? {
        return Ok(Some(held));
    }
    if !link.signature_holds() {
        return Ok(None);
    }
    tx.insert(receipt_quad(&link.proof, now).as_ref());
    Ok(Some(now))
}

/// The quad that records `proof`'s receipt at `now` (unix ms), in [`RECEIPTS_GRAPH`].
fn receipt_quad(proof: &ExpressionProof, now: u64) -> Quad {
    Quad::new(
        receipt_iri(proof),
        NamedNode::new_unchecked(ONT_RECEIVED_AT),
        literal(&now.to_string()),
        GraphName::NamedNode(NamedNode::new_unchecked(RECEIPTS_GRAPH)),
    )
}

/// Build the direct triple `(source, predicate, target)` for a link.
///
/// The target is rendered through [`target_to_storage_term`] so `literal:*`
/// wire-form targets become typed RDF literals in storage while plain IRIs
/// stay as [`NamedNode`]s.
fn make_direct_triple(link: &LinkExpression) -> (NamedNode, NamedNode, Term) {
    let source_iri = NamedNode::new_unchecked(&link.data.source);
    let predicate_val = link.data.predicate.as_deref().unwrap_or("");
    let predicate_iri = NamedNode::new_unchecked(predicate_val);
    let target_term = target_to_storage_term(&link.data.target);
    (source_iri, predicate_iri, target_term)
}

// The link triples of `links`, for the scope index ([`ScopeIndex`]).
#[cfg(test)]
thread_local! {static FAIL_INDEX_COMMIT:std::cell::Cell<bool>=const{std::cell::Cell::new(false)};}

// Runs inside `install_rules_locked` with the per-class dirt of a shape write marked,
// before its rebuild writes: a test sees which classes a registration of others leaves
// on the index path.
#[cfg(test)]
pub(crate) type TypeDirtMark = Option<Box<dyn Fn(&SparqlStore)>>;
#[cfg(test)]
thread_local! {
    pub(crate) static TYPE_DIRT_MARK: std::cell::RefCell<TypeDirtMark> =
        const { std::cell::RefCell::new(None) };
}

// Runs inside `private_for_write` after the open read the shared rules, before it registers
// the store: a test runs an install in that gap.
#[cfg(test)]
thread_local! {
    static PRIVATE_OPEN_READ_RULES: std::cell::RefCell<Option<Box<dyn FnOnce()>>> =
        const { std::cell::RefCell::new(None) };
}

// Runs inside `commit_indexed` before its transaction commits, while the caller holds the
// writer lock: a test observes the store mid-write — `settled_write_generation`, say.
#[cfg(test)]
thread_local! {
    static IN_INDEX_COMMIT: std::cell::RefCell<TypeDirtMark> =
        const { std::cell::RefCell::new(None) };
}
fn diff_of<'l>(links: impl IntoIterator<Item = &'l LinkExpression>) -> VerifiedDiff {
    let mut diff = VerifiedDiff::default();
    for link in links {
        let (s, p, o) = make_direct_triple(link);
        diff.push(s, p, o);
    }
    diff
}

/// The [`WriteDelta`] of writing `links` in `tx`, read before the write:
/// [`WriteDelta::Added`] when none of their reifiers is stored yet (or
/// written twice in `links`). A link written again over its own reifier
/// replaces its annotations, which may remove a value a reader matched.
fn added_delta(tx: &Transaction<'_>, links: &[LinkExpression]) -> Result<WriteDelta, Error> {
    let mut added = Vec::with_capacity(links.len());
    let mut reifiers = std::collections::HashSet::new();
    for link in links {
        let reifier = make_reifier_iri(link);
        let stored = tx_holds(tx, link)?;
        if stored || !reifiers.insert(reifier.clone()) {
            return Ok(WriteDelta::Other);
        }
        let (source, predicate, target) = make_direct_triple(link);
        added.push(AddedLink {
            source,
            predicate,
            target,
            reifier,
        });
    }
    Ok(WriteDelta::Added(added))
}

/// Whether `tx` holds a link with `reifier`, its own writes included.
fn tx_holds_reifier(tx: &Transaction<'_>, reifier: &NamedNode) -> bool {
    // Only the reifier's own `rdf:reifies` annotation: another link may use this IRI as
    // its source, and that triple does not mean this link is stored. Both link graphs: an
    // unsigned (mounted) link is stored in the unadmitted graph.
    link_graphs().into_iter().any(|graph| {
        tx.quads_for_pattern(
            Some(reifier.as_ref().into()),
            Some(NamedNodeRef::new_unchecked(RDF_REIFIES)),
            None,
            Some(graph),
        )
        .next()
        .is_some()
    })
}

/// Whether `reifier` already carries `lang`'s mount mark, as `tx` reads it.
/// The mark sits in the link's own graph, so it is read in either.
fn reifier_marked_by(tx: &Transaction<'_>, reifier: &NamedNode, lang: &str) -> bool {
    let owner = Literal::new_simple_literal(lang);
    tx.quads_for_pattern(
        Some(reifier.as_ref().into()),
        Some(NamedNodeRef::new_unchecked(ONT_MOUNTED_BY)),
        Some(owner.as_ref().into()),
        None,
    )
    .next()
    .is_some()
}

/// Which proof annotations an insert may write on `reifier` (#1146), as `tx`
/// reads the store.
///
/// The proof (key, signature, anchor and `wireTarget`) is one unit, and the
/// judgement of it (`proofValid`, the verdict and the person) goes with it.
/// The reifier does not hash it, so anyone who has seen a link can
/// re-assert its five fields with another proof and land here. The unit
/// is written only when nothing is stored yet, or as an upgrade: the
/// stored `proofValid` is not `"true"` and the incoming verdict counts.
/// Verified to verified is not an upgrade, because verification never reads
/// the key: a replay of the author's signature with another key would
/// rewrite it.
///
/// The same proof again (key, signature, anchor and signed target bytes all
/// as stored) is the link the store holds, judged anew: its judgement is
/// rewritten whichever way it moved, so a re-check records a log learned
/// since (`cantCheck` to `valid`) or a revocation (`valid` to `flagged`).
/// The one move it does not make is `valid` to `cantCheck`
/// ([`crate::identity::verdict::replaces`]): [`write_link_quads_proof`]
/// keeps the stored judgement then.
///
/// One partial write heals rows stored before #1141, which kept no
/// `wireTarget`: a verified row without one, re-inserted with the same
/// signature (the same statement), gets the signed target bytes back.
fn proof_write(
    tx: &Transaction<'_>,
    reifier: &NamedNode,
    incoming_valid: bool,
    incoming: &ExpressionProof,
    incoming_wire_target: Option<&str>,
) -> Result<ProofWrite, Error> {
    let key = annotation_values(tx, reifier, ONT_PROOF_KEY)?;
    let signature = annotation_values(tx, reifier, ONT_PROOF_SIG)?;
    let verdict = annotation_values(tx, reifier, ONT_PROOF_VALID)?;
    if key.is_empty() && signature.is_empty() && verdict.is_empty() {
        return Ok(ProofWrite::Whole);
    }
    let stored_valid = verdict.iter().any(|v| v == "true");
    if !stored_valid && incoming_valid {
        return Ok(ProofWrite::Whole);
    }
    let same_signature = signature == [incoming.signature.as_str()];
    let wire_target = annotation_values(tx, reifier, ONT_WIRE_TARGET)?;
    let no_wire_target = wire_target.is_empty();
    let heal_wire_target = stored_valid && incoming_valid && same_signature && no_wire_target;
    let anchor = annotation_values(tx, reifier, ONT_PROOF_ANCHOR)?;
    let incoming_anchor: Vec<String> = incoming.anchor.iter().map(u64::to_string).collect();
    let same_signed_bytes = wire_target
        .iter()
        .map(String::as_str)
        .eq(incoming_wire_target);
    if same_signature
        && key == [incoming.key.as_str()]
        && anchor == incoming_anchor
        && same_signed_bytes
    {
        return Ok(ProofWrite::Rejudge);
    }
    Ok(if heal_wire_target {
        ProofWrite::WireTargetOnly
    } else {
        ProofWrite::Nothing
    })
}

/// The values stored under `predicate` on `reifier`, as text ([`fact_text`]), as `src` reads
/// them: a transaction, or the other store of a private store's derived graphs.
fn annotation_values<Q: QuadSource + ?Sized>(
    src: &Q,
    reifier: &NamedNode,
    predicate: &str,
) -> Result<Vec<String>, Error> {
    src.find(
        Some(reifier.as_ref().into()),
        Some(NamedNodeRef::new_unchecked(predicate)),
        None,
        None,
    )
    .map(|q| {
        q.map(|quad| fact_text(&quad.object).unwrap_or_else(|| quad.object.to_string()))
            .map_err(Error::from)
    })
    .collect()
}

/// Something that answers a quad pattern: a transaction of a store, or a store.
pub(crate) trait QuadSource {
    fn find(
        &self,
        subject: Option<NamedOrBlankNodeRef<'_>>,
        predicate: Option<NamedNodeRef<'_>>,
        object: Option<TermRef<'_>>,
        graph: Option<GraphNameRef<'_>>,
    ) -> Box<dyn Iterator<Item = Result<Quad, oxigraph::store::StorageError>> + '_>;
}

impl QuadSource for Transaction<'_> {
    fn find(
        &self,
        subject: Option<NamedOrBlankNodeRef<'_>>,
        predicate: Option<NamedNodeRef<'_>>,
        object: Option<TermRef<'_>>,
        graph: Option<GraphNameRef<'_>>,
    ) -> Box<dyn Iterator<Item = Result<Quad, oxigraph::store::StorageError>> + '_> {
        Box::new(self.quads_for_pattern(subject, predicate, object, graph))
    }
}

impl QuadSource for Store {
    fn find(
        &self,
        subject: Option<NamedOrBlankNodeRef<'_>>,
        predicate: Option<NamedNodeRef<'_>>,
        object: Option<TermRef<'_>>,
        graph: Option<GraphNameRef<'_>>,
    ) -> Box<dyn Iterator<Item = Result<Quad, oxigraph::store::StorageError>> + '_> {
        Box::new(self.quads_for_pattern(subject, predicate, object, graph))
    }
}

/// Whether `store` holds `link`, by its reifier, admitted or not.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum RemoteWrite {
    Local,
    Changed,
    Unchanged,
}
fn tx_holds(tx: &Transaction<'_>, link: &LinkExpression) -> Result<bool, Error> {
    Ok(tx
        .quads_for_pattern(
            Some(make_reifier_iri(link).as_ref().into()),
            Some(NamedNodeRef::new_unchecked(RDF_REIFIES)),
            None,
            None,
        )
        .next()
        .transpose()?
        .is_some())
}
fn holds_reifier(store: &Store, link: &LinkExpression) -> Result<bool, Error> {
    Ok(store
        .quads_for_pattern(
            Some(make_reifier_iri(link).as_ref().into()),
            Some(NamedNodeRef::new_unchecked(RDF_REIFIES)),
            None,
            None,
        )
        .next()
        .transpose()?
        .is_some())
}

/// Remove all quads of `link` in `tx`, whichever link graph holds them: its reifier with its
/// annotations, and the direct triple of each graph unless another reifier of that graph still
/// references it. The transaction reads its own removals, so this reifier no longer counts.
fn remove_link_quads(tx: &mut Transaction<'_>, link: &LinkExpression) -> Result<(), Error> {
    let reifier_iri = make_reifier_iri(link);

    // 1. Remove all quads where reifier is subject (metadata + rdf:reifies)
    let quads: Vec<_> = tx
        .quads_for_pattern(Some(reifier_iri.as_ref().into()), None, None, None)
        .collect::<Result<Vec<_>, _>>()?;
    for quad in &quads {
        tx.remove(quad);
    }

    // 2. Remove the direct triple of a graph IF no other reifier of that graph references it.
    let (source, predicate, target_term) = make_direct_triple(link);
    drop_unreferenced_triple(tx, &source, &predicate, &target_term)
}

/// Remove the direct triple `source predicate target` from each link graph in which no
/// reifier references it any more.
fn drop_unreferenced_triple(
    tx: &mut Transaction<'_>,
    source: &NamedNode,
    predicate: &NamedNode,
    target_term: &Term,
) -> Result<(), Error> {
    let triple_term = Triple::new(source.clone(), predicate.clone(), target_term.clone());
    let rdf_reifies = NamedNodeRef::new_unchecked(RDF_REIFIES);
    let target_ref: TermRef = match target_term {
        Term::NamedNode(n) => TermRef::NamedNode(n.as_ref()),
        Term::Literal(l) => TermRef::Literal(l.as_ref()),
        Term::BlankNode(b) => TermRef::BlankNode(b.as_ref()),
        Term::Triple(_) => return Ok(()),
    };
    for graph in link_graphs() {
        let still_referenced = tx
            .quads_for_pattern(
                None,
                Some(rdf_reifies),
                Some(TermRef::Triple(&triple_term)),
                Some(graph),
            )
            .next()
            .is_some();
        if !still_referenced {
            tx.remove(QuadRef::new(
                source.as_ref(),
                predicate.as_ref(),
                target_ref,
                graph,
            ));
        }
    }
    Ok(())
}

/// The storage footprint of a link write: the quads it stores, and the
/// reifier's annotation predicates whose stored values the write clears
/// first. `clears` may name a predicate the write carries no value for —
/// that erases a stale annotation, as `wireTarget` after a canonical
/// re-encoding.
struct LinkWrite {
    /// The reifier node every annotation quad sits on; `clears` deletes
    /// are scoped to it.
    reifier: NamedNode,
    quads: Vec<Quad>,
    clears: Vec<&'static str>,
}

/// What the store judged of a link's proof: the verdict from its signature
/// and the signer's key log, never from the caller. `valid` is what
/// `proofValid` records, `verdict` the stored verdict, `person` the person
/// the signer stands for, `by_bot` whether that signer is a bot key of the
/// person. `keep`: the reifier's stored judgement stays (a `valid` is not
/// replaced by `cantCheck`), so none is written.
struct Judgement {
    valid: bool,
    verdict: String,
    person: Option<String>,
    by_bot: bool,
    keep: bool,
}

/// The quads of `link` stored with `status`: the direct triple, its
/// reifier, and the reifier's annotations as `write` ([`ProofWrite`])
/// allows, with `judgement` as the proof's verdict. The caller judges once
/// ([`LinkExpression::check_entered`]) because `proof_write` already needs
/// the result. Shared by the transactional writer
/// [`write_link_quads_proof`] and the bulk-load import
/// [`SparqlStore::import_links_file`], which always builds a
/// [`ProofWrite::Whole`] write — the quads of a link new to the store.
fn link_quads(
    link: &LinkExpression,
    reifier_iri: NamedNode,
    status: &LinkStatus,
    judgement: &Judgement,
    write: ProofWrite,
    graph: &GraphName,
) -> Result<LinkWrite, Error> {
    let (source_iri, predicate_iri, target_term) = make_direct_triple(link);

    // 1. Direct triple in default graph. `target_term` may be a typed
    //    literal (for `literal:*` wire values) or a NamedNode.
    if matches!(target_term, Term::Triple(_)) {
        return Err(anyhow!(
            "Triple-shaped target is not supported in link storage"
        ));
    }

    // 2. Reifier: <link:HASH> rdf:reifies <<( source predicate target )>>
    //    Triple's object position accepts any Term, so a typed literal
    //    target reifies the same way a NamedNode target does.
    let triple_term = Triple::new(
        source_iri.clone(),
        predicate_iri.clone(),
        target_term.clone(),
    );

    // 3. Metadata on the reifier node (all default graph)
    let proof = &link.proof;
    let valid_str = judgement.valid.to_string();
    let anchor_str = proof.anchor.map(|a| a.to_string());
    let wire_target = signed_target_annotation(link, &target_term);

    // `None` writes nothing, after clearing a stale value: a proof written
    // with a canonical target must not keep the wire target of an earlier
    // encoding, nor one without an anchor the anchor of an earlier proof.
    let mut annotations: Vec<(&str, Option<&str>)> = vec![
        (ONT_AUTHOR, Some(&link.author)),
        (ONT_TIMESTAMP, Some(&link.timestamp)),
        (
            ONT_WIRE_TIMESTAMP,
            signed_timestamp_annotation(&link.timestamp),
        ),
        (ONT_STATUS, Some(status_str(status))),
    ];
    let judged = if judgement.keep {
        vec![]
    } else {
        vec![
            (ONT_PROOF_VALID, Some(valid_str.as_str())),
            (ONT_LINK_VERDICT, Some(judgement.verdict.as_str())),
            (ONT_PERSON, judgement.person.as_deref()),
            (ONT_BY_BOT, judgement.by_bot.then_some("true")),
        ]
    };
    match write {
        ProofWrite::Whole => {
            annotations.extend([
                (ONT_PROOF_KEY, Some(proof.key.as_str())),
                (ONT_PROOF_SIG, Some(proof.signature.as_str())),
                (ONT_PROOF_ANCHOR, anchor_str.as_deref()),
                (ONT_WIRE_TARGET, wire_target.as_deref()),
            ]);
            annotations.extend(judged);
        }
        ProofWrite::Rejudge => annotations.extend(judged),
        ProofWrite::WireTargetOnly => annotations.push((ONT_WIRE_TARGET, wire_target.as_deref())),
        ProofWrite::Nothing => {}
    }

    let mut quads = Vec::with_capacity(2 + annotations.len());
    quads.push(Quad::new(
        source_iri,
        predicate_iri,
        target_term,
        graph.clone(),
    ));
    quads.push(Quad::new(
        reifier_iri.clone(),
        NamedNode::new_unchecked(RDF_REIFIES),
        triple_term,
        graph.clone(),
    ));
    let mut clears = Vec::with_capacity(annotations.len());
    for (pred_uri, value) in annotations {
        clears.push(pred_uri);
        if let Some(value) = value {
            quads.push(Quad::new(
                reifier_iri.clone(),
                NamedNode::new_unchecked(pred_uri),
                fact_term(pred_uri, value),
                graph.clone(),
            ));
        }
    }
    Ok(LinkWrite {
        reifier: reifier_iri,
        quads,
        clears,
    })
}

/// The status `link` is stored with. The caller decides it; it is not
/// defaulted here. A silent `None => Shared` fallback would let any write path
/// that forgot to set it mislabel a local link as shared — the kind of quiet
/// conflation that never surfaces in tests. Every production path
/// (add/update/batch, link-language ingest, migration, boot rebuild) assigns
/// status at its own boundary; a `None` reaching the store is a bug, and
/// refusing the insert makes it fail loudly.
fn explicit_status(link: &LinkExpression) -> Result<&LinkStatus, Error> {
    link.status.as_ref().ok_or_else(|| {
        anyhow!(
            "Refusing to store link without an explicit local/shared status: {} -[{}]-> {}",
            link.data.source,
            link.data.predicate.as_deref().unwrap_or(""),
            link.data.target
        )
    })
}

/// Write all quads of `link` with `status` in `tx`: the direct triple, its
/// reifier, and the reifier's annotations, each replacing what the reifier
/// held for it. The proof annotations are written as [`proof_write`] allows.
/// `own`: this executor created the link's proof during the call that writes it, so its
/// verdict needs no head the store confirmed within the window
/// ([`crate::identity::check_signed_own`]). A link that arrives already signed — a peer's,
/// one a caller hands in (`perspective.addLinkExpression`, an import), or a stored link
/// judged again — is not `own`, whichever key signed them.
///
/// Returns whether the link's quads live in the default graph (`true`) or
/// [`UNADMITTED_GRAPH`] (`false`): where a caller's own quads of the same
/// reifier — the mount ledger's mark — belong.
fn write_link_quads(
    tx: &mut Transaction<'_>,
    link: &LinkExpression,
    status: &LinkStatus,
    own: bool,
) -> Result<bool, Error> {
    write_link_quads_proof(tx, link, status, false, own)
}

/// [`write_link_quads`], but with `repair` the whole proof is rewritten
/// whatever the reifier holds. Only for a link the store rebuilt from its
/// own facts ([`SparqlStore::purge_link_metadata_links`]): the sweep may
/// have deleted one of the link's proof annotations along with a metadata
/// link whose direct triple equalled it, and [`proof_write`] would refuse
/// to put it back on a row still marked verified.
fn write_link_quads_proof(
    tx: &mut Transaction<'_>,
    link: &LinkExpression,
    status: &LinkStatus,
    repair: bool,
    own: bool,
) -> Result<bool, Error> {
    let reifier_iri = make_reifier_iri(link);

    // The verdict is a read view over the signature and the signer's log: always
    // compute it here (the key map answers without I/O), never trust the caller's
    // field. No test helper, migration, or external caller can slip a fabricated or
    // stale verdict onto disk; tests that want `valid` must carry a real signature.
    // `proofValid` stays for the readers that test it: `true` exactly when the
    // verdict is `valid`.
    //
    // A link this store already counts was here before any revocation its key
    // map holds now (`entered_after_revoke`). Nothing stored: no order known.
    let counted_before = annotation_values(tx, &reifier_iri, ONT_LINK_VERDICT)?
        .iter()
        .any(|v| v == "valid");
    let entered = counted_before.then_some(false);
    // The receipt belongs to the signed statement, not to the reifier: one proof, one time.
    let received_at = receive(
        tx,
        link,
        chrono::Utc::now().timestamp_millis().max(0) as u64,
    )?;
    let checked = if own {
        link.check_own_entered(entered, received_at)
    } else {
        link.check_entered(entered, received_at)
    };
    // A stored `valid` is not replaced by `cantCheck` ([`replaces`]): the stored judgement
    // (`proofValid`, the verdict, the person) stays as it is, and with it the order above.
    let stored = counted_before.then_some(LinkVerdict::Valid);
    let judgement = Judgement {
        keep: !replaces(stored.as_ref(), &checked.verdict),
        valid: checked.verdict.counts(),
        verdict: checked.verdict.stored(),
        person: checked.person,
        by_bot: checked.by_bot,
    };

    let wire_target = signed_target_annotation(link, &make_direct_triple(link).2);
    let write = if repair {
        ProofWrite::Whole
    } else {
        proof_write(
            tx,
            &reifier_iri,
            judgement.valid,
            &link.proof,
            wire_target.as_deref(),
        )?
    };
    // The link lives in the default graph when its judgement holds, else in the unadmitted
    // graph. A write that stores a judgement sets it; any other write leaves the link where it
    // is. A link whose verdict moved is moved with all its quads, in this transaction.
    let stored_graph = stored_link_graph(tx, &reifier_iri)?;
    let writes_judgement =
        !judgement.keep && matches!(write, ProofWrite::Whole | ProofWrite::Rejudge);
    let admitted = match stored_graph {
        Some(stored) if !writes_judgement => stored,
        _ => judgement.valid,
    };
    let graph = link_graph(admitted);
    if let Some(stored) = stored_graph.filter(|stored| *stored != admitted) {
        let from = link_graph(stored);
        let held: Vec<Quad> = tx
            .quads_for_pattern(
                Some(reifier_iri.as_ref().into()),
                None,
                None,
                Some(from.as_ref()),
            )
            .collect::<Result<_, _>>()?;
        for quad in held {
            tx.remove(&quad);
            tx.insert(Quad::new(quad.subject, quad.predicate, quad.object, graph.clone()).as_ref());
        }
        let (source, predicate, target) = make_direct_triple(link);
        drop_unreferenced_triple(tx, &source, &predicate, &target)?;
    }
    let LinkWrite {
        reifier,
        quads,
        clears,
    } = link_quads(link, reifier_iri, status, &judgement, write, &graph)?;

    // Delete before insert. `make_reifier_iri` hashes author, source,
    // predicate, target and timestamp — not the proof — so an upgraded
    // proof lands on the same reifier as the one it replaces. Without
    // the delete the old annotation stays alongside the new one, and
    // the `OPTIONAL { ?reifier <proofValid> ?proofValid }` in
    // `query_links` matches both quads and returns the link twice.
    for pred_uri in clears {
        let stale: Vec<_> = tx
            .quads_for_pattern(
                Some(reifier.as_ref().into()),
                Some(NamedNodeRef::new_unchecked(pred_uri)),
                None,
                Some(graph.as_ref()),
            )
            .collect::<Result<Vec<_>, _>>()?;
        for quad in &stale {
            tx.remove(quad);
        }
    }
    for quad in &quads {
        tx.insert(quad.as_ref());
    }
    Ok(admitted)
}

/// Whether the link of `reifier` is admitted, as `tx` holds it: `Some(true)` when its quads are
/// in the default graph, `Some(false)` in [`UNADMITTED_GRAPH`], `None` when `tx` holds none.
fn stored_link_graph(tx: &Transaction<'_>, reifier: &NamedNode) -> Result<Option<bool>, Error> {
    for (graph, admitted) in link_graphs().into_iter().zip([true, false]) {
        if tx
            .quads_for_pattern(Some(reifier.as_ref().into()), None, None, Some(graph))
            .next()
            .transpose()?
            .is_some()
        {
            return Ok(Some(admitted));
        }
    }
    Ok(None)
}

/// The link `reifier` stands for, from the facts on it that are the link's own
/// (see [`SparqlStore::purge_link_metadata_links`]), with its status. `None`
/// when `reifier` is no link's, or no author and timestamp on it hash to it.
fn signed_link_of(
    tx: &Transaction<'_>,
    reifier: &NamedNode,
) -> Result<Option<(LinkExpression, LinkStatus)>, Error> {
    let rdf_reifies = NamedNodeRef::new_unchecked(RDF_REIFIES);
    let mut triple = None;
    for quad in tx.quads_for_pattern(Some(reifier.as_ref().into()), Some(rdf_reifies), None, None) {
        if let Term::Triple(t) = quad?.object {
            if !is_link_metadata(t.predicate.as_str()) {
                triple = Some(*t);
            }
        }
    }
    let Some(triple) = triple else {
        return Ok(None);
    };
    let NamedOrBlankNode::NamedNode(source) = &triple.subject else {
        return Ok(None);
    };
    let values = |predicate: &str| -> Result<Vec<String>, Error> {
        let mut found = Vec::new();
        for quad in tx.quads_for_pattern(
            Some(reifier.as_ref().into()),
            Some(NamedNodeRef::new_unchecked(predicate)),
            None,
            None,
        ) {
            found.extend(fact_text(&quad?.object));
        }
        Ok(found)
    };
    let canonical = storage_term_to_target_string(&triple.object);
    let link_with =
        |author: &str, timestamp: &str, target: &str, key: &str, sig: &str, anchor: Option<u64>| {
            LinkExpression {
                author: author.to_string(),
                timestamp: timestamp.to_string(),
                data: Link {
                    source: source.as_str().to_string(),
                    predicate: Some(triple.predicate.as_str().to_string()),
                    target: target.to_string(),
                },
                proof: crate::types::ExpressionProof {
                    key: key.to_string(),
                    signature: sig.to_string(),
                    anchor,
                },
                status: None,
            }
        };

    // The signed time, when the store holds it apart, is the first candidate.
    let authors = values(ONT_AUTHOR)?;
    let mut timestamps = values(ONT_WIRE_TIMESTAMP)?;
    timestamps.extend(values(ONT_TIMESTAMP)?);
    let Some((author, timestamp)) = authors
        .iter()
        .flat_map(|a| timestamps.iter().map(move |t| (a, t)))
        .find(|(a, t)| &make_reifier_iri(&link_with(a, t, &canonical, "", "", None)) == reifier)
    else {
        return Ok(None);
    };

    let mut targets = values(ONT_WIRE_TARGET)?;
    targets.push(canonical.clone());
    let (mut keys, sigs) = (values(ONT_PROOF_KEY)?, values(ONT_PROOF_SIG)?);
    // The anchor is part of the signed bytes when present: try each stored one,
    // and none when the link was stored without.
    let mut anchors: Vec<Option<u64>> = values(ONT_PROOF_ANCHOR)?
        .iter()
        .filter_map(|a| a.parse().ok())
        .map(Some)
        .collect();
    if anchors.is_empty() {
        anchors.push(None);
    }
    // A signature verifies against the author's DID whatever key it names,
    // so the key the link was stored with is the one naming the author. The
    // candidate is chosen by its signature alone: the verdict (revocation
    // order, freshness) is judged afterwards from the restored proof,
    // and a genuine proof whose verdict does not count is still the one.
    keys.sort_by_key(|key| !key.starts_with(author.as_str()));
    let verified = targets.iter().find_map(|target| {
        keys.iter().find_map(|key| {
            sigs.iter()
                .flat_map(|sig| {
                    anchors
                        .iter()
                        .map(move |anchor| link_with(author, timestamp, target, key, sig, *anchor))
                })
                .find(|link| link.signature_holds())
        })
    });
    let link = verified.unwrap_or_else(|| {
        let first = |v: &[String]| v.first().cloned().unwrap_or_default();
        link_with(
            author,
            timestamp,
            &targets[0],
            &first(&keys),
            &first(&sigs),
            anchors[0],
        )
    });
    // A link's status is the executor's own bookkeeping, not signed; with
    // more than one stated, a peer's link is Shared.
    let statuses = values(ONT_STATUS)?;
    let status = match statuses.as_slice() {
        [only] if only == status_str(&LinkStatus::Local) => LinkStatus::Local,
        _ => LinkStatus::Shared,
    };
    Ok(Some((link, status)))
}

/// Bound on the RocksDB write-ahead log (WAL) of one perspective store, in bytes.
///
/// RocksDB deletes a WAL file only when every column family with data in it has flushed that
/// data. Oxigraph's 13 column families each hold 128 MiB write buffers (up to 6 per family), and
/// RocksDB's default bound on the log is 4 times their sum, tens of GiB. A column family that
/// is rarely written keeps its first unflushed write in the oldest WAL, so every later WAL
/// stays too: one store held 8 WAL files of 155-614 MB next to 212 MB of data, because every
/// shape-rule change rewrites the derived graphs in one transaction. With this bound RocksDB
/// flushes the families that hold the oldest WAL once the log passes it, then deletes that
/// WAL. The option also makes Oxigraph flush all families atomically: flushed one by one,
/// concurrent flushes left the oldest WAL marked as needed, and the bound never freed it.
///
/// A store opened with an older version holds its old log until open: RocksDB's recovery
/// flushes it and drops the files, so the store shrinks on the first start with no other step.
///
/// 256 MiB is twice a write buffer: a flush it forces writes at most about that much, and
/// ordinary writes (a link is a few hundred bytes of log) never reach it between the flushes
/// that RocksDB makes anyway. The bound is on the sum of the store's WAL files, not on one
/// file, and RocksDB checks it only when a write arrives. One transaction is never split
/// across files, so a single write larger than this leaves one file above it, and a store
/// that only reads keeps its logs until its next write.
pub const MAX_TOTAL_WAL_BYTES: u64 = 256 * 1024 * 1024;

/// Floor of [`table_cache_files`]: the old default `max_open_files`.
///
/// Oxigraph's default derives `max_open_files` from the process fd limit
/// (limit minus 48), so each of an executor's stores (one per perspective)
/// may claim nearly the whole limit, and raising the limit at startup raises
/// every store's share. This floor keeps a small store off that default.
/// Extras above it share one process pool ([`table_cache_extra_pool`]).
///
/// RocksDB gives `max_open_files - 10` to its table cache (open SSTs), split
/// into 64 shards (`table_cache_numshardbits = 6`, which oxigraph does not
/// expose). 266 gives 256 entries, four per shard. With one per shard (74),
/// two SSTs in one shard evict each other and every eviction reopens a file
/// and rereads its index: lookups ran up to 8× slower well below 64 SSTs.
pub const SPARQL_STORE_MAX_OPEN_FILES: u32 = 266;

/// Ceiling of [`table_cache_files`]: the tested `max_open_files`.
///
/// 4106 gives 4096 table-cache entries, 64 per shard. A store reaches it only
/// when [`table_cache_allowance`] can take the extra from the process pool.
pub const SPARQL_STORE_TABLE_CACHE_CEILING: u32 = 4106;

/// `max_open_files` derived from `sst_count`, before the process fd pool.
///
/// `clamp(sst_count * 3/2 + 10, 266, 4106)`. [`SparqlStore::new`] counts the
/// `*.sst` files in the store directory and passes the result through
/// [`table_cache_allowance`]. The cap limits how many SST files RocksDB may
/// keep open. It does not reserve them: a store holds one descriptor per SST
/// it keeps open, plus its fixed files. The number is chosen at open and
/// stays for that open, unless a bulk import widens it
/// (`HeldStore::widen_table_cache`).
pub fn table_cache_files(sst_count: u64) -> u32 {
    let scaled = sst_count
        .saturating_mul(3)
        .saturating_div(2)
        .saturating_add(10);
    let scaled = u32::try_from(scaled).unwrap_or(SPARQL_STORE_TABLE_CACHE_CEILING);
    scaled.clamp(
        SPARQL_STORE_MAX_OPEN_FILES,
        SPARQL_STORE_TABLE_CACHE_CEILING,
    )
}

/// Descriptors kept for Deno language runtimes, the Holochain conductor,
/// sockets and sqlx. The reserve is the larger of half the soft limit and
/// this floor, so a limit of 8192 or below leaves no extra table-cache slots
/// and the 65536 startup target leaves a pool of 32768.
#[cfg_attr(target_arch = "wasm32", allow(dead_code))]
const TABLE_CACHE_NON_STORE_RESERVE: u64 = 8192;

/// Extra `max_open_files` above [`SPARQL_STORE_MAX_OPEN_FILES`] that every
/// live store shares. `None` (limit unreadable, non-unix, wasm32) is an empty pool.
#[cfg_attr(target_arch = "wasm32", allow(dead_code))]
fn table_cache_extra_pool(soft_limit: Option<u64>) -> u64 {
    let Some(limit) = soft_limit else {
        return 0;
    };
    let reserve = (limit / 2).max(TABLE_CACHE_NON_STORE_RESERVE).min(limit);
    limit - reserve
}

/// `(max_open_files, extra taken from the pool)`.
///
/// `derived` is [`table_cache_files`]. `extras_held` is the sum of extras
/// already granted to live stores. The allowance is the floor plus
/// `min(derived - floor, pool - extras_held)`.
#[cfg_attr(target_arch = "wasm32", allow(dead_code))]
fn table_cache_allowance(derived: u32, soft_limit: Option<u64>, extras_held: u64) -> (u32, u64) {
    let floor = u64::from(SPARQL_STORE_MAX_OPEN_FILES);
    let want = u64::from(derived).saturating_sub(floor);
    let extra = want.min(table_cache_extra_pool(soft_limit).saturating_sub(extras_held));
    (
        u32::try_from(floor + extra).unwrap_or(SPARQL_STORE_MAX_OPEN_FILES),
        extra,
    )
}

#[cfg(all(unix, not(target_arch = "wasm32")))]
#[cfg_attr(target_pointer_width = "64", expect(clippy::useless_conversion))]
fn soft_nofile_limit() -> Option<u64> {
    let mut limit = libc::rlimit {
        rlim_cur: 0,
        rlim_max: 0,
    };
    // SAFETY: `limit` is a valid, writable `rlimit`.
    if unsafe { libc::getrlimit(libc::RLIMIT_NOFILE, &mut limit) } != 0 {
        return None;
    }
    // `rlim_t` is `u64` on 64-bit, so this conversion is a no-op there.
    Some(u64::from(limit.rlim_cur))
}

#[cfg(all(not(unix), not(target_arch = "wasm32")))]
fn soft_nofile_limit() -> Option<u64> {
    None
}

/// Process-wide sum of table-cache extras granted to live stores.
struct TableCachePool {
    extras: AtomicU64,
}

impl TableCachePool {
    fn new() -> Arc<Self> {
        Arc::new(Self {
            extras: AtomicU64::new(0),
        })
    }

    fn process() -> Arc<Self> {
        static POOL: OnceLock<Arc<TableCachePool>> = OnceLock::new();
        Arc::clone(POOL.get_or_init(Self::new))
    }

    #[cfg_attr(target_arch = "wasm32", allow(dead_code))]
    fn claim(self: &Arc<Self>, derived: u32, soft_limit: Option<u64>) -> TableCacheGrant {
        let extra = loop {
            let held = self.extras.load(Ordering::Acquire);
            let (_, extra) = table_cache_allowance(derived, soft_limit, held);
            if extra == 0
                || self
                    .extras
                    .compare_exchange(held, held + extra, Ordering::AcqRel, Ordering::Acquire)
                    .is_ok()
            {
                break extra;
            }
        };
        TableCacheGrant {
            extra,
            pool: Arc::clone(self),
        }
    }
}

/// Extra table-cache slots one store holds. Drop returns them. [`HeldStore`]
/// drops the database first, so this runs after RocksDB has closed.
struct TableCacheGrant {
    extra: u64,
    pool: Arc<TableCachePool>,
}

impl TableCacheGrant {
    fn none() -> Self {
        Self {
            extra: 0,
            pool: TableCachePool::process(),
        }
    }

    #[cfg_attr(target_arch = "wasm32", allow(dead_code))]
    fn allowance(&self) -> u32 {
        SPARQL_STORE_MAX_OPEN_FILES.saturating_add(u32::try_from(self.extra).unwrap_or(0))
    }

    /// Raise this grant toward `derived`, as a claim would if this grant's own extra were
    /// back in the pool. Returns whether the extra grew.
    #[cfg(not(target_arch = "wasm32"))]
    fn widen(&mut self, derived: u32, soft_limit: Option<u64>) -> bool {
        loop {
            let held = self.pool.extras.load(Ordering::Acquire);
            let others = held.saturating_sub(self.extra);
            let (_, extra) = table_cache_allowance(derived, soft_limit, others);
            if extra <= self.extra {
                return false;
            }
            if self
                .pool
                .extras
                .compare_exchange(held, others + extra, Ordering::AcqRel, Ordering::Acquire)
                .is_ok()
            {
                self.extra = extra;
                return true;
            }
        }
    }
}

impl Drop for TableCacheGrant {
    fn drop(&mut self) {
        // Before the slots go back: a test can see that RocksDB has already
        // closed, and that a claim made while the database was still open
        // still counted this extra.
        #[cfg(test)]
        {
            let hook = GRANT_DROP_HOOK.with(|slot| slot.borrow().clone());
            if let Some(hook) = hook {
                hook();
            }
        }
        if self.extra > 0 {
            self.pool.extras.fetch_sub(self.extra, Ordering::Release);
        }
    }
}

/// The database and the table-cache extras it holds.
///
/// `store` is first so Drop closes RocksDB and then `_grant` returns the
/// extras. Whoever keeps this value (a [`SparqlStore`] clone, a scope-index
/// build, a compaction) keeps the grant for the whole time the files are
/// open. A same-path re-open that claims while this value is still closing
/// sees a pool that still counts it and may get less than its derived value.
/// That allowance stays until the next open, or until a bulk load widens it
/// ([`HeldStore::widen_table_cache`]).
struct HeldStore<S = Store> {
    store: S,
    grant: Mutex<TableCacheGrant>,
}

impl<S> HeldStore<S> {
    fn new(store: S, grant: TableCacheGrant) -> Self {
        Self {
            store,
            grant: Mutex::new(grant),
        }
    }
}

impl HeldStore<Store> {
    /// Give the open database the table cache an open would give it now, if that is larger:
    /// a store opened small (a new perspective) and then bulk loaded holds far more SST
    /// files than its cache, and reopens a file on almost every read. Returns the
    /// `max_open_files` in force.
    #[cfg(not(target_arch = "wasm32"))]
    fn widen_table_cache(
        &self,
        store_dir: &std::path::Path,
        soft_limit: Option<u64>,
    ) -> Result<u32, Error> {
        let derived = table_cache_files(sst_file_count(store_dir)?);
        let mut grant = self.grant.lock().unwrap_or_else(|e| e.into_inner());
        // Widen the grant first: RocksDB resizes the cache before it writes the OPTIONS
        // file, so a failed write can leave the wider cache in force. Keeping the wider
        // grant then counts at most the extra a successful call would hold.
        if !grant.widen(derived, soft_limit) {
            return Ok(grant.allowance());
        }
        self.store.set_max_open_files(grant.allowance())?;
        Ok(grant.allowance())
    }
}

impl Deref for HeldStore<Store> {
    type Target = Store;

    fn deref(&self) -> &Store {
        &self.store
    }
}

impl std::borrow::Borrow<Store> for HeldStore<Store> {
    fn borrow(&self) -> &Store {
        &self.store
    }
}

#[cfg(test)]
thread_local! {
    static GRANT_DROP_HOOK: std::cell::RefCell<Option<Arc<dyn Fn() + Send + Sync>>> =
        const { std::cell::RefCell::new(None) };
}

/// Run `hook` from [`TableCacheGrant`]'s drop on this thread, until the guard drops.
#[cfg(test)]
fn set_grant_drop_hook(hook: impl Fn() + Send + Sync + 'static) -> GrantDropHookGuard {
    GRANT_DROP_HOOK.with(|slot| *slot.borrow_mut() = Some(Arc::new(hook)));
    GrantDropHookGuard
}

#[cfg(test)]
struct GrantDropHookGuard;

#[cfg(test)]
impl Drop for GrantDropHookGuard {
    fn drop(&mut self) {
        GRANT_DROP_HOOK.with(|slot| *slot.borrow_mut() = None);
    }
}

/// SST files directly in `store_dir` (names ending in `.sst`). A missing
/// directory counts as none.
#[cfg(not(target_arch = "wasm32"))]
fn sst_file_count(store_dir: &std::path::Path) -> std::io::Result<u64> {
    let mut count = 0u64;
    let entries = match std::fs::read_dir(store_dir) {
        Ok(entries) => entries,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(0),
        Err(e) => return Err(e),
    };
    for entry in entries {
        let name = entry?.file_name();
        if std::path::Path::new(&name)
            .extension()
            .is_some_and(|ext| ext == "sst")
        {
            count = count.saturating_add(1);
        }
    }
    Ok(count)
}

/// Descriptors a store at [`SPARQL_STORE_MAX_OPEN_FILES`] can hold: the 256
/// SSTs of a full table cache at that floor, plus its fixed files (LOCK, LOG,
/// MANIFEST, the WAL, and one directory handle per column family: 17 on a
/// fresh store), with room for an SST a flush or compaction is writing.
///
/// The cap is not a reservation of a descriptor per slot. A store holds one
/// descriptor per SST it keeps open, plus those fixed files. A typical store
/// has about 70 SSTs. A store opened at [`SPARQL_STORE_TABLE_CACHE_CEILING`]
/// can hold one descriptor per SST up to 4096, plus the fixed files. N stores
/// cost the sum of what each holds, not N times the cap. Extras above the
/// floor share one process pool ([`table_cache_extra_pool`]), so several
/// stores at the ceiling cannot each take a private slice of the soft limit.
///
/// The executor's soft `RLIMIT_NOFILE` must sit well above the 1024 default:
/// `fd_limit::raise_fd_limit_at_startup` (#1462) raises it.
pub const SPARQL_STORE_FD_BUDGET: usize = 274;

/// The write generation a [`SparqlStore::link_counts`] result was counted at, and the result
/// `(held, shared)`.
type CountedLinks = (u64, (u64, u64));

/// What of the type index a write left stale ([`SparqlStore::type_epoch`]): `All` after a
/// bulk import, whose rebuild clears and rewrites the graphs; `Classes` for the types a
/// shape write's scoped rebuild ([`type_index::rebuild_classes`]) recomputes — a type it
/// does not name keeps answering from the index while it runs. `Classes` outlives a failed
/// rebuild: its set still names the classes whose rebuild is owed, kept in
/// [`SparqlStore::type_pending`] until the next install rebuilds them.
#[derive(Debug, Default, PartialEq, Eq)]
enum TypeDirt {
    #[default]
    Clean,
    All,
    Classes(BTreeSet<String>),
}

/// The type index's bookkeeping under [`SparqlStore::type_epoch`]: the
/// generation an install answers to, the dirt a write left, and a version
/// that moves on every dirt write.
#[derive(Debug, Default)]
struct TypeEpoch {
    /// The install generation the index answers to: [`SparqlStore::publish_types`]
    /// installs only while this still equals the generation it was given.
    generation: u64,
    /// What of the index a write left stale.
    dirt: TypeDirt,
    /// Bumped on every `dirt` write: two snapshots with the same dirt still
    /// differ when a rebuild — `All` and `Clean` again — ran between them.
    version: u64,
}

/// A [`SparqlStore::type_dirt`] snapshot: `any` when some class's index rows
/// can be stale and `classes` the per-class set when the dirt is per class —
/// plus the dirt's version, so a rebuild that cleaned up after itself
/// between two reads still shows as a move.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct DirtSnapshot {
    /// Some class's index rows can be stale.
    pub(crate) any: bool,
    /// The per-class set, when the dirt is per class.
    pub(crate) classes: Option<BTreeSet<String>>,
    /// The version of the shared store's dirt and of the viewer's private store's: each
    /// moves on every dirt write of its store; only equality matters.
    version: (u64, u64),
}

impl DirtSnapshot {
    /// The snapshot that trusts no index row: every class reads structurally.
    pub(crate) const ALL_STALE: Self = Self {
        any: true,
        classes: None,
        version: (0, 0),
    };

    /// The dirt of a read of the shared store (`self`) and the viewer's private store
    /// (`private`): a class is stale when either marks it, and every class is stale when
    /// either marks all.
    fn join(self, private: Self) -> Self {
        let all =
            (self.any && self.classes.is_none()) || (private.any && private.classes.is_none());
        let classes = match (self.classes, private.classes) {
            (Some(mut shared), Some(private)) if !all => {
                shared.extend(private);
                Some(shared)
            }
            (Some(classes), None) | (None, Some(classes)) if !all => Some(classes),
            _ => None,
        };
        Self {
            any: self.any || private.any,
            classes,
            version: (self.version.0, private.version.0),
        }
    }
}

/// Set `flag` while the guard lives, on every path out of it.
struct SetWhileHeld<'a>(&'a std::sync::atomic::AtomicBool);
impl<'a> SetWhileHeld<'a> {
    fn new(flag: &'a std::sync::atomic::AtomicBool) -> Self {
        flag.store(true, std::sync::atomic::Ordering::Release);
        Self(flag)
    }
}
impl Drop for SetWhileHeld<'_> {
    fn drop(&mut self) {
        self.0.store(false, std::sync::atomic::Ordering::Release);
    }
}

/// How often a reader that crossed a type-dirt change runs again before it
/// plans every class structurally.
pub(crate) const TYPE_DIRT_RETRIES: usize = 3;

/// Oxigraph-backed SPARQL store for AD4M link data.
/// Uses RDF 1.2 reifiers: direct triples in default graph with metadata
/// attached via `rdf:reifies` triple terms.
///
/// # Storage Model
/// Each link is stored as:
/// 1. Direct triple: `<source> <predicate> <target> .` (default graph)
/// 2. Reifier: `<link:HASH> rdf:reifies <<( source predicate target )>> .`
/// 3. Metadata: `<link:HASH> ad4m://ontology/* value .` (default graph)
///
/// The values are typed, so that plain SPARQL compares and sorts them: `author` is the DID as an
/// IRI, `timestamp` is an `xsd:dateTime`, `proofValid` and `byBot` are `xsd:boolean`, and the
/// others are simple literals ([`facts`]). The store keeps an instant, not its text. When the signed text of
/// a time differs from the text the store gives back, the reifier also carries
/// `ad4m://ontology/wireTimestamp`.
///
/// Two sets of derived graphs follow from the links: the class membership ([`type_index`]) and
/// the current value of each single-valued property ([`current`]).
///
/// A `literal:*` target is stored as a typed literal, so its wire bytes are
/// not kept by the triple. When they differ from the canonical rendering, the
/// reifier also carries `ad4m://ontology/wireTarget`, and every read that
/// returns links (`get_all_links`, `query_links`, `model_query`'s `__links`)
/// hands back the signed bytes of the target and of the time.
///
/// # Thread Safety
/// Reads use Oxigraph snapshots. Clones share a writer lock held across each
/// link transaction: RocksDB repeatable-read transactions do not validate
/// reference-check conflicts when committing their write batches.
#[derive(Clone)]
pub struct SparqlStore {
    /// The database and its table-cache grant. See [`HeldStore`]: the database
    /// is the first field, so Drop closes RocksDB and then returns the extras.
    store: Arc<HeldStore>,
    /// Serializes link mutations and clear across every clone of this store.
    writer: Arc<Mutex<()>>,
    /// The scope index in the store's auxiliary space: ordered member lists
    /// of model classes, updated in the transaction of every link write.
    scope_index: Arc<ScopeIndex>,
    /// The rules of the type index ([`type_index`]). A write recomputes the classes of the
    /// subjects it touches with them. Empty until the perspective gives its shapes.
    /// The epoch pairs a generation with the dirt the generation left: `All` after a bulk
    /// import, `Classes` for the classes a shape write's rebuild is recomputing.
    type_epoch: Arc<std::sync::Mutex<TypeEpoch>>,
    /// A rebuild of every derived graph is owed the index: a bulk import's
    /// links bypassed the incremental maintenance. Recorded before the damage;
    /// only a committed full rebuild clears it, so a failed one keeps it for the
    /// next install — which must not take the scoped branch while it is owed.
    rebuild_all_owed: Arc<std::sync::atomic::AtomicBool>,
    /// The classes and touched abstracts a scoped rebuild did not finish, owed to the
    /// index: merged into the next install's diff so a failed shape write is retried even
    /// when the rules the next install brings equal the installed ones or name other
    /// classes. In-memory only: a restart installs on top of `TypeRules::default()`, which
    /// takes the full rebuild, and that covers every set.
    type_pending: Arc<std::sync::Mutex<type_index::RulesDiff>>,
    /// Raised for the span of the scoped type-index rebuild ([`install_rules_locked`]'s
    /// `rebuild_classes` call): the one writer hold that is not a link write, which
    /// `settled_write_generation` answers with. Kept apart from [`TypeDirt::Classes`]:
    /// that dirt stays marked after a failed rebuild, and a link write holding the lock
    /// while it is left must still unsettle the generation.
    type_rebuild_active: Arc<std::sync::atomic::AtomicBool>,
    /// The RocksDB directory; `None` for an in-memory store.
    store_dir: Option<Arc<std::path::Path>>,
    type_rules: Arc<std::sync::RwLock<Arc<TypeRules>>>,
    /// The private stores of the agents that wrote `Local` links here ([`private`]). Empty in a
    /// private store.
    private: Arc<private::PrivateStores>,
    /// The agent whose private store a read through this handle adds to the shared store
    /// ([`Self::view_for`]). `None`: the shared store alone.
    viewer: Option<Arc<str>>,
    /// A read through this handle also reads the links that are not admitted
    /// ([`UNADMITTED_GRAPH`]) as part of the default graph ([`Self::with_unadmitted`]).
    unadmitted: bool,
    default_path: Option<std::path::PathBuf>,
    include_default: Arc<std::sync::atomic::AtomicBool>,
    /// A read through this handle leaves the shared store out and reads the viewer's private
    /// store alone: `linkStatus: local` ([`Self::private_only`]).
    private_only: bool,
    /// Set on a private store: the shared store it sits beside.
    peer: Option<Peer>,
    /// Counts this store as open (`ad4m_sparql_stores_open`) until its last clone drops.
    _open: Arc<crate::metrics::OpenStore>,
    /// The write generation: bumped after every committed write, shared
    /// across clones. A reader that keeps a query result can reuse it while
    /// the generation it read before the query is unchanged, and can wait for
    /// the next write ([`Self::watch_writes`]) instead of polling.
    writes: Arc<tokio::sync::watch::Sender<u64>>,
    /// What each recent write did, by the generation it ended, so a reader
    /// that kept a result can read only what was added since
    /// ([`Self::additions_since`]).
    link_counts: Arc<tokio::sync::Mutex<Option<CountedLinks>>>,
    write_log: Arc<Mutex<WriteLog>>,
    /// Test-only: every read query's text, in order, shared across clones, so a test can
    /// assert which store queries a pipeline ran (see [`SparqlStore::queries_run`]).
    #[cfg(test)]
    query_log: Arc<Mutex<Vec<String>>>,
    /// Test-only: each SELECT's text with the number of rows it returned.
    #[cfg(test)]
    query_rows: Arc<Mutex<Vec<(String, usize)>>>,
    /// Test-only: how many index scans `query_links` and
    /// `query_links_top_n_by_timestamp` ran, shared across clones. They do not
    /// go through the query log.
    #[cfg(test)]
    link_scans: Arc<std::sync::atomic::AtomicUsize>,
    /// Test-only: source sets passed to full-record link reads (no predicate
    /// or target filter), shared across clones. Excludes removal lookups.
    #[cfg(test)]
    link_source_reads: Arc<Mutex<Vec<Vec<String>>>>,
}

/// What a private store shares with the shared store it sits beside: the store (its links are
/// part of the evidence of the derived graphs) and the write generation and log, so a private
/// write moves the generation every reader of the perspective keeps results against.
#[derive(Clone)]
struct Peer {
    store: Arc<HeldStore>,
    writes: Arc<tokio::sync::watch::Sender<u64>>,
    write_log: Arc<Mutex<WriteLog>>,
}

/// The SELECT behind [`SparqlStore::get_all_links`] and other link reads that
/// [`SparqlStore::query_decorated_links`] decodes: each link triple, its
/// reifier and the reifier's annotations, in the row shape that decoder reads.
///
/// `source_constraint` goes before the triple pattern (a `VALUES ?source {…}`
/// block, or empty for every link). `filter` is ANDed with `isIRI(?source)`
/// in a `FILTER`; it may use `?source`, `?predicate` and `?target`.
pub(crate) fn decorated_links_query(source_constraint: &str, filter: &str) -> String {
    format!(
        r#"PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#>
SELECT ?source ?predicate ?target ?wireTarget ?author ?timestamp ?wireTimestamp ?proofKey ?proofSig ?proofValid ?proofAnchor ?linkVerdict ?person ?byBot ?status WHERE {{
    {source_constraint}
    ?source ?predicate ?target .
    ?reifier rdf:reifies <<( ?source ?predicate ?target )>> .
    FILTER(isIRI(?source) && ({filter}))
    ?reifier <ad4m://ontology/author> ?author .
    ?reifier <ad4m://ontology/timestamp> ?timestamp .
    OPTIONAL {{ ?reifier <ad4m://ontology/proofKey> ?proofKey . }}
    OPTIONAL {{ ?reifier <ad4m://ontology/proofSignature> ?proofSig . }}
    OPTIONAL {{ ?reifier <ad4m://ontology/proofValid> ?proofValid . }}
    OPTIONAL {{ ?reifier <ad4m://ontology/proofAnchor> ?proofAnchor . }}
    OPTIONAL {{ ?reifier <ad4m://ontology/linkVerdict> ?linkVerdict . }}
    OPTIONAL {{ ?reifier <ad4m://ontology/person> ?person . }}
    OPTIONAL {{ ?reifier <ad4m://ontology/byBot> ?byBot . }}
    OPTIONAL {{ ?reifier <ad4m://ontology/status> ?status . }}
    OPTIONAL {{ ?reifier <ad4m://ontology/wireTarget> ?wireTarget . }}
    OPTIONAL {{ ?reifier <ad4m://ontology/wireTimestamp> ?wireTimestamp . }}
}}"#
    )
}

/// `filter` for [`decorated_links_query`], limited to the links whose reifier comes after
/// `after` in [`page_order`].
fn after_reifier(filter: &str, after: Option<&str>) -> String {
    match after {
        Some(after) => format!("({filter}) && STR(?reifier) > {}", sparql_string(after)),
        None => filter.to_string(),
    }
}

/// The order and size of a page of [`decorated_links_query`] rows: by reifier IRI, so
/// [`after_reifier`] continues where the last page stopped.
fn page_order(limit: usize) -> String {
    format!("ORDER BY STR(?reifier) LIMIT {limit}")
}

/// The reifier IRI of a stored link: the cursor that continues a paged read after it.
pub fn reifier_of(link: &DecoratedLinkExpression) -> String {
    make_reifier_iri(&LinkExpression::from(link.clone()))
        .as_str()
        .to_string()
}

/// Why an import refused the file: the file is at fault (malformed, not an
/// export, a link it may not carry), not the store or the disk. A caller
/// finds it with `downcast_ref` to answer with a request error rather than a
/// server one.
#[derive(Debug)]
pub struct ImportRefused(pub String);

impl std::fmt::Display for ImportRefused {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for ImportRefused {}

/// `anyhow!` for a refusal of the file ([`ImportRefused`]).
macro_rules! import_refused {
    ($($arg:tt)*) => {
        Error::new(ImportRefused(format!($($arg)*)))
    };
}

/// A file import's counters ([`SparqlStore::import_links_file`]).
#[derive(Debug, Default)]
pub struct LinkImportStats {
    /// Links the load wrote. A link a stored tombstone ended is not
    /// counted (see `covered`).
    pub imported: usize,
    /// Links a tombstone the store already held ends, as `ended_by_stored`
    /// decides on the write path: not written.
    pub covered: usize,
    /// Links refused: in the store's own metadata vocabulary
    /// ([`is_link_metadata`]).
    pub skipped: usize,
}

/// What the [`ElementScan`] expects next inside the `"links"` array, at
/// the level between elements.
#[derive(Clone, Copy, PartialEq, Eq)]
enum ElementPos {
    /// Just after `[`: an element's `{` or the array's `]` is next.
    Open,
    /// Just after `,`: an element's `{` is next (`]` would be a
    /// trailing comma, `"` or `,` a malformed token).
    Comma,
    /// Just after an element: `,` or `]` is next.
    Element,
}

/// Where the [`ElementScan`] stands in the document grammar — exactly
/// `{ "links" : [ element, ... ] }`, whitespace anywhere between the
/// tokens and after the closing `}`, and nothing else.
#[derive(Clone, Copy, PartialEq, Eq)]
enum DocPos {
    /// Nothing read yet: the document's `{` is due.
    Start,
    /// The top-level object is open: the `"links"` member's key is due.
    /// It is the only member the document may have.
    LinksKey,
    /// The `"links"` key closed: `:` is due.
    LinksColon,
    /// The `:` was read: the links `[` is due.
    LinksArray,
    /// Inside the links array — between elements when
    /// `depth == links_depth`, inside an element past it.
    Links,
    /// The links array closed: the document's `}` is due.
    Close,
    /// The `}` was read — the document is complete; only whitespace may
    /// follow.
    Sealed,
}

/// The longest raw spelling of the member name `links` in JSON: five
/// `\uXXXX` escapes.
const MAX_KEY_SPELLING: usize = 30;

/// Whether the raw bytes between a key's quotes decode, as a JSON string,
/// to `links` — `links` does, `l\inks` is no JSON string at all.
fn key_spells_links(raw: &[u8]) -> bool {
    if raw.len() > MAX_KEY_SPELLING {
        return false;
    }
    let mut quoted = Vec::with_capacity(raw.len() + 2);
    quoted.push(b'"');
    quoted.extend_from_slice(raw);
    quoted.push(b'"');
    serde_json::from_slice::<String>(&quoted).is_ok_and(|key| key == "links")
}

/// A byte range inside one segment, as the `u32` pair a [`LinkSegment`]
/// stores; `None` when an offset does not fit.
fn element_range(start: usize, end: usize) -> Option<(u32, u32)> {
    Some((u32::try_from(start).ok()?, u32::try_from(end).ok()?))
}

/// A resumable byte-walk over a perspective-export document — exactly
/// `{"links":[ element, ... ]}` — that reports the byte range of every
/// element in the `links` array, whatever the file's layout. Only
/// structure is read — `{`, `}`, `[`, `]`, `,`, `:` and string bounds
/// with their escapes — so a multi-gigabyte file scans in seconds, and
/// each element's bytes go whole to a worker for the real parse.
///
/// The scan ends either `surprise` — a token that does not fit the one
/// document shape: another top-level member before or after `links`, a
/// non-object element, a stray closer, trailing garbage — or `sealed`:
/// the closing `}` read with only whitespace after it. A file that
/// stops short of either is refused — a truncated export must not
/// import as a smaller perspective.
struct ElementScan {
    /// Inside a `"` … `"` token: every byte but an unescaped `"` is
    /// string content.
    in_string: bool,
    /// The previous byte inside the string was a `\`.
    escaped: bool,
    /// The open string's bytes, collected while [`Self::collecting`].
    key: Vec<u8>,
    /// The open string sits where the document's one member's key is
    /// due — it could spell `"links"`.
    key_collect: bool,
    /// Open `{`/`[` depth. The links array's elements are the tokens
    /// found exactly at `links_depth`.
    depth: usize,
    /// The depth inside the `"links"` array once it opened, else 0.
    links_depth: usize,
    /// Where the document grammar stands ([`DocPos`]).
    pos: DocPos,
    /// What the links array's element level expects next ([`ElementPos`]).
    epos: ElementPos,
    /// The top-level object's closing `}` was read — the document is
    /// complete; only whitespace may follow.
    sealed: bool,
    /// A token did not fit the export shape.
    surprise: bool,
    /// Offset, in the coordinates `feed` reports, where the still-open
    /// element began.
    element_start: Option<usize>,
}

impl ElementScan {
    fn new() -> Self {
        ElementScan {
            in_string: false,
            escaped: false,
            key: Vec::new(),
            key_collect: false,
            depth: 0,
            links_depth: 0,
            pos: DocPos::Start,
            epos: ElementPos::Open,
            sealed: false,
            surprise: false,
            element_start: None,
        }
    }

    /// The cursor sits between elements of the links array.
    fn at_element_level(&self) -> bool {
        self.pos == DocPos::Links && self.depth == self.links_depth
    }

    /// The cursor sits inside an open element — its own braces or
    /// deeper — where every token is content.
    fn inside_element(&self) -> bool {
        self.pos == DocPos::Links && self.depth > self.links_depth
    }

    /// The open string's raw bytes (escapes included) still matter: it
    /// sits where the `"links"` key is due and could yet spell it. The
    /// longest spelling of `links` — each letter as a `\uXXXX` escape — is
    /// [`MAX_KEY_SPELLING`] bytes; past that it cannot, and the rest is
    /// skippable.
    fn collecting(&self) -> bool {
        self.key_collect && self.key.len() <= MAX_KEY_SPELLING
    }

    /// Scan `buf` — bytes appended to the carried remainder that `base`
    /// counts — and report each complete element's `(start, end)` byte
    /// range in the carried buffer's coordinates.
    fn feed(&mut self, buf: &[u8], base: usize, out: &mut impl FnMut(usize, usize)) {
        let mut i = 0;
        while i < buf.len() {
            if self.surprise {
                return;
            }
            if self.in_string {
                if self.escaped {
                    self.escaped = false;
                    if self.collecting() {
                        self.key.push(buf[i]);
                    }
                    i += 1;
                    continue;
                }
                if self.collecting() {
                    match buf[i] {
                        b'\\' => {
                            self.escaped = true;
                            self.key.push(b'\\');
                        }
                        b'"' => {
                            self.in_string = false;
                            self.string_closed();
                        }
                        b => self.key.push(b),
                    }
                    i += 1;
                    continue;
                }
                match memchr::memchr2(b'"', b'\\', &buf[i..]) {
                    Some(off) => {
                        i += off;
                        if buf[i] == b'\\' {
                            self.escaped = true;
                        } else {
                            self.in_string = false;
                            self.string_closed();
                        }
                        i += 1;
                    }
                    None => return,
                }
                continue;
            }
            if self.sealed {
                // Past the closing `}` only whitespace may follow.
                if !matches!(buf[i], b' ' | b'\t' | b'\n' | b'\r') {
                    self.sealed = false;
                    self.surprise = true;
                    return;
                }
                i += 1;
                continue;
            }
            match buf[i] {
                b'"' => self.quote(),
                b'{' | b'[' => self.open(buf[i], base + i),
                b'}' | b']' => self.close(buf[i], base + i, out),
                b':' => self.colon(),
                b',' => self.comma(),
                b' ' | b'\t' | b'\n' | b'\r' => {}
                _ => self.other(),
            }
            i += 1;
        }
    }

    /// A `"` opens a string where one is legal: the document's member
    /// key ([`DocPos::LinksKey`]) or anywhere inside an element. Any
    /// other position — an element that is not an object, a member
    /// after `links` — does not fit.
    fn quote(&mut self) {
        self.in_string = true;
        self.escaped = false;
        self.key.clear();
        self.key_collect = self.pos == DocPos::LinksKey;
        if !self.key_collect && !self.inside_element() {
            self.surprise = true;
        }
    }

    fn open(&mut self, b: u8, at: usize) {
        match self.pos {
            DocPos::Start => {
                if b == b'{' {
                    self.pos = DocPos::LinksKey;
                } else {
                    self.surprise = true;
                }
            }
            DocPos::LinksArray => {
                if b == b'[' {
                    // Elements of this array are found at `links_depth`.
                    self.links_depth = self.depth + 1;
                    self.pos = DocPos::Links;
                    self.epos = ElementPos::Open;
                } else {
                    self.surprise = true;
                }
            }
            DocPos::Links if self.at_element_level() => {
                if b == b'{' && matches!(self.epos, ElementPos::Open | ElementPos::Comma) {
                    self.element_start = Some(at);
                    self.epos = ElementPos::Element;
                } else {
                    // A nested array cannot be a link.
                    self.surprise = true;
                }
            }
            DocPos::Links => {} // a `{` or `[` inside an element is content
            _ => self.surprise = true,
        }
        self.depth += 1;
    }

    fn close(&mut self, b: u8, at: usize, out: &mut impl FnMut(usize, usize)) {
        match self.pos {
            DocPos::Links if self.at_element_level() => {
                // A closer at the array's own level ends it: `]` where an
                // element or the array's end was due. `]` right after `,`
                // is a trailing comma; `}` here never fits.
                if b == b']' && matches!(self.epos, ElementPos::Open | ElementPos::Element) {
                    self.pos = DocPos::Close;
                } else {
                    self.surprise = true;
                }
            }
            DocPos::Links if self.depth == self.links_depth + 1 => {
                // The closer that returns to the array's level is the open
                // element's own — whichever bracket it is; a wrong one just
                // leaves malformed bytes for the worker's serde to report.
                match self.element_start.take() {
                    Some(start) => out(start, at + 1),
                    None => self.surprise = true,
                }
            }
            DocPos::Links => {} // a closer inside an element's nested value
            DocPos::Close => {
                if b == b'}' {
                    self.sealed = true;
                    self.pos = DocPos::Sealed;
                } else {
                    self.surprise = true;
                }
            }
            _ => self.surprise = true,
        }
        self.depth = self.depth.saturating_sub(1);
    }

    fn colon(&mut self) {
        match self.pos {
            DocPos::LinksColon => self.pos = DocPos::LinksArray,
            DocPos::Links if self.inside_element() => {} // a member's `:` in an element
            _ => self.surprise = true,
        }
    }

    fn comma(&mut self) {
        match self.pos {
            DocPos::Links if self.at_element_level() => {
                if self.epos == ElementPos::Element {
                    self.epos = ElementPos::Comma;
                } else {
                    // `[,` or `,,`.
                    self.surprise = true;
                }
            }
            DocPos::Links => {} // a `,` inside an element is content
            // A `,` anywhere else — a member before or after `links` —
            // does not fit the one-member document.
            _ => self.surprise = true,
        }
    }

    fn other(&mut self) {
        if !self.inside_element() {
            // A bare scalar is legal only inside an element — `"links":
            // 5`, an element that is a number, a member's value after
            // `links` never fit.
            self.surprise = true;
        }
    }

    fn string_closed(&mut self) {
        if self.pos == DocPos::LinksKey {
            if key_spells_links(&self.key) {
                self.pos = DocPos::LinksColon;
            } else {
                // A member other than `links` does not fit.
                self.surprise = true;
            }
        }
    }
}

/// One worker's share of the export file: raw JSON `bytes` and the
/// `(start, end)` byte range of each `"links"` element inside them.
struct LinkSegment {
    bytes: Vec<u8>,
    elements: Vec<(u32, u32)>,
}

/// The raw bytes one import segment carries. ~13k links apiece, small
/// enough that tens of segments in flight stay under half a gigabyte.
const IMPORT_SEGMENT_BYTES: u64 = 8 << 20;

/// Walk the export file in [`IMPORT_SEGMENT_BYTES`]-sized reads, scan
/// each for complete elements of the `"links"` array and hand the file
/// bytes plus their element ranges to `sink` as one segment. The bytes
/// after the last complete element — separators, or an element still
/// open — carry into the next segment, so a link can straddle a read
/// boundary.
///
/// The returned [`ElementScan`] tells the caller whether the document is
/// a whole export: `sealed`, or a `surprise` / unfinished file, which
/// the import refuses — and how many segments were sent, so the loader
/// can notice one lost to a dead worker. `Err` on I/O failure or a
/// closed `sink`.
fn segment_elements(
    mut reader: impl std::io::Read,
    sink: std::sync::mpsc::SyncSender<LinkSegment>,
) -> Result<(ElementScan, u64), Error> {
    use std::io::Read;
    let mut scan = ElementScan::new();
    // `bytes` is the carried remainder plus what this read appended; an
    // element larger than a whole read simply grows it.
    let mut bytes: Vec<u8> = Vec::new();
    let mut sent = 0u64;
    loop {
        let base = bytes.len();
        let got = (&mut reader)
            .take(IMPORT_SEGMENT_BYTES)
            .read_to_end(&mut bytes)
            .map_err(|e| anyhow!("Perspective import: failed to read the export file: {}", e))?;
        let mut ranges = Vec::new();
        let mut too_far = false;
        scan.feed(
            &bytes[base..],
            base,
            &mut |start, end| match element_range(start, end) {
                Some(range) => ranges.push(range),
                None => too_far = true,
            },
        );
        if too_far {
            // A truncated offset would be a reversed or wrong range: refuse the file.
            return Err(import_refused!(
                "Perspective import: a link element reaches past 4 GiB of one read"
            ));
        }
        let carry_from = scan.element_start.unwrap_or(bytes.len());
        if !ranges.is_empty() {
            let segment = std::mem::take(&mut bytes);
            bytes = segment[carry_from..].to_vec();
            scan.element_start = scan.element_start.map(|_| 0);
            if sink
                .send(LinkSegment {
                    bytes: segment,
                    elements: ranges,
                })
                .is_err()
            {
                return Err(anyhow!("Perspective import: the load stopped early"));
            }
            sent += 1;
        } else {
            bytes.drain(..carry_from);
            scan.element_start = scan.element_start.map(|_| 0);
        }
        if scan.surprise || got < IMPORT_SEGMENT_BYTES as usize {
            return Ok((scan, sent));
        }
    }
}

fn open_import_file(path: &std::path::Path) -> Result<std::io::BufReader<std::fs::File>, Error> {
    let file = std::fs::File::open(path)
        .map_err(|e| anyhow!("Failed to open perspective import file {:?}: {}", path, e))?;
    Ok(std::io::BufReader::with_capacity(1 << 20, file))
}

/// The distinct `(did:key, anchor)` pairs of an export file whose signature holds: the signers
/// whose logs the import reads before it judges the links
/// ([`crate::identity::resolver::Resolver::read_import_signers`]). Streams the file as the load
/// does, and checks one signature per pair. An element that does not parse is left to the load,
/// which refuses the file.
pub fn import_file_signers(path: &std::path::Path) -> Result<Vec<(String, Option<u64>)>, Error> {
    /// What names an element's signer, read without building the link.
    #[derive(serde::Deserialize)]
    struct Signed {
        author: String,
        proof: Anchored,
    }
    #[derive(serde::Deserialize)]
    struct Anchored {
        anchor: Option<u64>,
    }

    let file = open_import_file(path)?;
    let (seg_tx, seg_rx) = std::sync::mpsc::sync_channel::<LinkSegment>(1);
    std::thread::scope(|scope| {
        let scanner = scope.spawn(move || segment_elements(file, seg_tx));
        let mut found = HashSet::new();
        for segment in seg_rx {
            for &(start, end) in &segment.elements {
                let element = &segment.bytes[start as usize..end as usize];
                let Ok(signed) = serde_json::from_slice::<Signed>(element) else {
                    continue;
                };
                if found.contains(&(signed.author, signed.proof.anchor)) {
                    continue;
                }
                let Ok(link) = serde_json::from_slice::<DecoratedLinkExpression>(element) else {
                    continue;
                };
                found.extend(crate::identity::signers_to_prepare(&[link.into()]));
            }
        }
        scanner
            .join()
            .map_err(|_| anyhow!("Perspective import: the file scanner panicked"))??;
        Ok(found.into_iter().collect())
    })
}

/// One worker's share of the load: per element, what the loader thread
/// does with it ([`ImportElement`]). The loader consumes segments as
/// they arrive — the import's checks are order-independent.
struct SegmentQuads {
    elements: Vec<ImportElement>,
}

/// What the loader thread does with one element of the file, in
/// [`ImportKind`]; `key` is the element's reifier dedup key
/// ([`reifier_with_key`]), `at` its byte offset for the refusals, and
/// `ends_key` — when the element is coverable (Shared under a
/// retractable predicate) — the hash of the [`EndsKey`] a tombstone
/// ending it would name: a file tombstone carrying the same key refuses
/// the file.
///
/// [`EndsKey`]: crate::perspectives::monotonic::EndsKey
struct ImportElement {
    key: u64,
    at: u32,
    ends_key: Option<u64>,
    kind: ImportKind,
}

/// How one element imports ([`ImportElement`]).
enum ImportKind {
    /// In the store's own metadata vocabulary: counted, never written.
    Skipped,
    /// A stored tombstone already ends it: counted, never written.
    Covered,
    /// New to the store and so far unique in the file: its bulk quads,
    /// the agent whose private store takes them (`None`: the shared store),
    /// the link itself for the refusals, and — when the link is a valid
    /// Shared tombstone — the hash of the [`EndsKey`] it names: a stored
    /// or in-file link under that key refuses the file.
    ///
    /// [`EndsKey`]: crate::perspectives::monotonic::EndsKey
    Bulk {
        link: Box<LinkExpression>,
        quads: Vec<Quad>,
        owner: Option<String>,
        names_key: Option<u64>,
        /// The members of the ready classes the link may change (see
        /// [`scope_index::import`](super::scope_index::import)).
        candidates: Vec<(ClassId, String)>,
    },
}

/// Parse a segment's elements — `ranges` are their byte ranges inside
/// `bytes` — and classify each for the loader ([`ImportKind`]).
/// `serde_json::from_slice` per element runs on every worker at once; the
/// signature verdict is computed only for a link that can bulk-load,
/// exactly as `write_link_quads_proof` computes it. `store` reads the
/// pre-load snapshot — the bulk loader's staged SSTs are invisible until
/// commit — so a reifier or a retracted link found here was written
/// before the file, never by it, and its presence refuses the file:
/// an import adds links that are new to the perspective, it never
/// merges or retracts. A `Local` link goes to the private store of the store's viewer, the
/// owner the import names, so that store is read too; with no viewer the file is refused.
/// `ends_keys` is [`stored_tombstone_keys`]'s set.
///
/// [`stored_tombstone_keys`]: crate::perspectives::monotonic::stored_tombstone_keys
fn build_segment_quads(
    store: &SparqlStore,
    ends_keys: &HashSet<u64>,
    signers: &ImportSigners,
    ready: &[ClassRule],
    segment: &LinkSegment,
) -> Result<SegmentQuads, Error> {
    let mut out = Vec::with_capacity(segment.elements.len());
    for &(start, end) in &segment.elements {
        let decorated: DecoratedLinkExpression =
            serde_json::from_slice(&segment.bytes[start as usize..end as usize]).map_err(|e| {
                import_refused!(
                    "Perspective import: malformed link at byte {}: {}",
                    start,
                    e
                )
            })?;
        let mut link = LinkExpression::from(decorated);
        let (reifier, key) = reifier_with_key(&link);
        let kind;
        let mut ends_key = None;
        if is_link_metadata(link.data.predicate.as_deref().unwrap_or("")) {
            kind = ImportKind::Skipped;
        } else {
            if link.status.is_none() {
                link.status = Some(LinkStatus::Shared);
            }
            // The link's own `EndsKey` when a valid tombstone could end
            // it — the in-file half of the tombstone check.
            ends_key = crate::perspectives::monotonic::coverable(&link).then(|| {
                crate::perspectives::monotonic::ends_key_hash(
                    &crate::perspectives::monotonic::ends_key_of(&link),
                )
            });
            // A file holds no owner of its `Local` links, and the signer of one need not
            // be the agent that stored it: the import names the owner ([`SparqlStore::view_for`]).
            let owner = if link.status == Some(LinkStatus::Local) {
                let Some(owner) = store.viewer.as_deref() else {
                    return Err(import_refused!(
                        "Perspective import: the link at byte {} is local, and the import names no owner for local links",
                        start
                    ));
                };
                Some(owner.to_string())
            } else {
                None
            };
            // `None` for a `Local` link whose owner has no private store yet.
            let private = owner.as_deref().and_then(|did| store.private.get(did));
            kind = if crate::perspectives::monotonic::ended_by_stored(ends_keys, &link) {
                ImportKind::Covered
            } else if crate::perspectives::monotonic::tombstone_ends_stored(store, &link)? {
                // A valid Shared tombstone ending a stored link would
                // retract, not add — the file is refused.
                return Err(import_refused!(
                    "Perspective import: the tombstone at byte {} ends a link the store already holds ({} -[{}]-> {} by {})",
                    start,
                    link.data.source,
                    link.data.predicate.as_deref().unwrap_or(""),
                    link.data.target,
                    link.author
                ));
            } else if match &private {
                Some(private) => holds_reifier(&private.store, &link)?,
                None => false,
            } {
                // A retry after a private commit may already hold this owner’s copy.
                ImportKind::Skipped
            } else if holds_reifier(&store.store, &link)? {
                // The reifier already stands in the store: the import
                // adds links, it does not re-assert stored ones.
                return Err(import_refused!(
                    "Perspective import: the link at byte {} repeats a reifier the store already holds ({} -[{}]-> {} by {} at {})",
                    start,
                    link.data.source,
                    link.data.predicate.as_deref().unwrap_or(""),
                    link.data.target,
                    link.author,
                    link.timestamp
                ));
            } else {
                let status = link.status.clone().unwrap();
                // Judged as `write_link_quads_proof` judges a link that arrives already
                // signed (never `own`), for a reifier the store does not hold: no stored
                // `valid` to keep, so no entry order is known. The signers were read before
                // the load; for a `Shared` link, a signer that reading got no answer for
                // leaves an unanchored link `cantCheck` ([`LinkExpression::check_imported`]),
                // for the periodic re-check to judge. The re-check reads no private store, so
                // a `Local` link is judged as a write judges it. The receipt is the
                // statement's, held or new, in the store that takes the link, and a new one
                // is loaded with the link.
                let held_at = match (&owner, &private) {
                    (None, _) => store.received_at(&link)?,
                    (Some(_), Some(private)) => private.received_at(&link)?,
                    (Some(_), None) => None,
                };
                let (received_at, receipt) = match held_at {
                    Some(held) => (Some(held), None),
                    None if link.signature_holds() => {
                        let now = chrono::Utc::now().timestamp_millis().max(0) as u64;
                        (Some(now), Some(receipt_quad(&link.proof, now)))
                    }
                    None => (None, None),
                };
                let checked = match owner {
                    Some(_) => link.check_entered(None, received_at),
                    None => link.check_imported(signers, received_at),
                };
                let judgement = Judgement {
                    valid: checked.verdict.counts(),
                    verdict: checked.verdict.stored(),
                    person: checked.person,
                    by_bot: checked.by_bot,
                    keep: false,
                };
                let graph = link_graph(judgement.valid);
                let mut write = link_quads(
                    &link,
                    reifier,
                    &status,
                    &judgement,
                    ProofWrite::Whole,
                    &graph,
                )?;
                write.quads.extend(receipt);
                let mut candidates = Vec::new();
                // The scope index covers the shared store.
                if owner.is_none() && !ready.is_empty() {
                    let (s, p, o) = make_direct_triple(&link);
                    link_candidates(&store.store, ready, &s, &p, &o, &mut candidates)?;
                }
                ImportKind::Bulk {
                    names_key: crate::perspectives::monotonic::named_ends_key(&link)
                        .map(|key| crate::perspectives::monotonic::ends_key_hash(&key)),
                    link: Box::new(link),
                    quads: write.quads,
                    owner,
                    candidates,
                }
            };
        }
        out.push(ImportElement {
            key,
            at: start,
            ends_key,
            kind,
        });
    }
    Ok(SegmentQuads { elements: out })
}

/// Consume one segment's elements as they arrive: bulk candidates whose
/// reifier key is new to the file go to the loader of their store; the refusal checks
/// run on the two key sets — `seen` for a repeated reifier, `coverable`
/// and `named` for a file tombstone ending a file link in either order.
#[allow(clippy::too_many_arguments)]
fn consume_segment(
    segment: SegmentQuads,
    seen: &mut HashSet<u64>,
    coverable: &mut HashSet<u64>,
    named: &mut HashMap<u64, String>,
    stats: &mut LinkImportStats,
    candidates: &mut Candidates,
    private: &mut private::PrivateLoads<'_, '_>,
    loader: &mut oxigraph::store::BulkLoader<'_>,
) -> Result<(), Error> {
    let mut quads: Vec<Result<Quad, Error>> = Vec::new();
    let mut owned: HashMap<String, Vec<Quad>> = HashMap::new();
    for element in segment.elements {
        if let Some(ends_key) = element.ends_key {
            if let Some(tombstone) = named.get(&ends_key) {
                return Err(import_refused!(
                    "Perspective import: the tombstone {tombstone} ends the link at byte {} — an import only adds links",
                    element.at
                ));
            }
            coverable.insert(ends_key);
        }
        match element.kind {
            ImportKind::Skipped => stats.skipped += 1,
            ImportKind::Covered => {
                // A covered link is a fact of the file like any other: twice in the file
                // refuses it, as a repeat of a link that would be written does.
                if !seen.insert(element.key) {
                    return Err(import_refused!(
                        "Perspective import: the link at byte {} repeats a reifier the file already used (a stored tombstone ends it)",
                        element.at
                    ));
                }
                stats.covered += 1
            }
            ImportKind::Bulk {
                link,
                quads: built,
                owner,
                names_key,
                candidates: link_candidates,
            } => {
                if !seen.insert(element.key) {
                    return Err(import_refused!(
                        "Perspective import: the link at byte {} repeats a reifier the file already used ({} -[{}]-> {} by {} at {})",
                        element.at,
                        link.data.source,
                        link.data.predicate.as_deref().unwrap_or(""),
                        link.data.target,
                        link.author,
                        link.timestamp
                    ));
                }
                if let Some(named_key) = names_key {
                    if coverable.contains(&named_key) {
                        return Err(import_refused!(
                            "Perspective import: the tombstone at byte {} ends a link the file also carries ({} -[{}]-> {} by {}) — an import only adds links",
                            element.at,
                            link.data.source,
                            link.data.predicate.as_deref().unwrap_or(""),
                            link.data.target,
                            link.author
                        ));
                    }
                    named.insert(
                        named_key,
                        format!(
                            "at byte {} ({} -[{}]-> {} by {})",
                            element.at,
                            link.data.source,
                            link.data.predicate.as_deref().unwrap_or(""),
                            link.data.target,
                            link.author
                        ),
                    );
                }
                for (class, member) in link_candidates {
                    candidates.entry(class).or_default().insert(member);
                }
                match owner {
                    Some(owner) => owned.entry(owner).or_default().extend(built),
                    None => quads.extend(built.into_iter().map(Ok)),
                }
                stats.imported += 1;
            }
        }
    }
    loader.load_ok_quads::<Error, Error>(quads)?;
    for (owner, quads) in owned {
        private.load(owner, quads)?;
    }
    Ok(())
}

impl SparqlStore {
    /// Create a new SparqlStore.
    ///
    /// If `data_path` is `Some`, opens a persistent RocksDB-backed store at that path.
    /// If `data_path` is `None`, creates an in-memory store (useful for tests).
    pub fn new(data_path: Option<&str>) -> Result<Self, Error> {
        let this = Self::open(data_path, None, MAX_TOTAL_WAL_BYTES)?;
        // The private stores a restart finds beside the shared one.
        for (did, dir) in this.private.on_disk() {
            match Self::open(
                Some(&dir.to_string_lossy()),
                Some(this.as_peer()),
                MAX_TOTAL_WAL_BYTES,
            ) {
                Ok(store) => this.private.insert(&did, store),
                Err(e) => log::error!("Skipping private store {:?}: {}", dir, e),
            }
        }
        Ok(this)
    }

    fn as_peer(&self) -> Peer {
        Peer {
            store: self.store.clone(),
            writes: self.writes.clone(),
            write_log: self.write_log.clone(),
        }
    }

    /// Open the store under `data_path` (in memory without one), its write-ahead log bounded
    /// by `max_total_wal_size`. A private store is opened with the `peer` it sits beside.
    // The web executor has no RocksDB store, so the bound has no use there.
    #[cfg_attr(target_arch = "wasm32", allow(unused_variables))]
    fn open(
        data_path: Option<&str>,
        peer: Option<Peer>,
        max_total_wal_size: u64,
    ) -> Result<Self, Error> {
        let private_dir = data_path.map(std::path::PathBuf::from);
        let (held, store_dir) = match data_path {
            #[cfg(not(target_arch = "wasm32"))]
            Some(path) => {
                let store_path = std::path::PathBuf::from(path).join("sparql_store");
                let version = store_path.join("AD4M_FORMAT");
                let existing = store_path.try_exists()?;
                std::fs::create_dir_all(&store_path).map_err(|e| {
                    anyhow!(
                        "Failed to create SPARQL store directory {:?}: {}",
                        store_path,
                        e
                    )
                })?;
                if existing
                    && std::fs::read_dir(&store_path)?
                        .next()
                        .transpose()?
                        .is_some()
                {
                    if std::fs::read_to_string(&version).ok().as_deref() != Some("3") {
                        return Err(anyhow!("Missing or incompatible SPARQL store format at {:?}; export with the old executor and import into a new data directory",store_path));
                    }
                } else {
                    std::fs::write(version, "3")?;
                }
                let sst_count = sst_file_count(&store_path).map_err(|e| {
                    anyhow!(
                        "Failed to read SPARQL store directory {:?}: {}",
                        store_path,
                        e
                    )
                })?;
                let derived = table_cache_files(sst_count);
                let soft = soft_nofile_limit();
                let budget = TableCachePool::process();
                // Claim inside the retry. An attempt that never opens a store
                // returns its claim before sleeping, so the pool does not count
                // it. A store that did open returns its claim only after RocksDB
                // has closed it ([`HeldStore`]): a same-path re-open that claims
                // during that close still sees the old extra and may get less
                // than `derived`. It keeps that allowance until the next open.
                let mut delay = 1;
                let (store, grant) = loop {
                    let grant = budget.claim(derived, soft);
                    match Store::open_with_options(
                        &store_path,
                        StoreOptions::default()
                            .with_max_open_files(grant.allowance())
                            .with_max_total_wal_size(max_total_wal_size),
                    ) {
                        Ok(store) => break (store, grant),
                        Err(e)
                            if delay <= 512
                                && e.to_string().contains("lock hold by current process") =>
                        {
                            drop(grant);
                            std::thread::sleep(std::time::Duration::from_millis(delay));
                            delay *= 2;
                        }
                        Err(e) => {
                            return Err(anyhow!(
                                "Failed to open persistent SPARQL store at {:?}: {}",
                                store_path,
                                e
                            ))
                        }
                    }
                };
                let allowance = grant.allowance();
                if allowance < derived {
                    let pool = table_cache_extra_pool(soft);
                    let held = grant
                        .pool
                        .extras
                        .load(Ordering::Acquire)
                        .saturating_sub(grant.extra);
                    let limit = match soft {
                        Some(n) => n.to_string(),
                        None => "unreadable".to_string(),
                    };
                    log::info!(
                        "SPARQL store table cache at {allowance} instead of {derived} ({sst_count} SST files, soft fd limit {limit}, pool {pool}, {held} already granted)"
                    );
                }
                log::info!(
                    "Opening persistent SPARQL store at {:?} ({} SST files, max_open_files {})",
                    store_path,
                    sst_count,
                    allowance
                );
                (HeldStore::new(store, grant), Some(Arc::from(store_path)))
            }
            #[cfg(target_arch = "wasm32")]
            Some(path) => {
                return Err(anyhow!(
                    "A persistent SPARQL store is not available in the web executor (path {})",
                    path
                ))
            }
            None => (HeldStore::new(Store::new()?, TableCacheGrant::none()), None),
        };
        let scope_index = Arc::new(ScopeIndex::open(&held)?);
        let default_path = private_dir
            .as_ref()
            .map(|dir| dir.join("include-unverified"));
        let enabled = match &default_path {
            Some(path) => path.try_exists()?,
            None => false,
        };
        let this = SparqlStore {
            default_path,
            include_default: Arc::new(std::sync::atomic::AtomicBool::new(enabled)),
            store: Arc::new(held),
            writer: Arc::new(Mutex::new(())),
            scope_index,
            type_epoch: Default::default(),
            rebuild_all_owed: Default::default(),
            type_pending: Default::default(),
            type_rebuild_active: Default::default(),
            store_dir,
            type_rules: Arc::new(std::sync::RwLock::new(Arc::new(TypeRules::default()))),
            private: Arc::new(private::PrivateStores::new(
                private_dir.as_deref().filter(|_| peer.is_none()),
            )),
            viewer: None,
            unadmitted: false,
            private_only: false,
            _open: Arc::new(crate::metrics::OpenStore::open()),
            writes: peer
                .as_ref()
                .map(|p| p.writes.clone())
                .unwrap_or_else(|| Arc::new(tokio::sync::watch::Sender::new(0))),
            link_counts: Default::default(),
            write_log: peer
                .as_ref()
                .map(|p| p.write_log.clone())
                .unwrap_or_else(|| Arc::new(Mutex::new(WriteLog::default()))),
            peer,
            #[cfg(test)]
            query_log: Arc::new(Mutex::new(Vec::new())),
            #[cfg(test)]
            query_rows: Arc::new(Mutex::new(Vec::new())),
            #[cfg(test)]
            link_scans: Arc::new(std::sync::atomic::AtomicUsize::new(0)),
            #[cfg(test)]
            link_source_reads: Arc::new(Mutex::new(Vec::new())),
        };
        // Builds a restart interrupted go on from their marks.
        for rule in this.scope_index.unfinished(&this.store)? {
            this.spawn_scope_build(rule);
        }
        Ok(this)
    }

    /// After a bulk load: each segment's load wrote its own SST files, so a store opened small
    /// (a new perspective, a new private store) can now hold far more than its table cache.
    /// Size the cache from them before the index step and the type rebuild read every imported
    /// subject. An in-memory store has no files.
    fn widen_table_cache(&self) {
        #[cfg(not(target_arch = "wasm32"))]
        if let Some(dir) = self.store_dir.as_deref() {
            match self.store.widen_table_cache(dir, soft_nofile_limit()) {
                Ok(n) => log::info!(
                    "Perspective import: table cache at max_open_files {n} ({})",
                    dir.display()
                ),
                Err(e) => log::warn!(
                    "Perspective import: table cache of {} not widened: {e}",
                    dir.display()
                ),
            }
        }
    }

    /// Update the scope index for `diff` in `tx` and commit. The caller holds
    /// the writer lock. After the commit, head removals go to the compactor.
    fn commit_indexed(
        &self,
        mut tx: Transaction<'_>,
        diff: &VerifiedDiff,
    ) -> Result<Vec<ScopeDelta>, Error> {
        let deltas = if self.scope_index.enabled() {
            self.scope_index.rules().apply(&self.store, &mut tx, diff)?
        } else {
            Vec::new()
        };
        #[cfg(test)]
        if FAIL_INDEX_COMMIT.with(|f| f.replace(false)) {
            return Err(anyhow!("injected index commit failure"));
        }
        if diff.triples.iter().any(|(_, p, o)| {
            super::perspective_instance::shape_fact(
                p.as_str(),
                match o {
                    Term::NamedNode(n) => n.as_str(),
                    _ => "",
                },
            )
        }) {
            self.invalidate_types();
        }
        #[cfg(test)]
        IN_INDEX_COMMIT.with(|hook| {
            if let Some(observe) = hook.borrow_mut().take() {
                observe(self);
            }
        });
        tx.commit()?;
        if deltas
            .iter()
            .any(|d| d.change == super::scope_index::writer::ScopeChange::Removed)
        {
            self.scope_index.compactor.note(&self.store, &deltas);
        }
        Ok(deltas)
    }

    /// Index the class of `shape` when it has a flag (see
    /// [`ClassRule::from_shape`]) and the index can answer its queries (see
    /// [`index_serves`](super::model_query::index_path::index_serves)): a
    /// shape whose queries always go to SPARQL gets no index to build and keep.
    /// A class seen for the first time, or with another flag than before, gets
    /// a build in the background; until it ends, queries of the class use the
    /// SPARQL path. A class that is not ready and has no build waiting or
    /// running (its build failed) gets a new one. Returns the rule.
    pub fn scope_index_ensure(&self, shape: &ModelShape) -> Result<Option<ClassRule>, Error> {
        if !ClassRule::from_shape(shape)
            .is_some_and(|rule| super::model_query::index_path::index_serves(shape, &rule))
        {
            return Ok(None);
        }
        let Some((rule, _)) = self.scope_index_register(shape)? else {
            return Ok(None);
        };
        if self.scope_index.readiness(&rule) == Readiness::Building {
            self.spawn_scope_build(rule.clone());
        }
        Ok(Some(rule))
    }

    /// Put the rule of `shape` into the index, not ready, with a new build
    /// mark, unless the index holds that rule already. Returns the rule and
    /// whether it is new. Starts no build.
    pub(crate) fn scope_index_register(
        &self,
        shape: &ModelShape,
    ) -> Result<Option<(ClassRule, bool)>, Error> {
        let Some(rule) = ClassRule::from_shape(shape) else {
            return Ok(None);
        };
        if !self.scope_index.enabled() {
            return Ok(None);
        }
        if self.scope_index.rules().get(rule.id) == Some(&rule) {
            return Ok(Some((rule, false)));
        }
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        if self.scope_index.rules().get(rule.id) == Some(&rule) {
            return Ok(Some((rule, false)));
        }
        let mut tx = self.store.start_transaction()?;
        build::write_mark(
            &mut tx,
            &BuildMark {
                rule: rule.clone(),
                state: BuildState::Building {
                    phase: 0,
                    cursor: Vec::new(),
                },
            },
        );
        tx.commit()?;
        // Under the lock: every write from now on indexes the class.
        self.scope_index.install(rule.clone());
        Ok(Some((rule, true)))
    }

    /// Queue `rule`'s build, unless it waits or runs already. One worker
    /// thread per store runs the queued builds one after another.
    fn spawn_scope_build(&self, rule: ClassRule) {
        let start_worker = match self.scope_index.builds.lock() {
            Ok(mut builds) => builds.push(rule),
            Err(_) => return,
        };
        if !start_worker {
            return;
        }
        let store = Arc::downgrade(&self.store);
        let writer = self.writer.clone();
        let index = self.scope_index.clone();
        let spawned = std::thread::Builder::new()
            .name("scope-index-build".into())
            .spawn(move || loop {
                let next = match index.builds.lock() {
                    Ok(mut builds) => builds.take_next(),
                    Err(_) => None,
                };
                let Some(rule) = next else { break };
                // Phase 1's snapshot, kept across the calls of this build.
                let mut run = build::BuildRun::default();
                let began = Instant::now();
                let mut calls = 0usize;
                log::info!("Scope index: build of {} started", rule.class);
                loop {
                    calls += 1;
                    // `store` is a [`HeldStore`]: this batch keeps the
                    // table-cache grant until it drops the database. A closed
                    // perspective fails the upgrade and the build stops.
                    let Some(store) = store.upgrade() else { break };
                    // A few batches per hold of the store, so a closed
                    // perspective's store is not kept open by its build.
                    match build::build_class_in(
                        &store,
                        &writer,
                        &index,
                        &rule,
                        Some(16),
                        build::BatchLimits::default(),
                        &mut run,
                    ) {
                        Ok(BuildProgress::Paused) => continue,
                        Ok(end) => {
                            log::info!(
                                "Scope index: build of {} ended ({end:?}) after {:.1} s, {calls} calls of 16 batches",
                                rule.class,
                                began.elapsed().as_secs_f64()
                            );
                            break;
                        }
                        Err(e) => {
                            log::error!("Scope index: build of {} failed: {e}", rule.class);
                            if let Ok(mut builds)=index.builds.lock(){builds.failed(rule.clone());}
                            break;
                        }
                    }
                }
            });
        if spawned.is_err() {
            if let Ok(mut builds) = self.scope_index.builds.lock() {
                builds.abandon();
            }
        }
    }

    /// Whether `rule`'s build waits or runs.
    #[cfg(test)]
    pub(crate) fn scope_index_build_queued(&self, rule: &ClassRule) -> bool {
        self.scope_index
            .builds
            .lock()
            .map(|builds| builds.contains(rule))
            .unwrap_or(false)
    }

    /// Run `rule`'s build on this thread with other batch limits.
    #[cfg(test)]
    pub(crate) fn scope_index_build_limited(
        &self,
        rule: &ClassRule,
        batches: Option<usize>,
        limits: build::BatchLimits,
    ) -> Result<BuildProgress, Error> {
        build::build_class_with(
            &self.store,
            &self.writer,
            &self.scope_index,
            rule,
            batches,
            limits,
        )
    }

    /// Run at most `batches` batches of `rule`'s build on this thread, with
    /// `run` kept across calls as the worker keeps it.
    #[cfg(test)]
    pub(crate) fn scope_index_build_run(
        &self,
        rule: &ClassRule,
        batches: Option<usize>,
        limits: build::BatchLimits,
        run: &mut build::BuildRun,
    ) -> Result<BuildProgress, Error> {
        build::build_class_in(
            &self.store,
            &self.writer,
            &self.scope_index,
            rule,
            batches,
            limits,
            run,
        )
    }

    /// Whether this is the first time `rule`'s class is seen with members
    /// whose flag time is not canonical (see [`ScopeIndex::first_noncanonical`]).
    pub(crate) fn scope_index_first_noncanonical(&self, rule: &ClassRule) -> bool {
        self.scope_index.first_noncanonical(rule)
    }

    /// Run `rule`'s build to the end on this thread (tests and tools).
    pub fn scope_index_build_now(&self, rule: &ClassRule) -> Result<BuildProgress, Error> {
        build::build_class(&self.store, &self.writer, &self.scope_index, rule, None)
    }

    /// Run at most `batches` batches of `rule`'s build on this thread.
    #[cfg(test)]
    pub(crate) fn scope_index_build_batches(
        &self,
        rule: &ClassRule,
        batches: usize,
    ) -> Result<BuildProgress, Error> {
        build::build_class(
            &self.store,
            &self.writer,
            &self.scope_index,
            rule,
            Some(batches),
        )
    }

    /// Whether queries of `rule`'s class can read the scope index.
    pub fn scope_index_readiness(&self, rule: &ClassRule) -> Readiness {
        self.scope_index.readiness(rule)
    }

    /// The rule the index holds for `class`, if any.
    pub fn scope_index_rule(&self, class: &str) -> Option<ClassRule> {
        self.scope_index
            .rules()
            .get(super::scope_index::ClassId::of(class))
            .cloned()
    }

    /// The scope index's rule epoch: raised each time a rule is installed.
    pub(crate) fn scope_index_epoch(&self) -> Option<u64> {
        self.scope_index.epoch()
    }

    /// A reader of the scope index.
    pub fn scope_reader(&self) -> ScopeReader<'_> {
        ScopeReader::new(&self.store)
    }

    /// The Oxigraph store, for tests that read the auxiliary space.
    #[cfg(test)]
    pub(crate) fn raw_store(&self) -> &Store {
        &self.store
    }

    /// The compactor of this store's scope index.
    #[cfg(test)]
    pub(crate) fn scope_compactor(&self) -> Arc<super::scope_index::compact::Compactor> {
        self.scope_index.compactor.clone()
    }

    /// The rules the type index uses now.
    pub(crate) fn invalidate_types(&self) -> u64 {
        let mut state = self.type_epoch.lock().unwrap();
        state.generation += 1;
        state.dirt = TypeDirt::All;
        state.version += 1;
        state.generation
    }

    /// The private store of the viewer of this handle, when there is one open: its derived
    /// graphs join the shared store's in a read, so its dirt counts with the shared store's.
    fn viewer_store(&self) -> Option<SparqlStore> {
        self.private.get(self.viewer.as_deref()?)
    }

    #[cfg(test)]
    pub(crate) fn types_dirty(&self) -> bool {
        self.type_dirt().any
    }

    /// Whether `class`'s index rows are being rebuilt: a query on it tests the links
    /// structurally. A class the dirt does not name keeps the index path. A read of the
    /// overlay reads the derived graphs of two stores, so a class is dirty for it when it is
    /// dirty in either: the shared store or the viewer's private store.
    pub(crate) fn class_dirty(&self, class: &str) -> bool {
        self.own_class_dirty(class)
            || self
                .viewer_store()
                .is_some_and(|private| private.own_class_dirty(class))
    }

    fn own_class_dirty(&self, class: &str) -> bool {
        match &self.type_epoch.lock().unwrap().dirt {
            TypeDirt::Clean => false,
            TypeDirt::All => true,
            TypeDirt::Classes(classes) => classes.contains(class),
        }
    }

    /// The dirt a reader must respect, in one lock read per store: `any` when any class's
    /// index rows can be stale, the per-class set when the dirt is per class, and the dirt's
    /// version. Two snapshots differ exactly when the dirt moved or was rewritten between
    /// them: the version moves on every dirt write, so a rebuild's `All` → `Clean`
    /// round trip still invalidates a read that crossed the cleared graphs. The snapshot
    /// joins the dirt of the shared store and of the viewer's private store: every class
    /// either marks is stale for the read, and `All` in one is `All` for it.
    pub(crate) fn type_dirt(&self) -> DirtSnapshot {
        let own = self.own_type_dirt();
        match self.viewer_store() {
            Some(private) => own.join(private.own_type_dirt()),
            None => own,
        }
    }

    fn own_type_dirt(&self) -> DirtSnapshot {
        let state = self.type_epoch.lock().unwrap_or_else(|e| e.into_inner());
        DirtSnapshot {
            any: state.dirt != TypeDirt::Clean,
            classes: match &state.dirt {
                TypeDirt::Classes(classes) => Some(classes.clone()),
                _ => None,
            },
            version: (state.version, 0),
        }
    }

    /// Narrow the dirt to the classes the rebuild in flight recomputes. `Classes` replaces
    /// whatever was marked: the diff names every class whose rows can be stale.
    fn mark_classes_dirty(&self, classes: BTreeSet<String>) {
        let mut state = self.type_epoch.lock().unwrap();
        state.dirt = if classes.is_empty() {
            TypeDirt::Clean
        } else {
            TypeDirt::Classes(classes)
        };
        state.version += 1;
    }

    /// Whether the index is owed work no write is scheduled to run: a failed scoped
    /// rebuild's pending set, an owed rebuild of every derived graph, or dirt still
    /// marked — what an unchanged `register_shapes` retries rather than leave it
    /// waiting for the next real change.
    pub(crate) fn type_index_owed(&self) -> bool {
        self.own_type_index_owed()
            || self
                .private
                .all()
                .iter()
                .any(SparqlStore::own_type_index_owed)
    }

    fn own_type_index_owed(&self) -> bool {
        !self
            .type_pending
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .is_empty()
            || self.type_epoch.lock().unwrap().dirt != TypeDirt::Clean
            || self
                .rebuild_all_owed
                .load(std::sync::atomic::Ordering::Relaxed)
    }

    /// The scoped type-index rebuild holds the writer lock now
    /// ([`Self::type_rebuild_active`]). While it does, what
    /// [`Self::type_index_owed`] reports — the pending set and the marked
    /// dirt — is what that rebuild is already paying.
    pub(crate) fn type_rebuild_in_flight(&self) -> bool {
        self.type_rebuild_active
            .load(std::sync::atomic::Ordering::Acquire)
    }

    pub(crate) fn publish_types(
        &self,
        generation: u64,
        rules: Result<TypeRules, Error>,
    ) -> Result<(), Error> {
        let rules = rules?;
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        if self.type_epoch.lock().unwrap().generation != generation {
            return Ok(());
        }
        self.install_rules_locked(rules)?;
        let mut state = self.type_epoch.lock().unwrap();
        if state.generation == generation {
            state.dirt = TypeDirt::Clean;
            state.version += 1;
        }
        Ok(())
    }

    pub(crate) fn type_rules(&self) -> Arc<TypeRules> {
        self.type_rules
            .read()
            .unwrap_or_else(|e| e.into_inner())
            .clone()
    }

    /// Give the type index new rules (a shape was added or changed) and recompute the classes
    /// of the subjects the change touches, in the shared store and then in every private store
    /// (each keeps its own derived graphs and its own debts). Returns how many `rdf:type`
    /// triples the rebuild of the shared store wrote: every one for a first install or the
    /// rebuild after a bulk import, only the diff's new rows for a shape change.
    pub fn set_type_rules(&self, rules: TypeRules) -> Result<usize, Error> {
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        let held = self.install_rules_locked(rules)?;
        let mut state = self.type_epoch.lock().unwrap();
        state.dirt = TypeDirt::Clean;
        state.version += 1;
        Ok(held)
    }

    fn install_rules_locked(&self, rules: TypeRules) -> Result<usize, Error> {
        let held = self.install_store_rules_locked(rules.clone())?;
        // A private store derives from its own links and the shared ones, into graphs of its
        // own, and keeps its own debts (the import it owes a rebuild for, the classes of a
        // failed scoped rebuild). Each one installs the rules in its own writer lock and
        // decides there what it owes, so no check made here can go stale before the install.
        // The shared store's hold of its writer lock is a rebuild's for as long as it takes.
        let privates = self.private.all();
        let _active = (!privates.is_empty()).then(|| SetWhileHeld::new(&self.type_rebuild_active));
        for private in privates {
            private.set_type_rules(rules.clone())?;
        }
        Ok(held)
    }

    /// [`Self::install_rules_locked`] for the derived graphs of this store alone. The caller
    /// holds the writer lock of this store. A private store reads the shared store as `peer`.
    fn install_store_rules_locked(&self, rules: TypeRules) -> Result<usize, Error> {
        let rebuild_owed = self
            .rebuild_all_owed
            .load(std::sync::atomic::Ordering::Relaxed);
        let old = self.type_rules();
        // What a scoped rebuild that did not finish still owes the index — a failed shape
        // write leaves the diff's classes pending, and the next install rebuilds them:
        // a retry of the same rules must not take the shortcut, and a diff of its own
        // joins with the set that is owed.
        let pending =
            std::mem::take(&mut *self.type_pending.lock().unwrap_or_else(|e| e.into_inner()));
        if !rebuild_owed && pending.is_empty() && *old == rules {
            return Ok(0);
        }
        let started = Instant::now();
        let full = rebuild_owed || *old == TypeRules::default();
        // One line per rebuild, either path: which ran, its reach, how long, how it ended.
        let mut scope = format!("{} classes", rules.classes.len());
        let result = (|| -> Result<usize, Error> {
            Ok(if full {
                // Every derived graph owes a full rebuild: the import marked the index dirty
                // before its load committed, and the mark and `rebuild_all_owed` stay until
                // this rebuild succeeds. So readers already test the links, and the graphs
                // may be cleared and written chunk by chunk: one transaction would slow every
                // read of the rebuild, and its commit, faster than linearly. The first
                // install of a stored store is the same shape again: every class's rows are
                // stale or absent, and the whole rebuild cleans the graphs — the pending set
                // `pending` was taken is covered by it.
                type_index::rebuild_committed(&self.store, self.peer_store(), &rules)?
            } else {
                // A shape change: only the types the diff reaches are rebuilt, in chunks, and
                // only they are marked dirty while it runs — a reader of any other class keeps
                // the index path. The pending classes join the diff: their rebuild is owed.
                let mut diff = type_index::rules_diff(&old, &rules);
                diff.classes.extend(pending.classes.iter().cloned());
                diff.abstracts.extend(pending.abstracts.iter().cloned());
                let touched = diff.touched_abstracts(&old, &rules);
                scope = format!(
                    "{} classes, {} abstracts",
                    diff.classes.len(),
                    touched.len()
                );
                let mut dirty = touched.clone();
                dirty.extend(diff.classes.iter().cloned());
                // Owed until the rebuild commits: on failure the next install gets
                // the attempt back as `pending`.
                *self.type_pending.lock().unwrap_or_else(|e| e.into_inner()) =
                    type_index::RulesDiff {
                        classes: diff.classes.clone(),
                        abstracts: touched,
                    };
                // The scoped rebuild's own writer hold is not a link write in flight:
                // the marker covers the mark and the rebuild both.
                let _active = SetWhileHeld::new(&self.type_rebuild_active);
                self.mark_classes_dirty(dirty);
                #[cfg(test)]
                TYPE_DIRT_MARK.with(|mark| {
                    if let Some(observe) = mark.borrow().as_ref() {
                        observe(self);
                    }
                });
                let held = type_index::rebuild_classes(
                    &self.store,
                    self.peer_store(),
                    &old,
                    &rules,
                    &diff,
                )?;
                *self.type_pending.lock().unwrap_or_else(|e| e.into_inner()) =
                    type_index::RulesDiff::default();
                held
            })
        })();
        let path = if full { "full" } else { "scoped" };
        let ms = started.elapsed().as_millis();
        let held = match result {
            Ok(held) => {
                log::info!(
                    "Type index: {path} rebuild of {scope} done in {ms} ms, {held} memberships"
                );
                held
            }
            Err(e) => {
                log::warn!("Type index: {path} rebuild of {scope} failed after {ms} ms: {e}");
                return Err(e);
            }
        };
        // Cleared under the writer lock, as the rules are published: an import that lands
        // after the lock is free sets the flag again, and the next install sees it.
        self.rebuild_all_owed
            .store(false, std::sync::atomic::Ordering::Relaxed);
        *self.type_rules.write().unwrap_or_else(|e| e.into_inner()) = Arc::new(rules);
        self.note_write(WriteDelta::Other);
        Ok(held)
    }

    /// The shared store beside this private store; `None` in the shared store.
    fn peer_store(&self) -> Option<&Store> {
        self.peer.as_ref().map(|p| &**p.store)
    }

    /// A handle on this perspective's stores that reads as `did`: the shared store together with
    /// the private store of `did`. A handle from [`Self::clone`] has no viewer and reads the
    /// shared store alone, as a background pass and the link language do.
    pub(crate) fn view_for(&self, did: &str) -> SparqlStore {
        SparqlStore {
            viewer: Some(Arc::from(did)),
            ..self.clone()
        }
    }

    /// A handle on the shared store alone: what a read of `linkStatus: shared`, a background
    /// pass and the link language see.
    pub(crate) fn shared_only(&self) -> SparqlStore {
        SparqlStore {
            viewer: None,
            private_only: false,
            ..self.clone()
        }
    }
    /// Schema and consensus must never inherit either a viewer or a widened read.
    pub(crate) fn admitted_shared(&self) -> Self {
        Self {
            unadmitted: false,
            ..self.shared_only()
        }
    }

    /// A handle that reads the links that are not admitted too, as part of the default graph:
    /// what a re-check, a removal and an export read. Every other handle reads the admitted
    /// links alone.
    pub(crate) fn with_unadmitted(&self) -> SparqlStore {
        SparqlStore {
            unadmitted: true,
            ..self.clone()
        }
    }

    /// A handle that reads the admitted links alone, in the same stores as
    /// this one: a query that sends `includeUnverified: false` on a handle
    /// already widened.
    pub(crate) fn admitted(&self) -> SparqlStore {
        SparqlStore {
            unadmitted: false,
            ..self.clone()
        }
    }

    /// Background computation has no caller and cannot inherit a query override.
    pub(super) fn processing_view(&self) -> Self {
        Self {
            unadmitted: self.include_unverified_by_default(),
            ..self.shared_only()
        }
    }

    pub(crate) fn include_unverified_by_default(&self) -> bool {
        self.include_default
            .load(std::sync::atomic::Ordering::Acquire)
    }

    pub(crate) fn set_include_unverified_by_default(&self, enabled: bool) -> Result<(), Error> {
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        if enabled == self.include_unverified_by_default() {
            return Ok(());
        }
        // The derived graphs keep both the admitted and the wide sets current at every write, so
        // the setting changes which set a read selects, not what a set holds: no rebuild.
        if let Some(path) = &self.default_path {
            if enabled {
                std::fs::File::create_new(path)?;
            } else {
                std::fs::remove_file(path)?;
            }
        }
        self.include_default
            .store(enabled, std::sync::atomic::Ordering::Release);
        self.note_write(WriteDelta::Other);
        Ok(())
    }

    pub(crate) fn reads_unadmitted(&self) -> bool {
        self.unadmitted
    }

    /// The handle a query's `linkStatus` selects: `shared` reads the shared store alone, `local`
    /// the viewer's private store alone. No status: this handle.
    pub(crate) fn for_query(&self, link_status: Option<&LinkStatus>) -> SparqlStore {
        match link_status {
            Some(LinkStatus::Shared) => self.shared_only(),
            Some(LinkStatus::Local) => self.private_only(),
            None => self.clone(),
        }
    }

    /// A handle that reads the viewer's private store alone, without the shared store: what a
    /// read of `linkStatus: local` sees.
    pub(crate) fn private_only(&self) -> SparqlStore {
        SparqlStore {
            private_only: true,
            ..self.clone()
        }
    }

    /// The graphs a read of links through this handle covers in each store it reads.
    fn read_graphs(&self) -> Vec<GraphNameRef<'static>> {
        let graphs = link_graphs();
        if self.unadmitted {
            graphs.to_vec()
        } else {
            graphs[..1].to_vec()
        }
    }

    /// The stores a read of links through this handle covers: the shared store (unless the
    /// handle is private only) and the viewer's private store.
    fn read_stores(&self) -> Vec<Arc<HeldStore>> {
        let mut stores = Vec::with_capacity(2);
        if !self.private_only {
            stores.push(self.store.clone());
        }
        stores.extend(self.view_private().map(|p| p.store.clone()));
        stores
    }

    /// Every agent that has a private store in this perspective.
    pub(crate) fn private_agents(&self) -> Vec<String> {
        self.private.agents()
    }

    /// The DID this handle reads as, if any.
    pub(crate) fn viewer(&self) -> Option<&str> {
        self.viewer.as_deref()
    }

    /// This store read as the one agent that has a private store here: a test that seeds the
    /// links of one author reads them back as that author. A handle with a viewer, and a store
    /// of no or of several private stores, is itself.
    #[cfg(test)]
    pub(crate) fn as_sole_private_owner(&self) -> SparqlStore {
        if self.viewer.is_some() {
            return self.clone();
        }
        match self.private.agents().as_slice() {
            [did] => self.view_for(did),
            _ => self.clone(),
        }
    }

    /// The private store `did` has open, itself and not read as a view.
    pub(crate) fn view_private_of(&self, did: &str) -> Option<SparqlStore> {
        self.private.get(did)
    }

    /// The private store a read of this handle adds to the shared store: the viewer's, when it
    /// holds a link.
    pub(crate) async fn link_counts(&self, stop: &EvalStop) -> Result<(u64, u64), Error> {
        let (held, shared) = self.store_counts(stop).await?;
        let local = match self.view_private() {
            Some(p) => p.store_counts(stop).await?.0,
            None => 0,
        };
        Ok((held + local, shared))
    }
    /// `(links, shared)`: how many links the store holds, and how many of them are Shared,
    /// as of the call or later. A count made after the last write is reused; otherwise one
    /// count runs on a blocking thread, one at a time per store, and the callers that waited
    /// for it take its result. The count ends when `stop` fires, and holds `stop`'s slot
    /// until it has ended.
    pub(crate) async fn store_counts(&self, stop: &EvalStop) -> Result<(u64, u64), Error> {
        let arrived = self.write_generation();
        let mut last = stop
            .race("link count", self.link_counts.clone().lock_owned())
            .await?;
        if let Some((counted_at, counts)) = *last {
            // Counted at `arrived` or later: every write before this call is in it.
            if counted_at >= arrived {
                return Ok(counts);
            }
        }
        let store = self.clone();
        let stop = stop.clone();
        crate::rt::spawn_blocking(move || {
            let generation = store.write_generation();
            let counts = store.count_links(&stop)?;
            *last = Some((generation, counts));
            Ok(counts)
        })
        .await?
    }

    /// The scan behind [`Self::link_counts`]: index scans over the status annotations,
    /// without a query. A link stated both Local and Shared counts as Shared, as a read
    /// takes it.
    fn count_links(&self, stop: &EvalStop) -> Result<(u64, u64), Error> {
        #[cfg(test)]
        self.count_link_scan();
        let status = NamedNodeRef::new_unchecked(ONT_STATUS);
        let shared_status = literal(status_str(&LinkStatus::Shared));
        let local_status = literal(status_str(&LinkStatus::Local));
        // One atomic load per row.
        let stopped = || stop.stopped_err("link count").map_or(Ok(()), Err);
        let mut shared = 0;
        for quad in self.store.quads_for_pattern(
            None,
            Some(status),
            Some(shared_status.as_ref().into()),
            Some(GraphNameRef::DefaultGraph),
        ) {
            quad?;
            shared += 1;
            stopped()?;
        }
        let mut local_only = 0;
        for quad in self.store.quads_for_pattern(
            None,
            Some(status),
            Some(local_status.as_ref().into()),
            Some(GraphNameRef::DefaultGraph),
        ) {
            let quad = quad?;
            stopped()?;
            if !self.store.contains(QuadRef::new(
                quad.subject.as_ref(),
                status,
                shared_status.as_ref(),
                GraphNameRef::DefaultGraph,
            ))? {
                local_only += 1;
            }
        }
        Ok((shared + local_only, shared))
    }

    fn view_private(&self) -> Option<SparqlStore> {
        let did = self.viewer.as_deref()?;
        self.private.get(did).filter(|p| {
            self.read_graphs().into_iter().any(|graph| {
                p.store
                    .quads_for_pattern(None, None, None, Some(graph))
                    .next()
                    .is_some()
            })
        })
    }

    /// The viewer's private store for the mount ledger reads. A store that
    /// holds only unadmitted links has no quad in the default graph, so
    /// `view_private` — which answers what a link read covers — passes it
    /// by; the ledger still has to look inside it.
    fn ledger_private(&self) -> Option<SparqlStore> {
        self.private.get(self.viewer.as_deref()?)
    }

    /// Whether the viewer of this handle has a private store holding a member of `class` (an
    /// `rdf:type` fact of its derived graph). Such a class does not read through the scope index,
    /// which lists shared members only.
    pub(crate) fn viewer_holds_class(&self, class: &str) -> bool {
        self.view_private().is_some_and(|p| {
            p.store
                .quads_for_pattern(
                    None,
                    Some(NamedNodeRef::new_unchecked(RDF_TYPE)),
                    Some(NamedNodeRef::new_unchecked(class).into()),
                    Some(GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(
                        type_index::ALL_GRAPH,
                    ))),
                )
                .next()
                .is_some()
        })
    }

    /// Whether the viewer of this handle has a private store holding a link out of `subject`
    /// (any predicate) in the graphs this handle reads. Such a subject's `Under` list in the
    /// scope index, which is made of shared links, may lack members the viewer's dataset has, and
    /// a holder check of a containment edge on it may pass only on the private links.
    pub(crate) fn viewer_holds_links_of(&self, subject: &str) -> bool {
        let Ok(subject) = NamedNode::new(subject) else {
            // Not an IRI: no link of the store has it as its subject.
            return false;
        };
        self.view_private().is_some_and(|p| {
            self.read_graphs().into_iter().any(|graph| {
                p.store
                    .quads_for_pattern(Some(subject.as_ref().into()), None, None, Some(graph))
                    .next()
                    .is_some()
            })
        })
    }

    /// Close every private store of this perspective and delete their directories (the
    /// perspective is removed). The shared store's directory is the caller's.
    pub fn discard_private_stores(&self) -> Result<(), Error> {
        self.private.close()
    }

    /// The private store of `did`, opened when it is not yet. The open reads the shared rules
    /// and registers the store while it holds the registry's write lock, and an install
    /// publishes the shared rules before it lists the private stores (`install_rules_locked`)
    /// under that lock's read side: an install whose rules this open missed lists, and so
    /// installs, the new store.
    fn private_for_write(&self, did: &str) -> Result<SparqlStore, Error> {
        self.private.get_or_open(did, |dir| {
            let store = Self::open(
                dir.map(|d| d.to_string_lossy()).as_deref(),
                Some(self.as_peer()),
                MAX_TOTAL_WAL_BYTES,
            )?;
            *store.type_rules.write().unwrap_or_else(|e| e.into_inner()) = self.type_rules();
            #[cfg(test)]
            PRIVATE_OPEN_READ_RULES.with(|hook| {
                if let Some(hook) = hook.borrow_mut().take() {
                    hook();
                }
            });
            Ok(store)
        })
    }

    /// The agent whose private store takes, and gives up, a `Local` link written through this
    /// handle: the viewer, which is the agent that stores it, whoever signed it (`author`).
    ///
    /// A handle with no viewer writes for no caller (a rebuild, a migration, a background
    /// write): the link is its signer's when that is an agent of this
    /// executor, and the main agent's otherwise. Before there is a main agent, the signer's.
    pub(crate) fn local_owner(&self, author: &str) -> String {
        if let Some(viewer) = self.viewer.as_deref() {
            return viewer.to_string();
        }
        if crate::identity::is_local_agent(author) {
            return author.to_string();
        }
        crate::agent::did_for_context(&crate::agent::AgentContext::main_agent())
            .unwrap_or_else(|_| author.to_string())
    }

    /// Whether the private store of the author of `link` holds it.
    fn private_holds(&self, link: &LinkExpression) -> Result<bool, Error> {
        match self.private.get(&link.author) {
            Some(private) => holds_reifier(&private.store, link),
            None => Ok(false),
        }
    }

    /// After a write of the shared store: work the derived graphs of the subjects it touched
    /// out again in every private store, whose links of a subject count with the shared ones.
    /// Runs under the shared writer lock, before the write is announced.
    fn refresh_private_derived<'a>(
        &self,
        changed: impl Iterator<Item = (&'a str, &'a str)>,
    ) -> Result<(), Error> {
        let stores = self.private.all();
        if stores.is_empty() {
            return Ok(());
        }
        let changed: Vec<(&str, &str)> = changed.collect();
        for private in stores {
            let _writer = private
                .writer
                .lock()
                .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
            let mut tx = private.store.start_transaction()?;
            let rules = private.type_rules();
            type_index::refresh(
                &mut tx,
                private.peer_store(),
                &rules,
                changed.iter().copied(),
            )?;
            tx.commit()?;
        }
        Ok(())
    }

    /// The current write generation. Read it *before* a query whose result
    /// is kept: a write that lands during the query then shows as a newer
    /// generation, and the result is read again.
    pub(crate) fn write_generation(&self) -> u64 {
        *self.writes.borrow()
    }

    /// The write generation when no link write is in flight, or `None` while one
    /// holds the writer lock. A write is visible to readers once it commits
    /// and raises the generation only after that, still under the lock: a
    /// generation read here counts every write a reader could have seen.
    ///
    /// A writer hold that is the scoped type-index rebuild — [`SetWhileHeld`] raises
    /// [`SparqlStore::type_rebuild_active`] for exactly that call's span, and for
    /// nothing else — keeps the generation settled: it writes derived graphs and
    /// cannot interleave with a link write, so index readers keep their path for the
    /// whole rebuild. Leftover [`TypeDirt::Classes`] dirt does not settle it: after a
    /// failed rebuild a link write holds the lock, and its reads must not be trusted
    /// as settled.
    pub(crate) fn settled_write_generation(&self) -> Result<Option<u64>, Error> {
        let mut stores = vec![self.clone()];
        stores.extend(self.private.all());
        let mut held = Vec::new();
        for store in &stores {
            match store.writer.try_lock() {
                Ok(guard) => held.push(guard),
                // The hold of a type-index rebuild does not unsettle the generation.
                Err(std::sync::TryLockError::WouldBlock)
                    if store
                        .type_rebuild_active
                        .load(std::sync::atomic::Ordering::Acquire) => {}
                Err(std::sync::TryLockError::WouldBlock) => return Ok(None),
                Err(std::sync::TryLockError::Poisoned(_)) => {
                    return Err(anyhow!("SPARQL store writer lock poisoned"))
                }
            }
        }
        let generation = self.write_generation();
        drop(held);
        Ok(Some(generation))
    }

    /// A receiver that sees each new write generation.
    pub(crate) fn watch_writes(&self) -> tokio::sync::watch::Receiver<u64> {
        self.writes.subscribe()
    }

    /// Call after a write committed (or may have), with what it did: only
    /// [`WriteDelta::Added`] when it removed nothing and every link's reifier
    /// is new. The log entry and the new generation appear together, so a
    /// reader that sees a generation finds every write up to it in the log.
    fn note_write(&self, delta: WriteDelta) {
        // A private write is recorded as one that did more than add: a reader of another agent
        // never learns what a `Local` link was, and the owner reads everything again.
        let delta = if self.peer.is_some() {
            WriteDelta::Other
        } else {
            delta
        };
        let mut log = self.write_log.lock().unwrap_or_else(|e| e.into_inner());
        let generation = self.write_generation().wrapping_add(1);
        log.record(generation, delta);
        self.writes.send_modify(|g| *g = generation);
    }

    /// The links added after generation `from` up to `to` (read with
    /// [`Self::write_generation`]), or `None` when a write in between did
    /// more than add links or the log no longer reaches back to `from`: the
    /// reader must then read everything again. See [`WriteLog`].
    pub(crate) fn additions_since(&self, from: u64, to: u64) -> Option<Vec<AddedLink>> {
        self.write_log
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .additions_since(from, to)
    }

    /// Returns the number of quads in the store (for diagnostics).
    pub fn quad_count(&self) -> usize {
        self.store
            .quads_for_pattern(None, None, None, Some(GraphNameRef::DefaultGraph))
            .count()
    }

    /// Returns true if the store contains any quads beyond the migration marker. Receipts are
    /// not data.
    pub fn has_data(&self) -> bool {
        let migration_subj = NamedNodeRef::new_unchecked(MIGRATION_SUBJECT);
        let holds = |store: &Store| {
            link_graphs().into_iter().any(|graph| {
                store
                    .quads_for_pattern(None, None, None, Some(graph))
                    .any(|q| {
                        q.as_ref()
                            .map(|quad| quad.subject != migration_subj.into())
                            .unwrap_or(false)
                    })
            })
        };
        holds(&self.store) || self.private.all().iter().any(|p| holds(&p.store))
    }

    /// Write all quads of one link in a single transaction: a failure, or a
    /// crash before the commit, leaves none of them, and readers never see a
    /// direct triple without its reifier and annotations. Every link the
    /// store holds comes through here, so this is where a link in the store's
    /// own metadata vocabulary is refused ([`is_link_metadata`]). `own`: as
    /// [`write_link_quads`] takes it — true only for a proof this executor
    /// created during the call that writes the link.
    fn insert_link_triples(&self, link: &LinkExpression, own: bool) -> Result<(), Error> {
        self.write_link(link, own)
    }

    /// Write `link` where its status puts it: a `Shared` link in the shared store, a `Local`
    /// link in the private store of the agent that stores it ([`Self::local_owner`]), which
    /// opens on that agent's first one. This decision, which the file import makes by the same
    /// rule ([`build_segment_quads`]), keeps a `Local` link out of the shared store, and so out
    /// of every link-language diff and every other agent's reads.
    fn write_link(&self, link: &LinkExpression, own: bool) -> Result<(), Error> {
        let status = explicit_status(link)?;
        refuse_link_metadata(link)?;
        match status {
            LinkStatus::Local if self.peer.is_none() => self
                .private_for_write(&self.local_owner(&link.author))?
                .write_link_here(link, own)
                .map(|_| ()),
            _ => self.write_link_here(link, own).map(|_| ()),
        }
    }

    /// [`Self::write_link`] in this store: all quads of one link in a single transaction.
    fn write_link_here(&self, link: &LinkExpression, own: bool) -> Result<RemoteWrite, Error> {
        let status = explicit_status(link)?;
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        let mut tx = self.store.start_transaction()?;
        let delta = added_delta(&tx, std::slice::from_ref(link))?;
        write_link_quads(&mut tx, link, status, own)?;
        let rules = self.type_rules();
        type_index::refresh(
            &mut tx,
            self.peer_store(),
            &rules,
            link_keys(std::slice::from_ref(link)),
        )?;
        self.commit_indexed(tx, &diff_of([link]))?;
        self.refresh_private_derived(link_keys(std::slice::from_ref(link)))?;
        let changed = matches!(delta, WriteDelta::Added(_));
        self.note_write(delta);
        Ok(if changed {
            RemoteWrite::Changed
        } else {
            RemoteWrite::Unchanged
        })
    }

    /// Insert triples for a link into the store, as this executor's own write:
    /// the proof was created during the call that writes it (`addLink`,
    /// `addLinks`, `linkMutations`, `updateLink`, a `commitBatch` — and every
    /// path through them), so the link needs no head the store confirmed
    /// within the window.
    pub fn add_link(&self, link: &LinkExpression) -> Result<(), Error> {
        self.insert_link_triples(link, true)
    }

    /// [`Self::add_link`] for a link that arrives already signed
    /// (`perspective.addLinkExpression`, `import_perspective`, a store rebuild
    /// or migration): the proof is the caller's, not one this executor created
    /// now, so the link is judged as a peer's is — no fresh-head exemption,
    /// whichever key signed it.
    pub(crate) fn add_link_supplied(&self, link: &LinkExpression) -> Result<(), Error> {
        self.insert_link_triples(link, false)
    }

    /// A link language's addition: insert `link` unless this store holds it
    /// as `Local`. Returns whether it was inserted.
    pub(crate) fn add_remote_link(&self, link: &LinkExpression) -> Result<RemoteWrite, Error> {
        refuse_link_metadata(link)?;
        if explicit_status(link)? != &LinkStatus::Shared {
            return Ok(RemoteWrite::Local);
        }
        // The author's own `Local` copy of the same signed statement wins over a delivery of it:
        // the shared store would hold the statement a second time with another status.
        if self.private_holds(link)? {
            return Ok(RemoteWrite::Local);
        }
        self.write_link_here(link, false)
    }

    /// A stored link judged again (the re-check): written as [`Self::add_link`] writes it,
    /// but not as this executor's own, since the key that signed it says nothing about where
    /// it came from.
    pub(crate) fn rejudge_link(&self, link: &LinkExpression) -> Result<(), Error> {
        self.write_link(link, false)
    }

    /// When this store first received the statement `link`'s proof signs (unix ms): the
    /// receipt of its key and signature. `None` when it has no receipt: a signature that does
    /// not hold, or a link stored before the store kept receipts.
    pub(crate) fn received_at(&self, link: &LinkExpression) -> Result<Option<u64>, Error> {
        let receipt = receipt_iri(&link.proof);
        let quad = self
            .store
            .quads_for_pattern(
                Some(receipt.as_ref().into()),
                Some(NamedNodeRef::new_unchecked(ONT_RECEIVED_AT)),
                None,
                Some(GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(
                    RECEIPTS_GRAPH,
                ))),
            )
            .next()
            .transpose()?;
        Ok(quad.and_then(|q| match q.object {
            Term::Literal(l) => l.value().parse().ok(),
            _ => None,
        }))
    }

    /// A link language's removal: remove `link` unless this store holds it
    /// as `Local`. Returns whether it was applied.
    pub(crate) fn remove_remote_link(&self, link: &LinkExpression) -> Result<RemoteWrite, Error> {
        refuse_link_metadata(link)?;
        if !holds_reifier(&self.store, link)? {
            return Ok(RemoteWrite::Local);
        }
        self.delete_link_here(link)?;
        Ok(RemoteWrite::Changed)
    }

    /// Drop the `ad4m://ontology/wireTarget` quad from a link's reifier, so
    /// the store looks like one written before #1141, which kept no signed
    /// bytes for a non-canonical `literal:*` target.
    #[cfg(test)]
    pub(crate) fn remove_wire_target_annotation(&self, link: &LinkExpression) -> Result<(), Error> {
        self.remove_reifier_annotation(link, ONT_WIRE_TARGET)
    }

    #[cfg(test)]
    fn remove_reifier_annotation(
        &self,
        link: &LinkExpression,
        predicate: &str,
    ) -> Result<(), Error> {
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        let reifier_iri = make_reifier_iri(link);
        let mut tx = self.store.start_transaction()?;
        let quads: Vec<_> = tx
            .quads_for_pattern(
                Some(reifier_iri.as_ref().into()),
                Some(NamedNodeRef::new_unchecked(predicate)),
                None,
                None,
            )
            .collect::<Result<Vec<_>, _>>()?;
        if quads.is_empty() {
            return Err(anyhow!("link has no {predicate} annotation"));
        }
        for quad in &quads {
            tx.remove(quad);
        }
        // A verdict removed can end a membership.
        self.commit_indexed(tx, &diff_of([link]))?;
        self.note_write(WriteDelta::Other);
        Ok(())
    }

    /// Remove all triples for a link from the store.
    pub fn remove_link(&self, link: &LinkExpression) -> Result<(), Error> {
        refuse_link_metadata(link)?;
        // The shared store, and the private store of the agent this handle writes for.
        if self.peer.is_some() || holds_reifier(&self.store, link)? {
            self.delete_link_here(link)?;
        }
        if self.peer.is_none() {
            if let Some(private) = self.private.get(&self.local_owner(&link.author)) {
                if holds_reifier(&private.store, link)? {
                    private.delete_link_here(link)?;
                }
            }
        }
        // A removal is a write whether or not a store held the link: readers
        // that follow the write log read in full after it.
        self.note_write(WriteDelta::Other);
        Ok(())
    }

    /// Remove `link` from this store only: the reifier, its annotations and the direct
    /// triple, in one transaction under the writer lock.
    fn delete_link_here(&self, link: &LinkExpression) -> Result<(), Error> {
        // One transaction, as in `write_link_here`: the reifier, its
        // annotations and the direct triple go together or not at all.
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        let mut tx = self.store.start_transaction()?;
        remove_link_quads(&mut tx, link)?;
        let rules = self.type_rules();
        type_index::refresh(
            &mut tx,
            self.peer_store(),
            &rules,
            link_keys(std::slice::from_ref(link)),
        )?;
        self.commit_indexed(tx, &diff_of([link]))?;
        self.refresh_private_derived(link_keys(std::slice::from_ref(link)))?;
        self.note_write(WriteDelta::Other);
        Ok(())
    }

    /// Apply a diff in one transaction, removals before additions. Removal
    /// matches by reifier (author, triple and timestamp), so the other order
    /// would delete a link that is removed and re-added unchanged. Readers see
    /// the store before or after the whole diff. An addition without a status
    /// is skipped, as `add_link` refuses it; a link in the store's metadata
    /// vocabulary fails the whole diff, as `add_link` and `remove_link` refuse it.
    ///
    /// Returns the scope index entries the diff added or removed.
    ///
    /// `own`: as [`write_link_quads`] takes it — true only for proofs this executor
    /// created during the call that writes the diff (`add_link` vs `add_link_supplied`).
    pub fn apply_diff(
        &self,
        removals: &[LinkExpression],
        additions: &[LinkExpression],
        own: bool,
    ) -> Result<DiffResult, Error> {
        for link in removals.iter().chain(additions) {
            refuse_link_metadata(link)?;
        }
        if self.peer.is_some() {
            return self.apply_diff_here(removals, additions, own);
        }
        // One part of the diff per store that holds or takes its links.
        let mut shared_removals = Vec::new();
        let mut private_parts: BTreeMap<String, (Vec<LinkExpression>, Vec<LinkExpression>)> =
            BTreeMap::new();
        for link in removals {
            if holds_reifier(&self.store, link)? {
                shared_removals.push(link.clone());
            }
            let owner = self.local_owner(&link.author);
            if let Some(private) = self.private.get(&owner) {
                if holds_reifier(&private.store, link)? {
                    private_parts.entry(owner).or_default().0.push(link.clone());
                }
            }
        }
        let mut shared_additions = Vec::new();
        for link in additions {
            if link.status == Some(LinkStatus::Local) {
                private_parts
                    .entry(self.local_owner(&link.author))
                    .or_default()
                    .1
                    .push(link.clone());
            } else {
                shared_additions.push(link.clone());
            }
        }
        // Independent transactions cannot roll back a cross-store replacement.
        if private_parts.len()
            + usize::from(!shared_removals.is_empty() || !shared_additions.is_empty())
            > 1
        {
            // Copy before deleting: stage private additions, then commit the shared
            // transaction, then retire old private copies. Replaying a prefix is safe.
            let mut parts = Vec::new();
            for (owner, (removed, added)) in &private_parts {
                let store = self.private_for_write(owner)?;
                let retired: Vec<_> = removed
                    .iter()
                    .filter(|l| {
                        !added
                            .iter()
                            .any(|a| make_reifier_iri(a) == make_reifier_iri(l))
                    })
                    .cloned()
                    .collect();
                parts.push((owner, store, added, retired));
            }
            let mut result = DiffResult {
                counts: (0, 0),
                deltas: vec![],
            };
            let mut applied = Vec::new();
            for (owner, store, added, _) in &parts {
                if !added.is_empty() {
                    let part=store.apply_diff_here(&[],added,own).map_err(|e|anyhow!("Private additions for {owner} failed; applied {applied:?}; retry batch: {e}"))?;
                    result.counts.0 += part.counts.0;
                    applied.push(format!("private additions for {owner}"));
                }
            }
            if !shared_removals.is_empty() || !shared_additions.is_empty() {
                let part = self
                    .apply_diff_here(&shared_removals, &shared_additions, own)
                    .map_err(|e| {
                        anyhow!("Shared stage failed; applied {applied:?}; retry batch: {e}")
                    })?;
                result.counts.0 += part.counts.0;
                result.counts.1 += part.counts.1;
                result.deltas = part.deltas;
                applied.push("shared".to_string());
            }
            for (owner, store, _, removed) in parts {
                if !removed.is_empty() {
                    let part=store.apply_diff_here(&removed,&[],own).map_err(|e|anyhow!("Private removals for {owner} failed; applied {applied:?}; retry batch: {e}"))?;
                    result.counts.1 += part.counts.1;
                    applied.push(format!("private removals for {owner}"));
                }
            }
            return Ok(result);
        }
        let mut counts = (0, 0);
        for (owner, (removed, added)) in &private_parts {
            let part = self
                .private_for_write(owner)?
                .apply_diff_here(removed, added, own)?;
            counts.0 += part.counts.0;
            counts.1 += part.counts.1;
        }
        if private_parts.is_empty() || !shared_removals.is_empty() || !shared_additions.is_empty() {
            let mut result = self.apply_diff_here(&shared_removals, &shared_additions, own)?;
            result.counts.0 += counts.0;
            result.counts.1 += counts.1;
            return Ok(result);
        }
        Ok(DiffResult {
            counts,
            deltas: vec![],
        })
    }

    /// [`Self::apply_diff`] in this store alone.
    fn apply_diff_here(
        &self,
        removals: &[LinkExpression],
        additions: &[LinkExpression],
        own: bool,
    ) -> Result<DiffResult, Error> {
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        let mut tx = self.store.start_transaction()?;
        let delta = if removals.is_empty() {
            let stored: Vec<LinkExpression> = additions
                .iter()
                .filter(|l| l.status.is_some())
                .cloned()
                .collect();
            added_delta(&tx, &stored)?
        } else {
            WriteDelta::Other
        };
        let mut counts = (0, 0);
        for link in removals {
            counts.1 += usize::from(tx_holds(&tx, link)?);
            remove_link_quads(&mut tx, link)?;
        }
        for link in additions {
            let Some(status) = link.status.as_ref() else {
                log::warn!(
                    "Refusing to store link without an explicit local/shared status: {} -[{}]-> {}",
                    link.data.source,
                    link.data.predicate.as_deref().unwrap_or(""),
                    link.data.target
                );
                continue;
            };
            counts.0 += usize::from(!tx_holds(&tx, link)?);
            write_link_quads(&mut tx, link, status, own)?;
        }
        let rules = self.type_rules();
        type_index::refresh(
            &mut tx,
            self.peer_store(),
            &rules,
            link_keys(removals).chain(link_keys(additions)),
        )?;
        let deltas = self.commit_indexed(tx, &diff_of(removals.iter().chain(additions)))?;
        self.refresh_private_derived(link_keys(removals).chain(link_keys(additions)))
            .map_err(|e| anyhow!("transaction committed but derived refresh failed: {e}"))?;
        self.note_write(delta);
        Ok(DiffResult { counts, deltas })
    }

    /// Store `links` (each with its status) as written by the mount of
    /// `lang`: one transaction writes each link and marks its reifier with
    /// [`ONT_MOUNTED_BY`]. The mark goes with the reifier: removing the
    /// link removes it.
    #[cfg(test)]
    pub(crate) fn add_mount_links(
        &self,
        links: &[LinkExpression],
        lang: &str,
    ) -> Result<(), Error> {
        if self.peer.is_none() {
            let Some(first) = links.iter().next() else {
                return Ok(Default::default());
            };
            let did = self.local_owner(&first.author);
            return self.private_for_write(&did)?.add_mount_links(links, lang);
        }

        for link in links {
            refuse_link_metadata(link)?;
        }
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        let mut tx = self.store.start_transaction()?;
        let delta = added_delta(&tx, links)?;
        let mounted_by = NamedNodeRef::new_unchecked(ONT_MOUNTED_BY);
        let owner = Literal::new_simple_literal(lang);
        for link in links {
            let status = link
                .status
                .as_ref()
                .ok_or_else(|| anyhow!("Refusing to store a mount link without a status"))?;
            let admitted = write_link_quads(&mut tx, link, status, false)?;
            tx.insert(QuadRef::new(
                make_reifier_iri(link).as_ref(),
                mounted_by,
                owner.as_ref(),
                link_graph(admitted).as_ref(),
            ));
        }
        type_index::refresh(
            &mut tx,
            self.peer_store(),
            &self.type_rules(),
            link_keys(links),
        )?;
        self.commit_indexed(tx, &diff_of(links))?;
        self.note_write(delta);
        Ok(())
    }

    /// Remove `removals` and store `additions` as the mount of `lang`, in
    /// one transaction. An addition whose reifier is already stored, and is
    /// not already marked for `lang`, is left as stored and omitted from the
    /// result; a removal drops a reifier only while `lang`'s mark still
    /// stands on it — a caller's removal list can be stale against the
    /// marks, and a reifier whose mark went is someone else's link. A
    /// failure rolls the removals back with the additions.
    pub(crate) fn replace_mount_links(
        &self,
        removals: &[LinkExpression],
        additions: &[LinkExpression],
        lang: &str,
    ) -> Result<(Vec<LinkExpression>, Vec<LinkExpression>), Error> {
        if self.peer.is_none() {
            let mut owners = additions
                .iter()
                .chain(removals)
                .map(|link| self.local_owner(&link.author));
            let Some(did) = owners.next() else {
                return Ok(Default::default());
            };
            if owners.any(|owner| owner != did) {
                return Err(anyhow!(
                    "Refusing a mount batch whose links belong to more than one owner"
                ));
            }
            return self
                .private_for_write(&did)?
                .replace_mount_links(removals, additions, lang);
        }

        for link in additions {
            refuse_link_metadata(link)?;
        }
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        let mut tx = self.store.start_transaction()?;
        let mounted_by = NamedNodeRef::new_unchecked(ONT_MOUNTED_BY);
        let owner = Literal::new_simple_literal(lang);
        let mut removed = Vec::new();
        for link in removals {
            let reifier = make_reifier_iri(link);
            if tx_holds_reifier(&tx, &reifier) && reifier_marked_by(&tx, &reifier, lang) {
                remove_link_quads(&mut tx, link)?;
                removed.push(link.clone());
            }
        }
        let mut to_write = Vec::new();
        for link in additions {
            let reifier = make_reifier_iri(link);
            if tx_holds_reifier(&tx, &reifier) && !reifier_marked_by(&tx, &reifier, lang) {
                continue;
            }
            to_write.push(link.clone());
        }
        // Classify before the inserts: `added_delta` treats a reifier this
        // transaction just wrote as already stored.
        let delta = if !removals.is_empty() {
            WriteDelta::Other
        } else {
            added_delta(&tx, &to_write)?
        };
        let mut written = Vec::with_capacity(to_write.len());
        for link in to_write {
            let status = link
                .status
                .as_ref()
                .ok_or_else(|| anyhow!("Refusing to store a mount link without a status"))?;
            let reifier = make_reifier_iri(&link);
            let admitted = write_link_quads(&mut tx, &link, status, false)?;
            tx.insert(QuadRef::new(
                reifier.as_ref(),
                mounted_by,
                owner.as_ref(),
                link_graph(admitted).as_ref(),
            ));
            written.push(link.clone());
        }
        type_index::refresh(
            &mut tx,
            self.peer_store(),
            &self.type_rules(),
            link_keys(removals).chain(link_keys(additions)),
        )?;
        self.commit_indexed(tx, &diff_of(removals.iter().chain(additions)))?;
        self.note_write(delta);
        Ok((written, removed))
    }

    /// The reifiers the mount of `lang` wrote ([`Self::add_mount_links`]),
    /// as [`Self::reifier_of`] names them.
    pub(crate) fn mount_written(&self, lang: &str) -> Result<HashSet<String>, Error> {
        if self.peer.is_none() {
            let Some(private) = self.ledger_private() else {
                return Ok(Default::default());
            };
            return private.mount_written(lang);
        }

        let owner = Literal::new_simple_literal(lang);
        self.store
            .quads_for_pattern(
                None,
                Some(NamedNodeRef::new_unchecked(ONT_MOUNTED_BY)),
                Some(owner.as_ref().into()),
                None,
            )
            .map(|q| q.map(|quad| quad.subject.to_string()).map_err(Error::from))
            .collect()
    }

    /// Whether this exact link carries the mount engine's private ledger mark.
    /// A language URL or an unsigned local link alone is not mount provenance.
    pub(crate) fn is_mount_link(&self, link: &DecoratedLinkExpression) -> Result<bool, Error> {
        if self.peer.is_none() {
            let Some(private) = self.ledger_private() else {
                return Ok(Default::default());
            };
            return private.is_mount_link(link);
        }

        let reifier = make_reifier_iri(&LinkExpression::from(link.clone()));
        Ok(self
            .store
            .quads_for_pattern(
                Some(reifier.as_ref().into()),
                Some(NamedNodeRef::new_unchecked(ONT_MOUNTED_BY)),
                None,
                None,
            )
            .next()
            .transpose()?
            .is_some())
    }

    /// Every link the mount ledger marks for `lang`, read through the mark
    /// (one query per store; no scan of the perspective's other links).
    /// The mark sits in the link's own graph, so the query reads the
    /// unadmitted links too.
    pub(crate) fn mount_marked_links(
        &self,
        lang: &str,
    ) -> Result<Vec<DecoratedLinkExpression>, Error> {
        let owner = Literal::new_simple_literal(lang);
        self.with_unadmitted().query_decorated_links_per_store(
            &EvalStop::none(),
            &decorated_links_query(&format!("?reifier <{ONT_MOUNTED_BY}> {owner} ."), "true"),
        )
    }

    /// `query_decorated_links` on each store this handle reads, on its own. A
    /// Shared link and its Local mirror have the same identity, so their one
    /// reifier carries both stores' annotations: a query over the overlay
    /// joins them into rows for links that exist in neither store — a mirror
    /// marked `Local` could be read with the shared copy's verdict metadata.
    fn query_decorated_links_per_store(
        &self,
        stop: &EvalStop,
        query: &str,
    ) -> Result<Vec<DecoratedLinkExpression>, Error> {
        let mut views = Vec::with_capacity(2);
        if !self.private_only {
            views.push(self.shared_only());
        }
        if self.view_private().is_some() {
            views.push(self.private_only());
        }
        let mut links = Vec::new();
        for view in views {
            links.extend(view.query_decorated_links(stop, query)?);
        }
        Ok(links)
    }

    /// Every language whose mount ledger marks at least one link, sorted.
    pub(crate) fn mounted_languages(&self) -> Result<Vec<String>, Error> {
        if self.peer.is_none() {
            let Some(private) = self.ledger_private() else {
                return Ok(Default::default());
            };
            return private.mounted_languages();
        }

        let mut langs: Vec<String> = self
            .store
            .quads_for_pattern(
                None,
                Some(NamedNodeRef::new_unchecked(ONT_MOUNTED_BY)),
                None,
                None,
            )
            .filter_map(|q| match q.ok()?.object {
                Term::Literal(l) => Some(l.value().to_string()),
                _ => None,
            })
            .collect();
        langs.sort();
        langs.dedup();
        Ok(langs)
    }

    /// Mark `link`'s reifier as written by `lang`, without rewriting the link.
    /// Tests use it to store a link that is both signed and mount-marked.
    #[cfg(test)]
    #[allow(dead_code)]
    pub(crate) fn mark_reifier_mounted_for_test(
        &self,
        link: &LinkExpression,
        lang: &str,
    ) -> Result<(), Error> {
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        let mut tx = self.store.start_transaction()?;
        let owner = Literal::new_simple_literal(lang);
        tx.insert(QuadRef::new(
            make_reifier_iri(link).as_ref(),
            NamedNodeRef::new_unchecked(ONT_MOUNTED_BY),
            owner.as_ref(),
            GraphNameRef::DefaultGraph,
        ));
        tx.commit()?;
        Ok(())
    }

    /// The name of `link`'s reifier, as [`Self::mount_written`] lists it.
    pub(crate) fn reifier_of(link: &LinkExpression) -> String {
        make_reifier_iri(link).to_string()
    }

    /// Return all links in the store using a SPARQL 1.2 reifier query.
    pub fn get_all_links(&self, stop: &EvalStop) -> Result<Vec<DecoratedLinkExpression>, Error> {
        self.with_unadmitted()
            .query_decorated_links(stop, &decorated_links_query("", "isIRI(?predicate)"))
    }

    /// Run a SELECT that binds the link variables `?source ?predicate ?target
    /// ?author ?timestamp` (and optionally `?wireTarget ?wireTimestamp ?proofKey
    /// ?proofSig ?proofValid ?status`) and decode each solution into a link, the same way
    /// [`Self::get_all_links`] does. Solutions that do not decode to a link
    /// (non-IRI source, blank-node target, ...) are skipped. Timed (see [`timed`]).
    pub(crate) fn query_decorated_links(
        &self,
        stop: &EvalStop,
        query: &str,
    ) -> Result<Vec<DecoratedLinkExpression>, Error> {
        timed(query, || self.decorated_links_of(stop, query))
    }

    fn decorated_links_of(
        &self,
        stop: &EvalStop,
        query: &str,
    ) -> Result<Vec<DecoratedLinkExpression>, Error> {
        #[cfg(test)]
        let _eval_count = eval_count::one();
        let prepared = self
            .sparql_evaluator(stop)
            .parse_query(query)
            .map_err(|e| anyhow!("Failed to parse link query: {}", e))?;
        let results = self.execute_on_view(prepared).map_err(|e| {
            stop.stopped_err("link query")
                .unwrap_or_else(|| anyhow!("link query failed: {}", e))
        })?;

        match results {
            QueryResults::Solutions(solutions) => {
                let mut links = Vec::new();
                for solution in solutions {
                    let solution = solution.map_err(|e| {
                        stop.stopped_err("link query").unwrap_or_else(|| anyhow!(e))
                    })?;
                    if let Some(link) = self.link_from_solution(&solution) {
                        links.push(link);
                    }
                }
                Ok(links)
            }
            _ => Ok(Vec::new()),
        }
    }

    /// The links signed by any of `authors` (`did:key` DIDs): a page of at most `limit`, in
    /// reifier order, after the reifier `after` ([`reifier_of`] of the last link of the
    /// previous page).
    pub fn links_by_authors(
        &self,
        authors: &[String],
        after: Option<&str>,
        limit: usize,
    ) -> Result<Vec<DecoratedLinkExpression>, Error> {
        if authors.is_empty() {
            return Ok(vec![]);
        }
        let values = authors
            .iter()
            .map(|a| fact_term(ONT_AUTHOR, a).to_string())
            .collect::<Vec<_>>()
            .join(" ");
        let query = decorated_links_query(
            &format!("VALUES ?author {{ {values} }}"),
            &after_reifier("true", after),
        );
        self.with_unadmitted()
            .query_decorated_links(&EvalStop::none(), &format!("{query} {}", page_order(limit)))
    }

    /// The links whose stored verdict is `verdict`: a page of at most `limit`, in reifier
    /// order, after the reifier `after`.
    pub fn links_with_verdict(
        &self,
        verdict: &LinkVerdict,
        after: Option<&str>,
        limit: usize,
    ) -> Result<Vec<DecoratedLinkExpression>, Error> {
        // A FILTER, not VALUES: `?linkVerdict` is bound in an OPTIONAL, and a VALUES row would
        // survive the OPTIONAL that does not match it.
        let query = decorated_links_query(
            "",
            &after_reifier(
                &format!("?linkVerdict = {}", sparql_string(&verdict.stored())),
                after,
            ),
        );
        self.with_unadmitted()
            .query_decorated_links(&EvalStop::none(), &format!("{query} {}", page_order(limit)))
    }

    /// The links stored with a person (a valid link whose signer a key log lists): a page of at
    /// most `limit`, in reifier order, after the reifier `after`.
    pub fn links_with_person(
        &self,
        after: Option<&str>,
        limit: usize,
    ) -> Result<Vec<DecoratedLinkExpression>, Error> {
        // `?person` is bound in an OPTIONAL; the FILTER keeps the rows where it matched.
        let query = decorated_links_query("", &after_reifier("BOUND(?person)", after));
        self.with_unadmitted()
            .query_decorated_links(&EvalStop::none(), &format!("{query} {}", page_order(limit)))
    }

    /// Gives every link stored before verdicts (a `proofValid` annotation and no
    /// `linkVerdict`) the verdict it had: `valid` for `proofValid true`, else
    /// `invalid:badSignature`. Idempotent; answers how many links it changed.
    /// No commit_indexed needed: this migration never changes proofValid, so scope membership is unchanged.
    pub fn migrate_link_verdicts(&self) -> Result<usize, Error> {
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        let proof_valid = NamedNodeRef::new_unchecked(ONT_PROOF_VALID);
        let link_verdict = NamedNodeRef::new_unchecked(ONT_LINK_VERDICT);
        let mut tx = self.store.start_transaction()?;
        let mut migrated = 0;
        // A link is in the default graph or, when its verdict does not count, in the unadmitted
        // graph: the verdict goes where the `proofValid` annotation is.
        for graph in [link_graph(true), link_graph(false)] {
            let held: Vec<Quad> = tx
                .quads_for_pattern(None, Some(proof_valid), None, Some(graph.as_ref()))
                .collect::<Result<Vec<_>, _>>()?;
            for quad in held {
                let has_verdict = tx
                    .quads_for_pattern(
                        Some(quad.subject.as_ref()),
                        Some(link_verdict),
                        None,
                        Some(graph.as_ref()),
                    )
                    .next()
                    .is_some();
                if has_verdict {
                    continue;
                }
                let valid = match &quad.object {
                    Term::Literal(l) => l.value().to_string(),
                    _ => String::new(),
                };
                let verdict = literal(&decode_verdict("", &valid).stored());
                tx.insert(QuadRef::new(
                    quad.subject.as_ref(),
                    link_verdict,
                    TermRef::Literal(verdict.as_ref()),
                    graph.as_ref(),
                ));
                migrated += 1;
            }
        }
        tx.commit()?;
        Ok(migrated)
    }

    /// Query links matching optional filters using index-based pattern matching.
    /// Scans direct triples in the default graph, then looks up reifiers for metadata.
    /// `limit` truncates in iteration order (RocksDB scan order, not timestamp);
    /// callers that need a top-N page by timestamp should use
    /// [`Self::query_links_top_n_by_timestamp`] instead, which bounds memory.
    #[allow(clippy::too_many_arguments)]
    pub fn query_links(
        &self,
        stop: &EvalStop,
        source: Option<&str>,
        predicate: Option<&str>,
        target: Option<&str>,
        from_date: Option<&str>,
        until_date: Option<&str>,
        limit: Option<usize>,
    ) -> Result<Vec<DecoratedLinkExpression>, Error> {
        use std::ops::ControlFlow;
        #[cfg(test)]
        self.count_link_scan();
        #[cfg(test)]
        if let Some(source) = source.filter(|_| predicate.is_none() && target.is_none()) {
            self.link_source_reads
                .lock()
                .unwrap()
                .push(vec![source.to_string()]);
        }
        // Bail out early on the zero-page case: the closure below pushes first,
        // then checks `links.len() >= lim`, so without this guard `Some(0)`
        // would return one element instead of zero.
        if matches!(limit, Some(0)) {
            return Ok(Vec::new());
        }
        let mut links = Vec::new();
        self.for_each_matched_link(
            stop,
            source,
            predicate,
            target,
            from_date,
            until_date,
            |link| {
                links.push(link);
                match limit {
                    Some(lim) if links.len() >= lim => ControlFlow::Break(()),
                    _ => ControlFlow::Continue(()),
                }
            },
        )?;
        Ok(links)
    }

    /// Read links for a set of sources, grouped by source. Parseable IRIs
    /// share one SELECT; other IDs use the index reader, which accepts the
    /// same unchecked source terms as writes. Empty input reads nothing;
    /// repeated sources do not duplicate links.
    ///
    /// Matches `query_links`' metadata exclusions and decoration. Ordering
    /// is left to the caller (`get_links` and mount diffs sort by timestamp).
    pub(crate) fn query_links_by_sources(
        &self,
        stop: &EvalStop,
        sources: &[String],
    ) -> Result<HashMap<String, Vec<DecoratedLinkExpression>>, Error> {
        let mut seen = HashSet::new();
        let (sources, unchecked): (Vec<_>, Vec<_>) = sources
            .iter()
            .filter(|s| seen.insert(s.as_str()))
            .partition(|s| super::model_query::utils::emittable_iri(s));
        let mut by_source: HashMap<String, Vec<DecoratedLinkExpression>> = HashMap::new();
        if !sources.is_empty() {
            let values = sources
                .iter()
                .map(|s| format!("<{s}>"))
                .collect::<Vec<_>>()
                .join(" ");
            #[cfg(test)]
            self.link_source_reads
                .lock()
                .unwrap()
                .push(sources.iter().map(|s| s.to_string()).collect());
            let query = decorated_links_query(&format!("VALUES ?source {{ {values} }}"), "true");
            for link in self.query_decorated_links_per_store(stop, &query)? {
                // The index reader skips empty required metadata as well as
                // store metadata predicates. Keep exactly that read view.
                if !link.author.is_empty()
                    && !link.timestamp.is_empty()
                    && !is_link_metadata(link.data.predicate.as_deref().unwrap_or(""))
                {
                    by_source
                        .entry(link.data.source.clone())
                        .or_default()
                        .push(link);
                }
            }
        }
        // Do not embed unchecked IDs in SPARQL text: even an otherwise
        // harmless non-numeric port makes an IRIREF fail to parse. Keeping
        // these reads separate preserves indexed seeks for the valid IDs.
        for source in unchecked {
            let links = self.get_links_by_source(stop, source)?;
            if !links.is_empty() {
                by_source.insert(source.clone(), links);
            }
        }
        Ok(by_source)
    }

    /// Returns at most `limit` links matching the filters, sorted by RFC3339
    /// timestamp (ascending if `reverse=false`, descending if `reverse=true`).
    /// Uses a bounded heap of size `limit` so memory stays O(limit) regardless
    /// of how many links match — avoids the O(N) materialise-sort-truncate
    /// path when callers only want a top-N page (e.g. paginated `get_links`).
    #[allow(clippy::too_many_arguments)]
    pub fn query_links_top_n_by_timestamp(
        &self,
        stop: &EvalStop,
        source: Option<&str>,
        predicate: Option<&str>,
        target: Option<&str>,
        from_date: Option<&str>,
        until_date: Option<&str>,
        limit: usize,
        reverse: bool,
    ) -> Result<Vec<DecoratedLinkExpression>, Error> {
        self.top_n_by_timestamp(
            stop, source, predicate, target, from_date, until_date, limit, reverse,
        )
    }

    #[allow(clippy::too_many_arguments)]
    fn top_n_by_timestamp(
        &self,
        stop: &EvalStop,
        source: Option<&str>,
        predicate: Option<&str>,
        target: Option<&str>,
        from_date: Option<&str>,
        until_date: Option<&str>,
        limit: usize,
        reverse: bool,
    ) -> Result<Vec<DecoratedLinkExpression>, Error> {
        use std::cmp::Reverse;
        use std::collections::BinaryHeap;
        use std::ops::ControlFlow;
        #[cfg(test)]
        self.count_link_scan();

        if limit == 0 {
            return Ok(Vec::new());
        }

        let mut seq: u64 = 0;
        if !reverse {
            // Ascending: keep K smallest timestamps. BinaryHeap is a max-heap,
            // so evicting the top whenever size exceeds `limit` retains
            // exactly the K smallest.
            let mut heap: BinaryHeap<TimestampedLink> = BinaryHeap::with_capacity(limit + 1);
            self.for_each_matched_link(
                stop,
                source,
                predicate,
                target,
                from_date,
                until_date,
                |link| {
                    let dt =
                        ChronoDateTime::parse_from_rfc3339(&link.timestamp).unwrap_or_default();
                    heap.push(TimestampedLink { dt, seq, link });
                    seq += 1;
                    if heap.len() > limit {
                        heap.pop();
                    }
                    ControlFlow::Continue(())
                },
            )?;
            let mut out: Vec<DecoratedLinkExpression> = Vec::with_capacity(heap.len());
            while let Some(r) = heap.pop() {
                out.push(r.link);
            }
            // heap pops largest-first → out is currently DESC; flip to ASC.
            out.reverse();
            Ok(out)
        } else {
            // Descending: keep K largest. `Reverse` inverts the heap so it
            // evicts the smallest whenever size exceeds `limit`.
            let mut heap: BinaryHeap<Reverse<TimestampedLink>> =
                BinaryHeap::with_capacity(limit + 1);
            self.for_each_matched_link(
                stop,
                source,
                predicate,
                target,
                from_date,
                until_date,
                |link| {
                    let dt =
                        ChronoDateTime::parse_from_rfc3339(&link.timestamp).unwrap_or_default();
                    heap.push(Reverse(TimestampedLink { dt, seq, link }));
                    seq += 1;
                    if heap.len() > limit {
                        heap.pop();
                    }
                    ControlFlow::Continue(())
                },
            )?;
            let mut out: Vec<DecoratedLinkExpression> = Vec::with_capacity(heap.len());
            while let Some(Reverse(r)) = heap.pop() {
                out.push(r.link);
            }
            // Reverse-heap pops smallest-first → out is currently ASC; flip to DESC.
            out.reverse();
            Ok(out)
        }
    }

    /// Iterate over all links matching the given filters, calling `callback`
    /// for each. The callback returns `ControlFlow::Break(())` to stop early.
    /// Shared by [`Self::query_links`] and
    /// [`Self::query_links_top_n_by_timestamp`] so the (gnarly) RocksDB
    /// reifier walk lives in exactly one place.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn for_each_matched_link<F>(
        &self,
        stop: &EvalStop,
        source: Option<&str>,
        predicate: Option<&str>,
        target: Option<&str>,
        from_date: Option<&str>,
        until_date: Option<&str>,
        mut callback: F,
    ) -> Result<(), Error>
    where
        F: FnMut(DecoratedLinkExpression) -> std::ops::ControlFlow<()>,
    {
        #[cfg(test)]
        let _eval_count = eval_count::one();
        // The shared store, then the viewer's private store; in each, the admitted links, then
        // the links that are not when the handle reads them.
        for store in self.read_stores() {
            for graph in self.read_graphs() {
                let flow = Self::scan_links(
                    &store,
                    graph,
                    stop,
                    (source, predicate, target),
                    (from_date, until_date),
                    &mut callback,
                )?;
                if flow.is_break() {
                    return Ok(());
                }
            }
        }
        Ok(())
    }

    /// [`Self::for_each_matched_link`] over one store. `Break` when the callback stopped it.
    fn scan_links<F>(
        store: &Store,
        graph: GraphNameRef<'_>,
        stop: &EvalStop,
        (source, predicate, target): (Option<&str>, Option<&str>, Option<&str>),
        (from_date, until_date): (Option<&str>, Option<&str>),
        callback: &mut F,
    ) -> Result<std::ops::ControlFlow<()>, Error>
    where
        F: FnMut(DecoratedLinkExpression) -> std::ops::ControlFlow<()>,
    {
        use std::ops::ControlFlow;

        let source_node = source.map(NamedNode::new_unchecked);
        let predicate_node = predicate.map(NamedNode::new_unchecked);
        // Targets pass through the same wire→Term translation used at write
        // time so a wildcard query for a typed-literal target hits the same
        // POS index entry the write created.
        let target_term = target.map(target_to_storage_term);

        let s_ref = source_node.as_ref().map(|n| n.as_ref().into());
        let p_ref = predicate_node.as_ref().map(|n| n.as_ref());
        let t_ref: Option<TermRef> = target_term.as_ref().map(|t| match t {
            Term::NamedNode(n) => TermRef::NamedNode(n.as_ref()),
            Term::Literal(l) => TermRef::Literal(l.as_ref()),
            Term::BlankNode(b) => TermRef::BlankNode(b.as_ref()),
            Term::Triple(_) => {
                TermRef::NamedNode(NamedNodeRef::new_unchecked("ad4m://unreachable"))
            }
        });

        let rdf_reifies = NamedNodeRef::new_unchecked(RDF_REIFIES);

        // Search direct triples in the link graph
        for quad_result in store.quads_for_pattern(s_ref, p_ref, t_ref, Some(graph)) {
            if stop.is_stopped() {
                return Err(stop
                    .stopped_err("link scan")
                    .unwrap_or_else(|| anyhow!("query cancelled")));
            }
            let quad = quad_result?;

            // Skip reifier and metadata predicates — only process data triples
            let pred_str = quad.predicate.as_str();
            if is_link_metadata(pred_str) {
                continue;
            }

            let src = match &quad.subject {
                NamedOrBlankNode::NamedNode(n) => n.as_str().to_string(),
                _ => continue,
            };
            let pred = quad.predicate.as_str().to_string();
            // Re-serialise stored typed literals back into the wire-format
            // `literal:*:` URL so downstream consumers see the shape the SDK
            // expects, regardless of how the value is held in oxigraph.
            let tgt = match &quad.object {
                Term::NamedNode(_) | Term::Literal(_) => {
                    storage_term_to_target_string(&quad.object)
                }
                _ => continue,
            };

            // Build triple term for reifier lookup
            let triple_term = Triple::new(
                quad.subject.clone(),
                quad.predicate.clone(),
                quad.object.clone(),
            );

            // Find all reifiers for this triple
            for reifier_quad in store.quads_for_pattern(
                None,
                Some(rdf_reifies),
                Some(TermRef::Triple(&triple_term)),
                Some(graph),
            ) {
                let rq = reifier_quad?;
                let reifier_node = match &rq.subject {
                    NamedOrBlankNode::NamedNode(n) => n,
                    _ => continue,
                };

                let reifier_subject: NamedOrBlankNodeRef = reifier_node.as_ref().into();

                // Fetch ALL annotations in one pattern scan instead of 6
                // separate quads_for_pattern calls. Each call to oxigraph's
                // quads_for_pattern materialises an iterator (and likely a
                // RocksDB snapshot); for a 10K-row query that's 6 × 10K =
                // 60K iterator allocations on the hot path. One pass cuts
                // that to 1 per link.
                let mut author = String::new();
                let mut timestamp = String::new();
                let mut proof_key = String::new();
                let mut proof_sig = String::new();
                let mut proof_valid_str = String::new();
                let mut proof_anchor = String::new();
                let mut verdict_str = String::new();
                let mut person = String::new();
                let mut by_bot = String::new();
                let mut status_val = String::new();
                let mut wire_target = None;
                let mut wire_timestamp = None;
                for ann_quad in
                    store.quads_for_pattern(Some(reifier_subject), None, None, Some(graph))
                {
                    let aq = ann_quad?;
                    let pred_str = aq.predicate.as_str();
                    let Some(value) = fact_text(&aq.object) else {
                        continue;
                    };
                    match pred_str {
                        ONT_AUTHOR => author = value,
                        ONT_TIMESTAMP => timestamp = value,
                        ONT_PROOF_KEY => proof_key = value,
                        ONT_PROOF_SIG => proof_sig = value,
                        ONT_PROOF_VALID => proof_valid_str = value,
                        ONT_PROOF_ANCHOR => proof_anchor = value,
                        ONT_LINK_VERDICT => verdict_str = value,
                        ONT_PERSON => person = value,
                        ONT_BY_BOT => by_bot = value,
                        ONT_STATUS => status_val = value,
                        ONT_WIRE_TARGET => wire_target = Some(value),
                        ONT_WIRE_TIMESTAMP => wire_timestamp = Some(value),
                        _ => {}
                    }
                }

                // Skip links without required metadata
                if author.is_empty() || timestamp.is_empty() {
                    continue;
                }

                // Apply date filters using proper DateTime parsing
                // (string comparison is unreliable when subsecond precision differs)
                if let Some(from) = from_date {
                    match (
                        ChronoDateTime::parse_from_rfc3339(timestamp.as_str()),
                        ChronoDateTime::parse_from_rfc3339(from),
                    ) {
                        (Ok(ts), Ok(fd)) => {
                            if ts < fd {
                                continue;
                            }
                        }
                        _ => {
                            // Fallback to string comparison if parsing fails
                            if timestamp.as_str() < from {
                                continue;
                            }
                        }
                    }
                }
                if let Some(until) = until_date {
                    match (
                        ChronoDateTime::parse_from_rfc3339(timestamp.as_str()),
                        ChronoDateTime::parse_from_rfc3339(until),
                    ) {
                        (Ok(ts), Ok(ud)) => {
                            if ts > ud {
                                continue;
                            }
                        }
                        _ => {
                            // Fallback to string comparison if parsing fails
                            if timestamp.as_str() > until {
                                continue;
                            }
                        }
                    }
                }

                let (proof, verdict, person, by_bot) = decode_proof(
                    proof_key,
                    proof_sig,
                    &proof_anchor,
                    &verdict_str,
                    &proof_valid_str,
                    &person,
                    &by_bot,
                );
                let status = status_from_str(&status_val);

                let link = DecoratedLinkExpression {
                    author,
                    timestamp: wire_timestamp.unwrap_or(timestamp),
                    data: Link {
                        source: src.clone(),
                        predicate: if pred.is_empty() {
                            None
                        } else {
                            Some(pred.clone())
                        },
                        target: wire_target.unwrap_or_else(|| tgt.clone()),
                    },
                    proof,
                    status,
                    verdict: Some(verdict),
                    person,
                    by_bot,
                };

                if let ControlFlow::Break(_) = callback(link) {
                    return Ok(ControlFlow::Break(()));
                }
            }
        }

        Ok(ControlFlow::Continue(()))
    }

    /// Find a specific link by source, predicate, target, author, and timestamp, admitted or
    /// not: a write that names a stored link (a removal, an update) reaches an invalid or
    /// `cantCheck` link as well.
    pub fn get_link(
        &self,
        stop: &EvalStop,
        source: &str,
        predicate: Option<&str>,
        target: &str,
        author: &str,
        timestamp: &str,
    ) -> Result<Option<DecoratedLinkExpression>, Error> {
        let links = self.with_unadmitted().query_links(
            stop,
            Some(source),
            predicate,
            Some(target),
            None,
            None,
            None,
        )?;
        Ok(links
            .into_iter()
            .find(|l| l.author == author && l.timestamp == timestamp))
    }

    /// Get all links with the given source.
    pub fn get_links_by_source(
        &self,
        stop: &EvalStop,
        source: &str,
    ) -> Result<Vec<DecoratedLinkExpression>, Error> {
        self.query_links(stop, Some(source), None, None, None, None, None)
    }

    /// Get all links with the given target.
    pub fn get_links_by_target(
        &self,
        stop: &EvalStop,
        target: &str,
    ) -> Result<Vec<DecoratedLinkExpression>, Error> {
        self.query_links(stop, None, None, Some(target), None, None, None)
    }

    /// Whether the link triple `source predicate target` is stored, whoever
    /// wrote it. One index lookup on the direct triple, without reading the
    /// link's annotations.
    pub(crate) fn has_triple(
        &self,
        source: &str,
        predicate: &str,
        target: &str,
    ) -> Result<bool, Error> {
        let target = target_to_storage_term(target);
        for store in self.read_stores() {
            for graph in self.read_graphs() {
                let quad = QuadRef::new(
                    NamedNodeRef::new_unchecked(source),
                    NamedNodeRef::new_unchecked(predicate),
                    target.as_ref(),
                    graph,
                );
                if store.contains(quad)? {
                    return Ok(true);
                }
            }
        }
        Ok(false)
    }

    /// Whether the store holds `link` (by its reifier) as `Shared`. One index
    /// lookup on the reifier's status, without a query.
    pub(crate) fn holds_shared(&self, link: &LinkExpression) -> Result<bool, Error> {
        let status = literal(status_str(&LinkStatus::Shared));
        for graph in link_graphs() {
            if self.store.contains(QuadRef::new(
                make_reifier_iri(link).as_ref(),
                NamedNodeRef::new_unchecked(ONT_STATUS),
                status.as_ref(),
                graph,
            ))? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// `(predicate, other end)` of every link triple with `node` at either
    /// end, and with `predicate` when one is given, other ends in wire
    /// spelling. `None` when there are more than `limit`: the caller asked to
    /// stop there.
    pub(crate) fn neighbours(
        &self,
        node: &str,
        predicate: Option<&str>,
        limit: usize,
    ) -> Result<Option<Vec<(String, String)>>, Error> {
        let mut out = Vec::new();
        let as_subject = NamedNodeRef::new_unchecked(node);
        let predicate = predicate.map(NamedNodeRef::new_unchecked);
        let as_object = target_to_storage_term(node);
        for (store, graph) in self
            .read_stores()
            .iter()
            .flat_map(|s| self.read_graphs().into_iter().map(move |g| (s, g)))
        {
            for quad in
                store.quads_for_pattern(Some(as_subject.into()), predicate, None, Some(graph))
            {
                let quad = quad?;
                out.push((
                    quad.predicate.as_str().to_string(),
                    storage_term_to_target_string(&quad.object),
                ));
                if out.len() > limit {
                    return Ok(None);
                }
            }
            for quad in
                store.quads_for_pattern(None, predicate, Some(as_object.as_ref()), Some(graph))
            {
                let quad = quad?;
                let NamedOrBlankNode::NamedNode(source) = &quad.subject else {
                    continue;
                };
                // A reifier's annotations can carry the same literal; they are
                // not links.
                if source.as_str().starts_with("link:") {
                    continue;
                }
                out.push((
                    quad.predicate.as_str().to_string(),
                    source.as_str().to_string(),
                ));
                if out.len() > limit {
                    return Ok(None);
                }
            }
        }
        Ok(Some(out))
    }

    /// Get all links with the given predicate.
    pub fn get_links_by_predicate(
        &self,
        stop: &EvalStop,
        predicate: &str,
    ) -> Result<Vec<DecoratedLinkExpression>, Error> {
        self.query_links(stop, None, Some(predicate), None, None, None, None)
    }

    /// Run `prepared` on the dataset of this handle: the shared store, and the viewer's private
    /// store with it when that holds a link ([`overlay::Overlay`]). A read of the shared store's
    /// admitted links takes the store's own snapshot, with the dataset set on the query
    /// ([`overlay::admitted_only`]).
    fn execute_on_view(
        &self,
        mut prepared: oxigraph::sparql::PreparedSparqlQuery,
    ) -> Result<QueryResults<'static>, oxigraph::sparql::QueryEvaluationError> {
        let private = self.view_private();
        if private.is_none() && !self.private_only && !self.unadmitted {
            overlay::admitted_only(prepared.dataset_mut());
            return prepared.on_store(&self.store).execute();
        }
        prepared
            .on_queryable_dataset(overlay::Overlay {
                shared: (!self.private_only).then(|| self.store.clone()),
                private: private.map(|p| p.store.clone()),
                unadmitted: self.unadmitted,
            })
            .execute()
    }

    fn sparql_evaluator(&self, stop: &EvalStop) -> SparqlEvaluator {
        prefixes::with_prefixes(SparqlEvaluator::new())
            .with_cancellation_token(stop.token.clone())
            .with_custom_function(
                NamedNode::new_unchecked("ad4m://fn/strip_html"),
                strip_html_fn,
            )
            .with_custom_function(
                NamedNode::new_unchecked("ad4m://fn/expression_data"),
                expression_data_fn,
            )
    }

    fn link_from_solution(
        &self,
        solution: &oxigraph::sparql::QuerySolution,
    ) -> Option<DecoratedLinkExpression> {
        let source = match solution.get("source")? {
            Term::NamedNode(n) => n.as_str().to_string(),
            _ => return None,
        };
        let predicate = match solution.get("predicate")? {
            Term::NamedNode(n) => {
                let s = n.as_str().to_string();
                if s.is_empty() {
                    None
                } else {
                    Some(s)
                }
            }
            _ => return None,
        };
        // SPARQL solutions may bind ?target to either a NamedNode (raw IRI
        // target) or a typed Literal (post-typed-literal-migration storage).
        // Both are serialised back to the wire-format `literal:*:` form via
        // `storage_term_to_target_string` so callers see a stable shape,
        // unless the link was signed over another encoding (`?wireTarget`).
        let target = match solution.get("target")? {
            t @ Term::NamedNode(_) | t @ Term::Literal(_) => match solution.get("wireTarget") {
                Some(Term::Literal(w)) => w.value().to_string(),
                _ => storage_term_to_target_string(t),
            },
            _ => return None,
        };

        let get_str =
            |var: &str| -> String { solution.get(var).and_then(fact_text).unwrap_or_default() };

        let author = get_str("author");
        let timestamp = match get_str("wireTimestamp") {
            signed if signed.is_empty() => get_str("timestamp"),
            signed => signed,
        };
        let proof_key = get_str("proofKey");
        let proof_sig = get_str("proofSig");
        let (proof, verdict, person, by_bot) = decode_proof(
            proof_key,
            proof_sig,
            &get_str("proofAnchor"),
            &get_str("linkVerdict"),
            &get_str("proofValid"),
            &get_str("person"),
            &get_str("byBot"),
        );
        let status = status_from_str(&get_str("status"));

        Some(DecoratedLinkExpression {
            author,
            timestamp,
            data: Link {
                source,
                predicate,
                target,
            },
            proof,
            status,
            verdict: Some(verdict),
            person,
            by_bot,
        })
    }

    /// Execute a read-only SPARQL SELECT query, returning a JSON string.
    /// All data lives in the default graph — no union graph needed.
    ///
    /// Applies wire-format hydration to `?target`/`?t` bindings — this is
    /// the internal convention AD4M's own hydration/relation/projection
    /// query builders rely on. For query text supplied by an external or
    /// untrusted caller (who has no reason to expect — or want — a
    /// same-named variable of their own silently reformatted), use
    /// [`Self::query_arbitrary`] instead.
    pub fn query(&self, stop: &EvalStop, query_string: &str) -> Result<String, Error> {
        self.query_internal(stop, query_string, true)
    }

    /// Execute a caller-supplied read-only SPARQL SELECT query (e.g. the
    /// `perspective.querySparql` RPC). Unlike [`Self::query`], this never
    /// re-encodes `?target`/`?t` bindings as wire-format `literal:*:`
    /// strings — those names are purely an internal convention, and an
    /// external caller choosing the same name for something unrelated
    /// (say, `SELECT ?target WHERE { ?r <ad4m://ontology/author> ?target }`)
    /// should get its plain lexical value back, not a silently mangled one.
    pub fn query_arbitrary(&self, stop: &EvalStop, query_string: &str) -> Result<String, Error> {
        self.query_internal(stop, query_string, false)
    }

    /// [`Self::run_query`], timed (see [`timed`]).
    fn query_internal(
        &self,
        stop: &EvalStop,
        query_string: &str,
        hydrate_target_vars: bool,
    ) -> Result<String, Error> {
        timed(query_string, || {
            self.run_query(stop, query_string, hydrate_target_vars)
        })
    }

    fn run_query(
        &self,
        stop: &EvalStop,
        query_string: &str,
        hydrate_target_vars: bool,
    ) -> Result<String, Error> {
        // A stop that already fired must fail even on an empty store:
        // Oxigraph consults the token per quad it reads, so a query that
        // reads no quads would otherwise return `[]` as if nothing cancelled.
        if let Some(err) = stop.stopped_err("query") {
            return Err(err);
        }
        validate_readonly_query(query_string)?;
        #[cfg(test)]
        self.query_log
            .lock()
            .map_err(|_| anyhow!("SPARQL store query log lock poisoned"))?
            .push(query_string.to_string());
        #[cfg(test)]
        let _eval_count = eval_count::one();

        let prepared = self
            .sparql_evaluator(stop)
            .parse_query(query_string)
            .map_err(|e| anyhow!("Failed to parse SPARQL query: {}", e))?;
        let results = self.execute_on_view(prepared).map_err(|e| {
            let truncated = &query_string[..query_string.len().min(500)];
            stop.stopped_err("query")
                .unwrap_or_else(|| anyhow!("SPARQL query failed: {}\nQuery: {}", e, truncated))
        })?;

        match results {
            QueryResults::Solutions(solutions) => {
                let vars: Vec<String> = solutions
                    .variables()
                    .iter()
                    .map(|v| v.as_str().to_string())
                    .collect();
                let mut rows = Vec::new();
                for solution in solutions {
                    let solution = solution
                        .map_err(|e| stop.stopped_err("query").unwrap_or_else(|| anyhow!(e)))?;
                    let mut row = serde_json::Map::new();
                    for var in &vars {
                        if let Some(term) = solution.get(var.as_str()) {
                            // Variables named `target` (or `t`) are special:
                            // hydration / relation collection / projection
                            // code consumes them as wire-format `literal:*:`
                            // URLs.  Round-tripping typed literals back
                            // through [`storage_term_to_target_string`]
                            // keeps the JSON shape the SDK expects (an
                            // `xsd:integer 5` becomes `literal:number:5` and
                            // hydrates to a JSON `5`, not the string `"5"`).
                            // All other variables emit the lexical form so
                            // SPARQL `FILTER(STR(?x) = ...)` and `COUNT`
                            // consumers continue to see the raw value. Only
                            // applied for internal callers — see
                            // `query_arbitrary` for external/untrusted queries.
                            let is_target_var =
                                hydrate_target_vars && (var == "target" || var == "t");
                            let val = match term {
                                Term::NamedNode(n) => Value::String(n.as_str().to_string()),
                                Term::Literal(l) => {
                                    if is_target_var {
                                        Value::String(storage_term_to_target_string(term))
                                    } else {
                                        // A time reads as links write it ([`facts`]).
                                        Value::String(facts::timestamp_text(l))
                                    }
                                }
                                Term::BlankNode(b) => Value::String(format!("_:{}", b.as_str())),
                                Term::Triple(_) => Value::Null,
                            };
                            row.insert(var.clone(), val);
                        }
                    }
                    rows.push(Value::Object(row));
                }
                #[cfg(test)]
                self.query_rows
                    .lock()
                    .map_err(|_| anyhow!("SPARQL store query log lock poisoned"))?
                    .push((query_string.to_string(), rows.len()));
                Ok(serde_json::to_string(&rows)?)
            }
            QueryResults::Boolean(b) => Ok(serde_json::to_string(&b)?),
            QueryResults::Graph(triples) => {
                let mut rows: Vec<serde_json::Map<String, Value>> = Vec::new();
                for triple_result in triples {
                    let triple = triple_result?;
                    let mut row = serde_json::Map::new();
                    row.insert(
                        "subject".to_string(),
                        Value::String(triple.subject.to_string()),
                    );
                    row.insert(
                        "predicate".to_string(),
                        Value::String(triple.predicate.to_string()),
                    );
                    row.insert(
                        "object".to_string(),
                        Value::String(triple.object.to_string()),
                    );
                    rows.push(row);
                }
                Ok(serde_json::to_string(&rows)?)
            }
        }
    }

    /// Async wrapper around `query()` that runs the blocking SPARQL operation
    /// on a dedicated thread pool to avoid blocking the tokio runtime.
    /// `stop` decides when the eval ends: the gate that owns it fires it and
    /// the eval stops itself, reporting why.
    pub async fn query_async(&self, stop: &EvalStop, query_string: &str) -> Result<String, Error> {
        let store = self.clone();
        let stop = stop.clone();
        let query = query_string.to_string();
        // The phase is recorded here, on the awaiting side: the blocking pool's thread is not
        // in the call's task, so `call_diag::phase` would find no call there.
        let started = crate::rt::time::Instant::now();
        let result = crate::rt::spawn_blocking(move || store.query(&stop, &query))
            .await
            .map_err(|e| anyhow!("spawn_blocking join error: {}", e))?;
        crate::call_diag::phase("sparql", started.elapsed());
        result
    }

    /// `query_arbitrary` on the blocking pool under `stop` — the eval checks
    /// the token itself, so a stopped eval really ends (the oxigraph
    /// cancellation token fires in its inner quad loop), not merely its
    /// caller stops waiting. The error it reports says why: the deadline
    /// with its value, or cancelled.
    ///
    /// There is no race here on purpose: the gate on the caller's side
    /// already drops when the call's future ends, cancelling the token, so
    /// awaiting the worker is enough — and a cancelled call's running-query
    /// slot stays held (on the `EvalStop`) until the eval reports it ended.
    pub async fn query_cancellable(
        &self,
        stop: &EvalStop,
        query_string: &str,
    ) -> Result<String, Error> {
        let store = self.clone();
        let stop = stop.clone();
        let query = query_string.to_string();
        // query_arbitrary, not query: this is the arbitrary-caller-supplied-
        // SPARQL entry point (matches the non-cancellable sparql_query path
        // one level up in perspective_instance.rs). `query()` re-encodes
        // external ?target/?t bindings into AD4M's internal literal:*: wire
        // format, which callers of an ad-hoc query string have no reason to
        // expect (CodeRabbit review, PR #855).
        crate::rt::spawn_blocking(move || store.query_arbitrary(&stop, &query))
            .await
            .map_err(|e| anyhow!("spawn_blocking join error: {}", e))?
    }

    /// Remove all triples from the store, except the receipts ([`RECEIPTS_GRAPH`]): a link
    /// written again afterwards keeps the time its statement was first received.
    pub fn clear(&self) -> Result<(), Error> {
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        // Clearing the default graph leaves the auxiliary space as it is: the
        // index is emptied after it, with every class unready in between.
        self.scope_index.begin_rebuild(&self.store)?;
        let cleared = self.store.clear_graph(GraphNameRef::DefaultGraph);
        // The classes and current values are derived from the links: no link, neither.
        let derived = type_index::DERIVED_GRAPHS
            .iter()
            .copied()
            .chain([UNADMITTED_GRAPH])
            .try_for_each(|g| {
                self.store
                    .clear_graph(GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(g)))
            });
        // The private stores hold links too.
        let privates: Result<(), Error> = self.private.all().iter().try_for_each(|p| p.clear());
        self.note_write(WriteDelta::Other);
        cleared?;
        derived?;
        privates?;
        self.scope_index.clear(&self.store)?;
        Ok(())
    }

    /// [`Self::clear`] up to the write it records, with the index not yet
    /// emptied: a clear paused there. [`Self::finish_clear`] ends it.
    #[cfg(test)]
    pub(crate) fn begin_clear_for_test(&self) -> Result<(), Error> {
        let _writer = self.writer.lock().unwrap();
        self.scope_index.begin_rebuild(&self.store)?;
        self.store.clear_graph(GraphNameRef::DefaultGraph)?;
        self.store
            .clear_graph(GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(
                UNADMITTED_GRAPH,
            )))?;
        self.note_write(WriteDelta::Other);
        Ok(())
    }

    /// The rest of a clear [`Self::begin_clear_for_test`] began.
    #[cfg(test)]
    pub(crate) fn finish_clear(&self) -> Result<(), Error> {
        let _writer = self.writer.lock().unwrap();
        self.scope_index.clear(&self.store)
    }

    /// Flush pending writes to disk.
    /// This ensures RocksDB memtable data is written to SST files,
    /// allowing the memtable memory to be reclaimed.
    #[cfg(not(target_arch = "wasm32"))]
    pub fn flush(&self) -> Result<(), Error> {
        for private in self.private.all() {
            private.flush()?;
        }
        self.store
            .flush()
            .map_err(|e| anyhow!("SPARQL store flush failed: {}", e))
    }

    /// Write a consistent point-in-time copy of this store to `target`, which
    /// must not exist yet: a RocksDB checkpoint, with the data files
    /// hard-linked when `target` is on the same filesystem. Copying the live
    /// store directory instead can capture files that do not belong together,
    /// because writes and compaction keep changing it.
    #[cfg(not(target_arch = "wasm32"))]
    pub fn backup(&self, target: &std::path::Path) -> Result<(), Error> {
        self.store
            .backup(target)
            .map_err(|e| anyhow!("SPARQL store backup to {:?} failed: {}", target, e))?;
        std::fs::write(target.join("AD4M_FORMAT"), "3")?;
        // The private stores go beside it, in the layout of a perspective's directory
        // (`private/{agent-key}/sparql_store`), so a restore brings them back.
        let Some(perspective_dir) = target.parent() else {
            return Ok(());
        };
        for (did, private) in self.private.open_stores() {
            let agent_dir = perspective_dir
                .join(private::PRIVATE_DIR)
                .join(private::agent_key(&did));
            std::fs::create_dir_all(&agent_dir)
                .map_err(|e| anyhow!("Failed to create {:?}: {}", agent_dir, e))?;
            private::write_agent_file(&agent_dir, &did)?;
            private.backup(&agent_dir.join("sparql_store"))?;
        }
        Ok(())
    }

    /// Replace every link in the store with `links`, except those in the
    /// store's own metadata vocabulary, which no store keeps. The receipts
    /// stay, as in [`Self::clear`]. The clear, the rewrite and the type and
    /// scope index entries that follow from it are one
    /// transaction under the writer lock: a read in one SPARQL query or one
    /// store call sees the old links or the new ones, never an empty or partly
    /// written store. A read that makes several store calls, such as the scan
    /// in `for_each_matched_link`, takes a snapshot per call and can still
    /// see both sides, as it can with any write. A reload that
    /// fails (a link without a status) leaves the store as it was. The bulk
    /// loader of [`Self::import_links_file`] only adds quads, so it cannot
    /// do this.
    ///
    /// A `Local` link goes where a write puts it: its owner's private store
    /// ([`Self::write_link`]). The private stores are cleared and rewritten
    /// after the shared store commits, so they are not part of its transaction.
    ///
    /// `reload` is for import and recovery only. Its one production caller
    /// is boot rebuilding an empty store from the persisted link list, and
    /// it keeps nothing of the store it replaces: no earlier admission
    /// order survives it. Every re-inserted link is judged fresh, exactly
    /// like a link arriving through `import_perspective` — a rebuilt link
    /// waits for a store-confirmed head the way an imported one does; it is
    /// not "the link that was already there" just because it stood in this
    /// store before. Do not reach for it to reorder or re-admit links in a
    /// live store.
    pub fn reload(&self, links: Vec<LinkExpression>) -> Result<(), Error> {
        let skip = |link: &LinkExpression| {
            let refused = refuse_link_metadata(link).is_err();
            if refused {
                log::warn!(
                    "SPARQL reload: skipping a link in the metadata vocabulary: {} -[{}]-> {}",
                    link.data.source,
                    link.data.predicate.as_deref().unwrap_or(""),
                    link.data.target
                );
            }
            refused
        };
        let (local, here): (Vec<_>, Vec<_>) = links.into_iter().partition(|link| {
            self.peer.is_none() && link.status.as_ref() == Some(&LinkStatus::Local)
        });
        {
            let _writer = self
                .writer
                .lock()
                .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
            let mut tx = self.store.start_transaction()?;
            // The triples the reload removes and the ones it writes: the scope
            // index reconciles both in this transaction.
            let mut diff = VerifiedDiff::default();
            for quad in tx.quads_for_pattern(
                None,
                Some(NamedNodeRef::new_unchecked(RDF_REIFIES)),
                None,
                Some(GraphNameRef::DefaultGraph),
            ) {
                if let Term::Triple(triple) = quad?.object {
                    if let NamedOrBlankNode::NamedNode(subject) = triple.subject {
                        diff.push(subject, triple.predicate, triple.object);
                    }
                }
            }
            for graph in link_graphs() {
                tx.clear_graph(graph)?;
            }
            for link in here.iter().filter(|link| !skip(link)) {
                write_link_quads(&mut tx, link, explicit_status(link)?, false)?;
                let (source, predicate, target) = make_direct_triple(link);
                diff.push(source, predicate, target);
            }
            // The classes and current values of the new links, in the same commit.
            type_index::rebuild(&mut tx, self.peer_store(), &self.type_rules())?;
            self.commit_indexed(tx, &diff)?;
            self.note_write(WriteDelta::Other);
        }
        if self.peer.is_none() {
            for private in self.private.all() {
                private.clear()?;
            }
            for link in local.iter().filter(|link| !skip(link)) {
                self.write_link(link, false)?;
            }
        }
        // wasm32 stores are in memory: there is no flush and nothing to flush.
        #[cfg(not(target_arch = "wasm32"))]
        self.flush()?;
        Ok(())
    }

    /// Load the `links` of a perspective-export file — the shape
    /// `runtime.exportData {type:"perspective"}` writes — in one commit per
    /// store, holding the writer lock for the whole load so no other write
    /// interleaves.
    ///
    /// An import adds links that are new to the perspective: every link
    /// that imports lands through a bulk loader, one for the shared store
    /// and one for each agent's private store that takes `Local` links of the
    /// file ([`private::PrivateLoads`]). The loaders commit once each, the
    /// shared one first; the commits are not one transaction across stores.
    /// The whole file is refused — nothing committed, the staged SSTs
    /// dropped with the loaders — when
    /// - a file link's reifier already stands in the shared store, or, for a
    ///   `Local` link, in its owner's private store (the pre-load snapshot
    ///   reads decide this; staged bulk data is invisible until commit),
    /// - a reifier appears twice in the file (a covered link counts: the
    ///   repeat is refused too), or
    /// - a Shared tombstone in the file whose own signature verifies
    ///   ends a link stored before the import or another link in the
    ///   file, in either order — an import adds links, it never
    ///   retracts.
    ///
    /// Unchanged from the write path: a link in the store's own metadata
    /// vocabulary is skipped and counted, as [`SparqlStore::reload`]
    /// does; a file link a stored tombstone already ends is `covered` —
    /// not written — as `ended_by_stored` decides; a link without a
    /// status imports as [`LinkStatus::Shared`]; and each link's verdict
    /// is computed from its signature as [`write_link_quads_proof`] does — a
    /// forged file cannot import a `true` verdict. The load itself reads no
    /// key log: the caller reads the file's signers first
    /// ([`import_file_signers`]) and hands in the answers as `signers`. A
    /// `Shared` link whose signer has no answer there or in the key map is
    /// stored `cantCheck` if unanchored ([`LinkExpression::check_imported`]),
    /// and the periodic re-check ([`PerspectiveInstance::recheck_links`],
    /// scope `CantCheck`) reads the log and judges it. A `Local` link is
    /// judged as a write judges it: the re-check reads no private store. A
    /// tombstone that ends nothing bulk-loads like any link. A `Local` link
    /// goes to the private store of this handle's viewer, the owner the
    /// import names: the file does not name who stored it. With no viewer,
    /// a file that holds one is refused.
    ///
    /// A refusal of the file's content is an [`ImportRefused`] error (the
    /// RPC answers 400); a failure of the load itself (disk, worker,
    /// parser) is any other error (500). When links were added the store's
    /// write generation advances, so readers that cache by generation see
    /// the load. The key `links` is read as JSON reads it, so an escaped
    /// spelling of it is the same key.
    ///
    /// The file is streamed, never read whole (a snapshot of a large
    /// perspective is gigabytes). The load is a three-stage
    /// pipeline: one thread walks the file's bytes with [`ElementScan`]
    /// and hands [`IMPORT_SEGMENT_BYTES`]-sized segments of raw JSON to
    /// a worker pool; every worker parses its segment's elements with
    /// `serde_json::from_slice` and classifies them; the loader thread
    /// consumes the results as they arrive — the checks are
    /// order-independent, so no reorder is needed — feeding the bulk
    /// loader, whose own threads write the SSTs. A file that is not
    /// exactly a `{"links":[…]}` document (another top-level member, a
    /// non-object element, a stray comma, an unclosed array, trailing
    /// garbage, a truncated file) fails, and nothing of it is committed.
    pub fn import_links_file(
        &self,
        path: &std::path::Path,
        signers: &ImportSigners,
    ) -> Result<LinkImportStats, Error> {
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        let loaded = self.import_segmented(path, signers);
        // The classes still building build again, over the links the file added: the
        // ones that were building when it came, and the ones whose entries the import
        // could not write. A class that was ready is ready again already.
        match self.scope_index.unfinished(&self.store) {
            Ok(rules) => {
                for rule in rules {
                    self.spawn_scope_build(rule);
                }
            }
            Err(e) => log::error!("Scope index: cannot resume builds after import: {e}"),
        }
        let stats = loaded?;
        if stats.imported > 0 {
            // The load wrote no diff: the generation moves here, under the writer lock, so a
            // reader keyed on it (the auto-processor's transcript rows) reads the new links.
            self.note_write(WriteDelta::Other);
        }
        Ok(stats)
    }

    /// [`Self::import_links_file`] without the builds it starts: the marks
    /// stay as the import leaves them.
    #[cfg(test)]
    pub(crate) fn import_links_file_without_builds(
        &self,
        path: &std::path::Path,
    ) -> Result<LinkImportStats, Error> {
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        self.import_segmented(path, &ImportSigners::default())
    }

    /// The load: scan-segments ‖ worker pool ‖ the bulk loader, consumed
    /// in arrival order (see [`import_links_file`](Self::import_links_file)).
    /// A segment lost to a dead worker is caught by counting: the scanner
    /// reports how many it sent and this thread counts how many it
    /// consumed.
    fn import_segmented(
        &self,
        path: &std::path::Path,
        signers: &ImportSigners,
    ) -> Result<LinkImportStats, Error> {
        // The signature check is the load's one CPU-bound step; quad
        // building and element parsing ride along on the same workers.
        // The loader writes no scope index entry: every class goes back to building
        // before it opens (a transaction cannot start while a loader is open), so no
        // query reads the index as ready over members the file adds, and a crash
        // after the ingest resumes the builds. After the loader's commit, the
        // classes that were ready get the entries of the file's links and are ready
        // again (`scope_index::import`); `import_links_file` starts the builds of the
        // others, and of these when that step failed. A file the store refuses leaves
        // the builds to run over the unchanged store.
        let ready = Arc::new(self.scope_index.ready_rules());
        self.scope_index.begin_rebuild(&self.store)?;
        let n_workers = std::thread::available_parallelism()
            .map(|n| n.get().saturating_sub(2).max(1))
            .unwrap_or(1);
        let (seg_tx, seg_rx) = std::sync::mpsc::sync_channel::<LinkSegment>(n_workers);
        let seg_rx = Arc::new(Mutex::new(seg_rx));
        let (quad_tx, quad_rx) = std::sync::mpsc::sync_channel::<Result<SegmentQuads, Error>>(4);

        // The tombstones the store already holds decide which file links
        // the bulk path must drop (`ended_by_stored`); collected once, each
        // check is a set lookup instead of a `query_links` per link.
        let ends_keys = Arc::new(crate::perspectives::monotonic::stored_tombstone_keys(self)?);

        let file = open_import_file(path)?;

        let (stats, candidates) = std::thread::scope(|scope| -> Result<_, Error> {
            let parser = scope.spawn(move || segment_elements(file, seg_tx));
            for _ in 0..n_workers {
                let seg_rx = Arc::clone(&seg_rx);
                let quad_tx = quad_tx.clone();
                let ends_keys = Arc::clone(&ends_keys);
                let ready = Arc::clone(&ready);
                let store = self;
                scope.spawn(move || loop {
                    let segment = match seg_rx.lock() {
                        Ok(rx) => rx.recv(),
                        Err(_) => return,
                    };
                    let Ok(segment) = segment else { return };
                    if quad_tx
                        .send(build_segment_quads(
                            store, &ends_keys, signers, &ready, &segment,
                        ))
                        .is_err()
                    {
                        return;
                    }
                });
            }
            // The channel closes once every worker's sender drops.
            drop(quad_tx);

            let mut stats = LinkImportStats::default();
            let mut candidates = Candidates::new();
            let mut private = private::PrivateLoads::new(scope, self);
            let mut loader = self.store.bulk_loader();
            let mut load_result: Result<(), Error> = Ok(());
            // `seen` dedups reifiers by their 64-bit `reifier_with_key`
            // keys: a collision would refuse two different reifiers — a
            // false refusal with negligible probability (~n²/2⁶⁵ at a
            // million links), accepted for a set a fraction the size of
            // one of IRIs. `coverable`/`named` are the two `EndsKey` hash
            // sets the in-file tombstone check intersects: every
            // coverable file link's key, and every valid file tombstone's
            // named key with its description for the refusal.
            let mut seen: HashSet<u64> = HashSet::new();
            let mut coverable: HashSet<u64> = HashSet::new();
            let mut named: HashMap<u64, String> = HashMap::new();
            let mut consumed = 0u64;
            while let Ok(batch) = quad_rx.recv() {
                match batch {
                    Ok(segment) => {
                        consumed += 1;
                        if let Err(e) = consume_segment(
                            segment,
                            &mut seen,
                            &mut coverable,
                            &mut named,
                            &mut stats,
                            &mut candidates,
                            &mut private,
                            &mut loader,
                        ) {
                            load_result = Err(e);
                            break;
                        }
                    }
                    Err(e) => {
                        load_result = Err(e);
                        break;
                    }
                }
            }
            drop(quad_rx);
            // A stopped load must not leave the scanner pushing segments
            // nobody drains: dropping the last receiver ends its next send.
            drop(seg_rx);

            let outcome = parser
                .join()
                .map_err(|_| anyhow!("Perspective import: the parser thread panicked"))?;
            // A loader or worker error reports before the scan's own —
            // it carries the refused link or the store's failure.
            load_result?;
            let (scan, sent) = outcome?;
            if !scan.sealed {
                // The staged SSTs are dropped uncommitted with the loaders.
                return Err(import_refused!(
                    "Perspective import: {:?} is not a perspective export ({})",
                    path,
                    if scan.surprise {
                        match scan.pos {
                            DocPos::Start | DocPos::LinksKey => "its only member may be `links`",
                            DocPos::Close | DocPos::Sealed => {
                                "it carries more than the `links` member"
                            }
                            _ => "its `links` is not an array of link objects",
                        }
                    } else {
                        "it is truncated"
                    }
                ));
            }
            // A short count means a worker died between taking a segment
            // and sending its result: the file cannot import with
            // elements missing.
            if consumed != sent {
                return Err(anyhow!("Perspective import: a worker dropped a segment"));
            }
            // The commit ingests the staged SSTs into the manifest —
            // durable without a memtable flush.
            // The writer lock excludes publication. Invalidate before links become visible;
            // even a failed refresh must not let a later equal-rules retry skip the rebuild.
            if stats.imported > 0 {
                self.invalidate_types();
                self.rebuild_all_owed
                    .store(true, std::sync::atomic::Ordering::Relaxed);
            }
            private.commit()?;
            loader.commit()?;
            Ok((stats, candidates))
        })?;
        if stats.imported > 0 {
            self.widen_table_cache();
        }
        // The load is committed: its links stand whether or not the index step
        // works. A failure leaves the marks building, and the builds that
        // `import_links_file` starts bring the index level.
        if let Err(e) = index_import(&self.store, &self.scope_index, &ready, &candidates) {
            log::error!("Scope index: the import's entries were not written: {e}");
        }
        Ok(stats)
    }

    /// Remove every link in the store's metadata vocabulary that a store
    /// written before [`is_link_metadata`] was refused still holds, and give
    /// each link one of them targeted back the facts it was signed with
    /// (#1564). Returns how many links it removed.
    ///
    /// It runs each time a perspective opens and keeps no record that it ran:
    /// a record in the store could be one more such link, and one outside it
    /// would not follow the store when a snapshot is restored. On a store
    /// with none of these links it only reads.
    ///
    /// A link in that vocabulary is the only reified triple with such a
    /// predicate: the store never reifies its own annotations. Each goes with
    /// its reifier, its annotations and its direct triple. The direct triple
    /// may equal an annotation the store wrote on the targeted reifier, so
    /// each targeted link is rewritten afterwards from the facts the
    /// targeted reifier holds that are its own: the author and timestamp
    /// whose [`make_reifier_iri`] is that reifier, and the key, signature and
    /// signed target that verify, if any do; its verdict is computed again.
    pub fn purge_link_metadata_links(&self) -> Result<usize, Error> {
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        let mut tx = self.store.start_transaction()?;
        let rdf_reifies = NamedNodeRef::new_unchecked(RDF_REIFIES);
        let mut metadata_links: Vec<(NamedOrBlankNode, Triple)> = Vec::new();
        for quad in tx.quads_for_pattern(
            None,
            Some(rdf_reifies),
            None,
            Some(GraphNameRef::DefaultGraph),
        ) {
            let quad = quad?;
            if let Term::Triple(triple) = quad.object {
                if is_link_metadata(triple.predicate.as_str()) {
                    metadata_links.push((quad.subject, *triple));
                }
            }
        }
        if metadata_links.is_empty() {
            return Ok(0);
        }

        let mut targeted: Vec<NamedNode> = metadata_links
            .iter()
            .filter_map(|(_, triple)| match &triple.subject {
                NamedOrBlankNode::NamedNode(n) => Some(n.clone()),
                _ => None,
            })
            .collect();
        targeted.sort();
        targeted.dedup();
        let mut restored = Vec::new();
        for reifier in &targeted {
            if let Some(link) = signed_link_of(&tx, reifier)? {
                restored.push(link);
            }
        }

        for (reifier, triple) in &metadata_links {
            let own: Vec<_> = tx
                .quads_for_pattern(
                    Some(reifier.as_ref()),
                    None,
                    None,
                    Some(GraphNameRef::DefaultGraph),
                )
                .collect::<Result<Vec<_>, _>>()?;
            for quad in &own {
                tx.remove(quad);
            }
            tx.remove(QuadRef::new(
                triple.subject.as_ref(),
                triple.predicate.as_ref(),
                triple.object.as_ref(),
                GraphNameRef::DefaultGraph,
            ));
        }
        for (link, status) in &restored {
            write_link_quads_proof(&mut tx, link, status, true, false)?;
        }
        // The removed triples, and the restored links whose verdicts the
        // removal may have changed.
        let mut diff = diff_of(restored.iter().map(|(link, _)| link));
        for (_, triple) in &metadata_links {
            if let NamedOrBlankNode::NamedNode(s) = &triple.subject {
                diff.push(s.clone(), triple.predicate.clone(), triple.object.clone());
            }
        }
        type_index::rebuild(&mut tx, self.peer_store(), &self.type_rules())?;
        self.commit_indexed(tx, &diff)?;
        self.note_write(WriteDelta::Other);
        Ok(metadata_links.len())
    }

    /// Test-only: the read queries this store (and its clones) ran so far, in order.
    #[cfg(test)]
    pub(crate) fn queries_run(&self) -> Vec<String> {
        self.query_log
            .lock()
            .map(|log| log.clone())
            .unwrap_or_default()
    }

    /// Test-only: how many writes the write log holds.
    #[cfg(test)]
    pub(crate) fn write_log_entries(&self) -> usize {
        self.write_log
            .lock()
            .map(|log| log.entry_count())
            .unwrap_or_default()
    }

    /// Test-only: each SELECT this store (and its clones) ran so far, with the
    /// number of rows it returned, in order.
    #[cfg(test)]
    pub(crate) fn query_rows_run(&self) -> Vec<(String, usize)> {
        self.query_rows
            .lock()
            .map(|log| log.clone())
            .unwrap_or_default()
    }

    /// Test-only: how many link index scans this store (and its clones) ran so far.
    #[cfg(test)]
    pub(crate) fn link_scans_run(&self) -> usize {
        self.link_scans.load(std::sync::atomic::Ordering::Relaxed)
    }

    /// Test-only: source sets read by full-record link queries, in call order.
    #[cfg(test)]
    pub(crate) fn link_source_reads(&self) -> Vec<Vec<String>> {
        self.link_source_reads.lock().unwrap().clone()
    }

    #[cfg(test)]
    fn count_link_scan(&self) {
        self.link_scans
            .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    }

    /// Store `link` without refusing a link in the metadata vocabulary: the
    /// state of a store written before the store refused them.
    #[cfg(test)]
    pub(crate) fn add_link_unguarded(&self, link: &LinkExpression) -> Result<(), Error> {
        let _writer = self
            .writer
            .lock()
            .map_err(|_| anyhow!("SPARQL store writer lock poisoned"))?;
        let mut tx = self.store.start_transaction()?;
        write_link_quads(&mut tx, link, link.status.as_ref().unwrap(), true)?;
        type_index::rebuild(&mut tx, self.peer_store(), &self.type_rules())?;
        self.commit_indexed(tx, &diff_of([link]))?;
        self.note_write(WriteDelta::Other);
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn apply_diff_counts_a_link_whose_reifier_another_link_names_as_its_source() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let b = make_link(&signer, "ad4m://b", "ad4m://p", "ad4m://c");
        // A link about B, held before B: its direct triple has B's reifier as subject.
        let about_b = make_link(
            &signer,
            make_reifier_iri(&b).as_str(),
            "ad4m://note",
            "ad4m://x",
        );
        assert_eq!(
            svc.apply_diff(&[], &[about_b], false).unwrap().counts,
            (1, 0)
        );
        assert_eq!(
            svc.apply_diff(&[], std::slice::from_ref(&b), false)
                .unwrap()
                .counts,
            (1, 0)
        );
        assert_eq!(svc.apply_diff(&[], &[b], false).unwrap().counts, (0, 0));
    }

    #[tokio::test]
    async fn link_counts_count_held_links_and_the_shared_ones() {
        let signer = TestSigner::generate();
        let store = new_service();
        let none = EvalStop::none();
        assert_eq!(store.link_counts(&none).await.unwrap(), (0, 0));
        let shared = make_link(&signer, "ad4m://s", "test://pred", "test://shared");
        let local = LinkExpression {
            status: Some(LinkStatus::Local),
            ..make_link(&signer, "ad4m://s", "test://pred", "test://local")
        };
        let removed = make_link(&signer, "ad4m://s", "test://pred", "test://removed");
        for link in [&shared, &local, &removed] {
            store.view_for(&local.author).add_link(link).unwrap();
        }
        assert_eq!(
            store
                .view_for("did:key:other")
                .link_counts(&none)
                .await
                .unwrap(),
            (2, 2)
        );
        let store = store.view_for(&local.author);
        assert_eq!(store.link_counts(&none).await.unwrap(), (3, 2));
        store.remove_link(&removed).unwrap();
        assert_eq!(store.link_counts(&none).await.unwrap(), (2, 1));
    }

    /// A count made after the last write is reused, and callers that arrive together share
    /// one count; a write makes the next call count again.
    #[tokio::test]
    async fn link_counts_scan_once_per_write_and_share_the_scan() {
        let signer = TestSigner::generate();
        let store = new_service();
        let none = EvalStop::none();
        store
            .add_link(&make_link(&signer, "ad4m://s", "test://p", "test://a"))
            .unwrap();
        let scans = store.link_scans_run();
        let together = futures::future::join_all((0..8).map(|_| store.link_counts(&none))).await;
        assert!(together
            .iter()
            .all(|counts| counts.as_ref().unwrap() == &(1, 1)));
        assert_eq!(store.link_scans_run(), scans + 1, "eight callers, one scan");
        assert_eq!(store.link_counts(&none).await.unwrap(), (1, 1));
        assert_eq!(store.link_scans_run(), scans + 1, "no write, no scan");

        store
            .add_link(&make_link(&signer, "ad4m://s", "test://p", "test://b"))
            .unwrap();
        assert_eq!(store.link_counts(&none).await.unwrap(), (2, 2));
        assert_eq!(store.link_scans_run(), scans + 2, "a write, a new scan");
    }

    /// A fired stop ends the count with the stop's error, and the next call counts.
    #[tokio::test]
    async fn a_stopped_link_count_ends_and_keeps_nothing() {
        let signer = TestSigner::generate();
        let store = new_service();
        store
            .add_link(&make_link(&signer, "ad4m://s", "test://p", "test://a"))
            .unwrap();
        let stopped = EvalStop::cancelled();
        let err = store.count_links(&stopped).unwrap_err();
        assert!(is_stop_error(&err), "{err:#}");
        assert!(is_stop_error(
            &store.link_counts(&stopped).await.unwrap_err()
        ));
        assert_eq!(store.link_counts(&EvalStop::none()).await.unwrap(), (1, 1));
    }

    use super::*;
    use crate::agent::signatures::TestSigner;

    /// A store query awaited by a call is one `sparql` phase of that call (`rpc.slow` reports
    /// `sparql_ms` / `sparql_n` from it).
    #[tokio::test]
    async fn a_store_query_is_a_sparql_phase_of_the_call() {
        let store = SparqlStore::new(None).unwrap();
        let (_, phases) = crate::call_diag::timed(async {
            store
                .query_async(&EvalStop::none(), "SELECT ?s WHERE { ?s ?p ?o }")
                .await
                .unwrap()
        })
        .await;
        assert_eq!(phases.iter().filter(|(n, _)| *n == "sparql").count(), 1);
    }

    /// The timing log keeps the text's meaning: spaces stay, a line break is escaped (so a `#`
    /// comment still ends where it did), and the cut falls on a character boundary.
    #[test]
    fn the_timing_log_escapes_line_breaks_and_keeps_everything_else() {
        assert_eq!(
            one_line("SELECT \"a  b\" # note\r\n?x\n"),
            "SELECT \"a  b\" # note\\r\\n?x\\n"
        );
        let wide = "\u{e9}".repeat(5000);
        assert_eq!(one_line(&wide).chars().count(), 4000);
    }

    /// Every status reads back as itself; no annotation reads as `None`.
    #[test]
    fn a_stored_status_decodes_to_the_status_written() {
        for status in [LinkStatus::Shared, LinkStatus::Local] {
            assert_eq!(status_from_str(status_str(&status)), Some(status));
        }
        assert_eq!(status_from_str(""), None);
    }

    #[test]
    fn mixed_batch_keeps_private_source_until_shared_commit() {
        let s = SparqlStore::new(None).unwrap().view_for("alice");
        let signer = TestSigner::generate();
        let mut local = make_link(&signer, "ns://s", "ns://p", "ns://o");
        local.status = Some(LinkStatus::Local);
        let mut shared = local.clone();
        shared.status = Some(LinkStatus::Shared);
        s.add_link(&local).unwrap();
        let writer = s.writer.clone();
        let _ = std::thread::spawn(move || {
            let _lock = writer.lock().unwrap();
            panic!("simulate failure")
        })
        .join();
        let err = s
            .apply_diff(&[local.clone()], &[shared.clone()], true)
            .err()
            .unwrap();
        assert!(err.to_string().contains("Shared stage failed"));
        assert!(holds_reifier(&s.private.get("alice").unwrap().store, &local).unwrap());
        assert!(!holds_reifier(&s.store, &shared).unwrap());
        s.writer.clear_poison();
        s.apply_diff(&[local.clone()], &[shared.clone()], true)
            .unwrap();
        assert!(holds_reifier(&s.store, &shared).unwrap());
        assert!(!holds_reifier(&s.private.get("alice").unwrap().store, &local).unwrap());
    }

    /// Sum of the sizes of the RocksDB write-ahead log files in a perspective's data directory.
    fn wal_bytes(data_dir: &std::path::Path) -> u64 {
        std::fs::read_dir(data_dir.join("sparql_store"))
            .unwrap()
            .map(|e| e.unwrap())
            .filter(|e| e.path().extension().is_some_and(|x| x == "log"))
            .map(|e| match e.metadata() {
                Ok(metadata) => metadata.len(),
                Err(e) if e.kind() == std::io::ErrorKind::NotFound => 0,
                Err(e) => panic!("{e}"),
            })
            .sum()
    }

    /// Adds `links` subjects with a `t://text` link each, then changes the shape rules `rebuilds`
    /// times (each change rewrites every derived quad in one transaction). Returns the largest
    /// WAL total seen after any write, and the WAL total of the last rebuild alone.
    fn max_wal_over_rule_changes(wal_bound: u64, links: usize, rebuilds: usize) -> (u64, u64) {
        let signer = TestSigner::generate();
        crate::identity::cache::global_key_map().note_no_log(&signer.multikey());
        let dir = tempfile::tempdir().unwrap();
        let svc = SparqlStore::open(Some(dir.path().to_str().unwrap()), None, wal_bound).unwrap();
        let rules = |class: &str| TypeRules {
            classes: vec![type_index::ClassRule {
                class: class.into(),
                flags: vec![],
                required: vec!["t://text".into()],
                single: vec![current::SingleProperty {
                    predicate: "t://text".into(),
                    local: false,
                }],
            }],
            ..Default::default()
        };
        svc.set_type_rules(rules("t://Post0")).unwrap();
        let mut max_wal = 0;
        for chunk in (0..links).collect::<Vec<_>>().chunks(100) {
            for i in chunk {
                let text = format!("t://text-{i}-{}", "x".repeat(100));
                svc.add_link(&make_link(&signer, &format!("t://s{i}"), "t://text", &text))
                    .unwrap();
            }
            max_wal = max_wal.max(wal_bytes(dir.path()));
        }
        let mut last_rebuild = 0;
        for n in 1..=rebuilds {
            let before = wal_bytes(dir.path());
            svc.set_type_rules(rules(&format!("t://Post{n}"))).unwrap();
            let after = wal_bytes(dir.path());
            last_rebuild = after.saturating_sub(before);
            max_wal = max_wal.max(after);
        }
        (max_wal, last_rebuild)
    }

    /// The write-ahead log stays bounded under link writes and repeated type-index rebuilds, which
    /// rewrite every derived quad in one transaction. Without the bound RocksDB keeps every log
    /// file until the memtables fill (128 MiB each), so the log grows with every rebuild.
    #[test]
    fn the_write_ahead_log_stays_bounded_over_link_writes_and_rule_changes() {
        const BOUND: u64 = 2 * 1024 * 1024;
        // 0 is RocksDB's own default bound (tens of GiB), with atomic flush on. This test never
        // reaches it, so the last rebuild's growth is one rebuild's log.
        let (unbounded, rebuild) = max_wal_over_rule_changes(0, 3000, 8);
        let (bounded, _) = max_wal_over_rule_changes(BOUND, 3000, 8);
        eprintln!(
            "wal bytes: unbounded {unbounded}, bounded {bounded}, bound {BOUND}, one rebuild {rebuild}"
        );
        // One transaction's log cannot be split, and the log it fills lives until the flush it
        // triggers ends, while the next rebuild's log is already filling: up to the bound plus
        // two rebuilds, with the same again as slack for the background flush.
        let limit = 2 * BOUND + 3 * rebuild;
        assert!(
            bounded <= limit,
            "bounded log {bounded} bytes passed {limit} (bound {BOUND}, one rebuild {rebuild})"
        );
        assert!(
            unbounded > limit,
            "the unbounded log only reached {unbounded} bytes, so the test does not show the growth"
        );
    }

    /// A store written before the bound existed holds a large log. Opening it flushes what the log
    /// holds and drops the log, with no manual step.
    #[test]
    fn reopening_a_store_with_a_large_write_ahead_log_shrinks_it() {
        const BOUND: u64 = 2 * 1024 * 1024;
        let dir = tempfile::tempdir().unwrap();
        let store_dir = dir.path().join("sparql_store");
        std::fs::create_dir_all(&store_dir).unwrap();
        std::fs::write(store_dir.join("AD4M_FORMAT"), "3").unwrap();
        {
            // The options before the bound: RocksDB's default flushes nothing here.
            let old = Store::open(&store_dir).unwrap();
            let graph = NamedNode::new_unchecked("ad4m://derived/all");
            let payload = "x".repeat(200);
            for batch in 0..50 {
                old.extend((0..500).map(|i| {
                    Quad::new(
                        NamedNode::new_unchecked(format!("t://s{batch}-{i}")),
                        NamedNode::new_unchecked("t://p"),
                        Literal::new_simple_literal(format!("{payload}{batch}-{i}")),
                        graph.clone(),
                    )
                }))
                .unwrap();
            }
        }
        let before = wal_bytes(dir.path());
        assert!(
            before > 4 * BOUND,
            "the old store's log is only {before} bytes"
        );
        let svc = SparqlStore::open(Some(dir.path().to_str().unwrap()), None, BOUND).unwrap();
        let after = wal_bytes(dir.path());
        eprintln!("wal bytes: before reopen {before}, after {after}, bound {BOUND}");
        assert!(after <= BOUND, "the reopened store's log is {after} bytes");
        let graph = NamedNode::new_unchecked("ad4m://derived/all");
        let kept = svc
            .store
            .quads_for_pattern(
                None,
                None,
                None,
                Some(GraphNameRef::NamedNode(graph.as_ref())),
            )
            .map(|quad| quad.unwrap())
            .count();
        assert_eq!(kept, 25_000, "the flushed data must survive the reopen");
    }

    fn make_link(
        signer: &TestSigner,
        source: &str,
        predicate: &str,
        target: &str,
    ) -> LinkExpression {
        let data = Link {
            source: source.to_string(),
            predicate: if predicate.is_empty() {
                None
            } else {
                Some(predicate.to_string())
            },
            target: target.to_string(),
        };
        let signed = signer.sign(data.normalize());
        LinkExpression {
            author: signed.author,
            timestamp: signed.timestamp,
            data: signed.data,
            proof: signed.proof,
            status: Some(LinkStatus::Shared),
        }
    }

    fn make_link_with_ts(
        signer: &TestSigner,
        source: &str,
        predicate: &str,
        target: &str,
        ts: &str,
    ) -> LinkExpression {
        let data = Link {
            source: source.to_string(),
            predicate: if predicate.is_empty() {
                None
            } else {
                Some(predicate.to_string())
            },
            target: target.to_string(),
        };
        let signed = signer.sign_at(data.normalize(), ts.parse().expect("fixture timestamp"));
        LinkExpression {
            author: signed.author,
            timestamp: signed.timestamp,
            data: signed.data,
            proof: signed.proof,
            status: Some(LinkStatus::Shared),
        }
    }

    use crate::perspectives::scope_index::test_support::{
        flag_link, index_view, message_shape, T0,
    };
    fn ready_message(store: &SparqlStore) {
        let (rule, _) = store
            .scope_index_register(&message_shape())
            .unwrap()
            .unwrap();
        store.scope_index_build_now(&rule).unwrap();
    }
    #[test]
    fn failed_diff_rolls_back_ready_index() {
        let store = new_service();
        ready_message(&store);
        let flag = flag_link(&TestSigner::generate(), "si://rollback", T0);
        let before = index_view(&store);
        let rdf = quads_of(&store);
        FAIL_INDEX_COMMIT.with(|f| f.set(true));
        assert!(store.apply_diff(&[], &[flag], true).is_err());
        assert_eq!(before, index_view(&store));
        assert_eq!(rdf, quads_of(&store));
    }
    fn new_service() -> SparqlStore {
        SparqlStore::new(None).unwrap()
    }

    /// A write commits before it raises the generation, still holding the
    /// writer lock: while the lock is held, no generation is settled.
    #[test]
    fn no_generation_is_settled_while_a_write_holds_the_lock() {
        let svc = new_service();
        let before = svc.write_generation();
        {
            let _in_flight = svc.writer.lock().unwrap();
            assert_eq!(svc.settled_write_generation().unwrap(), None);
        }
        assert_eq!(svc.settled_write_generation().unwrap(), Some(before));
    }

    /// `apply_diff` removes before it adds, so a link removed and re-added
    /// unchanged in the same diff (same reifier) stays, a re-add of its triple
    /// with a new timestamp stays beside it, a replaced value is swapped, and
    /// an addition without a status is skipped alone.
    #[test]
    fn apply_diff_removes_before_it_adds() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let kept = make_link_with_ts(
            &signer,
            "ad4m://n",
            "ad4m://status",
            "ad4m://active",
            "2026-01-01T00:00:01Z",
        );
        let old = make_link_with_ts(
            &signer,
            "ad4m://n",
            "ad4m://expires",
            "ad4m://t1",
            "2026-01-01T00:00:01Z",
        );
        svc.add_link(&kept).unwrap();
        svc.add_link(&old).unwrap();

        let kept_again = make_link_with_ts(
            &signer,
            "ad4m://n",
            "ad4m://status",
            "ad4m://active",
            "2026-01-01T00:00:02Z",
        );
        let new = make_link_with_ts(
            &signer,
            "ad4m://n",
            "ad4m://expires",
            "ad4m://t2",
            "2026-01-01T00:00:02Z",
        );
        let mut no_status = make_link(&signer, "ad4m://n", "ad4m://other", "ad4m://x");
        no_status.status = None;
        svc.apply_diff(
            &[kept.clone(), old],
            &[kept_again, new, kept.clone(), no_status],
            false,
        )
        .unwrap();

        let mut targets: Vec<(String, String)> = svc
            .get_links_by_source(&EvalStop::none(), "ad4m://n")
            .unwrap()
            .into_iter()
            .map(|l| (l.data.predicate.unwrap_or_default(), l.data.target))
            .collect();
        targets.sort();
        assert_eq!(
            targets,
            vec![
                ("ad4m://expires".to_string(), "ad4m://t2".to_string()),
                ("ad4m://status".to_string(), "ad4m://active".to_string()),
                ("ad4m://status".to_string(), "ad4m://active".to_string()),
            ]
        );
    }

    // ── Storage Model Tests (Reifier Model) ──

    #[test]
    fn test_add_link_creates_direct_triple() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link(
            &signer,
            "ad4m://source1",
            "ad4m://predicate1",
            "ad4m://target1",
        );
        svc.add_link(&link).unwrap();

        // Direct triple should be in default graph
        let result = svc
            .query(&EvalStop::none(),
                "SELECT ?s ?p ?o WHERE { ?s ?p ?o . FILTER(isIRI(?s) && isIRI(?o) && ?p != <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies>) }",
            )
            .unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        let direct = rows.iter().find(|r| {
            r["s"].as_str() == Some("ad4m://source1")
                && r["p"].as_str() == Some("ad4m://predicate1")
                && r["o"].as_str() == Some("ad4m://target1")
        });
        assert!(direct.is_some(), "Direct triple not found. Got: {}", result);
    }

    #[test]
    fn test_add_link_creates_reifier() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link(&signer, "ad4m://src", "ad4m://pred", "ad4m://tgt");
        svc.add_link(&link).unwrap();
        let reifier = make_reifier_iri(&link);

        // Reifier should reference the triple term
        let rdf_reifies = NamedNodeRef::new_unchecked(RDF_REIFIES);
        let reifier_quads: Vec<_> = svc
            .store
            .quads_for_pattern(
                Some(reifier.as_ref().into()),
                Some(rdf_reifies),
                None,
                Some(GraphNameRef::DefaultGraph),
            )
            .collect::<Result<Vec<_>, _>>()
            .unwrap();
        assert_eq!(reifier_quads.len(), 1, "Expected 1 rdf:reifies triple");
    }

    #[test]
    fn test_add_link_creates_metadata_on_reifier() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link(&signer, "ad4m://src", "ad4m://pred", "ad4m://tgt");
        svc.add_link(&link).unwrap();
        let reifier = make_reifier_iri(&link);

        // Query for metadata on the reifier IRI
        let result = svc
            .query(
                &EvalStop::none(),
                &format!(
                    r#"SELECT ?p ?v WHERE {{
                <{}> ?p ?v .
                FILTER(STRSTARTS(STR(?p), "ad4m://ontology/"))
            }}"#,
                    reifier.as_str()
                ),
            )
            .unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();

        let preds: Vec<&str> = rows.iter().filter_map(|r| r["p"].as_str()).collect();
        assert!(
            preds.contains(&"ad4m://ontology/author"),
            "Missing author annotation"
        );
        assert!(
            preds.contains(&"ad4m://ontology/timestamp"),
            "Missing timestamp annotation"
        );
        assert!(
            preds.contains(&"ad4m://ontology/proofKey"),
            "Missing proofKey annotation"
        );
        assert!(
            preds.contains(&"ad4m://ontology/proofSignature"),
            "Missing proofSig annotation"
        );
        assert!(
            preds.contains(&"ad4m://ontology/status"),
            "Missing status annotation"
        );

        let author_row = rows
            .iter()
            .find(|r| r["p"].as_str() == Some("ad4m://ontology/author"))
            .unwrap();
        assert_eq!(author_row["v"].as_str().unwrap(), signer.did.as_str());
    }

    /// A link the store refuses leaves no quad behind. The status check used
    /// to run after the direct triple and the reifier were already stored.
    #[test]
    fn a_refused_link_leaves_no_quads() {
        assert_refused_link_leaves_no_quads(new_service());
    }

    #[test]
    fn inclusion_default_survives_reopen() {
        let dir = tempfile::tempdir().unwrap();
        let open = || SparqlStore::new(Some(dir.path().to_str().unwrap())).unwrap();
        for enabled in [true, false] {
            let store = open();
            assert_ne!(store.include_unverified_by_default(), enabled);
            store.set_include_unverified_by_default(enabled).unwrap();
            drop(store);
            assert_eq!(open().include_unverified_by_default(), enabled);
        }
    }

    #[test]
    fn a_refused_link_leaves_no_quads_on_disk() {
        let dir = tempfile::tempdir().unwrap();
        assert_refused_link_leaves_no_quads(
            SparqlStore::new(Some(dir.path().to_str().unwrap())).unwrap(),
        );
    }

    fn assert_refused_link_leaves_no_quads(svc: SparqlStore) {
        let signer = TestSigner::generate();
        let mut link = make_link(&signer, "ad4m://s", "ad4m://p", "ad4m://t");
        link.status = None;

        assert!(svc.add_link(&link).is_err());
        assert_eq!(svc.quad_count(), 0);
    }

    /// A concurrent reader sees each link whole or not at all: never a direct
    /// triple without its complete reifier, while links are added and removed.
    #[test]
    fn a_reader_never_sees_a_half_written_link() {
        assert_reader_never_sees_a_half_written_link(new_service());
    }

    #[test]
    fn a_reader_never_sees_a_half_written_link_on_disk() {
        let dir = tempfile::tempdir().unwrap();
        assert_reader_never_sees_a_half_written_link(
            SparqlStore::new(Some(dir.path().to_str().unwrap())).unwrap(),
        );
    }

    fn assert_reader_never_sees_a_half_written_link(svc: SparqlStore) {
        let signer = TestSigner::generate();
        let links: Vec<_> = (0..300)
            .map(|i| make_link(&signer, &format!("ad4m://s/{i}"), "ad4m://p", "ad4m://t"))
            .collect();
        let half_written = format!(
            "SELECT ?s WHERE {{ ?s <ad4m://p> ?t . FILTER NOT EXISTS {{ \
               ?r <{RDF_REIFIES}> <<( ?s <ad4m://p> ?t )>> ; \
                  <{ONT_AUTHOR}> ?a ; <{ONT_PROOF_VALID}> ?v }} }}"
        );

        let done = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
        let writer = {
            let (svc, done) = (svc.clone(), done.clone());
            std::thread::spawn(move || {
                for link in &links {
                    svc.add_link(link).unwrap();
                }
                for link in &links {
                    svc.remove_link(link).unwrap();
                }
                done.store(true, std::sync::atomic::Ordering::SeqCst);
            })
        };

        let mut reads = 0;
        while !done.load(std::sync::atomic::Ordering::SeqCst) {
            let rows: Vec<serde_json::Value> =
                serde_json::from_str(&svc.query(&EvalStop::none(), &half_written).unwrap())
                    .unwrap();
            assert!(
                rows.is_empty(),
                "read {reads} saw half-written links: {rows:?}"
            );
            reads += 1;
        }
        writer.join().unwrap();
        assert_eq!(svc.quad_count(), 0);
    }

    /// Two signed links can share one direct triple. Their removals must not
    /// each retain the triple because a transaction snapshot still sees the
    /// other reifier. Exercise cloned stores on RocksDB, not the serializing
    /// in-memory transaction implementation.
    #[test]
    fn concurrent_removals_of_shared_triples_leave_no_ghosts_on_disk() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().to_str().unwrap();
        let svc = SparqlStore::new(Some(path)).unwrap();
        let signer = TestSigner::generate();
        for i in 0..64 {
            let source = format!("ad4m://shared/{i}");
            let first = make_link_with_ts(
                &signer,
                &source,
                "ad4m://p",
                "ad4m://t",
                "2024-01-01T00:00:00Z",
            );
            let second = make_link_with_ts(
                &signer,
                &source,
                "ad4m://p",
                "ad4m://t",
                "2024-01-02T00:00:00Z",
            );
            svc.add_link(&first).unwrap();
            svc.add_link(&second).unwrap();
            let start = Arc::new(std::sync::Barrier::new(2));
            let removals: Vec<_> = [first, second]
                .into_iter()
                .map(|link| {
                    let (svc, start) = (svc.clone(), start.clone());
                    std::thread::spawn(move || {
                        start.wait();
                        svc.remove_link(&link).unwrap();
                    })
                })
                .collect();
            for removal in removals {
                removal.join().unwrap();
            }
            let rows: Vec<Value> = serde_json::from_str(
                &svc.query(
                    &EvalStop::none(),
                    "SELECT ?s WHERE { ?s <ad4m://p> <ad4m://t> }",
                )
                .unwrap(),
            )
            .unwrap();
            assert!(
                rows.is_empty(),
                "round {i}: direct triples outlived their links: {rows:?}"
            );
            assert!(svc.get_all_links(&EvalStop::none()).unwrap().is_empty());
            assert_eq!(
                svc.quad_count(),
                0,
                "round {i}: stale reifier or annotation"
            );
        }
        svc.flush().unwrap();
        drop(svc);
        let reopened = SparqlStore::new(Some(path)).unwrap();
        assert_eq!(reopened.quad_count(), 0, "no ghost survives reopening");
    }

    #[test]
    fn test_remove_link_removes_direct_triple() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link(&signer, "ad4m://src", "ad4m://pred", "ad4m://tgt");
        svc.add_link(&link).unwrap();
        svc.remove_link(&link).unwrap();

        // Direct triple should be gone
        let result = svc
            .query(
                &EvalStop::none(),
                "SELECT ?s ?p ?o WHERE { ?s ?p ?o . FILTER(?s = <ad4m://src>) }",
            )
            .unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert!(
            rows.is_empty(),
            "Triple still exists after removal: {}",
            result
        );
    }

    #[test]
    fn test_remove_link_removes_reifier_and_metadata() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link(&signer, "ad4m://src", "ad4m://pred", "ad4m://tgt");
        svc.add_link(&link).unwrap();
        let reifier = make_reifier_iri(&link);
        svc.remove_link(&link).unwrap();

        // No reifier triples should remain
        let result = svc
            .query(
                &EvalStop::none(),
                &format!(r#"SELECT ?p ?v WHERE {{ <{}> ?p ?v . }}"#, reifier.as_str()),
            )
            .unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert!(rows.is_empty(), "Reifier triples still exist: {}", result);
    }

    #[test]
    fn test_remove_preserves_shared_direct_triple() {
        let signer = TestSigner::generate();
        let svc = new_service();
        // Two different links with same s/p/o but different timestamps
        let link1 = make_link_with_ts(
            &signer,
            "ad4m://src",
            "ad4m://pred",
            "ad4m://tgt",
            "2024-01-01T00:00:00Z",
        );
        let link2 = make_link_with_ts(
            &signer,
            "ad4m://src",
            "ad4m://pred",
            "ad4m://tgt",
            "2024-01-02T00:00:00Z",
        );
        svc.add_link(&link1).unwrap();
        svc.add_link(&link2).unwrap();

        // Remove link1 — direct triple should remain because link2 still references it
        svc.remove_link(&link1).unwrap();

        let all = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(all.len(), 1, "Should have 1 link remaining");
        assert_eq!(all[0].author, signer.did);
    }

    #[test]
    fn test_no_named_graphs_used() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link(&signer, "ad4m://src", "ad4m://pred", "ad4m://tgt");
        svc.add_link(&link).unwrap();

        // The receipts graph is the only named graph.
        let named: Vec<_> = svc
            .store
            .named_graphs()
            .collect::<Result<Vec<_>, _>>()
            .unwrap();
        assert_eq!(
            named,
            vec![oxigraph::model::NamedOrBlankNode::from(
                NamedNode::new_unchecked(RECEIPTS_GRAPH)
            )],
            "only the receipts graph is named in the reifier model"
        );
    }

    #[test]
    fn test_all_data_in_default_graph() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link(&signer, "ad4m://src", "ad4m://pred", "ad4m://tgt");
        svc.add_link(&link).unwrap();

        // Every quad is in the default graph, but the one receipt.
        let all_quads: Vec<_> = svc
            .store
            .quads_for_pattern(None, None, None, None)
            .collect::<Result<Vec<_>, _>>()
            .unwrap();
        let (linked, receipts): (Vec<_>, Vec<_>) = all_quads
            .iter()
            .partition(|q| q.graph_name == GraphName::DefaultGraph);
        assert_eq!(receipts.len(), 1, "one receipt: {receipts:?}");
        assert_eq!(
            receipts[0].graph_name,
            GraphName::NamedNode(NamedNode::new_unchecked(RECEIPTS_GRAPH))
        );

        // Should have: 1 direct triple + 1 reifier + 7 metadata (no anchor, no person for a
        // link without an anchor whose key no log lists) = 9 quads
        assert_eq!(linked.len(), 9, "Expected 9 quads in the default graph");
    }

    /// The canonical storage model needs no migration: a `literal:*` wire target
    /// is stored as a native typed RDF literal on write and rendered back to the
    /// exact same wire form on read. This is the round-trip every scalar relies
    /// on — including `SHACLFlow`'s bookkeeping links, which encode stateName /
    /// stateValue / actionName as `literal:string:` / `literal:number:` targets
    /// via the same `Literal` helper the model layer uses, then read them back
    /// with `Literal.fromUrl(target)` (which requires the `literal:` wire form).
    /// If this holds, SHACLFlow round-trips on a fresh store with no migration.
    #[test]
    fn test_literal_targets_round_trip_to_wire_form_without_migration() {
        let signer = TestSigner::generate();
        let svc = new_service();

        // SHACLFlow-shaped bookkeeping links (string + number) and an ordinary
        // model-style string property — all added through the normal write path.
        svc.add_link(&make_link(
            &signer,
            "flow://TODO.ready",
            "ad4m://stateName",
            "literal:string:ready",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            "flow://TODO.ready",
            "ad4m://stateValue",
            "literal:number:0",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            "task://1",
            "ns://title",
            "literal:string:Write%20the%20guide",
        ))
        .unwrap();

        let by = |source: &str, pred: &str| -> String {
            svc.get_all_links(&EvalStop::none())
                .unwrap()
                .into_iter()
                .find(|l| l.data.source == source && l.data.predicate.as_deref() == Some(pred))
                .unwrap_or_else(|| panic!("link {source} {pred} not found"))
                .data
                .target
        };

        // Read returns the exact wire form SHACLFlow / Literal.fromUrl expects…
        assert_eq!(
            by("flow://TODO.ready", "ad4m://stateName"),
            "literal:string:ready"
        );
        assert_eq!(
            by("flow://TODO.ready", "ad4m://stateValue"),
            "literal:number:0"
        );
        assert_eq!(
            by("task://1", "ns://title"),
            "literal:string:Write%20the%20guide"
        );

        // …while the stored term is a native typed literal (indexed WHERE), not a
        // `literal:*` NamedNode IRI — so no migration is ever needed to reach the
        // indexed shape.
        let stored = svc
            .store
            .quads_for_pattern(
                Some(NamedNodeRef::new_unchecked("flow://TODO.ready").into()),
                Some(NamedNodeRef::new_unchecked("ad4m://stateName")),
                None,
                Some(GraphNameRef::DefaultGraph),
            )
            .next()
            .unwrap()
            .unwrap();
        match stored.object {
            Term::Literal(ref l) => {
                assert_eq!(l.value(), "ready");
                assert_eq!(
                    l.datatype().as_str(),
                    "http://www.w3.org/2001/XMLSchema#string"
                );
            }
            other => panic!("expected a typed literal in storage, got {other:?}"),
        }
    }

    // ── Query Tests ──

    #[test]
    fn test_query_links_by_source() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://p", "ad4m://t1"))
            .unwrap();
        svc.add_link(&make_link(&signer, "ad4m://b", "ad4m://p", "ad4m://t2"))
            .unwrap();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://q", "ad4m://t3"))
            .unwrap();

        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://a"),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 2);
        assert!(results.iter().all(|l| l.data.source == "ad4m://a"));
    }

    #[test]
    fn test_query_links_by_predicate() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://p", "ad4m://t1"))
            .unwrap();
        svc.add_link(&make_link(&signer, "ad4m://b", "ad4m://q", "ad4m://t2"))
            .unwrap();
        svc.add_link(&make_link(&signer, "ad4m://c", "ad4m://p", "ad4m://t3"))
            .unwrap();

        let results = svc
            .query_links(
                &EvalStop::none(),
                None,
                Some("ad4m://p"),
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 2);
        assert!(results
            .iter()
            .all(|l| l.data.predicate.as_deref() == Some("ad4m://p")));
    }

    #[test]
    fn test_query_links_by_target() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://p", "ad4m://t1"))
            .unwrap();
        svc.add_link(&make_link(&signer, "ad4m://b", "ad4m://q", "ad4m://t1"))
            .unwrap();
        svc.add_link(&make_link(&signer, "ad4m://c", "ad4m://r", "ad4m://t2"))
            .unwrap();

        let results = svc
            .query_links(
                &EvalStop::none(),
                None,
                None,
                Some("ad4m://t1"),
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 2);
        assert!(results.iter().all(|l| l.data.target == "ad4m://t1"));
    }

    #[test]
    fn test_query_links_by_source_and_predicate() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://p", "ad4m://t1"))
            .unwrap();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://q", "ad4m://t2"))
            .unwrap();
        svc.add_link(&make_link(&signer, "ad4m://b", "ad4m://p", "ad4m://t3"))
            .unwrap();

        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://a"),
                Some("ad4m://p"),
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].data.target, "ad4m://t1");
    }

    #[test]
    fn test_query_links_by_source_predicate_target() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://p", "ad4m://t1"))
            .unwrap();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://p", "ad4m://t2"))
            .unwrap();

        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://a"),
                Some("ad4m://p"),
                Some("ad4m://t1"),
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].data.target, "ad4m://t1");
    }

    #[test]
    fn test_query_links_returns_metadata() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link_with_ts(
            &signer,
            "ad4m://s",
            "ad4m://p",
            "ad4m://t",
            "2024-06-01T12:00:00.000Z",
        );
        svc.add_link(&link).unwrap();

        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://s"),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].author, signer.did);
        assert_eq!(results[0].timestamp, "2024-06-01T12:00:00.000Z");
        assert_eq!(results[0].proof.key, signer.key_id);
        assert!(!results[0].proof.signature.is_empty());
        assert_eq!(results[0].proof.valid, Some(true));
        assert_eq!(results[0].status, Some(LinkStatus::Shared));
    }

    #[test]
    fn test_query_links_date_filter() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link_with_ts(
            &signer,
            "ad4m://s",
            "ad4m://p",
            "ad4m://t1",
            "2024-01-01T00:00:00Z",
        ))
        .unwrap();
        svc.add_link(&make_link_with_ts(
            &signer,
            "ad4m://s",
            "ad4m://p",
            "ad4m://t2",
            "2024-06-15T00:00:00Z",
        ))
        .unwrap();
        svc.add_link(&make_link_with_ts(
            &signer,
            "ad4m://s",
            "ad4m://p",
            "ad4m://t3",
            "2024-12-31T00:00:00Z",
        ))
        .unwrap();

        // fromDate filter
        let results = svc
            .query_links(
                &EvalStop::none(),
                None,
                None,
                None,
                Some("2024-06-01T00:00:00Z"),
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 2);

        // untilDate filter
        let results = svc
            .query_links(
                &EvalStop::none(),
                None,
                None,
                None,
                None,
                Some("2024-06-30T00:00:00Z"),
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 2);

        // both
        let results = svc
            .query_links(
                &EvalStop::none(),
                None,
                None,
                None,
                Some("2024-06-01T00:00:00Z"),
                Some("2024-06-30T00:00:00Z"),
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].data.target, "ad4m://t2");
    }

    #[test]
    fn test_query_links_limit() {
        let signer = TestSigner::generate();
        let svc = new_service();
        for i in 0..10 {
            svc.add_link(&make_link_with_ts(
                &signer,
                "ad4m://s",
                "ad4m://p",
                &format!("ad4m://t{}", i),
                &format!("2024-01-{:02}T00:00:00Z", i + 1),
            ))
            .unwrap();
        }

        let results = svc
            .query_links(&EvalStop::none(), None, None, None, None, None, Some(3))
            .unwrap();
        assert_eq!(results.len(), 3);
    }

    #[test]
    fn test_sparql_query_direct_triple_pattern() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(
            &signer,
            "flux://community1",
            "flux://has_channel",
            "flux://channel1",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            "flux://community1",
            "flux://has_channel",
            "flux://channel2",
        ))
        .unwrap();

        let result = svc
            .query(
                &EvalStop::none(),
                r#"SELECT ?channel WHERE {
                <flux://community1> <flux://has_channel> ?channel .
            }"#,
            )
            .unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert_eq!(rows.len(), 2);
        let channels: Vec<&str> = rows.iter().filter_map(|r| r["channel"].as_str()).collect();
        assert!(channels.contains(&"flux://channel1"));
        assert!(channels.contains(&"flux://channel2"));
    }

    #[test]
    fn test_sparql_query_with_join() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(
            &signer,
            "flux://ch1",
            "flux://entry_type",
            "flux://channel",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            "flux://ch1",
            "flux://name",
            "literal:string:general",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            "flux://ch2",
            "flux://entry_type",
            "flux://channel",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            "flux://ch2",
            "flux://name",
            "literal:string:random",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            "flux://msg1",
            "flux://entry_type",
            "flux://message",
        ))
        .unwrap();

        let result = svc
            .query(
                &EvalStop::none(),
                r#"SELECT ?ch ?name WHERE {
                ?ch <flux://entry_type> <flux://channel> .
                ?ch <flux://name> ?name .
            }"#,
            )
            .unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert_eq!(rows.len(), 2);
    }

    // ── Sync / reload tests ──

    #[test]
    fn test_sync_existing_links_to_sparql() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let links = vec![
            make_link(&signer, "ad4m://a", "ad4m://p1", "ad4m://t1"),
            make_link(&signer, "ad4m://b", "ad4m://p2", "ad4m://t2"),
            make_link(&signer, "ad4m://c", "ad4m://p3", "ad4m://t3"),
        ];
        svc.reload(links).unwrap();

        let all = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(all.len(), 3);
    }

    /// A reload is one transaction: one that fails part way (here on a link
    /// without a status, which the store refuses) leaves the store as it was.
    #[test]
    fn a_reload_that_fails_leaves_the_old_contents() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let old = make_link(&signer, "ad4m://old", "ad4m://p", "ad4m://t");
        svc.add_link(&old).unwrap();

        let new = make_link(&signer, "ad4m://new", "ad4m://p", "ad4m://t");
        let mut no_status = make_link(&signer, "ad4m://bad", "ad4m://p", "ad4m://t");
        no_status.status = None;
        assert!(svc.reload(vec![new, no_status]).is_err());

        let sources: Vec<String> = svc
            .get_all_links(&EvalStop::none())
            .unwrap()
            .into_iter()
            .map(|l| l.data.source)
            .collect();
        assert_eq!(sources, vec!["ad4m://old".to_string()]);
    }

    /// A reader running beside a reload sees the links from before it or the
    /// links after it, never an empty or partly written store.
    #[test]
    #[ignore = "a read through the overlay (`overlay.rs`) takes a snapshot per pattern, so one \
                query can see two commits; it holds again when the overlay reads one snapshot \
                of each store"]
    fn a_reader_never_sees_a_reload_half_done() {
        const OLD: usize = 50;
        const NEW: usize = 1000;
        let signer = TestSigner::generate();
        let svc = new_service();
        for i in 0..OLD {
            svc.add_link(&make_link(
                &signer,
                &format!("ad4m://old/{i}"),
                "ad4m://p",
                "ad4m://t",
            ))
            .unwrap();
        }
        let new: Vec<LinkExpression> = (0..NEW)
            .map(|i| make_link(&signer, &format!("ad4m://new/{i}"), "ad4m://p", "ad4m://t"))
            .collect();

        let done = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let (looked, first_look) = std::sync::mpsc::channel();
        let reader = {
            let svc = svc.clone();
            let done = done.clone();
            std::thread::spawn(move || {
                let mut seen = Vec::new();
                while !done.load(std::sync::atomic::Ordering::Acquire) {
                    seen.push(svc.get_all_links(&EvalStop::none()).unwrap().len());
                    // The receiver takes the first one only.
                    let _ = looked.send(());
                }
                seen
            })
        };
        // The reader's first look comes before the reload.
        first_look.recv().unwrap();
        svc.reload(new).unwrap();
        done.store(true, std::sync::atomic::Ordering::Release);
        let seen = reader.join().unwrap();

        assert!(!seen.is_empty());
        let torn: Vec<usize> = seen
            .into_iter()
            .filter(|n| *n != OLD && *n != NEW)
            .collect();
        assert!(
            torn.is_empty(),
            "a reader saw a reload half done: link counts {torn:?}"
        );
        assert_eq!(svc.get_all_links(&EvalStop::none()).unwrap().len(), NEW);
    }

    /// A reload replaces the links, not the receipts: as after `clear`, a
    /// statement keeps the time it was first received.
    #[test]
    fn a_reload_keeps_the_receipts() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link(&signer, "ad4m://a", "ad4m://p", "ad4m://t");
        svc.add_link(&link).unwrap();
        let first = svc.received_at(&link).unwrap().expect("a receipt");

        svc.reload(vec![]).unwrap();

        assert_eq!(svc.received_at(&link).unwrap(), Some(first));
    }

    #[test]
    fn the_first_received_time_is_set_once_and_never_changed() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link(&signer, "literal:string:a", "p://x", "literal:string:b");
        assert_eq!(svc.received_at(&link).unwrap(), None, "nothing stored yet");
        let before = chrono::Utc::now().timestamp_millis() as u64;
        svc.add_link(&link).unwrap();
        let first = svc
            .received_at(&link)
            .unwrap()
            .expect("stamped by the first write");
        assert!(first >= before);

        std::thread::sleep(std::time::Duration::from_millis(5));
        svc.add_link(&link).unwrap();
        svc.rejudge_link(&link).unwrap();
        assert_eq!(
            svc.received_at(&link).unwrap(),
            Some(first),
            "a re-write keeps it"
        );

        // A removal, a wipe and a write again keep it.
        svc.remove_link(&link).unwrap();
        svc.clear().unwrap();
        svc.add_link(&link).unwrap();
        assert_eq!(svc.received_at(&link).unwrap(), Some(first));
    }

    /// A person's log with d1 live (published at seq 0), and a link d1 signed anchored at 0.
    /// `tamper` swaps the signature for one that does not hold.
    fn d1_link(log: &crate::identity::cache::tests::TestLog, tamper: bool) -> LinkExpression {
        let data = Link {
            source: "ad4m://post".into(),
            predicate: Some("we://mention".into()),
            target: "ad4m://someone".into(),
        };
        d1_signed(log, data, tamper)
    }

    /// [`d1_link`] over `data`.
    fn d1_signed(
        log: &crate::identity::cache::tests::TestLog,
        data: Link,
        tamper: bool,
    ) -> LinkExpression {
        use ad4m_identity_core::build::Signer;
        let key = log.device.key();
        let bytes = crate::agent::signatures::anchored_signing_bytes(&data, T1, 0).unwrap();
        let signature = if tamper {
            hex::encode([7u8; 64])
        } else {
            hex::encode(log.device.sign(&bytes))
        };
        LinkExpression {
            author: format!("did:key:{key}"),
            timestamp: T1.into(),
            data,
            proof: crate::types::ExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature,
                anchor: Some(0),
            },
            status: Some(LinkStatus::Shared),
        }
    }

    fn publish_log(log: &crate::identity::cache::tests::TestLog, trusted: u64) {
        use crate::identity::cache::{global_key_map, TrustedLog};
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted,
            },
        );
        map.note_confirmed(&log.scid(), chrono::Utc::now().timestamp() as u64);
    }

    fn now_ms() -> u64 {
        chrono::Utc::now().timestamp_millis() as u64
    }

    fn pause() {
        std::thread::sleep(std::time::Duration::from_millis(5));
    }

    fn verdict_of(svc: &SparqlStore) -> Option<LinkVerdict> {
        let links = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(links.len(), 1, "{links:?}");
        links[0].verdict.clone()
    }

    /// The time of a bad signature is not the time of the statement: the same five fields
    /// written with a signature that does not hold at T0 and with the real one at T2 are
    /// received at T2, so a revoke with a `since` between them flags the link.
    #[test]
    fn a_forged_proof_does_not_lend_its_time_to_the_real_signature() {
        use crate::identity::cache::global_key_map;
        let mut log = crate::identity::cache::tests::TestLog::new(116);
        publish_log(&log, 0);
        let forged = d1_link(&log, true);
        let real = d1_link(&log, false);
        let svc = new_service();

        svc.add_remote_link(&forged).unwrap();
        assert_eq!(
            svc.received_at(&forged).unwrap(),
            None,
            "no receipt for a forgery"
        );
        pause();
        let since = now_ms();
        pause();
        svc.add_remote_link(&real).unwrap();
        assert_eq!(verdict_of(&svc), Some(LinkVerdict::Valid));
        assert!(svc.received_at(&real).unwrap().unwrap() >= since);

        // The key is revoked, with a `since` after the forgery and before the real write.
        log.revoke_d1_since(Some(since));
        publish_log(&log, 1);
        svc.rejudge_link(&real).unwrap();
        assert_eq!(verdict_of(&svc), Some(LinkVerdict::Flagged));
        global_key_map().forget(&log.scid());
    }

    /// A removal and a write again (one `apply_diff`, or a peer's diff, which removes before it
    /// adds) keep the time the statement was first received: a revoke with a `since` between
    /// the first time and the replay does not flag the link by `since`.
    #[test]
    fn a_removal_and_a_write_again_keep_the_first_received_time() {
        use crate::identity::cache::global_key_map;
        for remote in [false, true] {
            let mut log =
                crate::identity::cache::tests::TestLog::new(if remote { 117 } else { 118 });
            publish_log(&log, 0);
            let link = d1_link(&log, false);
            let svc = new_service();
            svc.add_remote_link(&link).unwrap();
            let first = svc.received_at(&link).unwrap().unwrap();
            pause();
            let since = now_ms();
            pause();
            if remote {
                assert_ne!(svc.remove_remote_link(&link).unwrap(), RemoteWrite::Local);
                assert_ne!(svc.add_remote_link(&link).unwrap(), RemoteWrite::Local);
            } else {
                let one = std::slice::from_ref(&link);
                svc.apply_diff(one, one, false).unwrap();
            }
            assert_eq!(
                svc.received_at(&link).unwrap(),
                Some(first),
                "remote: {remote}"
            );
            assert_eq!(verdict_of(&svc), Some(LinkVerdict::Valid));

            log.revoke_d1_since(Some(since));
            publish_log(&log, 1);
            svc.rejudge_link(&link).unwrap();
            assert_eq!(
                verdict_of(&svc),
                Some(LinkVerdict::Valid),
                "counted before the revoke, received before its since (remote: {remote})"
            );
            global_key_map().forget(&log.scid());
        }
    }

    /// The scope index follows a verdict re-check: a flag link whose signer's log is not
    /// known yet makes no member, the re-check that finds it valid adds the member, and the
    /// one that flags it removes the member.
    #[test]
    fn a_rechecked_verdict_moves_the_scope_index_membership() {
        use crate::identity::cache::global_key_map;
        use crate::perspectives::scope_index::test_support::{message_shape, MESSAGE, TYPE};
        let mut log = crate::identity::cache::tests::TestLog::new(124);
        let flag = d1_signed(
            &log,
            Link {
                source: "si://m/1".into(),
                predicate: Some(TYPE.into()),
                target: MESSAGE.into(),
            },
            false,
        );
        let svc = new_service();
        let (rule, _) = svc
            .scope_index_register(&message_shape())
            .unwrap()
            .expect("Message has a flag");
        svc.scope_index_build_now(&rule).unwrap();
        let members = || svc.scope_reader().count(&rule.class_scope()).unwrap();

        let since = now_ms();
        pause();
        svc.add_remote_link(&flag).unwrap();
        assert_eq!(verdict_of(&svc), Some(LinkVerdict::CantCheck));
        assert_eq!(members(), 0);

        publish_log(&log, 0);
        svc.rejudge_link(&flag).unwrap();
        assert_eq!(verdict_of(&svc), Some(LinkVerdict::Valid));
        assert_eq!(members(), 1);

        // Revoked from before this store first received the link.
        let mut revoked = crate::identity::cache::tests::TestLog::new(125);
        let other = d1_signed(
            &revoked,
            Link {
                source: "si://m/2".into(),
                predicate: Some(TYPE.into()),
                target: MESSAGE.into(),
            },
            false,
        );
        revoked.revoke_d1_since(Some(since));
        publish_log(&revoked, 1);
        svc.add_remote_link(&other).unwrap();
        assert_eq!(members(), 1, "a flagged flag link makes no member");

        log.revoke_d1_since(Some(since));
        publish_log(&log, 1);
        svc.rejudge_link(&flag).unwrap();
        assert_eq!(members(), 0);
        global_key_map().forget(&log.scid());
        global_key_map().forget(&revoked.scid());
    }

    /// A link that is not admitted is outside the default graph, so a SPARQL read, a link query
    /// and the type index do not see it; a handle that reads the unadmitted links does. The
    /// re-check that finds it valid moves it in, the one that flags it moves it out, and the
    /// type index follows each move.
    #[test]
    fn a_rechecked_verdict_moves_a_link_in_and_out_of_the_default_graph() {
        use crate::identity::cache::global_key_map;
        use type_index::ClassRule;
        const BODY: &str = "t://body";
        const MESSAGE: &str = "t://Message";
        let mut log = crate::identity::cache::tests::TestLog::new(126);
        let link = d1_signed(
            &log,
            Link {
                source: "t://m/1".into(),
                predicate: Some(BODY.into()),
                target: "literal://string:hi".into(),
            },
            false,
        );
        let svc = new_service();
        svc.set_type_rules(TypeRules {
            classes: vec![ClassRule {
                class: MESSAGE.into(),
                flags: vec![],
                required: vec![BODY.into()],
                single: vec![current::SingleProperty {
                    predicate: BODY.into(),
                    local: false,
                }],
            }],
            ..TypeRules::default()
        })
        .unwrap();
        let since = now_ms();
        pause();
        svc.add_remote_link(&link).unwrap();
        assert_eq!(verdict_of(&svc), Some(LinkVerdict::CantCheck));

        let ask = "ASK { <t://m/1> <t://body> ?o }";
        let sparql_sees = |store: &SparqlStore| {
            store
                .query_arbitrary(&EvalStop::none(), ask)
                .unwrap()
                .contains("true")
        };
        let links_seen = |store: &SparqlStore| {
            store
                .query_links(
                    &EvalStop::none(),
                    Some("t://m/1"),
                    None,
                    None,
                    None,
                    None,
                    None,
                )
                .unwrap()
                .len()
        };
        let classes = || type_index::types_of(&svc, type_index::ALL_GRAPH, "t://m/1");
        let unadmitted = svc.with_unadmitted();

        assert!(!sparql_sees(&svc));
        assert_eq!(links_seen(&svc), 0);
        assert!(classes().is_empty());
        let visible = |flag: Option<bool>| {
            let view = if flag.unwrap_or_else(|| svc.include_unverified_by_default()) {
                svc.with_unadmitted()
            } else {
                svc.clone()
            };
            view.query_arbitrary(&EvalStop::none(),"ASK { GRAPH <ad4m://derived/all> { <t://m/1> a <t://Message> } GRAPH <ad4m://derived/current> { <t://m/1> <t://body> ?v } }").unwrap().contains("true")
        };
        assert!(visible(Some(true)));
        svc.set_include_unverified_by_default(true).unwrap();
        assert!(visible(None));
        assert!(!visible(Some(false)));
        svc.set_include_unverified_by_default(false).unwrap();
        assert!(!visible(None));
        assert!(sparql_sees(&unadmitted));
        assert_eq!(links_seen(&unadmitted), 1);
        assert!(!sparql_sees(&svc.shared_only()));

        publish_log(&log, 0);
        svc.rejudge_link(&link).unwrap();
        assert_eq!(verdict_of(&svc), Some(LinkVerdict::Valid));
        assert!(sparql_sees(&svc));
        assert_eq!(links_seen(&svc), 1);
        assert_eq!(classes(), vec![MESSAGE.to_string()]);

        log.revoke_d1_since(Some(since));
        publish_log(&log, 1);
        svc.rejudge_link(&link).unwrap();
        assert!(!sparql_sees(&svc));
        assert_eq!(links_seen(&svc), 0);
        assert!(classes().is_empty());
        assert_eq!(links_seen(&unadmitted), 1, "the flagged link is kept");
        global_key_map().forget(&log.scid());
    }

    /// A receipt is not a link, an annotation or data: no SPARQL read, link query, link count
    /// or `has_data` sees it, while the store keeps it.
    #[test]
    fn receipts_do_not_show_as_links_or_annotations() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link(&signer, "ad4m://a", "ad4m://p", "ad4m://t");
        assert!(!svc.has_data());
        svc.add_link(&link).unwrap();
        assert!(svc.received_at(&link).unwrap().is_some());

        let rows = svc
            .query_arbitrary(&EvalStop::none(), "SELECT ?s ?p ?o WHERE { ?s ?p ?o }")
            .unwrap();
        assert!(
            !rows.contains("receipt:") && !rows.contains("receivedAt"),
            "{rows}"
        );
        assert!(!rows.contains("ad4m://receipts"), "{rows}");
        let links = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(links.len(), 1);
        assert_eq!(
            svc.quad_count(),
            9,
            "direct triple, rdf:reifies, 7 annotations"
        );

        svc.remove_link(&link).unwrap();
        assert_eq!(svc.quad_count(), 0);
        assert!(!svc.has_data(), "a receipt alone is no data");
        assert!(svc.get_all_links(&EvalStop::none()).unwrap().is_empty());
        assert!(
            svc.received_at(&link).unwrap().is_some(),
            "the receipt stays"
        );
    }

    #[test]
    fn test_link_add_then_query_roundtrip() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link(
            &signer,
            "literal:string:hello",
            "flux://has_channel",
            "did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK",
        );
        svc.add_link(&link).unwrap();

        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("literal:string:hello"),
                Some("flux://has_channel"),
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].data.source, "literal:string:hello");
        assert_eq!(
            results[0].data.predicate.as_deref(),
            Some("flux://has_channel")
        );
        assert_eq!(
            results[0].data.target,
            "did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK"
        );
        assert_eq!(results[0].author, signer.did);
    }

    // ── Validate readonly ──

    #[test]
    fn test_validate_readonly_rejects_insert() {
        assert!(validate_readonly_query("INSERT DATA { <a> <b> <c> }").is_err());
    }

    #[test]
    fn test_validate_readonly_allows_select() {
        assert!(validate_readonly_query("SELECT ?s ?p ?o WHERE { ?s ?p ?o }").is_ok());
    }

    // ── Clear / reload ──

    #[test]
    fn test_clear_removes_all() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://p", "ad4m://t"))
            .unwrap();
        svc.clear().unwrap();
        let all = svc.get_all_links(&EvalStop::none()).unwrap();
        assert!(all.is_empty());
    }

    // ── Concurrent write protection tests ──

    #[test]
    fn test_concurrent_writes_no_panic() {
        let svc = new_service();
        let svc = Arc::new(svc);
        let mut handles = vec![];
        for thread_id in 0..10 {
            let svc = svc.clone();
            handles.push(std::thread::spawn(move || {
                let signer = TestSigner::generate();
                for i in 0..100 {
                    let link = make_link_with_ts(
                        &signer,
                        &format!("ad4m://src_{}", thread_id),
                        "ad4m://pred",
                        &format!("ad4m://tgt_{}_{}", thread_id, i),
                        &format!("2024-01-01T{:02}:{:02}:{:02}Z", thread_id, i / 60, i % 60),
                    );
                    svc.add_link(&link).unwrap();
                }
            }));
        }
        for h in handles {
            h.join().unwrap();
        }
        let all = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(all.len(), 1000, "Expected 1000 links, got {}", all.len());
    }

    #[test]
    fn test_concurrent_read_during_write() {
        let svc = Arc::new(new_service());
        let svc_writer = svc.clone();
        let svc_reader = svc.clone();

        let writer = std::thread::spawn(move || {
            let signer = TestSigner::generate();
            for i in 0..200 {
                let link = make_link_with_ts(
                    &signer,
                    "ad4m://src",
                    "ad4m://pred",
                    &format!("ad4m://tgt_{}", i),
                    &format!("2024-01-01T00:{:02}:{:02}Z", i / 60, i % 60),
                );
                svc_writer.add_link(&link).unwrap();
            }
        });

        let reader = std::thread::spawn(move || {
            for _ in 0..200 {
                // Should never error, even during concurrent writes
                let _ = svc_reader
                    .query(
                        &EvalStop::none(),
                        "SELECT ?s ?p ?o WHERE { ?s ?p ?o } LIMIT 10",
                    )
                    .unwrap();
            }
        });

        writer.join().unwrap();
        reader.join().unwrap();
    }

    #[test]
    fn test_concurrent_removes_no_corruption() {
        let svc = Arc::new(new_service());
        let signer = TestSigner::generate();
        // Pre-generate all links so the same author+timestamp is used for both
        // add and remove (the reifier IRI hashes author + s/p/o + timestamp).
        let mut remove_links: Vec<LinkExpression> = Vec::new();
        for i in 0..100 {
            svc.add_link(&make_link_with_ts(
                &signer,
                "ad4m://keep",
                "ad4m://pred",
                &format!("ad4m://tgt_{}", i),
                &format!("2024-01-01T00:{:02}:{:02}Z", i / 60, i % 60),
            ))
            .unwrap();
            let remove = make_link_with_ts(
                &signer,
                "ad4m://remove",
                "ad4m://pred",
                &format!("ad4m://tgt_{}", i),
                &format!("2024-01-01T01:{:02}:{:02}Z", i / 60, i % 60),
            );
            svc.add_link(&remove).unwrap();
            remove_links.push(remove);
        }

        // Remove the "remove" links in parallel from 5 threads
        let remove_links = Arc::new(remove_links);
        let mut handles = vec![];
        for chunk_start in (0..100).step_by(20) {
            let svc = svc.clone();
            let remove_links = remove_links.clone();
            handles.push(std::thread::spawn(move || {
                for i in chunk_start..chunk_start + 20 {
                    svc.remove_link(&remove_links[i]).unwrap();
                }
            }));
        }
        for h in handles {
            h.join().unwrap();
        }

        let keep_links = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://keep"),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(keep_links.len(), 100, "Keep links corrupted");
        let remove_links = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://remove"),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(remove_links.len(), 0, "Remove links not fully removed");
    }

    // ── Persistence tests ──

    #[test]
    fn test_inmemory_store_for_tests() {
        let signer = TestSigner::generate();
        let svc = SparqlStore::new(None).unwrap();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://p", "ad4m://t"))
            .unwrap();
        assert!(svc.has_data());
    }

    #[test]
    fn test_has_data_empty_store() {
        let svc = new_service();
        assert!(!svc.has_data());
    }

    #[test]
    fn test_has_data_after_add() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://p", "ad4m://t"))
            .unwrap();
        assert!(svc.has_data());
    }

    // ── Links in the store's metadata vocabulary (#1564) ──

    const T1: &str = "2026-10-01T12:01:00.000Z";
    const T2: &str = "2026-10-01T12:02:00.000Z";

    /// `name` in the store's annotation vocabulary.
    fn ontology(name: &str) -> String {
        format!("{ONT_PREFIX}{name}")
    }

    /// A genuine mention, a mention claiming an author whose signature fails,
    /// and their reifiers.
    fn two_mentions(
        writer: &TestSigner,
        member: &TestSigner,
        impostor: &TestSigner,
        me: &str,
    ) -> (LinkExpression, LinkExpression, String, String) {
        let genuine = make_link_with_ts(writer, "ad4m://post", "we://mention", me, T1);
        let mut claimed = make_link_with_ts(member, "ad4m://claimed", "we://mention", me, T2);
        claimed.author = impostor.did.clone();
        let (g, c) = (
            make_reifier_iri(&genuine).as_str().to_string(),
            make_reifier_iri(&claimed).as_str().to_string(),
        );
        (genuine, claimed, g, c)
    }

    /// Every `we://mention` link to `me` that another agent wrote and whose
    /// signature verified, with the provenance its reifier holds: the facts
    /// a model query's `__links` reads for a mention relation.
    fn mention_rows(svc: &SparqlStore, me: &str) -> Value {
        let query = format!(
            "SELECT ?source ?author ?timestamp ?proofValid WHERE {{ \
             ?source <we://mention> ?mentioned . \
             FILTER(STR(?mentioned) = \"{me}\") \
             ?reifier <{RDF_REIFIES}> <<( ?source <we://mention> ?mentioned )>> . \
             ?reifier <{ONT_PREFIX}author> ?author . \
             ?reifier <{ONT_PREFIX}timestamp> ?timestamp . \
             ?reifier <{ONT_PREFIX}proofValid> ?proofValid . \
             FILTER(STR(?proofValid) = \"true\" && STR(?author) != \"{me}\") \
             }} ORDER BY DESC(?timestamp)"
        );
        serde_json::from_str(&svc.query(&EvalStop::none(), &query).unwrap()).unwrap()
    }

    fn only_the_writers_mention(writer: &TestSigner) -> Value {
        serde_json::json!([{
            "source": "ad4m://post",
            "author": writer.did,
            "timestamp": T1,
            "proofValid": "true",
        }])
    }

    /// Every write and delete of a link refuses one that would state a fact
    /// in the store's own vocabulary, so none reaches another link's
    /// reifier; a rebuild skips one.
    #[test]
    fn the_store_refuses_links_in_its_metadata_vocabulary() {
        let (me, writer, member, impostor) = (
            TestSigner::generate(),
            TestSigner::generate(),
            TestSigner::generate(),
            TestSigner::generate(),
        );
        let svc = new_service();
        let (genuine, claimed, g, c) = two_mentions(&writer, &member, &impostor, &me.did);
        svc.add_link(&genuine).unwrap();
        svc.add_link(&claimed).unwrap();

        let forged_author = make_link(
            &member,
            &g,
            &ontology("author"),
            &format!("literal:string:{}", impostor.did),
        );
        let forged_verdict = make_link(&member, &c, &ontology("proofValid"), "literal:string:true");
        let forged_reifies = make_link(&member, &g, RDF_REIFIES, "ad4m://elsewhere");
        let forged_bookkeeping = swept_flag(&member);
        for forged in [
            &forged_author,
            &forged_verdict,
            &forged_reifies,
            &forged_bookkeeping,
        ] {
            let refused = svc.add_link(forged).unwrap_err().to_string();
            assert!(refused.contains("metadata vocabulary"), "{refused}");
        }
        let erase = make_link(
            &member,
            &g,
            &ontology("author"),
            &format!("literal:string:{}", writer.did),
        );
        assert!(svc.remove_link(&erase).is_err());
        assert!(svc.remove_link(&forged_bookkeeping).is_err());
        assert_eq!(
            mention_rows(&svc, &me.did),
            only_the_writers_mention(&writer)
        );

        svc.reload(vec![genuine, claimed, forged_author, forged_verdict])
            .unwrap();
        assert_eq!(
            mention_rows(&svc, &me.did),
            only_the_writers_mention(&writer)
        );
        assert_eq!(svc.get_all_links(&EvalStop::none()).unwrap().len(), 2);
    }

    /// A store written before it refused those links keeps what they stated
    /// until the sweep: it removes them, and gives the link they targeted
    /// back its own author, time and verdict, including an annotation a
    /// forged link happened to equal. A swept store is swept again: nothing
    /// in it says it was.
    #[test]
    fn the_sweep_removes_metadata_links_a_store_already_holds() {
        let (me, writer, member, impostor) = (
            TestSigner::generate(),
            TestSigner::generate(),
            TestSigner::generate(),
            TestSigner::generate(),
        );
        let svc = new_service();
        let (genuine, claimed, g, c) = two_mentions(&writer, &member, &impostor, &me.did);
        svc.add_link(&genuine).unwrap();
        svc.add_link(&claimed).unwrap();
        let as_string = |v: &str| format!("literal:string:{v}");
        let forged = [
            make_link(&member, &g, &ontology("author"), &as_string(&impostor.did)),
            make_link(&member, &g, &ontology("author"), &as_string(&writer.did)),
            make_link(
                &member,
                &g,
                &ontology("timestamp"),
                &as_string("2099-01-01T00:00:00.000Z"),
            ),
            make_link(&member, &g, &ontology("proofKey"), &as_string(&member.did)),
            make_link(&member, &c, &ontology("proofValid"), &as_string("true")),
        ];
        for link in &forged {
            svc.add_link_unguarded(link).unwrap();
        }
        assert_ne!(
            mention_rows(&svc, &me.did),
            only_the_writers_mention(&writer)
        );

        ready_message(&svc);
        let snapshot = index_view(&svc);
        assert_eq!(svc.purge_link_metadata_links().unwrap(), forged.len());
        assert_eq!(snapshot, index_view(&svc));
        assert_eq!(
            mention_rows(&svc, &me.did),
            only_the_writers_mention(&writer)
        );
        let mut links = svc.get_all_links(&EvalStop::none()).unwrap();
        links.sort_by(|a, b| a.data.source.cmp(&b.data.source));
        assert_eq!(links.len(), 2, "{links:?}");
        assert_eq!(links[0].data.source, "ad4m://claimed");
        assert_eq!(links[0].proof.valid, Some(false));
        assert_eq!(links[1].data.source, "ad4m://post");
        assert_eq!(links[1].author, writer.did);
        assert_eq!(links[1].timestamp, T1);
        assert_eq!(links[1].proof.key, genuine.proof.key);
        assert_eq!(links[1].proof.valid, Some(true));

        svc.add_link_unguarded(&forged[4]).unwrap();
        assert_eq!(svc.purge_link_metadata_links().unwrap(), 1, "swept again");
        assert_eq!(
            mention_rows(&svc, &me.did),
            only_the_writers_mention(&writer)
        );
    }

    /// A metadata link whose direct triple is the genuine link's own
    /// signature annotation: the sweep deletes that annotation with it while
    /// the row stays verified. The rebuilt link must get its whole proof
    /// back, not only what an ordinary insert on a verified row may write.
    #[test]
    fn the_sweep_restores_a_signature_a_metadata_link_equalled() {
        let (me, writer, member, impostor) = (
            TestSigner::generate(),
            TestSigner::generate(),
            TestSigner::generate(),
            TestSigner::generate(),
        );
        let svc = new_service();
        let (genuine, _, g, _) = two_mentions(&writer, &member, &impostor, &me.did);
        svc.add_link(&genuine).unwrap();
        let overlap = make_link(
            &member,
            &g,
            &ontology("proofSignature"),
            &format!("literal:string:{}", genuine.proof.signature),
        );
        svc.add_link_unguarded(&overlap).unwrap();

        assert_eq!(svc.purge_link_metadata_links().unwrap(), 1);
        let check = |svc: &SparqlStore| {
            let links = svc.get_all_links(&EvalStop::none()).unwrap();
            assert_eq!(links.len(), 1, "{links:?}");
            let link = &links[0];
            assert_eq!(link.author, writer.did);
            assert_eq!(link.timestamp, T1);
            assert_eq!(link.data, genuine.data);
            assert_eq!(link.proof.key, genuine.proof.key);
            assert_eq!(link.proof.signature, genuine.proof.signature);
            assert_eq!(link.proof.valid, Some(true));
            assert!(link.compute_proof_valid(), "{link:?}");
        };
        check(&svc);
        assert_eq!(svc.purge_link_metadata_links().unwrap(), 0, "idempotent");
        check(&svc);
    }

    /// The sweep picks a link's proof by its signature, not its verdict: a
    /// genuine anchored link the key map cannot check yet (`cantCheck`) gets
    /// its own signature back, not a forged one a metadata link stated beside
    /// it.
    #[test]
    fn the_sweep_restores_a_genuine_signature_whose_verdict_does_not_count() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use ad4m_identity_core::build::Signer;
        let member = TestSigner::generate();
        let log = TestLog::new(68);
        // The cached log is at seq 0; the link is anchored at 1: it cannot be checked yet.
        global_key_map().publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 0,
            },
        );
        let key = log.device.key();
        let data = Link {
            source: "ad4m://post".into(),
            predicate: Some("we://mention".into()),
            target: "ad4m://someone".into(),
        };
        let bytes = crate::agent::signatures::anchored_signing_bytes(&data, T1, 1).unwrap();
        let genuine = LinkExpression {
            author: format!("did:key:{key}"),
            timestamp: T1.into(),
            data,
            proof: crate::types::ExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature: hex::encode(log.device.sign(&bytes)),
                anchor: Some(1),
            },
            status: Some(LinkStatus::Shared),
        };
        assert!(genuine.signature_holds());
        assert!(!genuine.compute_proof_valid());
        let svc = new_service();
        svc.add_link(&genuine).unwrap();
        let g = make_reifier_iri(&genuine).as_str().to_string();
        // "0" sorts before any hex signature: the first stated one.
        let forged = make_link(&member, &g, &ontology("proofSignature"), "literal:string:0");
        svc.add_link_unguarded(&forged).unwrap();

        assert_eq!(svc.purge_link_metadata_links().unwrap(), 1);
        let links = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(links.len(), 1, "{links:?}");
        assert_eq!(links[0].proof.signature, genuine.proof.signature);
        assert_eq!(links[0].proof.anchor, Some(1));
        assert_eq!(links[0].verdict, Some(LinkVerdict::CantCheck));
        global_key_map().forget(&log.scid());
    }

    /// The same link written again while its signer's log is not in the key map keeps its
    /// stored `valid` (and person): `cantCheck` never replaces it. The stored `valid` is the
    /// order the store knows, so once the log is back with the key revoked after the anchor,
    /// a third write still counts the link.
    #[test]
    fn a_write_while_the_log_is_unknown_keeps_a_stored_valid() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use ad4m_identity_core::build::Signer;
        let mut log = TestLog::new(113);
        let map = global_key_map();
        let publish = |log: &TestLog, trusted: u64| {
            map.publish(
                &log.scid(),
                TrustedLog {
                    state: log.chain().state().clone(),
                    trusted,
                },
            );
            map.note_confirmed(&log.scid(), chrono::Utc::now().timestamp() as u64);
        };
        publish(&log, 0);
        let person = ad4m_identity_core::did_of(&log.scid());
        let key = log.device.key();
        let data = Link {
            source: "ad4m://post".into(),
            predicate: Some("we://mention".into()),
            target: "ad4m://someone".into(),
        };
        let bytes = crate::agent::signatures::anchored_signing_bytes(&data, T1, 0).unwrap();
        let link = LinkExpression {
            author: format!("did:key:{key}"),
            timestamp: T1.into(),
            data,
            proof: crate::types::ExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature: hex::encode(log.device.sign(&bytes)),
                anchor: Some(0),
            },
            status: Some(LinkStatus::Shared),
        };
        let svc = new_service();
        let judged = |svc: &SparqlStore| {
            let links = svc.get_all_links(&EvalStop::none()).unwrap();
            assert_eq!(links.len(), 1, "{links:?}");
            (
                links[0].verdict.clone(),
                links[0].proof.valid,
                links[0].person.clone(),
            )
        };
        let counted = (Some(LinkVerdict::Valid), Some(true), Some(person.clone()));
        assert_ne!(svc.add_remote_link(&link).unwrap(), RemoteWrite::Local);
        assert_eq!(judged(&svc), counted);

        // The log leaves the key map: the link alone would judge `cantCheck` now.
        map.forget(&log.scid());
        assert_eq!(
            link.check_entered(None, None).verdict,
            LinkVerdict::CantCheck
        );
        assert_ne!(svc.add_remote_link(&link).unwrap(), RemoteWrite::Local);
        assert_eq!(judged(&svc), counted, "the stored valid stays");
        svc.rejudge_link(&link).unwrap();
        assert_eq!(judged(&svc), counted, "a re-check write keeps it too");

        // The log comes back with the device revoked at seq 1, after the anchor.
        log.revoke_d1();
        publish(&log, 1);
        assert_ne!(svc.add_remote_link(&link).unwrap(), RemoteWrite::Local);
        assert_eq!(judged(&svc), counted, "counted before the revocation");
        map.forget(&log.scid());
    }

    /// A reader that learns of the revocation before it sees the link a revoked key signed
    /// has no order between them, so the link reads `flagged` (and no person) until the
    /// space's order (identity slice 3.B) says it came first.
    #[test]
    fn a_link_of_a_key_revoked_before_it_was_read_is_flagged() {
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use ad4m_identity_core::build::Signer;
        let mut log = TestLog::new(115);
        // The reader learns the revocation first: the log at seq 1 revokes d1 there.
        log.revoke_d1();
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 1,
            },
        );
        map.note_confirmed(&log.scid(), chrono::Utc::now().timestamp() as u64);
        // A link signed by d1, anchored at seq 0, before the revocation.
        let data = Link {
            source: "ad4m://post".into(),
            predicate: Some("we://mention".into()),
            target: "ad4m://someone".into(),
        };
        let key = log.device.key();
        let bytes = crate::agent::signatures::anchored_signing_bytes(&data, T1, 0).unwrap();
        let link = LinkExpression {
            author: format!("did:key:{key}"),
            timestamp: T1.into(),
            data,
            proof: crate::types::ExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature: hex::encode(log.device.sign(&bytes)),
                anchor: Some(0),
            },
            status: Some(LinkStatus::Shared),
        };
        let svc = new_service();
        assert_ne!(svc.add_remote_link(&link).unwrap(), RemoteWrite::Local);
        let links = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(links[0].verdict, Some(LinkVerdict::Flagged));
        assert_eq!(links[0].person, None);
        map.forget(&log.scid());
    }

    /// A link stating, in the store's bookkeeping vocabulary, that the store
    /// was swept: what a member could sign before the store refused it.
    fn swept_flag(member: &TestSigner) -> LinkExpression {
        make_link(
            member,
            "ad4m://system/migration",
            "ad4m://system/linkMetadataSwept",
            "literal:string:true",
        )
    }

    /// A perspective in the executor's database whose store, at
    /// `<data path>/perspectives/<uuid>`, an older executor wrote: a genuine
    /// mention, a claimed one, and links in the metadata vocabulary on both.
    /// When dropped, it forgets the perspective and restores the data path.
    struct OldStore {
        _dir: tempfile::TempDir,
        previous_path: Option<String>,
        uuid: String,
        me: TestSigner,
        writer: TestSigner,
    }

    impl OldStore {
        fn new(extra: impl Fn(&TestSigner) -> Vec<LinkExpression>) -> Self {
            crate::test_utils::setup_wallet();
            crate::db::Ad4mDb::init_global_instance(":memory:").unwrap();
            crate::agent::AgentService::init_global_test_instance();
            let dir = tempfile::tempdir().unwrap();
            let previous_path = crate::perspectives::get_app_data_path();
            crate::perspectives::set_app_data_path(dir.path().to_str().unwrap().to_string());
            let handle = crate::types::PerspectiveHandle::new_from_name("old store".to_string());
            crate::db::Ad4mDb::with_global_instance(|db| db.add_perspective(&handle)).unwrap();

            let (me, writer, member, impostor) = (
                TestSigner::generate(),
                TestSigner::generate(),
                TestSigner::generate(),
                TestSigner::generate(),
            );
            let store_path = dir.path().join("perspectives").join(&handle.uuid);
            let svc = SparqlStore::new(Some(store_path.to_str().unwrap())).unwrap();
            let (genuine, claimed, g, c) = two_mentions(&writer, &member, &impostor, &me.did);
            svc.add_link(&genuine).unwrap();
            svc.add_link(&claimed).unwrap();
            let as_string = |v: &str| format!("literal:string:{v}");
            let mut old_links = vec![
                make_link(&member, &g, &ontology("author"), &as_string(&impostor.did)),
                make_link(&member, &c, &ontology("proofValid"), &as_string("true")),
            ];
            old_links.extend(extra(&member));
            for link in &old_links {
                svc.add_link_unguarded(link).unwrap();
            }
            assert_ne!(
                mention_rows(&svc, &me.did),
                only_the_writers_mention(&writer)
            );
            drop(svc);

            OldStore {
                _dir: dir,
                previous_path,
                uuid: handle.uuid,
                me,
                writer,
            }
        }

        /// Start the executor's perspectives, wait for them, and return this
        /// one if it opened.
        async fn start(
            &self,
        ) -> Option<crate::perspectives::perspective_instance::PerspectiveInstance> {
            for task in crate::perspectives::initialize_from_db() {
                task.await.unwrap();
            }
            crate::perspectives::get_perspective(&self.uuid)
        }

        fn forget(&self) {
            crate::perspectives::PERSPECTIVES
                .write()
                .unwrap()
                .remove(&self.uuid);
        }
    }

    impl Drop for OldStore {
        fn drop(&mut self) {
            self.forget();
            crate::perspectives::FAIL_METADATA_SWEEP
                .lock()
                .unwrap()
                .retain(|uuid| uuid != &self.uuid);
            *crate::perspectives::APP_DATA_PATH.write().unwrap() = self.previous_path.take();
        }
    }

    /// An old store may also hold a member's link saying the store was
    /// swept. Startup does not take the store's word for it: it opens the
    /// perspective with the mention's own provenance.
    #[tokio::test]
    async fn startup_sweeps_an_old_store_that_says_it_was_swept() {
        let old = OldStore::new(|member| vec![swept_flag(member)]);
        let p = old.start().await.expect("the perspective opens");
        assert_eq!(
            mention_rows(&p.sparql_store, &old.me.did),
            only_the_writers_mention(&old.writer)
        );
    }

    /// When the sweep fails, the perspective does not open over a store that
    /// may still hold forged provenance. The next start opens it swept.
    #[tokio::test]
    async fn startup_does_not_open_a_perspective_whose_sweep_failed() {
        let old = OldStore::new(|_| vec![]);
        crate::perspectives::FAIL_METADATA_SWEEP
            .lock()
            .unwrap()
            .push(old.uuid.clone());
        assert!(old.start().await.is_none(), "opened unswept");

        crate::perspectives::FAIL_METADATA_SWEEP
            .lock()
            .unwrap()
            .retain(|uuid| uuid != &old.uuid);
        let p = old.start().await.expect("the perspective opens");
        assert_eq!(
            mention_rows(&p.sparql_store, &old.me.did),
            only_the_writers_mention(&old.writer)
        );
    }

    // ── Error messages ──

    #[test]
    fn test_validation_error_is_descriptive() {
        let result = validate_readonly_query("NOT VALID SPARQL");
        assert!(result.is_err());
        let err_msg = result.unwrap_err().to_string();
        assert!(
            err_msg.contains("not valid read-only SPARQL"),
            "Validation error should be descriptive, got: {}",
            err_msg
        );
    }

    #[test]
    fn test_valid_query_on_empty_store_returns_ok() {
        let svc = new_service();
        let result = svc.query(&EvalStop::none(), "SELECT ?s ?p ?o WHERE { ?s ?p ?o }");
        assert!(result.is_ok());
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result.unwrap()).unwrap();
        assert_eq!(rows.len(), 0);
    }

    // ── Parser-based SPARQL validation ──

    #[test]
    fn test_rejects_insert_query() {
        assert!(validate_readonly_query("INSERT DATA { <a> <b> <c> }").is_err());
    }

    #[test]
    fn test_rejects_delete_query() {
        assert!(validate_readonly_query("DELETE DATA { <a> <b> <c> }").is_err());
    }

    #[test]
    fn test_accepts_valid_select() {
        assert!(validate_readonly_query("SELECT ?s ?p ?o WHERE { ?s ?p ?o }").is_ok());
    }

    #[test]
    fn test_accepts_ask_query() {
        assert!(validate_readonly_query("ASK WHERE { ?s ?p ?o }").is_ok());
    }

    #[test]
    fn test_accepts_construct_query() {
        assert!(validate_readonly_query("CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o }").is_ok());
    }

    #[test]
    fn test_accepts_describe_query() {
        assert!(validate_readonly_query("DESCRIBE <http://example.org>").is_ok());
    }

    // ── Reifier IRI tests ──

    #[test]
    fn test_reifier_iri_is_deterministic() {
        let signer = TestSigner::generate();
        let link = make_link(&signer, "ad4m://a", "ad4m://p", "ad4m://t");
        let iri1 = make_reifier_iri(&link);
        let iri2 = make_reifier_iri(&link);
        assert_eq!(iri1, iri2, "Same link data should produce same reifier IRI");
    }

    #[test]
    fn test_reifier_iri_differs_for_different_timestamps() {
        let signer = TestSigner::generate();
        let link1 = make_link_with_ts(
            &signer,
            "ad4m://a",
            "ad4m://p",
            "ad4m://t",
            "2024-01-01T00:00:00Z",
        );
        let link2 = make_link_with_ts(
            &signer,
            "ad4m://a",
            "ad4m://p",
            "ad4m://t",
            "2024-01-02T00:00:00Z",
        );
        let iri1 = make_reifier_iri(&link1);
        let iri2 = make_reifier_iri(&link2);
        assert_ne!(
            iri1, iri2,
            "Different timestamps should produce different reifier IRIs"
        );
    }

    // ── Direct query finds data without GRAPH pattern ──

    #[test]
    fn test_direct_query_finds_triples() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(
            &signer,
            "ad4m://src",
            "ad4m://pred",
            "ad4m://tgt",
        ))
        .unwrap();

        // Direct query should find the triple without GRAPH wrapper
        let result = svc.query(&EvalStop::none(),
            "SELECT ?s ?p ?o WHERE { ?s ?p ?o . FILTER(?s = <ad4m://src> && ?p = <ad4m://pred>) }"
        ).unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert!(
            !rows.is_empty(),
            "Direct query should find data triples in default graph"
        );
    }

    #[test]
    fn test_persistent_store_survives_drop() {
        let signer = TestSigner::generate();
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().to_str().unwrap();

        // Create store, add data, drop
        {
            let store = SparqlStore::new(Some(path)).unwrap();
            store
                .add_link(&make_link(
                    &signer,
                    "ad4m://src",
                    "ad4m://pred",
                    "ad4m://tgt",
                ))
                .unwrap();
            assert!(store.has_data());
        }

        // Reopen — data should still be there
        {
            let store = SparqlStore::new(Some(path)).unwrap();
            assert!(
                store.has_data(),
                "Persistent store should retain data after drop"
            );
            let links = store.get_all_links(&EvalStop::none()).unwrap();
            assert_eq!(links.len(), 1);
            assert_eq!(links[0].data.source, "ad4m://src");
            assert_eq!(links[0].data.predicate.as_deref(), Some("ad4m://pred"));
            assert_eq!(links[0].data.target, "ad4m://tgt");
        }
    }

    #[test]
    fn test_inmemory_store_loses_data_on_drop() {
        let signer = TestSigner::generate();
        {
            let store = SparqlStore::new(None).unwrap();
            store
                .add_link(&make_link(
                    &signer,
                    "ad4m://src",
                    "ad4m://pred",
                    "ad4m://tgt",
                ))
                .unwrap();
            assert!(store.has_data());
        }

        let store2 = SparqlStore::new(None).unwrap();
        assert!(
            !store2.has_data(),
            "In-memory store should lose data after drop"
        );
    }

    #[test]
    fn test_has_data_skips_rebuild_for_persistent_store() {
        let signer = TestSigner::generate();
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().to_str().unwrap();

        {
            let store = SparqlStore::new(Some(path)).unwrap();
            assert!(!store.has_data());
            store
                .add_link(&make_link(&signer, "ad4m://a", "ad4m://b", "ad4m://c"))
                .unwrap();
            assert!(store.has_data());
        }

        {
            let store = SparqlStore::new(Some(path)).unwrap();
            assert!(store.has_data());
        }
    }

    // ── query_links optimization tests ──

    #[test]
    fn query_links_by_source() {
        let signer = TestSigner::generate();
        let svc = new_service();
        for i in 0..50 {
            let src = format!("ad4m://source{}", i);
            let link = make_link(&signer, &src, "ad4m://pred", "ad4m://target");
            svc.add_link(&link).unwrap();
        }
        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://source7"),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].data.source, "ad4m://source7");
    }

    #[test]
    fn query_links_by_predicate() {
        let signer = TestSigner::generate();
        let svc = new_service();
        for i in 0..20 {
            let pred = format!("ad4m://pred{}", i % 4);
            let src = format!("ad4m://src{}", i);
            let link = make_link(&signer, &src, &pred, "ad4m://tgt");
            svc.add_link(&link).unwrap();
        }
        let results = svc
            .query_links(
                &EvalStop::none(),
                None,
                Some("ad4m://pred2"),
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 5);
        for r in &results {
            assert_eq!(r.data.predicate.as_deref(), Some("ad4m://pred2"));
        }
    }

    #[test]
    fn query_links_by_target() {
        let signer = TestSigner::generate();
        let svc = new_service();
        for i in 0..10 {
            let tgt = format!("ad4m://tgt{}", i % 3);
            let src = format!("ad4m://src{}", i);
            let link = make_link(&signer, &src, "ad4m://pred", &tgt);
            svc.add_link(&link).unwrap();
        }
        let results = svc
            .query_links(
                &EvalStop::none(),
                None,
                None,
                Some("ad4m://tgt1"),
                None,
                None,
                None,
            )
            .unwrap();
        assert!(results.len() >= 3);
        for r in &results {
            assert_eq!(r.data.target, "ad4m://tgt1");
        }
    }

    #[test]
    fn query_links_date_range() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let timestamps = [
            "2024-01-10T00:00:00.000Z",
            "2024-01-15T00:00:00.000Z",
            "2024-01-20T00:00:00.000Z",
            "2024-01-25T00:00:00.000Z",
        ];
        for (i, ts) in timestamps.iter().enumerate() {
            let src = format!("ad4m://src{}", i);
            let link = make_link_with_ts(&signer, &src, "ad4m://pred", "ad4m://tgt", ts);
            svc.add_link(&link).unwrap();
        }
        let results = svc
            .query_links(
                &EvalStop::none(),
                None,
                None,
                None,
                Some("2024-01-14T00:00:00.000Z"),
                Some("2024-01-21T00:00:00.000Z"),
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 2);
    }

    #[test]
    fn query_links_with_limit() {
        let signer = TestSigner::generate();
        let svc = new_service();
        for i in 0..20 {
            let src = format!("ad4m://src{}", i);
            let link = make_link(&signer, &src, "ad4m://pred", "ad4m://tgt");
            svc.add_link(&link).unwrap();
        }
        let results = svc
            .query_links(&EvalStop::none(), None, None, None, None, None, Some(5))
            .unwrap();
        assert_eq!(results.len(), 5);
    }

    #[test]
    fn query_links_with_limit_zero_returns_empty() {
        let signer = TestSigner::generate();
        let svc = new_service();
        for i in 0..5 {
            let src = format!("ad4m://src{}", i);
            svc.add_link(&make_link(&signer, &src, "ad4m://pred", "ad4m://tgt"))
                .unwrap();
        }
        // The closure-based collector pushes a link before checking the limit,
        // so without the early-return for `Some(0)` this would return 1 row.
        let results = svc
            .query_links(&EvalStop::none(), None, None, None, None, None, Some(0))
            .unwrap();
        assert!(
            results.is_empty(),
            "query_links(.., Some(0)) must return zero rows, got {} — \
             zero-page semantics regressed",
            results.len()
        );
    }

    #[test]
    fn query_links_top_n_ascending_returns_oldest() {
        let signer = TestSigner::generate();
        let svc = new_service();
        // 10 links with timestamps spaced one day apart, ts9 newest.
        for i in 0..10 {
            let ts = format!("2024-01-{:02}T00:00:00.000Z", i + 1);
            let src = format!("ad4m://src{}", i);
            let link = make_link_with_ts(&signer, &src, "ad4m://pred", "ad4m://tgt", &ts);
            svc.add_link(&link).unwrap();
        }
        // Top 3 ascending = the 3 oldest, sorted oldest→newest.
        let results = svc
            .query_links_top_n_by_timestamp(
                &EvalStop::none(),
                None,
                None,
                None,
                None,
                None,
                3,
                false,
            )
            .unwrap();
        assert_eq!(results.len(), 3);
        assert_eq!(results[0].timestamp, "2024-01-01T00:00:00.000Z");
        assert_eq!(results[1].timestamp, "2024-01-02T00:00:00.000Z");
        assert_eq!(results[2].timestamp, "2024-01-03T00:00:00.000Z");
    }

    #[test]
    fn query_links_top_n_descending_returns_newest() {
        let signer = TestSigner::generate();
        let svc = new_service();
        for i in 0..10 {
            let ts = format!("2024-01-{:02}T00:00:00.000Z", i + 1);
            let src = format!("ad4m://src{}", i);
            let link = make_link_with_ts(&signer, &src, "ad4m://pred", "ad4m://tgt", &ts);
            svc.add_link(&link).unwrap();
        }
        // Top 3 descending = the 3 newest, sorted newest→oldest.
        let results = svc
            .query_links_top_n_by_timestamp(
                &EvalStop::none(),
                None,
                None,
                None,
                None,
                None,
                3,
                true,
            )
            .unwrap();
        assert_eq!(results.len(), 3);
        assert_eq!(results[0].timestamp, "2024-01-10T00:00:00.000Z");
        assert_eq!(results[1].timestamp, "2024-01-09T00:00:00.000Z");
        assert_eq!(results[2].timestamp, "2024-01-08T00:00:00.000Z");
    }

    #[test]
    fn query_links_top_n_limit_exceeds_results() {
        let signer = TestSigner::generate();
        let svc = new_service();
        for i in 0..3 {
            let ts = format!("2024-01-{:02}T00:00:00.000Z", i + 1);
            let src = format!("ad4m://src{}", i);
            let link = make_link_with_ts(&signer, &src, "ad4m://pred", "ad4m://tgt", &ts);
            svc.add_link(&link).unwrap();
        }
        // Asking for 100 but only 3 exist — should return all 3 sorted.
        let results = svc
            .query_links_top_n_by_timestamp(
                &EvalStop::none(),
                None,
                None,
                None,
                None,
                None,
                100,
                false,
            )
            .unwrap();
        assert_eq!(results.len(), 3);
        assert_eq!(results[0].timestamp, "2024-01-01T00:00:00.000Z");
        assert_eq!(results[2].timestamp, "2024-01-03T00:00:00.000Z");
    }

    #[test]
    fn query_links_top_n_limit_zero_returns_empty() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://p", "ad4m://t"))
            .unwrap();
        let results = svc
            .query_links_top_n_by_timestamp(
                &EvalStop::none(),
                None,
                None,
                None,
                None,
                None,
                0,
                false,
            )
            .unwrap();
        assert!(results.is_empty());
    }

    #[test]
    fn query_links_combined_filters() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://likes", "ad4m://b"))
            .unwrap();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://knows", "ad4m://c"))
            .unwrap();
        svc.add_link(&make_link(&signer, "ad4m://b", "ad4m://likes", "ad4m://c"))
            .unwrap();
        svc.add_link(&make_link(&signer, "ad4m://a", "ad4m://likes", "ad4m://c"))
            .unwrap();

        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://a"),
                Some("ad4m://likes"),
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 2);
        for r in &results {
            assert_eq!(r.data.source, "ad4m://a");
            assert_eq!(r.data.predicate.as_deref(), Some("ad4m://likes"));
        }

        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://a"),
                Some("ad4m://likes"),
                Some("ad4m://b"),
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].data.target, "ad4m://b");
    }

    #[test]
    fn query_links_empty_store() {
        let svc = new_service();
        let results = svc
            .query_links(&EvalStop::none(), None, None, None, None, None, None)
            .unwrap();
        assert!(results.is_empty());
    }

    #[test]
    fn query_links_no_filters_returns_all() {
        let signer = TestSigner::generate();
        let svc = new_service();
        for i in 0..10 {
            let src = format!("ad4m://src{}", i);
            svc.add_link(&make_link(&signer, &src, "ad4m://pred", "ad4m://tgt"))
                .unwrap();
        }
        let results = svc
            .query_links(&EvalStop::none(), None, None, None, None, None, None)
            .unwrap();
        assert_eq!(results.len(), 10);
    }

    #[test]
    fn test_query_links_skips_literal_targets() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(
            &signer,
            "ad4m://src",
            "ad4m://pred",
            "ad4m://normal_target",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            "ad4m://src",
            "ad4m://pred",
            "literal:string:hello",
        ))
        .unwrap();

        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://src"),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 2);

        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://src"),
                None,
                Some("literal:string:hello"),
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].data.target, "literal:string:hello");
    }

    #[test]
    fn test_query_links_same_source_many_predicates() {
        let signer = TestSigner::generate();
        let svc = new_service();
        for i in 0..100 {
            svc.add_link(&make_link(
                &signer,
                "ad4m://src",
                &format!("ad4m://pred_{}", i),
                &format!("ad4m://target_{}", i),
            ))
            .unwrap();
        }

        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://src"),
                Some("ad4m://pred_42"),
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].data.target, "ad4m://target_42");

        let all = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://src"),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(all.len(), 100);
    }

    #[test]
    fn test_query_links_unicode_roundtrip() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(
            &signer,
            "ad4m://héllo",
            "ad4m://prédicat",
            "ad4m://目标",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            "ad4m://emoji🎉",
            "ad4m://pred",
            "ad4m://target",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            "ad4m://中文源",
            "ad4m://日本語述語",
            "ad4m://한국어대상",
        ))
        .unwrap();

        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://héllo"),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].data.target, "ad4m://目标");

        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://emoji🎉"),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 1);

        let results = svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://中文源"),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 1);
        assert_eq!(
            results[0].data.predicate.as_deref(),
            Some("ad4m://日本語述語")
        );
        assert_eq!(results[0].data.target, "ad4m://한국어대상");
    }

    #[test]
    fn test_query_links_date_range_exact_boundary() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let exact_ts = "2024-06-15T12:00:00.000Z";
        svc.add_link(&make_link_with_ts(
            &signer,
            "ad4m://s",
            "ad4m://p",
            "ad4m://t1",
            exact_ts,
        ))
        .unwrap();

        let results = svc
            .query_links(
                &EvalStop::none(),
                None,
                None,
                None,
                Some(exact_ts),
                None,
                None,
            )
            .unwrap();
        assert_eq!(
            results.len(),
            1,
            "from_date at exact timestamp should include the link"
        );

        let results = svc
            .query_links(
                &EvalStop::none(),
                None,
                None,
                None,
                None,
                Some(exact_ts),
                None,
            )
            .unwrap();
        assert_eq!(
            results.len(),
            1,
            "until_date at exact timestamp should include the link"
        );

        let results = svc
            .query_links(
                &EvalStop::none(),
                None,
                None,
                None,
                Some(exact_ts),
                Some(exact_ts),
                None,
            )
            .unwrap();
        assert_eq!(results.len(), 1, "exact from+until should include the link");
    }

    // ── proof.valid is a derived boolean, never "unevaluated" ──
    //
    // `proof.valid` is a read view over the signature. The store's contract is
    // that `proofValid` is always present and always "true" or "false", and
    // that the value is always one a signature check produced — either the
    // caller's, or one the store derives when the caller left the field empty.
    //
    // Each test below names the mutation that turns it red. Every one of those
    // mutations was applied and confirmed red before this landed.

    /// Build a link whose signature genuinely verifies, with the verdict left
    /// uncomputed — the shape `migrate_links_from_rusqlite_to_sparql` used to
    /// hand the store.
    fn signed_link_without_verdict(signer: &TestSigner, source: &str) -> LinkExpression {
        let signed = signer.sign(
            Link {
                source: source.to_string(),
                predicate: Some("ad4m://pred".to_string()),
                target: "ad4m://tgt".to_string(),
            }
            .normalize(),
        );
        LinkExpression {
            author: signed.author,
            timestamp: signed.timestamp,
            data: signed.data,
            proof: signed.proof,
            status: Some(LinkStatus::Shared),
        }
    }

    /// Count the `proofValid` quads on a link's reifier. A stale verdict left
    /// behind by a re-insert shows up here as a second quad.
    fn proof_valid_quads(svc: &SparqlStore, link: &LinkExpression) -> Vec<String> {
        let reifier = make_reifier_iri(link);
        svc.store
            .quads_for_pattern(
                Some(reifier.as_ref().into()),
                Some(NamedNodeRef::new_unchecked(ONT_PROOF_VALID)),
                None,
                Some(GraphNameRef::DefaultGraph),
            )
            .map(|q| match q.unwrap().object {
                Term::Literal(l) => l.value().to_string(),
                other => panic!("proofValid must be a literal, got {other:?}"),
            })
            .collect()
    }

    /// A caller that supplies no verdict gets one computed from the signature,
    /// not the absent annotation the tri-state used to write.
    ///
    /// Turns red on: deleting `.unwrap_or_else(|| link.compute_proof_valid())`
    /// in `insert_link_triples` and writing `proof.valid.unwrap_or(false)`
    /// instead — the pre-#1064 write. The link reads back `Some(false)`.
    #[test]
    fn store_derives_the_verdict_when_the_caller_supplies_none() {
        let svc = new_service();
        let signer = TestSigner::generate();
        let link = signed_link_without_verdict(&signer, "ad4m://derive-src");
        svc.add_link(&link).unwrap();

        let links = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(links.len(), 1);
        assert_eq!(
            links[0].proof.valid,
            Some(true),
            "a genuinely valid signature with no caller verdict must be \
             verified by the store, not recorded as unevaluated or false — got \
             {:?}",
            links[0].proof.valid
        );
        assert_eq!(links[0].proof.invalid, Some(false));
    }

    /// The derivation is a real signature check, not a constant `true`.
    ///
    /// Turns red on: making the derivation a constant —
    /// `.unwrap_or_else(|| true)` in `insert_link_triples`. That mutation
    /// leaves `caller_supplied_false_is_stored_as_false` green, so only this
    /// test pins that the store actually checks the signature.
    #[test]
    fn store_derives_false_for_a_broken_signature() {
        let svc = new_service();
        let signer = TestSigner::generate();
        let mut link = signed_link_without_verdict(&signer, "ad4m://derive-bad");
        // Same length, still valid hex, wrong bytes: this reaches the crypto
        // and fails there, rather than erroring out of `hex::decode`. Flip
        // the first byte with XOR: it always changes. A character replace
        // such as 'a' -> 'b' is a no-op when the random signature happens
        // to contain no 'a' (about 1 run in 3870).
        let mut sig = hex::decode(&link.proof.signature).unwrap();
        sig[0] ^= 0xff;
        link.proof.signature = hex::encode(sig);
        svc.add_link(&link).unwrap();

        let links = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(links.len(), 1);
        assert_eq!(
            links[0].proof.valid,
            Some(false),
            "a tampered signature must derive as false"
        );
        assert_eq!(links[0].proof.invalid, Some(true));
    }

    /// A malformed proof envelope — the case where `verify` returns `Err`
    /// rather than `Ok(false)` — is a failed verification, not a panic and not
    /// a third state. `!!!` is not hex, so `hex::decode` errors.
    ///
    /// Turns red on: changing `verify_or_false` to return `true` on `Err`.
    /// It also catches a `.unwrap()`/`.expect()` there, as a panic.
    #[test]
    fn store_derives_false_when_verification_errors() {
        let svc = new_service();
        let signer = TestSigner::generate();
        let mut link = signed_link_without_verdict(&signer, "ad4m://derive-malformed");
        link.proof.signature = "!!!not-hex!!!".to_string();
        svc.add_link(&link).unwrap();

        let links = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(links.len(), 1);
        assert_eq!(
            links[0].proof.valid,
            Some(false),
            "a proof that cannot even be parsed has not verified"
        );
    }

    /// Re-inserting a link whose proof now verifies must overwrite the stored
    /// verdict, not add a second one.
    ///
    /// `make_reifier_iri` hashes author, source, predicate, target and
    /// timestamp — not the proof — so the second insert lands on the same
    /// reifier. Before the delete-before-insert fix the old `proofValid` quad
    /// stayed beside the new one, and `query_links` returned the link twice
    /// because its `OPTIONAL` matched both quads.
    ///
    /// Turns red on: removing the stale collect-and-remove loop from
    /// `insert_link_triples`. Both assertions fail — two quads, and the link
    /// comes back twice.
    #[test]
    fn reinserting_a_link_overwrites_a_stale_verdict() {
        let svc = new_service();
        let signer = TestSigner::generate();
        let link = make_link(&signer, "ad4m://restale", "ad4m://pred", "ad4m://tgt");

        // First insert: corrupted signature → proofValid "false".
        let mut broken = link.clone();
        broken.proof.signature = "deadbeef".to_string();
        svc.add_link(&broken).unwrap();

        // Second insert: the real signature → proofValid "true", same reifier.
        svc.add_link(&link).unwrap();

        assert_eq!(
            proof_valid_quads(&svc, &link),
            vec!["true".to_string()],
            "a re-insert must replace the verdict quad, not add a second one"
        );

        let links = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(
            links.len(),
            1,
            "a duplicated verdict quad makes the OPTIONAL match twice and the \
             link come back twice"
        );
        assert_eq!(
            links[0].proof.valid,
            Some(true),
            "the re-inserted verdict must win over the stored one"
        );
    }

    /// `Whole` always writes all four proof annotations, so no production
    /// path stores a partial row. These two pin how `proof_write` reads one.
    ///
    /// A verified row with no stored signature is not healed: an empty
    /// signature is never the same statement as the incoming one.
    #[test]
    fn a_verified_row_without_a_signature_is_not_healed() {
        let svc = new_service();
        let signer = TestSigner::generate();
        let link = make_link(
            &signer,
            "ad4m://partial-sig",
            "ad4m://pred",
            "literal:string:Write the guide",
        );
        svc.add_link(&link).unwrap();
        svc.remove_reifier_annotation(&link, ONT_WIRE_TARGET)
            .unwrap();
        svc.remove_reifier_annotation(&link, ONT_PROOF_SIG).unwrap();

        svc.add_link(&link).unwrap();
        let links = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(links.len(), 1);
        assert_eq!(
            links[0].data.target, "literal:string:Write%20the%20guide",
            "no wireTarget is written for a row without a stored signature"
        );
    }

    /// A partial row (key and signature, no verdict) counts as not verified:
    /// a proof that does not verify does not replace it.
    #[test]
    fn a_partial_row_without_a_verdict_is_not_replaced_by_a_bad_proof() {
        let svc = new_service();
        let signer = TestSigner::generate();
        let link = make_link(
            &signer,
            "ad4m://partial-verdict",
            "ad4m://pred",
            "ad4m://tgt",
        );
        svc.add_link(&link).unwrap();
        svc.remove_reifier_annotation(&link, ONT_PROOF_VALID)
            .unwrap();

        let mut bad = link.clone();
        bad.proof.signature = "cafebabe".to_string();
        svc.add_link(&bad).unwrap();
        let links = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(links.len(), 1);
        assert_eq!(links[0].proof.signature, link.proof.signature);
    }

    /// Every write carries the annotation, so the two read paths never have to
    /// answer "nobody checked". Pins both, because each decodes independently.
    ///
    /// Turns red on: dropping the `(ONT_PROOF_VALID, &valid_str)` entry from
    /// the `annotations` vec in `insert_link_triples` — the state the old
    /// `if let Some(valid_str) = …` guard produced for a caller-`None` link.
    #[test]
    fn stored_verdict_is_always_present_and_boolean() {
        let svc = new_service();
        let signer = TestSigner::generate();
        let link = signed_link_without_verdict(&signer, "ad4m://always-present");
        svc.add_link(&link).unwrap();

        assert_eq!(
            proof_valid_quads(&svc, &link).len(),
            1,
            "exactly one proofValid quad must be stored for every link"
        );

        for from_get_all in svc.get_all_links(&EvalStop::none()).unwrap() {
            assert!(
                from_get_all.proof.valid.is_some(),
                "get_all_links must never report an unevaluated verdict"
            );
        }
        for from_query in svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://always-present"),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap()
        {
            assert!(
                from_query.proof.valid.is_some(),
                "query_links must never report an unevaluated verdict"
            );
        }
    }

    /// A negative verdict the caller computed is still recorded as one — the
    /// control that stops "always store true" from passing the tests above.
    ///
    /// Turns red on: hard-coding `"true"` as the `ONT_PROOF_VALID` value.
    #[test]
    fn invalid_signature_is_stored_as_false() {
        let signer = TestSigner::generate();
        let svc = new_service();
        // Corrupt the signature so compute_proof_valid() returns false.
        let mut link = make_link(&signer, "ad4m://neg", "ad4m://pred", "ad4m://tgt");
        link.proof.signature = "deadbeef".to_string();
        svc.add_link(&link).unwrap();

        let from_get_all = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(from_get_all.len(), 1);
        assert_eq!(from_get_all[0].proof.valid, Some(false));

        // The default dataset does not hold it: an invalid link is not admitted.
        assert!(svc
            .query_links(
                &EvalStop::none(),
                Some("ad4m://neg"),
                None,
                None,
                None,
                None,
                None
            )
            .unwrap()
            .is_empty());
        let from_query = svc
            .with_unadmitted()
            .query_links(
                &EvalStop::none(),
                Some("ad4m://neg"),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(from_query.len(), 1);
        assert_eq!(from_query[0].proof.valid, Some(false));
    }

    /// The graph of the links that are not admitted is no graph of a caller's dataset: no query
    /// reaches it by its name, through a graph variable or through `FROM`. Only a handle from
    /// `with_unadmitted` reads those links, and as part of its default graph.
    ///
    /// Turns red on: running a query on the raw store, where the graph is a named graph like any
    /// other.
    #[test]
    fn no_query_reaches_the_unadmitted_graph_by_name() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let mut forged = make_link(&signer, "ad4m://neg", "ad4m://pred", "ad4m://forged");
        forged.proof.signature = "deadbeef".to_string();
        svc.add_link(&forged).unwrap();
        let mut local = make_link(&signer, "ad4m://mine", "ad4m://pred", "ad4m://local");
        local.status = Some(LinkStatus::Local);
        svc.add_link(&local).unwrap();

        let rows = |store: &SparqlStore, query: &str| -> Vec<Value> {
            serde_json::from_str(&store.query_arbitrary(&EvalStop::none(), query).unwrap()).unwrap()
        };
        let by_name = [
            "SELECT ?o WHERE { GRAPH <ad4m://graph/unadmitted> { <ad4m://neg> <ad4m://pred> ?o } }",
            "SELECT ?g ?o WHERE { GRAPH ?g { <ad4m://neg> <ad4m://pred> ?o } }",
            "SELECT ?o FROM <ad4m://graph/unadmitted> WHERE { <ad4m://neg> <ad4m://pred> ?o }",
            "SELECT ?g ?o FROM NAMED <ad4m://graph/unadmitted> \
             WHERE { GRAPH ?g { <ad4m://neg> <ad4m://pred> ?o } }",
        ];
        // The shared store alone, a caller with no `Local` link, and one with a `Local` link.
        for store in [
            svc.clone(),
            svc.view_for("did:key:reader"),
            svc.view_for(&local.author),
            svc.shared_only(),
        ] {
            let leaking: Vec<&str> = by_name
                .into_iter()
                .filter(|query| !rows(&store, query).is_empty())
                .collect();
            assert_eq!(leaking, Vec::<&str>::new());
            let graphs = rows(&store, "SELECT ?g WHERE { GRAPH ?g {} }");
            assert!(
                graphs.iter().all(|row| row["g"] != UNADMITTED_GRAPH),
                "{graphs:?}"
            );
            assert_eq!(
                store
                    .query_arbitrary(
                        &EvalStop::none(),
                        "ASK { GRAPH <ad4m://graph/unadmitted> {} }"
                    )
                    .unwrap(),
                "false"
            );
        }
        let object = "SELECT ?o WHERE { <ad4m://neg> <ad4m://pred> ?o }";
        assert_eq!(rows(&svc.with_unadmitted(), object).len(), 1);
    }

    /// A mount writes its record links unsigned (`Local`, no proof): they
    /// are not admitted. The ledger's `mountedBy` mark must sit on the
    /// reifier in the link's own graph: in the default graph
    /// `stored_link_graph` reads the link as admitted, and a later rewrite
    /// of it — a sync touching the record, or a forged copy of the
    /// statement — puts the unverified link's quads into the default
    /// graph, where a plain read returns it.
    ///
    /// Turns red on: `tx.insert` of the mark with `GraphNameRef::DefaultGraph`.
    #[test]
    fn mount_mark_stays_in_the_links_own_graph() {
        let svc = new_service();
        let lang = "mounttest://lang";
        let link = LinkExpression {
            author: "mounttest://user/a".to_string(),
            timestamp: "2026-11-21T10:00:00.000Z".to_string(),
            data: Link {
                source: format!("{lang}/t1"),
                predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".to_string()),
                target: "mounttest://MountThing".to_string(),
            },
            proof: ExpressionProof::default(),
            status: Some(LinkStatus::Local),
        };
        let owner = svc.view_for(&link.author);
        owner
            .replace_mount_links(&[], &[link.clone()], lang)
            .unwrap();

        // Every quad of the reifier — mark included — is in the
        // unadmitted graph alone, and a plain read does not return it.
        let private = svc.private.get(&link.author).unwrap();
        let graphs_of = |store: &Store| -> BTreeSet<String> {
            store
                .quads_for_pattern(
                    Some(make_reifier_iri(&link).as_ref().into()),
                    None,
                    None,
                    None,
                )
                .map(|q| {
                    q.unwrap()
                        .graph_name
                        .to_string()
                        .trim_matches(|c| c == '<' || c == '>')
                        .to_string()
                })
                .collect()
        };
        assert_eq!(
            graphs_of(&private.store),
            [UNADMITTED_GRAPH.to_string()].into_iter().collect(),
            "the mount mark must sit beside the link's own quads"
        );
        let visible = |store: &SparqlStore| {
            store
                .query_links(
                    &EvalStop::none(),
                    Some(&format!("{lang}/t1")),
                    None,
                    None,
                    None,
                    None,
                    None,
                )
                .unwrap()
        };
        assert!(visible(&owner).is_empty(), "an unverified mount link reads");
        assert_eq!(visible(&owner.with_unadmitted()).len(), 1);

        // Re-adding the stored marked link, as a sync rewrite does, keeps
        // it unadmitted; a copy under another proof does not admit it.
        owner
            .replace_mount_links(&[], &[link.clone()], lang)
            .unwrap();
        let mut forged = link.clone();
        forged.proof.signature = "deadbeef".to_string();
        owner.replace_mount_links(&[], &[forged], lang).unwrap();
        assert_eq!(
            graphs_of(&private.store),
            [UNADMITTED_GRAPH.to_string()]
                .into_iter()
                .collect::<BTreeSet<_>>(),
        );
        assert!(visible(&owner).is_empty());
        assert_eq!(visible(&owner.with_unadmitted()).len(), 1);

        // A removal leaves nothing of the reifier behind in either graph.
        owner
            .replace_mount_links(&[link.clone()], &[], lang)
            .unwrap();
        assert!(graphs_of(&private.store).is_empty());
        assert!(visible(&owner.with_unadmitted()).is_empty());
    }

    /// On the perspective handle — no viewer — a mount batch routes to the
    /// private store `local_owner` resolves, and one store transaction
    /// writes it whole. A batch whose links belong to two owners cannot
    /// land whole in either's store; the call refuses it instead of
    /// writing the second owner's links under the first.
    ///
    /// Turns red on: `let did = self.local_owner(&first.author)` in
    /// `replace_mount_links` (`peer.is_none()`), which reads the owner of
    /// the first link alone.
    #[test]
    fn a_mount_batch_of_two_owners_is_refused() {
        // Two managed agents: `local_owner` resolves each author's DID to
        // itself, whatever the main agent's.
        if crate::db::Ad4mDb::global_instance()
            .lock()
            .unwrap()
            .is_none()
        {
            crate::db::Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        for did in ["mounttest://owner/one", "mounttest://owner/two"] {
            crate::db_backend::db_backend()
                .add_user_prehashed(did, None, None)
                .unwrap();
        }
        let svc = new_service();
        let lang = "mounttest://lang";
        let mount_link = |author: &str, target: &str| LinkExpression {
            author: author.to_string(),
            timestamp: "2026-11-21T10:00:00.000Z".to_string(),
            data: Link {
                source: format!("{lang}/t1"),
                predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".to_string()),
                target: target.to_string(),
            },
            proof: ExpressionProof::default(),
            status: Some(LinkStatus::Local),
        };
        let a = mount_link("mounttest://owner/one", "mounttest://A");
        let b = mount_link("mounttest://owner/two", "mounttest://B");

        let err = svc
            .replace_mount_links(&[], &[a.clone(), b.clone()], lang)
            .unwrap_err();
        assert!(err.to_string().contains("more than one owner"), "{err}");
        // The refusal wrote nothing under either owner.
        for (did, link) in [("mounttest://owner/one", &a), ("mounttest://owner/two", &b)] {
            if let Some(private) = svc.private.get(did) {
                assert!(!holds_reifier(&private.store, link).unwrap());
            }
        }
    }

    /// Data this store did not write — hand-seeded rows, a foreign dump — can
    /// still arrive with no `proofValid` quad. That decodes fail-closed, the
    /// way every consumer of the field reads an unverified link, and never as
    /// an "unevaluated" third state.
    ///
    /// Turns red on: `decode_proof_valid(s) -> bool { s != "false" }`, the
    /// fail-open reading, under which an absent annotation reports verified.
    #[test]
    fn absent_annotation_decodes_fail_closed() {
        assert!(!decode_proof_valid(""), "absent must read as not verified");
        assert!(!decode_proof_valid("false"));
        assert!(decode_proof_valid("true"));
        assert!(
            !decode_proof_valid("TRUE"),
            "only the exact literal this store writes counts as verified"
        );
    }

    /// The store keeps each link's verdict and anchor, and `proofValid` is `true` only for a
    /// `valid` verdict. A key no log the executor knows lists makes an anchored link
    /// `cantCheck`, which the re-check finds and a read that includes the unadmitted shows.
    #[test]
    fn stored_links_keep_their_verdict_and_anchor() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let plain = make_link(&signer, "ad4m://v", "ad4m://p", "ad4m://plain");
        let mut forged = make_link(&signer, "ad4m://v", "ad4m://p", "ad4m://forged");
        forged.proof.signature = "deadbeef".into();
        let signed = signer.sign_anchored(
            Link {
                source: "ad4m://v".into(),
                predicate: Some("ad4m://p".into()),
                target: "ad4m://anchored".into(),
            },
            0,
        );
        let mut anchored: LinkExpression = signed.into();
        anchored.status = Some(LinkStatus::Shared);
        for link in [&plain, &forged, &anchored] {
            svc.add_link(link).unwrap();
        }

        let everything = svc.with_unadmitted();
        let verdict_of = |target: &str| {
            let found = everything
                .query_links(
                    &EvalStop::none(),
                    Some("ad4m://v"),
                    None,
                    Some(target),
                    None,
                    None,
                    None,
                )
                .unwrap();
            assert_eq!(found.len(), 1, "{target}");
            found[0].clone()
        };
        let read = verdict_of("ad4m://plain");
        assert_eq!(read.verdict, Some(LinkVerdict::Valid));
        assert_eq!(read.proof.valid, Some(true));
        let read = verdict_of("ad4m://forged");
        assert_eq!(
            read.verdict,
            Some(LinkVerdict::Invalid(InvalidReason::BadSignature))
        );
        let read = verdict_of("ad4m://anchored");
        assert_eq!(read.verdict, Some(LinkVerdict::CantCheck));
        assert_eq!(read.proof.valid, Some(false));
        assert_eq!(read.proof.anchor, Some(0), "the anchor reads back");
        let back = crate::types::Expression::from(LinkExpression::from(read));
        assert!(
            crate::agent::signatures::signature_holds(&back),
            "the read-back link carries what was signed"
        );

        let waiting = svc
            .links_with_verdict(&LinkVerdict::CantCheck, None, 10)
            .unwrap();
        assert_eq!(waiting.len(), 1);
        assert_eq!(waiting[0].data.target, "ad4m://anchored");

        let page_of = |store: &SparqlStore| {
            store
                .query_links_top_n_by_timestamp(
                    &EvalStop::none(),
                    Some("ad4m://v"),
                    None,
                    None,
                    None,
                    None,
                    10,
                    false,
                )
                .unwrap()
        };
        let page = page_of(&svc);
        assert_eq!(
            page.iter()
                .map(|l| l.data.target.as_str())
                .collect::<Vec<_>>(),
            ["ad4m://plain"],
            "a page holds the admitted links only"
        );
        let page = page_of(&svc.with_unadmitted());
        let mut targets: Vec<_> = page.iter().map(|l| l.data.target.as_str()).collect();
        targets.sort();
        assert_eq!(
            targets,
            ["ad4m://anchored", "ad4m://forged", "ad4m://plain"],
            "the unadmitted links join the page when the dataset holds them"
        );
    }

    #[test]
    fn links_by_authors_finds_only_their_links() {
        let alice = TestSigner::generate();
        let bob = TestSigner::generate();
        let svc = new_service();
        svc.add_link(&make_link(&alice, "ad4m://a", "ad4m://p", "ad4m://t"))
            .unwrap();
        svc.add_link(&make_link(&bob, "ad4m://b", "ad4m://p", "ad4m://t"))
            .unwrap();
        let found = svc
            .links_by_authors(std::slice::from_ref(&alice.did), None, 10)
            .unwrap();
        assert_eq!(found.len(), 1);
        assert_eq!(found[0].author, alice.did);
    }

    /// Pages continue after the reifier of the previous page's last link: every link of the
    /// author comes once, across more links than a page holds.
    #[test]
    fn links_by_authors_pages_after_the_last_reifier() {
        let alice = TestSigner::generate();
        let svc = new_service();
        for i in 0..5 {
            svc.add_link(&make_link(
                &alice,
                "ad4m://a",
                "ad4m://p",
                &format!("ad4m://t{i}"),
            ))
            .unwrap();
        }
        let authors = std::slice::from_ref(&alice.did);
        let mut seen = Vec::new();
        let mut after: Option<String> = None;
        loop {
            let page = svc.links_by_authors(authors, after.as_deref(), 2).unwrap();
            assert!(page.len() <= 2);
            seen.extend(page.iter().map(|l| l.data.target.clone()));
            match page.last() {
                Some(last) if page.len() == 2 => after = Some(reifier_of(last)),
                _ => break,
            }
        }
        seen.sort();
        assert_eq!(
            seen,
            (0..5).map(|i| format!("ad4m://t{i}")).collect::<Vec<_>>()
        );
    }

    /// Links stored before verdicts keep the validity they had.
    #[test]
    fn the_migration_gives_old_links_their_verdict() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let good = make_link(&signer, "ad4m://m", "ad4m://p", "ad4m://good");
        let mut bad = make_link(&signer, "ad4m://m", "ad4m://p", "ad4m://bad");
        bad.proof.signature = "deadbeef".into();
        for link in [&good, &bad] {
            svc.add_link(link).unwrap();
            svc.remove_reifier_annotation(link, ONT_LINK_VERDICT)
                .unwrap();
        }
        // Before the migration, reads fall back to `proofValid`.
        let verdicts = |svc: &SparqlStore| {
            let mut all: Vec<_> = svc
                .get_all_links(&EvalStop::none())
                .unwrap()
                .into_iter()
                .map(|l| (l.data.target, l.verdict))
                .collect();
            all.sort_by(|a, b| a.0.cmp(&b.0));
            all
        };
        let expected = vec![
            (
                "ad4m://bad".to_string(),
                Some(LinkVerdict::Invalid(InvalidReason::BadSignature)),
            ),
            ("ad4m://good".to_string(), Some(LinkVerdict::Valid)),
        ];
        assert_eq!(verdicts(&svc), expected);
        assert!(svc
            .links_with_verdict(&LinkVerdict::Valid, None, 10)
            .unwrap()
            .is_empty());

        assert_eq!(svc.migrate_link_verdicts().unwrap(), 2);
        assert_eq!(verdicts(&svc), expected);
        assert_eq!(
            svc.links_with_verdict(&LinkVerdict::Valid, None, 10)
                .unwrap()
                .len(),
            1,
            "the verdict is stored now"
        );
        assert_eq!(svc.migrate_link_verdicts().unwrap(), 0, "idempotent");
    }

    /// The same proof re-inserted (as a re-check does) rewrites the judgement the
    /// store holds for it, even on a verified row, where a different proof could
    /// not (#1146): the verdict follows the key map, the proof stays.
    ///
    /// Turns red on: a `proof_write` that only upgrades (no `Rejudge`), under
    /// which a verified row keeps whatever verdict it was first given.
    #[test]
    fn the_same_proof_again_rewrites_its_judgement() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link(&signer, "ad4m://rejudge", "ad4m://p", "ad4m://t");
        svc.add_link(&link).unwrap();
        // An earlier judgement of the same proof, recorded before a re-check.
        svc.remove_reifier_annotation(&link, ONT_LINK_VERDICT)
            .unwrap();
        let earlier = literal(&LinkVerdict::Flagged.stored());
        svc.store
            .insert(QuadRef::new(
                make_reifier_iri(&link).as_ref(),
                NamedNodeRef::new_unchecked(ONT_LINK_VERDICT),
                TermRef::Literal(earlier.as_ref()),
                GraphNameRef::DefaultGraph,
            ))
            .unwrap();
        let verdict = |svc: &SparqlStore| {
            let links = svc.get_all_links(&EvalStop::none()).unwrap();
            assert_eq!(links.len(), 1, "{links:?}");
            links[0].verdict.clone()
        };
        assert_eq!(verdict(&svc), Some(LinkVerdict::Flagged), "setup");

        svc.add_link(&link).unwrap();
        assert_eq!(verdict(&svc), Some(LinkVerdict::Valid));

        // Another proof on the verified row still writes nothing.
        let other = TestSigner::generate();
        let mut replay = link.clone();
        replay.proof = make_link(&other, "ad4m://rejudge", "ad4m://p", "ad4m://t").proof;
        svc.add_link(&replay).unwrap();
        let row = &svc.get_all_links(&EvalStop::none()).unwrap()[0];
        assert_eq!(row.proof.key, link.proof.key);
        assert_eq!(row.verdict, Some(LinkVerdict::Valid));
    }

    /// v4 migration converts every `literal:*:` IRI-shaped object into the
    /// matching typed RDF literal and bumps the version marker.
    #[test]
    fn test_multi_user_sync_wildcard_query() {
        let signer = TestSigner::generate();
        let svc = new_service();

        // Setup link (created by node 1 user 1 during neighbourhood creation)
        let setup = make_link_with_ts(
            &signer,
            "test://setup",
            "test://init",
            "test://neighbourhood",
            "2024-01-15T10:00:00.000Z",
        );

        // 4 user links (simulating the integration test)
        let n1u1 = make_link_with_ts(
            &signer,
            "test://node1user1",
            "test://created",
            "test://link1",
            "2024-01-15T10:00:01.000Z",
        );
        let n1u2 = make_link_with_ts(
            &signer,
            "test://node1user2",
            "test://created",
            "test://link2",
            "2024-01-15T10:00:02.000Z",
        );
        let n2u1 = make_link_with_ts(
            &signer,
            "test://node2user1",
            "test://created",
            "test://link3",
            "2024-01-15T10:00:03.000Z",
        );
        let n2u2 = make_link_with_ts(
            &signer,
            "test://node2user2",
            "test://created",
            "test://link4",
            "2024-01-15T10:00:04.000Z",
        );

        // Node 1 adds its local links
        svc.add_link(&setup).unwrap();
        svc.add_link(&n1u1).unwrap();
        svc.add_link(&n1u2).unwrap();

        // Simulate sync: Node 2's links arrive via diff_from_link_language
        svc.add_link(&n2u1).unwrap();
        svc.add_link(&n2u2).unwrap();

        // Wildcard query (same as the integration test: LinkQuery({}))
        let all = svc
            .query_links(&EvalStop::none(), None, None, None, None, None, None)
            .unwrap();

        assert_eq!(
            all.len(),
            5,
            "Expected 5 links (1 setup + 4 user), got {}. Links: {:?}",
            all.len(),
            all.iter()
                .map(|l| format!("{} -> {} (by {})", l.data.source, l.data.target, l.author))
                .collect::<Vec<_>>()
        );

        // Verify each link is present
        let sources: Vec<&str> = all.iter().map(|l| l.data.source.as_str()).collect();
        assert!(sources.contains(&"test://setup"), "Missing setup link");
        assert!(
            sources.contains(&"test://node1user1"),
            "Missing node1user1 link"
        );
        assert!(
            sources.contains(&"test://node1user2"),
            "Missing node1user2 link"
        );
        assert!(
            sources.contains(&"test://node2user1"),
            "Missing node2user1 link"
        );
        assert!(
            sources.contains(&"test://node2user2"),
            "Missing node2user2 link"
        );
    }

    /// Same scenario but also test get_all_links() (SPARQL-based query path)
    #[test]
    fn test_multi_user_sync_get_all_links() {
        let signer = TestSigner::generate();
        let svc = new_service();

        let links: Vec<LinkExpression> = (0..5)
            .map(|i| {
                make_link_with_ts(
                    &signer,
                    &format!("test://source{}", i),
                    "test://pred",
                    &format!("test://target{}", i),
                    &format!("2024-01-15T10:00:0{}.000Z", i),
                )
            })
            .collect();

        for link in &links {
            svc.add_link(link).unwrap();
        }

        let all = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(
            all.len(),
            5,
            "get_all_links returned {} links, expected 5",
            all.len()
        );

        // Also check query_links returns the same count
        let queried = svc
            .query_links(&EvalStop::none(), None, None, None, None, None, None)
            .unwrap();
        assert_eq!(
            queried.len(),
            5,
            "query_links returned {} links, expected 5",
            queried.len()
        );
    }

    /// Test that re-adding the same link (idempotent insert from sync) doesn't
    /// cause duplicates or data corruption.
    #[test]
    fn test_idempotent_sync_insert() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link_with_ts(
            &signer,
            "test://src",
            "test://pred",
            "test://tgt",
            "2024-01-15T10:00:00.000Z",
        );

        // Add twice (simulates: local add + sync receives same link back)
        svc.add_link(&link).unwrap();
        svc.add_link(&link).unwrap();

        let all = svc
            .query_links(&EvalStop::none(), None, None, None, None, None, None)
            .unwrap();
        assert_eq!(
            all.len(),
            1,
            "Idempotent insert should produce exactly 1 link, got {}",
            all.len()
        );
    }

    // ── Summarisation Pipeline SPARQL Tests ──
    //
    // These tests reproduce the exact SPARQL queries used by the Flux
    // summarisation pipeline against a real Oxigraph store with reifier
    // storage to catch edge cases that mocked tests miss.

    /// Helper: set up a conversation channel with messages in the store.
    /// Returns (channel_id, conversation_id, message_ids).
    fn setup_conversation_channel(
        svc: &SparqlStore,
        channel_id: &str,
        is_conversation: bool,
        message_count: usize,
    ) -> (String, String, Vec<String>) {
        let signer = TestSigner::generate();
        // Channel entry_type flag
        svc.add_link(&make_link(
            &signer,
            channel_id,
            "flux://entry_type",
            "flux://has_channel",
        ))
        .unwrap();

        // isConversation property
        if is_conversation {
            svc.add_link(&make_link(
                &signer,
                channel_id,
                "flux://channel_is_conversation",
                "true",
            ))
            .unwrap();
        }

        // Conversation entity as child of channel
        let conv_id = format!("{}-conv", channel_id);
        svc.add_link(&make_link(
            &signer,
            channel_id,
            "ad4m://has_child",
            &conv_id,
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            &conv_id,
            "flux://entry_type",
            "flux://conversation",
        ))
        .unwrap();

        // Channel creation link (parent -> channel)
        svc.add_link(&make_link(
            &signer,
            "ad4m://self",
            "flux://has_channel",
            channel_id,
        ))
        .unwrap();

        // Messages as children of channel
        let mut msg_ids = Vec::new();
        for i in 0..message_count {
            let msg_id = format!("{}-msg-{}", channel_id, i);
            let link = make_link_with_ts(
                &signer,
                channel_id,
                "ad4m://has_child",
                &msg_id,
                &format!("2026-01-15T10:{:02}:00.000Z", i),
            );
            svc.add_link(&link).unwrap();
            svc.add_link(&make_link(
                &signer,
                &msg_id,
                "flux://entry_type",
                "flux://has_message",
            ))
            .unwrap();
            svc.add_link(&make_link(
                &signer,
                &msg_id,
                "flux://body",
                &format!("literal:string:Message%20{}", i),
            ))
            .unwrap();
            msg_ids.push(msg_id);
        }

        (channel_id.to_string(), conv_id, msg_ids)
    }

    #[test]
    fn test_recent_conversations_sparql_basic() {
        // Tests the exact SPARQL query from Channel.recentConversations()
        // against the real store with reifier storage model.
        let svc = new_service();
        setup_conversation_channel(&svc, "flux://ch1", true, 3);

        let query = r#"
            PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#>
            SELECT ?channelId (SAMPLE(?cId) AS ?conversationId) (MAX(?ts) AS ?lastActivity) WHERE {
                ?channelId <flux://entry_type> <flux://has_channel> .
                ?channelId <flux://channel_is_conversation> ?_isConv .
                FILTER(STR(?_isConv) = "true")
                OPTIONAL {
                    ?channelId <ad4m://has_child> ?cId .
                    ?cId <flux://entry_type> <flux://conversation> .
                }
                OPTIONAL {
                    ?channelId <ad4m://has_child> ?item .
                    ?_itemReifier rdf:reifies <<( ?channelId <ad4m://has_child> ?item )>> .
                    ?_itemReifier <ad4m://ontology/timestamp> ?itemTs .
                    ?item <flux://entry_type> ?itemType .
                    FILTER(?itemType IN (<flux://has_message>, <flux://has_post>))
                }
                OPTIONAL {
                    ?_chanReifier rdf:reifies <<( ?_parent <flux://has_channel> ?channelId )>> .
                    ?_chanReifier <ad4m://ontology/timestamp> ?chanCreatedTs .
                }
                BIND(COALESCE(?itemTs, ?chanCreatedTs, "1970-01-01T00:00:00Z"^^<http://www.w3.org/2001/XMLSchema#dateTime>) AS ?ts)
            }
            GROUP BY ?channelId
            ORDER BY DESC(?lastActivity)
            LIMIT 20
        "#;

        let result = svc.query(&EvalStop::none(), query).unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert!(
            !rows.is_empty(),
            "recentConversations query returned no results. Raw: {}",
            result
        );
        assert_eq!(
            rows[0]["channelId"].as_str().unwrap(),
            "flux://ch1",
            "Expected channel ID flux://ch1, got: {:?}",
            rows[0]
        );
        assert_eq!(
            rows[0]["conversationId"].as_str().unwrap(),
            "flux://ch1-conv",
            "Expected conversation ID, got: {:?}",
            rows[0]
        );
        // lastActivity should be set (from message timestamps)
        let last_activity = rows[0]["lastActivity"].as_str().unwrap_or("");
        assert!(
            !last_activity.is_empty() && last_activity != "1970-01-01T00:00:00Z",
            "Expected valid lastActivity timestamp, got: {}",
            last_activity
        );
    }

    #[test]
    fn test_recent_conversations_non_conversation_channel_excluded() {
        // A channel without isConversation=true should NOT appear
        let svc = new_service();
        setup_conversation_channel(&svc, "flux://ch-space", false, 5);
        setup_conversation_channel(&svc, "flux://ch-conv", true, 2);

        let query = r#"
            PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#>
            SELECT ?channelId (SAMPLE(?cId) AS ?conversationId) (MAX(?ts) AS ?lastActivity) WHERE {
                ?channelId <flux://entry_type> <flux://has_channel> .
                ?channelId <flux://channel_is_conversation> ?_isConv .
                FILTER(STR(?_isConv) = "true")
                OPTIONAL {
                    ?channelId <ad4m://has_child> ?cId .
                    ?cId <flux://entry_type> <flux://conversation> .
                }
                OPTIONAL {
                    ?channelId <ad4m://has_child> ?item .
                    ?_itemReifier rdf:reifies <<( ?channelId <ad4m://has_child> ?item )>> .
                    ?_itemReifier <ad4m://ontology/timestamp> ?itemTs .
                    ?item <flux://entry_type> ?itemType .
                    FILTER(?itemType IN (<flux://has_message>, <flux://has_post>))
                }
                OPTIONAL {
                    ?_chanReifier rdf:reifies <<( ?_parent <flux://has_channel> ?channelId )>> .
                    ?_chanReifier <ad4m://ontology/timestamp> ?chanCreatedTs .
                }
                BIND(COALESCE(?itemTs, ?chanCreatedTs, "1970-01-01T00:00:00Z"^^<http://www.w3.org/2001/XMLSchema#dateTime>) AS ?ts)
            }
            GROUP BY ?channelId
            ORDER BY DESC(?lastActivity)
            LIMIT 20
        "#;

        let result = svc.query(&EvalStop::none(), query).unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        let channel_ids: Vec<&str> = rows
            .iter()
            .filter_map(|r| r["channelId"].as_str())
            .collect();
        assert!(
            !channel_ids.contains(&"flux://ch-space"),
            "Non-conversation channel should be excluded. Got: {:?}",
            channel_ids
        );
        assert!(
            channel_ids.contains(&"flux://ch-conv"),
            "Conversation channel should be included. Got: {:?}",
            channel_ids
        );
    }

    #[test]
    fn test_recent_conversations_boolean_literal_prefix() {
        let signer = TestSigner::generate();
        // Tests that isConversation stored as "literal:boolean:true" also works
        let svc = new_service();
        svc.add_link(&make_link(
            &signer,
            "flux://ch-lit",
            "flux://entry_type",
            "flux://has_channel",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            "flux://ch-lit",
            "flux://channel_is_conversation",
            "literal:boolean:true",
        ))
        .unwrap();

        let query = r#"
            SELECT ?channelId WHERE {
                ?channelId <flux://entry_type> <flux://has_channel> .
                ?channelId <flux://channel_is_conversation> ?_isConv .
                FILTER(STR(?_isConv) = "true")
            }
        "#;

        let result = svc.query(&EvalStop::none(), query).unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert!(
            !rows.is_empty(),
            "literal:boolean:true should pass expression_data filter. Raw: {}",
            result
        );
    }

    #[test]
    fn test_recent_conversations_empty_channel_no_messages() {
        // Channel with isConversation=true but no messages should still appear
        // (using channel creation timestamp as fallback)
        let svc = new_service();
        setup_conversation_channel(&svc, "flux://ch-empty", true, 0);

        let query = r#"
            PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#>
            SELECT ?channelId (SAMPLE(?cId) AS ?conversationId) (MAX(?ts) AS ?lastActivity) WHERE {
                ?channelId <flux://entry_type> <flux://has_channel> .
                ?channelId <flux://channel_is_conversation> ?_isConv .
                FILTER(STR(?_isConv) = "true")
                OPTIONAL {
                    ?channelId <ad4m://has_child> ?cId .
                    ?cId <flux://entry_type> <flux://conversation> .
                }
                OPTIONAL {
                    ?channelId <ad4m://has_child> ?item .
                    ?_itemReifier rdf:reifies <<( ?channelId <ad4m://has_child> ?item )>> .
                    ?_itemReifier <ad4m://ontology/timestamp> ?itemTs .
                    ?item <flux://entry_type> ?itemType .
                    FILTER(?itemType IN (<flux://has_message>, <flux://has_post>))
                }
                OPTIONAL {
                    ?_chanReifier rdf:reifies <<( ?_parent <flux://has_channel> ?channelId )>> .
                    ?_chanReifier <ad4m://ontology/timestamp> ?chanCreatedTs .
                }
                BIND(COALESCE(?itemTs, ?chanCreatedTs, "1970-01-01T00:00:00Z"^^<http://www.w3.org/2001/XMLSchema#dateTime>) AS ?ts)
            }
            GROUP BY ?channelId
            ORDER BY DESC(?lastActivity)
            LIMIT 20
        "#;

        let result = svc.query(&EvalStop::none(), query).unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert!(
            !rows.is_empty(),
            "Empty conversation channel should still appear in results. Raw: {}",
            result
        );
    }

    #[test]
    fn test_unprocessed_items_sparql_basic() {
        let signer = TestSigner::generate();
        // Tests the exact SPARQL queries from Channel.unprocessedItems()
        let svc = new_service();
        let (ch_id, _, msg_ids) = setup_conversation_channel(&svc, "flux://ch-unproc", true, 5);

        // Query 1: all items
        let all_items_query = format!(
            r#"SELECT ?id WHERE {{
                <{}> <ad4m://has_child> ?id .
                ?id <flux://entry_type> ?type .
                FILTER(?type IN (<flux://has_message>, <flux://has_post>, <flux://has_task>))
            }}"#,
            ch_id
        );
        let result = svc.query(&EvalStop::none(), &all_items_query).unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert_eq!(
            rows.len(),
            5,
            "Expected 5 items, got {}. Raw: {}",
            rows.len(),
            result
        );

        // Mark some as processed (add to subgroup)
        let sg_id = "flux://ch-unproc-sg-1";
        svc.add_link(&make_link(
            &signer,
            sg_id,
            "flux://entry_type",
            "flux://conversation_subgroup",
        ))
        .unwrap();
        svc.add_link(&make_link(&signer, sg_id, "flux://has_item", &msg_ids[0]))
            .unwrap();
        svc.add_link(&make_link(&signer, sg_id, "flux://has_item", &msg_ids[1]))
            .unwrap();

        // Query 2: processed items
        let processed_query = r#"SELECT ?id WHERE {
            ?sg <flux://has_item> ?id .
            ?sg <flux://entry_type> <flux://conversation_subgroup> .
        }"#;
        let result = svc.query(&EvalStop::none(), processed_query).unwrap();
        let processed: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert_eq!(
            processed.len(),
            2,
            "Expected 2 processed items, got {}",
            processed.len()
        );
    }

    #[test]
    fn test_unprocessed_items_data_query_with_reifier() {
        // Tests Query 3 from unprocessedItems — fetching full item data
        // including reifier metadata (author, timestamp)
        let svc = new_service();
        let (ch_id, _, msg_ids) = setup_conversation_channel(&svc, "flux://ch-data", true, 2);

        let values_clause = msg_ids
            .iter()
            .map(|id| format!("<{}>", id))
            .collect::<Vec<_>>()
            .join(" ");

        let data_query = format!(
            r#"PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#>
            SELECT ?id ?author ?timestamp ?type ?body WHERE {{
                VALUES ?id {{ {} }}
                <{}> <ad4m://has_child> ?id .
                ?_reifier rdf:reifies <<( <{}> <ad4m://has_child> ?id )>> .
                ?_reifier <ad4m://ontology/author> ?author .
                ?_reifier <ad4m://ontology/timestamp> ?timestamp .
                ?id <flux://entry_type> ?type .
                FILTER(?type IN (<flux://has_message>, <flux://has_post>, <flux://has_task>))
                OPTIONAL {{ ?id <flux://body> ?body . }}
            }}
            ORDER BY ?timestamp"#,
            values_clause, ch_id, ch_id
        );

        let result = svc.query(&EvalStop::none(), &data_query).unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert_eq!(
            rows.len(),
            2,
            "Expected 2 data rows, got {}. Raw: {}",
            rows.len(),
            result
        );
        // Verify author and timestamp are populated from reifier
        for row in &rows {
            assert!(
                row["author"].as_str().is_some() && !row["author"].as_str().unwrap().is_empty(),
                "Author should be populated from reifier. Row: {:?}",
                row
            );
            assert!(
                row["timestamp"].as_str().is_some()
                    && !row["timestamp"].as_str().unwrap().is_empty(),
                "Timestamp should be populated from reifier. Row: {:?}",
                row
            );
        }
    }

    #[test]
    fn test_recent_conversations_multiple_channels_ordering() {
        let signer = TestSigner::generate();
        // Two conversation channels with different last-activity times.
        // The one with more recent messages should come first.
        let svc = new_service();

        // Channel 1: older messages
        let ch1 = "flux://ch-old";
        svc.add_link(&make_link(
            &signer,
            ch1,
            "flux://entry_type",
            "flux://has_channel",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            ch1,
            "flux://channel_is_conversation",
            "true",
        ))
        .unwrap();
        let msg1 = make_link_with_ts(
            &signer,
            ch1,
            "ad4m://has_child",
            "flux://ch-old-msg",
            "2026-01-01T01:00:00.000Z",
        );
        svc.add_link(&msg1).unwrap();
        svc.add_link(&make_link(
            &signer,
            "flux://ch-old-msg",
            "flux://entry_type",
            "flux://has_message",
        ))
        .unwrap();

        // Channel 2: newer messages
        let ch2 = "flux://ch-new";
        svc.add_link(&make_link(
            &signer,
            ch2,
            "flux://entry_type",
            "flux://has_channel",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            ch2,
            "flux://channel_is_conversation",
            "true",
        ))
        .unwrap();
        let msg2 = make_link_with_ts(
            &signer,
            ch2,
            "ad4m://has_child",
            "flux://ch-new-msg",
            "2026-01-15T10:00:00.000Z",
        );
        svc.add_link(&msg2).unwrap();
        svc.add_link(&make_link(
            &signer,
            "flux://ch-new-msg",
            "flux://entry_type",
            "flux://has_message",
        ))
        .unwrap();

        let query = r#"
            PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#>
            SELECT ?channelId (SAMPLE(?cId) AS ?conversationId) (MAX(?ts) AS ?lastActivity) WHERE {
                ?channelId <flux://entry_type> <flux://has_channel> .
                ?channelId <flux://channel_is_conversation> ?_isConv .
                FILTER(STR(?_isConv) = "true")
                OPTIONAL {
                    ?channelId <ad4m://has_child> ?cId .
                    ?cId <flux://entry_type> <flux://conversation> .
                }
                OPTIONAL {
                    ?channelId <ad4m://has_child> ?item .
                    ?_itemReifier rdf:reifies <<( ?channelId <ad4m://has_child> ?item )>> .
                    ?_itemReifier <ad4m://ontology/timestamp> ?itemTs .
                    ?item <flux://entry_type> ?itemType .
                    FILTER(?itemType IN (<flux://has_message>, <flux://has_post>))
                }
                OPTIONAL {
                    ?_chanReifier rdf:reifies <<( ?_parent <flux://has_channel> ?channelId )>> .
                    ?_chanReifier <ad4m://ontology/timestamp> ?chanCreatedTs .
                }
                BIND(COALESCE(?itemTs, ?chanCreatedTs, "1970-01-01T00:00:00Z"^^<http://www.w3.org/2001/XMLSchema#dateTime>) AS ?ts)
            }
            GROUP BY ?channelId
            ORDER BY DESC(?lastActivity)
            LIMIT 20
        "#;

        let result = svc.query(&EvalStop::none(), query).unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert_eq!(rows.len(), 2, "Expected 2 channels. Raw: {}", result);
        // Newer channel should come first
        assert_eq!(
            rows[0]["channelId"].as_str().unwrap(),
            "flux://ch-new",
            "Newer channel should be first. Got: {:?}",
            rows
        );
        assert_eq!(
            rows[1]["channelId"].as_str().unwrap(),
            "flux://ch-old",
            "Older channel should be second. Got: {:?}",
            rows
        );
    }

    #[test]
    fn test_conversation_has_child_subscription_direct_triple() {
        let signer = TestSigner::generate();
        // Verify that `<channel> <ad4m://has_child> <msg>` exists as a direct
        // triple (required for SPARQL subscription matching)
        let svc = new_service();
        let link = make_link(&signer, "flux://ch-sub", "ad4m://has_child", "flux://msg-1");
        svc.add_link(&link).unwrap();

        let query = r#"SELECT ?id WHERE {
            <flux://ch-sub> <ad4m://has_child> ?id .
        }"#;
        let result = svc.query(&EvalStop::none(), query).unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert_eq!(rows.len(), 1);
        assert_eq!(rows[0]["id"].as_str().unwrap(), "flux://msg-1");
    }

    #[test]
    fn test_literal_string_target_is_typed_literal_in_store() {
        let signer = TestSigner::generate();
        // `literal:string:X` wire targets land as typed xsd:string literals,
        // so `STR(?raw)` yields the decoded value directly — no custom
        // function needed.
        let svc = new_service();
        svc.add_link(&make_link(
            &signer,
            "flux://test",
            "flux://prop",
            "literal:string:hello",
        ))
        .unwrap();

        let query = r#"SELECT ?val WHERE {
            <flux://test> <flux://prop> ?raw .
            BIND(STR(?raw) AS ?val)
        }"#;
        let result = svc.query(&EvalStop::none(), query).unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert_eq!(rows.len(), 1, "Expected 1 result. Raw: {}", result);
        assert_eq!(
            rows[0]["val"].as_str().unwrap(),
            "hello",
            "typed-literal storage should expose decoded value via STR()"
        );

        // The stored object must be a typed literal, not an IRI — proves the
        // POS index entry is shaped for native xsd comparison.
        use oxigraph::model::Term;
        let any_quad = svc
            .store
            .quads_for_pattern(
                Some(NamedNodeRef::new_unchecked("flux://test").into()),
                Some(NamedNodeRef::new_unchecked("flux://prop")),
                None,
                Some(GraphNameRef::DefaultGraph),
            )
            .next()
            .and_then(|r| r.ok())
            .expect("triple should exist");
        match any_quad.object {
            Term::Literal(ref l) => {
                assert_eq!(l.value(), "hello");
                assert_eq!(
                    l.datatype().as_str(),
                    "http://www.w3.org/2001/XMLSchema#string"
                );
            }
            other => panic!("Expected typed literal, got: {other:?}"),
        }
    }

    #[test]
    fn test_bare_true_target_stays_as_named_node() {
        let signer = TestSigner::generate();
        // A bare `"true"` target isn't a `literal:*:` wire value, so it stays
        // as a NamedNode <true> in the store. `STR(?val)` returns the IRI
        // text, so the same FILTER pattern still works.
        let svc = new_service();
        svc.add_link(&make_link(&signer, "flux://item", "flux://flag", "true"))
            .unwrap();

        let query = r#"SELECT ?s WHERE {
            ?s <flux://flag> ?val .
            FILTER(STR(?val) = "true")
        }"#;
        let result = svc.query(&EvalStop::none(), query).unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert_eq!(
            rows.len(),
            1,
            "Bare 'true' target should match STR(?val)=\"true\". Raw: {}",
            result
        );
    }

    #[test]
    fn test_group_by_with_reifier_and_optional() {
        let signer = TestSigner::generate();
        // Isolated test: GROUP BY + OPTIONAL with reifier pattern.
        // This is the specific combination used in recentConversations.
        let svc = new_service();

        // Add two items to one group
        let link1 = make_link_with_ts(
            &signer,
            "flux://group1",
            "flux://has_item",
            "flux://item1",
            "2026-01-15T10:00:00.000Z",
        );
        svc.add_link(&link1).unwrap();

        let link2 = make_link_with_ts(
            &signer,
            "flux://group1",
            "flux://has_item",
            "flux://item2",
            "2026-01-15T11:00:00.000Z",
        );
        svc.add_link(&link2).unwrap();

        let query = r#"
            PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#>
            SELECT ?groupId (MAX(?ts) AS ?lastTs) WHERE {
                ?groupId <flux://has_item> ?item .
                OPTIONAL {
                    ?_reifier rdf:reifies <<( ?groupId <flux://has_item> ?item )>> .
                    ?_reifier <ad4m://ontology/timestamp> ?ts .
                }
            }
            GROUP BY ?groupId
        "#;

        let result = svc.query(&EvalStop::none(), query).unwrap();
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert_eq!(rows.len(), 1, "Expected 1 group. Raw: {}", result);
        assert_eq!(
            rows[0]["groupId"].as_str().unwrap(),
            "flux://group1",
            "Group ID mismatch"
        );
        // MAX timestamp should be the later one
        let last_ts = rows[0]["lastTs"].as_str().unwrap_or("");
        assert!(
            !last_ts.is_empty(),
            "MAX timestamp should be present. Raw: {}",
            result
        );
    }

    // ── Cancellation tests ──────────────────────────────────────────────

    #[tokio::test]
    async fn query_cancellable_returns_normally_when_not_cancelled() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let link = make_link(&signer, "ad4m://s", "ad4m://p", "ad4m://t");
        svc.add_link(&link).unwrap();

        let result = svc
            .query_cancellable(&EvalStop::none(), "SELECT ?s ?p ?o WHERE { ?s ?p ?o }")
            .await
            .expect("non-cancelled query should succeed");
        let rows: Vec<serde_json::Value> = serde_json::from_str(&result).unwrap();
        assert!(!rows.is_empty(), "expected at least one row");
    }

    #[tokio::test]
    async fn query_cancellable_returns_error_when_cancelled_before_call() {
        let svc = new_service();
        // Cancel up front — the eval never really starts.
        let err = svc
            .query_cancellable(&EvalStop::cancelled(), "SELECT ?s ?p ?o WHERE { ?s ?p ?o }")
            .await
            .expect_err("pre-cancelled query should error");
        assert!(
            err.to_string().contains("query cancelled"),
            "expected cancellation marker in error, got: {}",
            err
        );
    }

    #[tokio::test]
    async fn query_cancellable_biased_select_prefers_cancel_over_ready_handle() {
        let signer = TestSigner::generate();
        // Honest framing (review nit, PR #855): this does NOT test true
        // mid-flight cancellation — we can't deterministically force the
        // SPARQL eval to be slow, so there's no way to land the cancel
        // while `spawn_blocking` is actually still running without
        // introducing timing-dependent flakiness.
        //
        // What this test does verify: cancelling before the handle is
        // awaited, on a query with real work to do (50 links, not the
        // trivial empty-store case the other pre-cancelled test uses),
        // still takes the `cancel.cancelled()` arm of the `select!` and
        // never touches the query result — i.e. the `biased` ordering
        // holds even when the blocking handle would very plausibly have
        // already resolved by the time we poll (a fast query over 50
        // triples on a local RocksDB-backed store almost certainly has).
        let svc = new_service();
        // Insert a handful of links so the query has actual work to do.
        for i in 0..50 {
            let link = make_link(
                &signer,
                &format!("ad4m://s{}", i),
                "ad4m://p",
                &format!("ad4m://t{}", i),
            );
            svc.add_link(&link).unwrap();
        }

        // Cancel before the eval — the token fires the moment the
        // evaluator's first internalize/quads call checks it.
        let err = svc
            .query_cancellable(&EvalStop::cancelled(), "SELECT ?s ?p ?o WHERE { ?s ?p ?o }")
            .await
            .expect_err("cancelled query should error");
        assert!(err.to_string().contains("query cancelled"));
    }

    // ── Reifier IRI stability for literal:json: targets ──

    #[test]
    fn test_remove_link_with_hydrated_json_target_round_trip() {
        let signer = TestSigner::generate();
        // The realistic failure mode: a caller inserts with a hand-written
        // (whitespace-containing) JSON target, later reads it back via a
        // query — receiving the re-serialized, whitespace-compacted wire
        // string `storage_term_to_target_string` produces — and then
        // removes the link using that hydrated string. Before normalizing
        // the reifier-IRI hash input, insert and remove hashed two
        // differently-formatted (but semantically identical) strings to
        // two different reifier IRIs, so removal silently no-opped: the
        // recomputed reifier IRI never matched the one stored at insert
        // time. Note: canonicalization here normalizes whitespace, not
        // object key order (this crate builds serde_json with the
        // `preserve_order` feature via a transitive dependency).
        let svc = new_service();
        let insert_target = "literal:json:{\"a\": 1, \"b\": 2}".to_string();
        // Use a fixed timestamp for both insert and remove so both calls produce
        // the same reifier IRI (reifier hashes author + s/p/o + timestamp).
        let ts = "2024-01-15T10:00:00.000Z";

        let link = make_link_with_ts(
            &signer,
            "ad4m://json_source",
            "ad4m://json_pred",
            &insert_target,
            ts,
        );
        svc.add_link(&link).unwrap();

        let before = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(
            before
                .iter()
                .filter(|l| l.data.source == "ad4m://json_source")
                .count(),
            1,
            "link should be present after insert"
        );

        // Simulate "query, then remove what you read back".
        let hydrated_target =
            storage_term_to_target_string(&target_to_storage_term(&insert_target));
        assert_ne!(
            hydrated_target, insert_target,
            "test setup: hydration must actually reformat the target (whitespace-compacted), \
             otherwise this test isn't exercising the mismatch at all"
        );

        let remove_link = make_link_with_ts(
            &signer,
            "ad4m://json_source",
            "ad4m://json_pred",
            &hydrated_target,
            ts,
        );
        svc.remove_link(&remove_link).unwrap();

        let after = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(
            after
                .iter()
                .filter(|l| l.data.source == "ad4m://json_source")
                .count(),
            0,
            "link should be gone after removing with the hydrated (re-serialized) JSON target"
        );
    }

    // ── query() vs query_arbitrary() target-hydration scoping ──

    #[test]
    fn test_query_arbitrary_does_not_hydrate_coincidentally_named_variables() {
        let signer = TestSigner::generate();
        // A caller-supplied query has no reason to expect a variable it
        // happens to name `?target` or `?t` to be silently re-encoded into
        // AD4M's internal literal:*: wire format.
        let svc = new_service();
        svc.add_link(&make_link(
            &signer,
            "ad4m://msg1",
            "flux://author",
            "did:key:zAlice",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            "ad4m://msg1",
            "flux://priority",
            "literal:number:5",
        ))
        .unwrap();

        // query_arbitrary(): ?t bound to a typed-integer literal must come
        // back as its plain lexical value, not `literal:number:5`.
        let arbitrary_result = svc
            .query_arbitrary(
                &EvalStop::none(),
                "SELECT ?t WHERE { <ad4m://msg1> <flux://priority> ?t . }",
            )
            .unwrap();
        let arbitrary_rows: Vec<serde_json::Value> =
            serde_json::from_str(&arbitrary_result).unwrap();
        assert_eq!(
            arbitrary_rows[0]["t"].as_str(),
            Some("5"),
            "query_arbitrary must not wire-encode a coincidentally-named ?t: {}",
            arbitrary_result
        );

        // query(): same shape, but through the internal-hydration path —
        // still wire-encodes ?t, unchanged from before this fix.
        let internal_result = svc
            .query(
                &EvalStop::none(),
                "SELECT ?t WHERE { <ad4m://msg1> <flux://priority> ?t . }",
            )
            .unwrap();
        let internal_rows: Vec<serde_json::Value> = serde_json::from_str(&internal_result).unwrap();
        assert_eq!(
            internal_rows[0]["t"].as_str(),
            Some("literal:number:5"),
            "query() must keep wire-encoding ?t for internal callers: {}",
            internal_result
        );
    }

    // ── Source literal round-trip (no normalization) ─────────────────────

    #[test]
    fn test_literal_string_source_remove_round_trip() {
        let signer = TestSigner::generate();
        let store = new_service();
        let link = make_link(&signer, "literal:string:hello", "test://pred", "test://obj");
        store.add_link(&link).expect("add");

        // Verify it was added
        let all = store.get_all_links(&EvalStop::none()).expect("get_all");
        assert!(
            all.iter().any(|l| l.data.source == "literal:string:hello"),
            "link should appear in get_all_links"
        );

        // Remove it
        store.remove_link(&link).expect("remove");

        // Verify removal
        let all_after = store
            .get_all_links(&EvalStop::none())
            .expect("get_all_after");
        assert!(
            !all_after
                .iter()
                .any(|l| l.data.source == "literal:string:hello"),
            "link should no longer appear after removal"
        );
    }

    /// `holds_shared` finds a stored Shared link, also as read back from the
    /// store (a JSON target in another spelling), and not a Local or a
    /// removed one.
    #[test]
    fn holds_shared_answers_by_the_links_reifier() {
        let signer = TestSigner::generate();
        let store = new_service();
        let json = make_link(
            &signer,
            "ad4m://s",
            "test://pred",
            "literal:json:{\"b\": 1, \"a\": 2}",
        );
        let local = LinkExpression {
            status: Some(LinkStatus::Local),
            ..make_link(&signer, "ad4m://s", "test://pred", "test://local")
        };
        let removed = make_link(&signer, "ad4m://s", "test://pred", "test://removed");
        for link in [&json, &local, &removed] {
            store.add_link(link).unwrap();
        }
        store.remove_link(&removed).unwrap();

        let read_back = store
            .get_all_links(&EvalStop::none())
            .unwrap()
            .into_iter()
            .find(|l| l.data.target.starts_with("literal:json:"))
            .map(LinkExpression::from)
            .unwrap();
        assert!(store.holds_shared(&json).unwrap());
        assert!(store.holds_shared(&read_back).unwrap());
        assert!(!store.holds_shared(&local).unwrap());
        assert!(!store.holds_shared(&removed).unwrap());
    }

    #[tokio::test]
    async fn gate_deadline_stops_slow_query_store_level() {
        let svc = new_service();
        let signer = TestSigner::generate();
        for i in 0..80 {
            svc.add_link(&make_link(
                &signer,
                &format!("test://s/{i}"),
                "test://p",
                &format!("test://t/{i}"),
            ))
            .unwrap();
        }
        eval_count::reset();
        let gate = EvalGate::request(Duration::from_millis(500), None);
        let stop = gate.stop();
        let res = svc.query_async(&stop, r#"SELECT ?a ?o WHERE { ?a ?p ?o . FILTER EXISTS { ?b ?q ?r . FILTER EXISTS { ?c ?q2 ?r2 . FILTER(STR(?c) = "urn:no-match") } } }"#).await;
        let err = res.expect_err("the deadline must stop the eval");
        assert!(
            err.to_string().contains("deadline"),
            "the error names the deadline: {err}"
        );
        assert!(eval_count::running() == 0);
    }

    // ── File import (runtime.importData {type:"perspective"}) ──

    /// The file `runtime.exportData {type:"perspective"}` writes, laid out
    /// for `import_links_file` to stream back.
    pub(super) fn export_file(links: Vec<DecoratedLinkExpression>) -> tempfile::NamedTempFile {
        let file = tempfile::NamedTempFile::new().unwrap();
        let snapshot = crate::types::domain::Perspective { links };
        std::fs::write(
            file.path(),
            serde_json::to_string_pretty(&snapshot).unwrap(),
        )
        .unwrap();
        file
    }

    /// An export of links written the normal way loads into a fresh store
    /// as the same links: same fields, statuses and signature verdicts.
    #[test]
    fn import_round_trips_what_export_wrote() {
        let signer = TestSigner::generate();
        let other = TestSigner::generate();
        // Signers no log lists, so the import judges as the write path did.
        for s in [&signer, &other] {
            crate::identity::cache::global_key_map().note_no_log(&s.multikey());
        }
        let svc = new_service();
        let mut links = vec![
            make_link_with_ts(
                &signer,
                "ad4m://s/1",
                "ad4m://p",
                "ad4m://t/1",
                "2026-02-01T00:00:01Z",
            ),
            make_link_with_ts(
                &other,
                "ad4m://s/2",
                "ad4m://p",
                // A non-canonical literal target, so the reifier carries a
                // wireTarget annotation the import must reproduce.
                "literal:string:hello world",
                "2026-02-01T00:00:02Z",
            ),
            make_link_with_ts(
                &signer,
                "ad4m://s/3",
                "",
                "ad4m://t/3",
                "2026-02-01T00:00:03Z",
            ),
        ];
        let mut local = make_link_with_ts(
            &signer,
            "ad4m://s/4",
            "ad4m://p",
            "ad4m://t/4",
            "2026-02-01T00:00:04Z",
        );
        local.status = Some(LinkStatus::Local);
        links.push(local);
        for link in &links {
            svc.view_for(&link.author).add_link(link).unwrap();
        }
        // The author's view: the shared links and the author's own Local one.
        let author = links[0].author.clone();
        let file = export_file(
            svc.view_for(&author)
                .get_all_links(&EvalStop::none())
                .unwrap(),
        );

        let fresh = new_service();
        let stats = fresh
            .view_for(&author)
            .import_links_file(file.path(), &ImportSigners::default())
            .unwrap();
        assert_eq!((stats.imported, stats.skipped), (links.len(), 0));
        // The Local link landed in the author's private store, not the shared one.
        assert_eq!(
            fresh.get_all_links(&EvalStop::none()).unwrap().len(),
            links.len() - 1
        );

        let mut expected = svc
            .view_for(&author)
            .get_all_links(&EvalStop::none())
            .unwrap();
        let mut imported = fresh
            .view_for(&author)
            .get_all_links(&EvalStop::none())
            .unwrap();
        let key = |l: &DecoratedLinkExpression| {
            (
                l.author.clone(),
                l.timestamp.clone(),
                l.data.source.clone(),
                l.data.predicate.clone().unwrap_or_default(),
                l.data.target.clone(),
            )
        };
        expected.sort_by_key(&key);
        imported.sort_by_key(&key);
        assert_eq!(imported, expected);
    }

    #[test]
    fn import_refreshes_members_and_current_values_with_unchanged_rules() {
        let signer = TestSigner::generate();
        crate::identity::cache::global_key_map().note_no_log(&signer.multikey());
        let svc = new_service();
        let rules = TypeRules {
            classes: vec![type_index::ClassRule {
                class: "t://Post".into(),
                flags: vec![],
                required: vec!["t://text".into()],
                single: vec![current::SingleProperty {
                    predicate: "t://text".into(),
                    local: false,
                }],
            }],
            ..Default::default()
        };
        svc.set_type_rules(rules.clone()).unwrap();
        let signed = |s, t| make_link(&signer, s, "t://text", t);
        svc.add_link(&signed("t://a", "t://old")).unwrap();
        std::thread::sleep(std::time::Duration::from_millis(10));
        let file = export_file(vec![
            (signed("t://a", "t://later"), LinkStatus::Shared).into(),
            (signed("t://b", "t://first"), LinkStatus::Shared).into(),
        ]);
        svc.import_links_file(file.path(), &ImportSigners::default())
            .unwrap();
        assert!(svc.types_dirty());
        // The perspective republishes its shapes immediately after the load.
        svc.publish_types(svc.invalidate_types(), Ok(rules))
            .unwrap();
        assert!(!svc.types_dirty());
        assert_eq!(
            type_index::types_of(&svc, type_index::ALL_GRAPH, "t://b"),
            vec!["t://Post"]
        );
        let values = svc
            .query(
                &EvalStop::none(),
                "SELECT ?value WHERE { GRAPH <ad4m://derived/current> { ?s <t://text> ?value } }",
            )
            .unwrap();
        assert!(
            values.contains("t://later")
                && values.contains("t://first")
                && !values.contains("t://old"),
            "{values}"
        );
    }

    /// A class marked out of date in the viewer's private store only is out of date for that
    /// viewer's reads and for no other read: a read of the overlay joins the dirt of both stores.
    #[test]
    fn a_class_dirty_in_the_viewers_private_store_is_dirty_for_that_viewer_only() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let mut local = make_link(&signer, "t://a", "t://p", "t://x");
        local.status = Some(LinkStatus::Local);
        let owner = local.author.clone();
        svc.view_for(&owner).add_link(&local).unwrap();
        let private = svc.private.get(&owner).expect("the owner's private store");
        assert!(!svc.view_for(&owner).type_dirt().any);
        private.mark_classes_dirty(BTreeSet::from(["t://Card".to_string()]));

        let viewer = svc.view_for(&owner);
        assert!(viewer.class_dirty("t://Card"));
        assert!(!viewer.class_dirty("t://Other"));
        assert!(viewer.type_dirt().any);
        assert!(!svc.class_dirty("t://Card"), "a read without the viewer");
        assert!(!svc.type_dirt().any);
        // A shared mark joins the private one.
        svc.mark_classes_dirty(BTreeSet::from(["t://Note".to_string()]));
        let joined = svc.view_for(&owner).type_dirt();
        assert_eq!(
            joined.classes,
            Some(BTreeSet::from([
                "t://Card".to_string(),
                "t://Note".to_string()
            ]))
        );
    }

    /// A private store that imported owes a full rebuild, and the next install of the rules
    /// pays it even when the rules did not change and the shared store owes nothing.
    #[test]
    fn a_private_import_is_rebuilt_by_the_next_install_of_unchanged_rules() {
        let signer = TestSigner::generate();
        crate::identity::cache::global_key_map().note_no_log(&signer.multikey());
        let rules = TypeRules {
            classes: vec![type_index::ClassRule {
                class: "t://Message".into(),
                flags: vec![("t://entry_type".into(), "t://message".into())],
                required: vec!["t://body".into()],
                single: vec![],
            }],
            ..Default::default()
        };
        let links: Vec<DecoratedLinkExpression> = [
            ("t://entry_type", "t://message"),
            ("t://body", "literal:string:hi"),
        ]
        .into_iter()
        .map(|(p, o)| {
            let signed = signer.sign_at(
                Link {
                    source: "t://m/0".into(),
                    predicate: Some(p.to_string()),
                    target: o.to_string(),
                }
                .normalize(),
                "2026-01-01T00:00:00Z".parse().unwrap(),
            );
            (
                LinkExpression {
                    author: signed.author,
                    timestamp: signed.timestamp,
                    data: signed.data,
                    proof: signed.proof,
                    status: Some(LinkStatus::Local),
                },
                LinkStatus::Local,
            )
                .into()
        })
        .collect();
        let owner = links[0].author.clone();
        let file = export_file(links);
        let svc = new_service();
        svc.set_type_rules(rules.clone()).unwrap();
        svc.view_for(&owner)
            .import_links_file(file.path(), &ImportSigners::default())
            .unwrap();
        let private = svc.private.get(&owner).expect("the owner's private store");
        assert!(private.own_type_index_owed());
        assert!(svc.type_index_owed());
        assert!(type_index::types_of(&private, type_index::ALL_GRAPH, "t://m/0").is_empty());

        svc.set_type_rules(rules).unwrap();
        assert!(!svc.type_index_owed(), "the install pays the private debt");
        assert!(!private.own_type_index_owed());
        assert_eq!(
            type_index::types_of(&private, type_index::ALL_GRAPH, "t://m/0"),
            vec!["t://Message"]
        );
    }

    #[test]
    fn a_private_store_opened_during_an_install_takes_the_new_rules() {
        let dir = tempfile::tempdir().unwrap();
        let shared = SparqlStore::new(dir.path().to_str()).unwrap();
        let rules = |class: &str| TypeRules {
            classes: vec![type_index::ClassRule {
                class: class.into(),
                flags: vec![("t://entry_type".into(), "t://message".into())],
                required: vec![],
                single: vec![],
            }],
            ..Default::default()
        };
        shared.set_type_rules(rules("t://Old")).unwrap();
        let (read, has_read) = std::sync::mpsc::channel();
        let (go, may_go) = std::sync::mpsc::channel::<()>();
        let opener = {
            let shared = shared.clone();
            std::thread::spawn(move || {
                PRIVATE_OPEN_READ_RULES.with(|hook| {
                    *hook.borrow_mut() = Some(Box::new(move || {
                        read.send(()).unwrap();
                        may_go.recv().unwrap();
                    }))
                });
                shared.private_for_write("did:test:late").unwrap()
            })
        };
        // The open has read the old rules and not yet registered the store.
        has_read.recv().unwrap();
        let installer = {
            let shared = shared.clone();
            std::thread::spawn(move || shared.set_type_rules(rules("t://New")).unwrap())
        };
        // The install publishes the shared rules, then lists the private stores.
        while shared.type_rules().classes[0].class != "t://New" {
            std::thread::yield_now();
        }
        go.send(()).unwrap();
        let private = opener.join().unwrap();
        installer.join().unwrap();
        assert_eq!(private.type_rules().classes[0].class, "t://New");
    }

    /// A shape write that adds a class rebuilds only that class's rows: while the rebuild
    /// runs, the classes it does not name are not dirty — a query on them keeps the index
    /// path (`has_type_rule` reads [`SparqlStore::class_dirty`]) and their `rdf:type` rows
    /// stay — and the new class's index is complete afterwards.
    #[test]
    fn a_new_class_rebuild_dirties_no_other_class() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let post = || type_index::ClassRule {
            class: "t://Post".into(),
            flags: vec![],
            required: vec!["t://text".into()],
            single: vec![],
        };
        svc.set_type_rules(TypeRules {
            classes: vec![post()],
            ..Default::default()
        })
        .unwrap();
        // Indexed members of the unchanged class, and one subject the new class claims.
        for i in 0..100 {
            svc.add_link(&make_link(
                &signer,
                &format!("t://s{i}"),
                "t://text",
                "t://x",
            ))
            .unwrap();
        }
        for (p, o) in [
            ("t://entry_type", "t://message"),
            ("t://body", "literal:string:hi"),
        ] {
            svc.add_link(&make_link(&signer, "t://m", p, o)).unwrap();
        }
        TYPE_DIRT_MARK.with(|m| {
            *m.borrow_mut() = Some(Box::new(|store: &SparqlStore| {
                assert!(store.types_dirty());
                assert!(store.class_dirty("t://Message"));
                assert!(!store.class_dirty("t://Post"));
                assert_eq!(
                    type_index::types_of(store, type_index::ALL_GRAPH, "t://s0"),
                    vec!["t://Post"]
                );
                // The rebuild's own hold of the writer lock is not a link write
                // in flight: index readers keep their settled generation.
                assert_eq!(
                    store.settled_write_generation().unwrap(),
                    Some(store.write_generation())
                );
            }));
        });
        let held = svc
            .set_type_rules(TypeRules {
                classes: vec![
                    post(),
                    type_index::ClassRule {
                        class: "t://Message".into(),
                        flags: vec![("t://entry_type".into(), "t://message".into())],
                        required: vec!["t://body".into()],
                        single: vec![],
                    },
                ],
                ..Default::default()
            })
            .unwrap();
        TYPE_DIRT_MARK.with(|m| m.borrow_mut().take());
        assert_eq!(held, 1);
        assert!(!svc.types_dirty());
        assert_eq!(
            type_index::types_of(&svc, type_index::ALL_GRAPH, "t://m"),
            vec!["t://Message"]
        );
        assert_eq!(
            type_index::types_of(&svc, type_index::ALL_GRAPH, "t://s99"),
            vec!["t://Post"]
        );
    }

    /// A rule for `t://Post` whose flag and required property tests use.
    fn post_rule(required: &[&str]) -> type_index::ClassRule {
        type_index::ClassRule {
            class: "t://Post".into(),
            flags: vec![("t://flag".into(), "t://post".into())],
            required: required.iter().map(|r| r.to_string()).collect(),
            single: vec![],
        }
    }

    /// A scoped rebuild that fails leaves its classes pending: the next install
    /// owes them their rebuild even when the rules it brings are the installed
    /// ones, so an equal-rules retry runs — it does not shortcut — and clears
    /// the leftover dirt only after the rebuild succeeded.
    #[test]
    fn a_failed_scoped_rebuild_stays_pending_and_is_retried() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let rules = TypeRules {
            classes: vec![post_rule(&["t://text"])],
            ..Default::default()
        };
        svc.set_type_rules(rules.clone()).unwrap();
        svc.add_link(&make_link(&signer, "t://s0", "t://flag", "t://post"))
            .unwrap();
        svc.add_link(&make_link(
            &signer,
            "t://s0",
            "t://text",
            "literal:string:x",
        ))
        .unwrap();
        assert_eq!(
            type_index::types_of(&svc, type_index::ALL_GRAPH, "t://s0"),
            vec!["t://Post"]
        );

        // The shape change fails its rebuild after the dirt was marked.
        type_index::FAIL_TYPE_REBUILD.with(|f| f.set(true));
        let changed = TypeRules {
            classes: vec![post_rule(&["t://text", "t://image"])],
            ..Default::default()
        };
        assert!(svc.set_type_rules(changed).is_err());
        assert!(svc.types_dirty());
        assert!(svc.class_dirty("t://Post"));
        // The attempt's rules were not installed.
        assert_eq!(*svc.type_rules(), rules);

        // A retry of the installed rules owes the failed diff its rebuild: it
        // does not take the equal-rules shortcut.
        let held = svc.set_type_rules(rules).unwrap();
        assert!(
            held > 0,
            "the pending rebuild ran for the equal rules: {held}"
        );
        assert!(!svc.types_dirty());
        assert_eq!(
            type_index::types_of(&svc, type_index::ALL_GRAPH, "t://s0"),
            vec!["t://Post"]
        );
    }

    /// The pending set joins the next install's own diff: a shape write that
    /// names another class also rebuilds the classes a failed rebuild left
    /// dirty.
    #[test]
    fn a_pending_rebuild_joins_the_next_installs_diff() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.set_type_rules(TypeRules {
            classes: vec![post_rule(&["t://text"])],
            ..Default::default()
        })
        .unwrap();
        svc.add_link(&make_link(&signer, "t://s0", "t://flag", "t://post"))
            .unwrap();
        svc.add_link(&make_link(
            &signer,
            "t://s0",
            "t://text",
            "literal:string:x",
        ))
        .unwrap();

        type_index::FAIL_TYPE_REBUILD.with(|f| f.set(true));
        assert!(svc
            .set_type_rules(TypeRules {
                classes: vec![post_rule(&["t://text", "t://image"])],
                ..Default::default()
            })
            .is_err());
        assert!(svc.class_dirty("t://Post"));

        // The next install names a different class; the pending class is
        // marked dirty alongside it.
        TYPE_DIRT_MARK.with(|m| {
            *m.borrow_mut() = Some(Box::new(|store: &SparqlStore| {
                assert!(store.class_dirty("t://Post"));
                assert!(store.class_dirty("t://Message"));
            }));
        });
        svc.add_link(&make_link(
            &signer,
            "t://m",
            "t://entry_type",
            "t://message",
        ))
        .unwrap();
        svc.add_link(&make_link(
            &signer,
            "t://m",
            "t://body",
            "literal:string:hi",
        ))
        .unwrap();
        let held = svc
            .set_type_rules(TypeRules {
                classes: vec![
                    post_rule(&["t://text"]),
                    type_index::ClassRule {
                        class: "t://Message".into(),
                        flags: vec![("t://entry_type".into(), "t://message".into())],
                        required: vec!["t://body".into()],
                        single: vec![],
                    },
                ],
                ..Default::default()
            })
            .unwrap();
        TYPE_DIRT_MARK.with(|m| m.borrow_mut().take());
        assert_eq!(held, 2, "s0's Post row and m's Message row were written");
        assert!(!svc.types_dirty());
        assert_eq!(
            type_index::types_of(&svc, type_index::ALL_GRAPH, "t://s0"),
            vec!["t://Post"]
        );
        assert_eq!(
            type_index::types_of(&svc, type_index::ALL_GRAPH, "t://m"),
            vec!["t://Message"]
        );
    }

    /// A scoped rebuild that fails after writing into the derived graphs does
    /// not roll the chunk's writes back: the rows already hold the new rules'
    /// answer — which the install has not — so the changed classes stay dirty
    /// and their rebuild stays owed until a retry installs it.
    #[test]
    fn a_failed_scoped_rebuild_leaves_written_rows_and_the_dirt() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.set_type_rules(TypeRules {
            classes: vec![post_rule(&["t://text"])],
            ..Default::default()
        })
        .unwrap();
        for (p, o) in [("t://flag", "t://post"), ("t://text", "literal:string:x")] {
            svc.add_link(&make_link(&signer, "t://s0", p, o)).unwrap();
        }
        // s1 also carries the image the new rule will ask for: it stays a
        // member, s0 does not.
        for (p, o) in [
            ("t://flag", "t://post"),
            ("t://text", "literal:string:x"),
            ("t://image", "t://i.png"),
        ] {
            svc.add_link(&make_link(&signer, "t://s1", p, o)).unwrap();
        }
        let changed = || TypeRules {
            classes: vec![post_rule(&["t://text", "t://image"])],
            ..Default::default()
        };
        type_index::FAIL_TYPE_REBUILD.with(|f| f.set(true));
        assert!(svc.set_type_rules(changed()).is_err());
        // The chunks had committed before the failure: the derived graphs
        // answer the rejected rules. The dirt covers it — Post's reads test
        // the links, and its rebuild is owed to the next install.
        assert_eq!(
            type_index::types_of(&svc, type_index::ALL_GRAPH, "t://s0"),
            Vec::<String>::new(),
            "s0's row was already removed under the new rule"
        );
        assert_eq!(
            type_index::types_of(&svc, type_index::ALL_GRAPH, "t://s1"),
            vec!["t://Post"]
        );
        assert!(svc.class_dirty("t://Post"));
        assert!(svc.type_index_owed());

        let held = svc.set_type_rules(changed()).unwrap();
        assert!(!svc.types_dirty());
        assert!(!svc.type_index_owed());
        assert_eq!(held, 0, "the retry found the chunk's rows already right");
        assert_eq!(
            type_index::types_of(&svc, type_index::ALL_GRAPH, "t://s1"),
            vec!["t://Post"]
        );
    }

    /// A rebuild that completes between a reader's two dirt observations moves
    /// the snapshot's version although the dirt reads `Clean` both times: a
    /// read that crossed the write is not trusted. While the write runs, the
    /// changed class is dirty — its stored rows still answer the old rules —
    /// so a read of it tests the links; an unchanged class's rows are never
    /// touched and stay on the index path throughout.
    #[test]
    fn a_rebuild_completing_mid_read_moves_the_dirt_snapshot() {
        use crate::perspectives::model_query::test_helpers::{
            flag, prop, shape, StaticShapeResolver,
        };
        use crate::perspectives::subject_classes_of::{indexed_class_iris_of, DIRT_MID_READ};

        let signer = TestSigner::generate();
        let svc = new_service();
        let message_rule = || type_index::ClassRule {
            class: "t://Message".into(),
            flags: vec![("t://entry_type".into(), "t://message".into())],
            required: vec!["t://body".into()],
            single: vec![],
        };
        // Both classes are registered concrete classes, so a read whose dirt
        // mark names one can still answer it — structurally, from the links.
        for class in ["t://Post", "t://Message"] {
            for (p, o) in [
                (
                    "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
                    "ad4m://SubjectClass",
                ),
                ("ad4m://shape", &format!("{class}Shape") as &str),
            ] {
                svc.add_link(&make_link(&signer, class, p, o)).unwrap();
            }
        }
        svc.set_type_rules(TypeRules {
            classes: vec![post_rule(&["t://text"]), message_rule()],
            ..Default::default()
        })
        .unwrap();
        for (p, o) in [("t://flag", "t://post"), ("t://text", "literal:string:x")] {
            svc.add_link(&make_link(&signer, "t://s0", p, o)).unwrap();
        }
        for (p, o) in [
            ("t://entry_type", "t://message"),
            ("t://body", "literal:string:hi"),
        ] {
            svc.add_link(&make_link(&signer, "t://m", p, o)).unwrap();
        }
        let resolver = std::sync::Arc::new(StaticShapeResolver::new());
        resolver.register(
            "Message",
            shape(
                "Message",
                vec![
                    flag("entry_type", "t://entry_type", "t://message"),
                    prop("body", "t://body"),
                ],
            ),
        );
        resolver.register(
            "Post",
            shape(
                "Post",
                vec![
                    flag("flag", "t://flag", "t://post"),
                    prop("text", "t://text"),
                    {
                        let mut p = prop("image", "t://image");
                        p.is_required = true;
                        p
                    },
                ],
            ),
        );

        // A read's first dirt snapshot, taken before the write: the index is
        // clean.
        let before = svc.type_dirt();
        assert!(!before.any);

        // The shape write lands between the read's dirt snapshot and its row
        // reads: the race a shape write under the writer lock gives an index
        // read. Its dirt mark precedes the rebuild — inside the mark, s0's
        // stored row still answers the old rules, so a read of Post must
        // answer structurally instead, while t://m's untouched row is trusted.
        let saw_mark = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
        {
            let svc = svc.clone();
            let saw_mark = saw_mark.clone();
            let resolver = resolver.clone();
            TYPE_DIRT_MARK.with(|m| {
                *m.borrow_mut() = Some(Box::new(move |store: &SparqlStore| {
                    saw_mark.store(true, std::sync::atomic::Ordering::SeqCst);
                    assert!(store.class_dirty("t://Post"));
                    assert!(!store.class_dirty("t://Message"));
                    assert_eq!(
                        type_index::types_of(&svc, type_index::ALL_GRAPH, "t://s0"),
                        vec!["t://Post"],
                        "the stale row is still stored — it must not be trusted"
                    );
                    let found = indexed_class_iris_of(
                        &svc,
                        type_index::ALL_GRAPH,
                        resolver.as_ref(),
                        &["t://s0".to_string(), "t://m".to_string()],
                    );
                    assert_eq!(
                        found.get("t://s0"),
                        None,
                        "Post answers structurally inside the window: s0 does not conform"
                    );
                    assert_eq!(
                        found.get("t://m"),
                        Some(&vec!["t://Message".to_string()]),
                        "the unchanged class reads from its rows inside the window"
                    );
                }));
            });
        }
        DIRT_MID_READ.with(|m| {
            *m.borrow_mut() = Some(Box::new(move |store: &SparqlStore| {
                store
                    .set_type_rules(TypeRules {
                        classes: vec![post_rule(&["t://text", "t://image"]), message_rule()],
                        ..Default::default()
                    })
                    .unwrap();
            }));
        });
        let out = indexed_class_iris_of(
            &svc,
            type_index::ALL_GRAPH,
            resolver.as_ref(),
            &["t://s0".to_string(), "t://m".to_string()],
        );
        TYPE_DIRT_MARK.with(|m| m.borrow_mut().take());
        assert!(
            saw_mark.load(std::sync::atomic::Ordering::SeqCst),
            "the rebuild marked its classes while the read was mid-flight"
        );

        // The read's second dirt snapshot: the dirt is Clean again but the
        // version moved — the read retries rather than trust the rows it read
        // across the write, and the answer is the rebuilt set: s0's stale
        // Post membership is gone, the unchanged class stays.
        let after = svc.type_dirt();
        assert_ne!(
            before, after,
            "the snapshot moves although the dirt is Clean before and after"
        );
        assert!(!after.any);
        assert_eq!(out.get("t://s0"), None);
        assert_eq!(
            out.get("t://m"),
            Some(&vec!["t://Message".to_string()]),
            "the unchanged class stays in the response"
        );
    }

    /// A scoped rebuild's current-value scans bind the subject: when the
    /// changed class's single-valued predicate is another class's too, they
    /// read the visited subjects' rows only — the other class's members keep
    /// theirs, and do not cost the scan.
    #[test]
    fn a_scoped_rebuild_scans_only_the_visited_subjects_current_rows() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let title = || current::SingleProperty {
            predicate: "t://title".into(),
            local: false,
        };
        let card_rule = |required: &[&str]| type_index::ClassRule {
            class: "t://Card".into(),
            flags: vec![("t://flag".into(), "t://card".into())],
            required: required.iter().map(|r| r.to_string()).collect(),
            single: vec![title()],
        };
        let note_rule = || type_index::ClassRule {
            class: "t://Note".into(),
            flags: vec![("t://flag".into(), "t://note".into())],
            required: vec!["t://body".into()],
            single: vec![title()],
        };
        svc.set_type_rules(TypeRules {
            classes: vec![card_rule(&["t://text"]), note_rule()],
            ..Default::default()
        })
        .unwrap();
        // t://a is a Card member — it stays one under the changed rule, which
        // also asks for the image it already carries.
        for (p, o) in [
            ("t://flag", "t://card"),
            ("t://text", "literal:string:x"),
            ("t://image", "t://i.png"),
            ("t://title", "literal:string:a"),
        ] {
            svc.add_link(&make_link(&signer, "t://a", p, o)).unwrap();
        }
        // t://n0..n9 are members of the unchanged class; each holds a current
        // row on the same `t://title` predicate.
        for i in 0..10 {
            for (p, o) in [
                ("t://flag", "t://note"),
                ("t://body", "literal:string:x"),
                ("t://title", "literal:string:n"),
            ] {
                svc.add_link(&make_link(&signer, &format!("t://n{i}"), p, o))
                    .unwrap();
            }
        }
        let current_rows = |subject: &str| -> usize {
            [type_index::WIDE_CURRENT, current::ALL_GRAPH]
                .iter()
                .map(|name| {
                    svc.raw_store()
                        .quads_for_pattern(
                            Some(NamedNodeRef::new_unchecked(subject).into()),
                            Some(NamedNodeRef::new_unchecked("t://title")),
                            None,
                            Some(GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(name))),
                        )
                        .count()
                })
                .sum()
        };

        type_index::CURRENT_ROWS_SCANNED.store(0, std::sync::atomic::Ordering::Relaxed);
        svc.set_type_rules(TypeRules {
            classes: vec![card_rule(&["t://text", "t://image"]), note_rule()],
            ..Default::default()
        })
        .unwrap();
        // t://a is the only visited subject: the derive reads its current
        // rows — one in each of the two graphs — and no other's.
        assert_eq!(
            type_index::CURRENT_ROWS_SCANNED.load(std::sync::atomic::Ordering::Relaxed),
            2,
            "the scans stayed inside the visited subjects"
        );
        assert_eq!(current_rows("t://a"), 2);
        assert_eq!(
            current_rows("t://n0"),
            2,
            "the unvisited subject's current rows were kept"
        );
    }

    /// Leftover `Classes` dirt of a failed rebuild is not a rebuild in flight:
    /// a link write that holds the writer lock while the dirt is left still
    /// unsettles the write generation.
    #[test]
    fn leftover_dirt_does_not_settle_a_link_write() {
        let signer = TestSigner::generate();
        let svc = new_service();
        svc.set_type_rules(TypeRules {
            classes: vec![post_rule(&["t://text"])],
            ..Default::default()
        })
        .unwrap();
        type_index::FAIL_TYPE_REBUILD.with(|f| f.set(true));
        assert!(svc
            .set_type_rules(TypeRules {
                classes: vec![post_rule(&["t://text", "t://image"])],
                ..Default::default()
            })
            .is_err());
        assert!(svc.types_dirty());

        // A real link write holds the writer lock: no settled generation.
        IN_INDEX_COMMIT.with(|hook| {
            *hook.borrow_mut() = Some(Box::new(|store: &SparqlStore| {
                assert_eq!(store.settled_write_generation().unwrap(), None);
            }));
        });
        svc.add_link(&make_link(&signer, "t://s1", "t://text", "t://x"))
            .unwrap();
        // Nor does a bare writer hold, with the same dirt left.
        {
            let _in_flight = svc.writer.lock().unwrap();
            assert_eq!(svc.settled_write_generation().unwrap(), None);
        }
        assert_eq!(
            svc.settled_write_generation().unwrap(),
            Some(svc.write_generation())
        );
    }

    /// A shape write that marks a class between `indexed_class_iris_of`'s dirt
    /// snapshot and its row reads must not leave the batch answered from rows
    /// the rebuild still owns: the read starts over with the marked set.
    #[test]
    fn a_mark_landing_mid_read_reclassifies_from_the_links() {
        use crate::perspectives::model_query::test_helpers::{
            flag, prop, shape, StaticShapeResolver,
        };
        use crate::perspectives::subject_classes_of::{indexed_class_iris_of, DIRT_MID_READ};

        let signer = TestSigner::generate();
        let svc = new_service();
        // Post is a registered concrete class, so structural classification can
        // find it while it is dirty.
        for (p, o) in [
            (
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
                "ad4m://SubjectClass",
            ),
            ("ad4m://shape", "t://PostShape"),
        ] {
            svc.add_link(&make_link(&signer, "t://Post", p, o)).unwrap();
        }
        svc.set_type_rules(TypeRules {
            classes: vec![post_rule(&["t://text"])],
            ..Default::default()
        })
        .unwrap();
        svc.add_link(&make_link(&signer, "t://s0", "t://flag", "t://post"))
            .unwrap();
        svc.add_link(&make_link(
            &signer,
            "t://s0",
            "t://text",
            "literal:string:x",
        ))
        .unwrap();
        // The index row is gone: only the links can still name Post.
        let mut tx = svc.raw_store().start_transaction().unwrap();
        tx.remove(&Quad::new(
            NamedNode::new_unchecked("t://s0"),
            NamedNode::new_unchecked(type_index::RDF_TYPE),
            NamedNode::new_unchecked("t://Post"),
            NamedNode::new_unchecked(type_index::ALL_GRAPH),
        ));
        tx.commit().unwrap();

        let resolver = StaticShapeResolver::new();
        resolver.register(
            "Post",
            shape(
                "Post",
                vec![
                    flag("flag", "t://flag", "t://post"),
                    prop("text", "t://text"),
                ],
            ),
        );
        // The shape write lands between the snapshot and the reads: it marks
        // Post and fails after its chunks, leaving the dirt.
        DIRT_MID_READ.with(|m| {
            *m.borrow_mut() = Some(Box::new(|store: &SparqlStore| {
                type_index::FAIL_TYPE_REBUILD.with(|f| f.set(true));
                assert!(store
                    .set_type_rules(TypeRules {
                        classes: vec![post_rule(&["t://text", "t://image"])],
                        ..Default::default()
                    })
                    .is_err());
            }));
        });
        let out = indexed_class_iris_of(
            &svc,
            type_index::ALL_GRAPH,
            &resolver,
            &["t://s0".to_string()],
        );
        assert_eq!(
            out.get("t://s0"),
            Some(&vec!["t://Post".to_string()]),
            "Post is answered structurally once its mark is seen"
        );
    }

    /// A URI repeated in the batch keeps the classes the structural pass found
    /// for it: its second pass reads the same matches, not the ones only the
    /// index still holds.
    #[test]
    fn a_repeated_uri_keeps_its_structural_matches() {
        use crate::perspectives::model_query::test_helpers::{
            flag, prop, shape, StaticShapeResolver,
        };
        use crate::perspectives::subject_classes_of::indexed_class_iris_of;

        let signer = TestSigner::generate();
        let svc = new_service();
        for class in ["t://Post", "t://Info"] {
            for (p, o) in [
                (
                    "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
                    "ad4m://SubjectClass",
                ),
                ("ad4m://shape", &format!("{class}Shape") as &str),
            ] {
                svc.add_link(&make_link(&signer, class, p, o)).unwrap();
            }
        }
        svc.set_type_rules(TypeRules {
            classes: vec![
                post_rule(&["t://text"]),
                type_index::ClassRule {
                    class: "t://Info".into(),
                    flags: vec![("t://flag".into(), "t://info".into())],
                    required: vec!["t://i".into()],
                    single: vec![],
                },
            ],
            ..Default::default()
        })
        .unwrap();
        for (p, o) in [
            ("t://flag", "t://post"),
            ("t://flag", "t://info"),
            ("t://text", "literal:string:x"),
            ("t://i", "literal:string:y"),
        ] {
            svc.add_link(&make_link(&signer, "t://s0", p, o)).unwrap();
        }
        assert_eq!(
            type_index::types_of(&svc, type_index::ALL_GRAPH, "t://s0"),
            vec!["t://Info", "t://Post"]
        );
        // Post stays dirty: its rebuild failed after the chunks committed.
        type_index::FAIL_TYPE_REBUILD.with(|f| f.set(true));
        assert!(svc
            .set_type_rules(TypeRules {
                classes: vec![
                    post_rule(&["t://text", "t://image"]),
                    type_index::ClassRule {
                        class: "t://Info".into(),
                        flags: vec![("t://flag".into(), "t://info".into())],
                        required: vec!["t://i".into()],
                        single: vec![],
                    },
                ],
                ..Default::default()
            })
            .is_err());
        assert!(svc.class_dirty("t://Post"));

        let resolver = StaticShapeResolver::new();
        resolver.register(
            "Post",
            shape(
                "Post",
                vec![
                    flag("flag", "t://flag", "t://post"),
                    prop("text", "t://text"),
                ],
            ),
        );
        resolver.register(
            "Info",
            shape(
                "Info",
                vec![flag("flag", "t://flag", "t://info"), prop("i", "t://i")],
            ),
        );
        let uris = vec!["t://s0".to_string(), "t://s0".to_string()];
        let out = indexed_class_iris_of(&svc, type_index::ALL_GRAPH, &resolver, &uris);
        let mut found = out.get("t://s0").cloned().unwrap_or_default();
        found.sort();
        assert_eq!(
            found,
            vec!["t://Info".to_string(), "t://Post".to_string()],
            "the repeated URI kept its structural Post match and its indexed Info"
        );
    }

    /// The verdict is computed from the signature, never trusted from the
    /// file: a link claiming `valid: true` while carrying a signature that
    /// does not verify stores `false`.
    #[test]
    fn import_computes_the_verdict_it_stores() {
        let signer = TestSigner::generate();
        // A signer no log lists (asked about, answered): an unanchored link counts. An
        // unasked one would be `cantCheck` ([`LinkExpression::check_imported`]).
        crate::identity::cache::global_key_map().note_no_log(&signer.multikey());
        let genuine: DecoratedLinkExpression = (
            make_link(&signer, "ad4m://s", "ad4m://p", "ad4m://z/ok"),
            LinkStatus::Shared,
        )
            .into();
        let mut forged: DecoratedLinkExpression = (
            make_link(&signer, "ad4m://s", "ad4m://p", "ad4m://a/changed"),
            LinkStatus::Shared,
        )
            .into();
        forged.data.target = "ad4m://a/attacker".to_string();
        forged.proof.valid = Some(true);
        forged.proof.invalid = Some(false);
        let file = export_file(vec![genuine, forged]);

        let svc = new_service();
        let stats = svc
            .import_links_file(file.path(), &ImportSigners::default())
            .unwrap();
        assert_eq!((stats.imported, stats.skipped), (2, 0));
        let mut links = svc.get_all_links(&EvalStop::none()).unwrap();
        links.sort_by_key(|l| l.data.target.clone());
        assert_eq!(links[0].data.target, "ad4m://a/attacker");
        assert_eq!(links[0].proof.valid, Some(false));
        assert_eq!(links[1].data.target, "ad4m://z/ok");
        assert_eq!(links[1].proof.valid, Some(true));
    }

    /// A link in the store's own metadata vocabulary is skipped and
    /// counted — the refusal `reload` and every write path apply.
    #[test]
    fn import_skips_links_in_the_metadata_vocabulary() {
        let signer = TestSigner::generate();
        let file = export_file(
            [
                make_link(&signer, "ad4m://s", "ad4m://p", "ad4m://t"),
                make_link(
                    &signer,
                    "ad4m://s",
                    &format!("{ONT_PREFIX}author"),
                    "did:key:x",
                ),
                make_link(&signer, "ad4m://s", RDF_REIFIES, "ad4m://t"),
            ]
            .into_iter()
            .map(|l| (l, LinkStatus::Shared).into())
            .collect(),
        );

        let svc = new_service();
        let stats = svc
            .import_links_file(file.path(), &ImportSigners::default())
            .unwrap();
        assert_eq!((stats.imported, stats.skipped), (1, 2));
        assert_eq!(svc.get_all_links(&EvalStop::none()).unwrap().len(), 1);
    }

    /// A link without a status imports as Shared, as
    /// `sync_existing_links_to_sparql` defaults it.
    #[test]
    fn import_defaults_a_missing_status_to_shared() {
        let signer = TestSigner::generate();
        let mut decorated: DecoratedLinkExpression = (
            make_link(&signer, "ad4m://s", "ad4m://p", "ad4m://t"),
            LinkStatus::Shared,
        )
            .into();
        decorated.status = None;
        let file = export_file(vec![decorated]);

        let svc = new_service();
        svc.import_links_file(file.path(), &ImportSigners::default())
            .unwrap();
        let links = svc.get_all_links(&EvalStop::none()).unwrap();
        assert_eq!(links[0].status, Some(LinkStatus::Shared));
    }

    /// The bulk path must land exactly the quads the transactional writer
    /// produces for the same link — the shared builder is the guarantee,
    /// this compares the two stores' contents rather than the read-back
    /// view.
    #[test]
    fn bulk_load_stores_the_same_quads_as_the_transactional_write() {
        let signer = TestSigner::generate();
        // A signer no log lists (asked, answered): the import then judges as the write does.
        // For an unasked one it stores `cantCheck` ([`LinkExpression::check_imported`]).
        crate::identity::cache::global_key_map().note_no_log(&signer.multikey());
        for target in ["ad4m://t", "literal:string:raw text"] {
            let link = make_link_with_ts(
                &signer,
                "ad4m://s",
                "ad4m://p",
                target,
                "2026-02-01T00:00:05Z",
            );
            let tx_store = new_service();
            tx_store.add_link(&link).unwrap();

            let file = export_file(vec![(link.clone(), LinkStatus::Shared).into()]);
            let bulk_store = new_service();
            bulk_store
                .import_links_file(file.path(), &ImportSigners::default())
                .unwrap();

            // Each store stamps its own receipt time (the moment it first saw the
            // statement), so the receipt is compared by its node, not its time.
            let quads = |svc: &SparqlStore| {
                let mut all: Vec<String> = svc
                    .store
                    .quads_for_pattern(None, None, None, None)
                    .map(|q| q.unwrap())
                    .map(|q| {
                        if q.predicate.as_str() == ONT_RECEIVED_AT {
                            format!("{} receivedAt {}", q.subject, q.graph_name)
                        } else {
                            format!("{q:?}")
                        }
                    })
                    .collect();
                all.sort();
                all
            };
            assert_eq!(quads(&tx_store), quads(&bulk_store), "target {target}");
        }
    }

    /// A malformed file fails rather than importing a prefix silently.
    #[test]
    fn import_fails_on_malformed_json() {
        let file = tempfile::NamedTempFile::new().unwrap();
        std::fs::write(file.path(), "{\"links\": [not json").unwrap();
        let svc = new_service();
        assert!(svc
            .import_links_file(file.path(), &ImportSigners::default())
            .is_err());
    }

    /// A document that is not an export — `links` not an array, an
    /// unclosed array — is refused by name and leaves the store empty.
    #[test]
    fn import_refuses_a_file_that_is_not_an_export() {
        for input in ["{\"links\": 42}", "{\"links\": [1, 2]}", "{\"other\": []}"] {
            let file = tempfile::NamedTempFile::new().unwrap();
            std::fs::write(file.path(), input).unwrap();
            let svc = new_service();
            let err = svc
                .import_links_file(file.path(), &ImportSigners::default())
                .unwrap_err()
                .to_string();
            assert!(
                err.contains("is not a perspective export"),
                "{input}: {err}"
            );
            assert_eq!(
                svc.get_all_links(&EvalStop::none()).unwrap().len(),
                0,
                "{input}"
            );
        }
    }

    /// The member name is read as JSON reads it: `\u006cinks` is `links`, and
    /// `l\inks` — an escape JSON does not have — is no name at all, so the
    /// file is refused and nothing commits.
    #[test]
    fn import_reads_the_links_key_as_json_does() {
        let signer = TestSigner::generate();
        let link = make_link(&signer, "ad4m://s", "ad4m://p", "ad4m://t");
        let file = export_file(vec![(link, LinkStatus::Shared).into()]);
        let json = std::fs::read_to_string(file.path()).unwrap();
        assert!(json.contains("\"links\""));

        let escaped = tempfile::NamedTempFile::new().unwrap();
        std::fs::write(
            escaped.path(),
            json.replacen("\"links\"", "\"\\u006cinks\"", 1),
        )
        .unwrap();
        let svc = new_service();
        assert_eq!(
            svc.import_links_file(escaped.path(), &ImportSigners::default())
                .unwrap()
                .imported,
            1
        );

        for spelling in [
            "\"l\\inks\"",
            "\"l\\u0069nk\"",
            "\"\\u006c\\u0069\\u006e\\u006b\\u0073x\"",
        ] {
            let bad = tempfile::NamedTempFile::new().unwrap();
            std::fs::write(bad.path(), json.replacen("\"links\"", spelling, 1)).unwrap();
            let svc = new_service();
            assert!(
                svc.import_links_file(bad.path(), &ImportSigners::default())
                    .is_err(),
                "{spelling} was taken for links"
            );
            assert_eq!(svc.get_all_links(&EvalStop::none()).unwrap().len(), 0);
        }
    }

    /// An offset that does not fit a `u32` is no range: it is never cut to
    /// one (a reversed range would read the wrong bytes).
    #[test]
    fn element_range_refuses_an_offset_past_u32() {
        assert_eq!(element_range(3, 9), Some((3, 9)));
        let past = u32::MAX as usize + 1;
        assert_eq!(element_range(past + 0x2F_77F0, past + 0x2F_7800), None);
        assert_eq!(element_range(5, past), None);
    }

    /// The import advances the store's write generation (a reader keyed on
    /// it must read the new links), and a file that adds nothing does not.
    #[test]
    fn import_advances_the_write_generation_only_when_it_adds_links() {
        let signer = TestSigner::generate();
        let svc = new_service();
        let before = svc.write_generation();
        let file = export_file(vec![(
            make_link(&signer, "ad4m://s", "ad4m://p", "ad4m://t"),
            LinkStatus::Shared,
        )
            .into()]);
        assert_eq!(
            svc.import_links_file(file.path(), &ImportSigners::default())
                .unwrap()
                .imported,
            1
        );
        assert_eq!(svc.write_generation(), before + 1);
        assert!(
            svc.additions_since(before, before + 1).is_none(),
            "a bulk load is not a log of added links"
        );

        let empty = export_file(vec![]);
        let now = svc.write_generation();
        assert_eq!(
            svc.import_links_file(empty.path(), &ImportSigners::default())
                .unwrap()
                .imported,
            0
        );
        assert_eq!(svc.write_generation(), now);
    }

    /// A fact a stored tombstone ends, twice in the file, refuses the file as a
    /// repeated reifier does — the covered path must not skip the check.
    #[test]
    fn import_refuses_a_covered_link_repeated_in_the_file() {
        let signer = TestSigner::generate();
        let fact = signed_link(
            &signer,
            Link {
                source: "ad4m://s".to_string(),
                predicate: Some("ad4m://acceptedBy".to_string()),
                target: "ad4m://t".to_string(),
            },
            "2026-02-01T00:00:08Z",
        );
        let tombstone = tombstone_for(&signer, &fact, "2026-02-01T00:00:09Z");
        let other = make_link(&signer, "ad4m://s/2", "test://likes", "ad4m://t/2");
        let svc = new_service();
        svc.add_link(&tombstone).unwrap();
        let file = export_file(vec![
            (fact.clone(), LinkStatus::Shared).into(),
            (other.clone(), LinkStatus::Shared).into(),
            (fact.clone(), LinkStatus::Shared).into(),
        ]);
        let err = svc
            .import_links_file(file.path(), &ImportSigners::default())
            .unwrap_err()
            .to_string();
        assert!(
            err.contains("repeats a reifier the file already used"),
            "{err}"
        );
        assert_eq!(
            svc.get_all_links(&EvalStop::none()).unwrap().len(),
            1,
            "only the stored tombstone: nothing of the file committed"
        );
    }

    /// Every quad of `svc`, for comparing a store's whole contents —
    /// read-back views (`get_all_links`) can hide competing annotations
    /// on one reifier; the raw quads cannot.
    fn quads_of(svc: &SparqlStore) -> Vec<String> {
        let mut all: Vec<String> = svc
            .store
            .quads_for_pattern(None, None, None, None)
            .map(|q| format!("{:?}", q.unwrap()))
            .collect();
        all.sort();
        all
    }

    /// A reifier appearing twice in the file — here the same statement
    /// verified and forged, in both orders — refuses the whole file and
    /// commits nothing: an import adds links, it does not merge
    /// duplicates.
    #[test]
    fn import_refuses_a_reifier_repeated_in_the_file() {
        let signer = TestSigner::generate();
        let genuine = make_link_with_ts(
            &signer,
            "ad4m://s",
            "ad4m://p",
            "ad4m://t",
            "2026-02-01T00:00:06Z",
        );
        let mut forged = genuine.clone();
        forged.proof.signature = "ff".repeat(64);
        let other = make_link(&signer, "ad4m://s/2", "ad4m://p", "ad4m://t/2");
        for first_forged in [false, true] {
            let pair = if first_forged {
                vec![forged.clone(), genuine.clone()]
            } else {
                vec![genuine.clone(), forged.clone()]
            };
            let file = export_file(
                [other.clone()]
                    .into_iter()
                    .chain(pair.iter().cloned())
                    .map(|l| (l, LinkStatus::Shared).into())
                    .collect(),
            );

            let imported = new_service();
            let err = imported
                .import_links_file(file.path(), &ImportSigners::default())
                .unwrap_err()
                .to_string();
            assert!(
                err.contains("repeats a reifier"),
                "forged first: {first_forged}: {err}"
            );
            assert!(
                imported
                    .get_all_links(&EvalStop::none())
                    .unwrap()
                    .is_empty(),
                "forged first: {first_forged}: a refused file commits nothing"
            );
        }
    }

    /// A file link whose reifier the store already holds refuses the
    /// whole file: the import adds links, it does not re-assert stored
    /// ones — not even the identical statement. The store is unchanged.
    #[test]
    fn import_refuses_a_reifier_the_store_holds() {
        let signer = TestSigner::generate();
        let stored = make_link_with_ts(
            &signer,
            "ad4m://s",
            "ad4m://p",
            "ad4m://t",
            "2026-02-01T00:00:07Z",
        );
        let mut local = stored.clone();
        local.status = Some(LinkStatus::Local);
        let other = make_link(&signer, "ad4m://s/2", "ad4m://p", "ad4m://t/2");
        // The stored statement again with another status, and a new link
        // that would import on its own.
        let file = export_file(vec![
            (local.clone(), LinkStatus::Local).into(),
            (other.clone(), LinkStatus::Shared).into(),
        ]);

        let imported = new_service();
        ready_message(&imported);
        let snapshot = index_view(&imported);
        imported.add_link(&stored).unwrap();
        let before = quads_of(&imported);
        let err = imported
            .view_for(&signer.did)
            .import_links_file(file.path(), &ImportSigners::default())
            .unwrap_err()
            .to_string();
        assert_eq!(snapshot, index_view(&imported));
        assert!(err.contains("repeats a reifier"), "{err}");
        assert_eq!(
            quads_of(&imported),
            before,
            "a refused file commits nothing"
        );
    }

    /// Sign `data` for `signer` as of `ts` into a Shared
    /// `LinkExpression` — the shape an export file carries.
    fn signed_link(signer: &TestSigner, data: Link, ts: &str) -> LinkExpression {
        let signed = signer.sign_at(data.normalize(), ts.parse().expect("fixture timestamp"));
        LinkExpression {
            author: signed.author,
            timestamp: signed.timestamp,
            data: signed.data,
            proof: signed.proof,
            status: Some(LinkStatus::Shared),
        }
    }

    /// `fact`'s tombstone, signed by its own author — the only tombstone
    /// that ends it.
    fn tombstone_for(signer: &TestSigner, fact: &LinkExpression, ts: &str) -> LinkExpression {
        signed_link(
            signer,
            crate::perspectives::monotonic::retraction_for(fact).unwrap(),
            ts,
        )
    }

    /// A tombstone the store already holds ends a link the file
    /// re-asserts: restoring an older export does not revive it — the
    /// file link is `covered`, and the rest of the file imports.
    #[test]
    fn import_does_not_revive_what_a_stored_tombstone_ended() {
        let signer = TestSigner::generate();
        for predicate in ["ad4m://acceptedBy", "ad4m://flow/to_state"] {
            let fact = signed_link(
                &signer,
                Link {
                    source: "ad4m://s".to_string(),
                    predicate: Some(predicate.to_string()),
                    target: "ad4m://t".to_string(),
                },
                "2026-02-01T00:00:08Z",
            );
            let tombstone = tombstone_for(&signer, &fact, "2026-02-01T00:00:09Z");
            let other = make_link(&signer, "ad4m://s/2", "test://likes", "ad4m://t/2");

            let svc = new_service();
            svc.add_link(&tombstone).unwrap();
            let file = export_file(vec![
                (fact.clone(), LinkStatus::Shared).into(),
                (other.clone(), LinkStatus::Shared).into(),
            ]);
            let stats = svc
                .import_links_file(file.path(), &ImportSigners::default())
                .unwrap();
            assert_eq!(
                (stats.imported, stats.covered, stats.skipped),
                (1, 1, 0),
                "{predicate}"
            );
            let links = svc.get_all_links(&EvalStop::none()).unwrap();
            let mut predicates: Vec<&str> = links
                .iter()
                .map(|l| l.data.predicate.as_deref().unwrap_or(""))
                .collect();
            predicates.sort();
            assert_eq!(
                predicates,
                [
                    crate::perspectives::monotonic::RETRACTED_PREDICATE,
                    "test://likes",
                ],
                "{predicate}"
            );
        }
    }

    /// A valid Shared tombstone inside the file ending a link the file
    /// also carries — before it or after it — refuses the whole file:
    /// an import adds links, it never retracts. Nothing commits.
    #[test]
    fn import_refuses_a_file_tombstone_ending_a_file_link() {
        let signer = TestSigner::generate();
        let fact = signed_link(
            &signer,
            Link {
                source: "ad4m://s/flow".to_string(),
                predicate: Some("ad4m://flow/to_state".to_string()),
                target: "ad4m://state/1".to_string(),
            },
            "2026-02-01T00:00:10Z",
        );
        // An unrelated, non-retractable link the import would take on its own.
        let other = signed_link(
            &signer,
            Link {
                source: "ad4m://s".to_string(),
                predicate: Some("test://likes".to_string()),
                target: "ad4m://t".to_string(),
            },
            "2026-02-01T00:00:11Z",
        );
        let tombstone = tombstone_for(&signer, &fact, "2026-02-01T00:00:12Z");
        for order in [
            vec![fact.clone(), other.clone(), tombstone.clone()],
            vec![tombstone.clone(), fact.clone(), other.clone()],
        ] {
            let file = export_file(
                order
                    .into_iter()
                    .map(|l| (l, LinkStatus::Shared).into())
                    .collect(),
            );

            let svc = new_service();
            let err = svc
                .import_links_file(file.path(), &ImportSigners::default())
                .unwrap_err()
                .to_string();
            assert!(err.contains("ends"), "{err}");
            assert!(
                svc.get_all_links(&EvalStop::none()).unwrap().is_empty(),
                "a refused file commits nothing"
            );
        }
    }

    /// A valid Shared tombstone in the file ending a link the store
    /// already holds refuses the whole file — the stored link stays.
    #[test]
    fn import_refuses_a_tombstone_ending_a_stored_link() {
        let signer = TestSigner::generate();
        let fact = signed_link(
            &signer,
            Link {
                source: "ad4m://s".to_string(),
                predicate: Some("ad4m://acceptedBy".to_string()),
                target: "did:key:zVoter".to_string(),
            },
            "2026-02-01T00:00:13Z",
        );
        let tombstone = tombstone_for(&signer, &fact, "2026-02-01T00:00:12Z");
        let other = make_link(&signer, "ad4m://s/2", "test://likes", "ad4m://t/2");
        let file = export_file(
            [tombstone, other]
                .into_iter()
                .map(|l| (l, LinkStatus::Shared).into())
                .collect(),
        );

        let svc = new_service();
        svc.add_link(&fact).unwrap();
        let before = quads_of(&svc);
        let err = svc
            .import_links_file(file.path(), &ImportSigners::default())
            .unwrap_err()
            .to_string();
        assert!(err.contains("ends a link the store already holds"), "{err}");
        assert_eq!(quads_of(&svc), before, "a refused file commits nothing");
    }

    /// A tombstone that ends nothing — it names a link neither the store
    /// nor the file holds — bulk-loads like any link.
    #[test]
    fn import_loads_a_tombstone_that_ends_nothing() {
        let signer = TestSigner::generate();
        let fact = signed_link(
            &signer,
            Link {
                source: "ad4m://s".to_string(),
                predicate: Some("ad4m://acceptedBy".to_string()),
                target: "did:key:zVoter".to_string(),
            },
            "2026-02-01T00:00:13Z",
        );
        // A valid tombstone for `fact`, which is nowhere in this import.
        let tombstone = tombstone_for(&signer, &fact, "2026-02-01T00:00:12Z");
        let other = make_link(&signer, "ad4m://s/2", "test://likes", "ad4m://t/2");
        let file = export_file(
            [tombstone, other]
                .into_iter()
                .map(|l| (l, LinkStatus::Shared).into())
                .collect(),
        );

        let svc = new_service();
        let stats = svc
            .import_links_file(file.path(), &ImportSigners::default())
            .unwrap();
        assert_eq!((stats.imported, stats.covered, stats.skipped), (2, 0, 0));
        assert_eq!(svc.get_all_links(&EvalStop::none()).unwrap().len(), 2);
    }

    /// A file that is not exactly `{"links":[…]}` is refused and commits
    /// nothing: a member before or after `links`, trailing garbage, and
    /// every truncation.
    #[test]
    fn import_refuses_anything_but_the_links_member() {
        let signer = TestSigner::generate();
        let link: DecoratedLinkExpression = (
            make_link(&signer, "ad4m://s", "ad4m://p", "ad4m://t"),
            LinkStatus::Shared,
        )
            .into();
        let whole = serde_json::to_string(&crate::types::domain::Perspective {
            links: vec![link.clone()],
        })
        .unwrap();
        for input in [
            // A member after `links`.
            format!("{}\"meta\":{{\"n\":1}}}}", whole.trim_end_matches('}')),
            format!("{}\"note\":\"a}}b\"}}", whole.trim_end_matches('}')),
            // A member before `links`.
            format!("{{\"meta\":1,{}", whole.trim_start_matches('{')),
            // Trailing garbage.
            format!("{whole}x"),
            // Every truncation.
            whole.trim_end_matches('}').to_string(),
            whole[..whole.len() / 2].to_string(),
        ] {
            let file = tempfile::NamedTempFile::new().unwrap();
            std::fs::write(file.path(), &input).unwrap();
            let svc = new_service();
            assert!(
                svc.import_links_file(file.path(), &ImportSigners::default())
                    .is_err(),
                "{input:?} must refuse"
            );
            assert_eq!(
                svc.get_all_links(&EvalStop::none()).unwrap().len(),
                0,
                "{input:?} committed a prefix"
            );
        }
    }

    // ── ElementScan / the segmented load ──

    /// Feed `input` through the scan in `step`-sized pieces — the splits
    /// exercise the carry between reads — and collect the element ranges
    /// it reports, in `input`'s coordinates.
    fn scanned_ranges(input: &str, step: usize) -> (ElementScan, Vec<(usize, usize)>) {
        let mut scan = ElementScan::new();
        let mut ranges = Vec::new();
        let mut base = 0;
        for chunk in input.as_bytes().chunks(step) {
            scan.feed(chunk, base, &mut |start, end| ranges.push((start, end)));
            base += chunk.len();
        }
        (scan, ranges)
    }

    /// The scan finds every element whatever the layout — compact or
    /// pretty — and is never fooled by structure inside strings; a whole
    /// document ends `sealed`.
    #[test]
    fn element_scan_finds_link_ranges_in_any_layout() {
        let input = r#"{"links":[  {"a":1,"b":"} ,["},{"a":2} ]}"#;
        for step in [1, 3, 7, usize::MAX] {
            let (scan, ranges) = scanned_ranges(input, step);
            assert!(scan.sealed && !scan.surprise, "step {step}");
            let elements: Vec<&str> = ranges.iter().map(|&(s, e)| &input[s..e]).collect();
            assert_eq!(
                elements,
                [r#"{"a":1,"b":"} ,["}"#, r#"{"a":2}"#],
                "step {step}"
            );
        }
    }

    /// Every shape that is not exactly `{"links":[…]}` ends `surprise`,
    /// and anything short of the top-level `}` leaves it un-`sealed` —
    /// the import refuses each rather than loading a prefix.
    #[test]
    fn element_scan_flags_shapes_it_does_not_read() {
        for (input, sealed, surprise) in [
            (r#"{"links":[{}]}"#, true, false),
            (r#"{"links":[]}"#, true, false),
            (r#"{"links":[{}]}  "#, true, false), // trailing whitespace
            (r#"{"links":"x"}"#, false, true),    // not an array
            (r#"{"links":42}"#, false, true),     // not an array
            (r#"{"links":[1,2]}"#, false, true),  // non-object element
            (r#"{"links":[[1]]}"#, false, true),  // non-object element
            (r#"{"links":[{"a":1},]}"#, false, true), // trailing comma
            (r#"{"links":[}"#, false, true),      // wrong closer
            (r#"{"links":[{"a":1}}"#, false, true), // root closed early
            (r#"{"links":[{}]"#, false, false),   // truncated after `]`
            (r#"{"links":[{"a":1]"#, false, false), // `]` ends the element
            (r#"{"links":[{"a":1"#, false, false), // truncated
            // Any member but `links` — before or after it, whole or
            // truncated — is a surprise.
            (r#"{"other":[]}"#, false, true),
            (r#"{"links":[],"x":42}"#, false, true),
            (
                r#"{"links":[],"x":{"a":[1,{"b":"}]"}]},"y":null}"#,
                false,
                true,
            ),
            (r#"{"links":[],"x":"a}b"}"#, false, true),
            (r#"{"x":1,"links":[{}],"y":[2],"z":{"w":{}}}"#, false, true),
            (r#"{"links":[{}],"x":"#, false, true),
            (r#"{"links":[{}],"x""#, false, true),
            (r#"{"links":[{}],"x":"a"#, false, true),
            (r#"{"links":[{}],"x":tru"#, false, true),
            (r#"{"links":[{}],"x":{"a":"#, false, true),
            (r#"{"links":[{}],"x"}"#, false, true),
            (r#"{"links":[{}],"x":}"#, false, true),
            (r#"{"links":[{}],}"#, false, true), // `,` where `}` is due
            (r#"{"links":[{}]}}x"#, false, true), // garbage after `}`
            (r#"{"links":[{}]}x"#, false, true), // garbage after `}`
            (r#"{"links":[{}]},"x":1"#, false, true), // closed root continues
            // No document at all, or one that never opens its object.
            (r#""#, false, false),
            (r#"   "#, false, false),
            (r#"[{"a":1}]"#, false, true),
            (r#"42"#, false, true),
        ] {
            let (scan, _) = scanned_ranges(input, 4);
            assert_eq!((scan.sealed, scan.surprise), (sealed, surprise), "{input}");
        }
    }

    /// The segmented path reads any JSON layout — here a compact
    /// document — not only the pretty-printed shape the exporter writes.
    #[test]
    fn refuses_unknown_formats() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("sparql_store");
        std::fs::create_dir(&path).unwrap();
        drop(SparqlStore::new(dir.path().to_str()).unwrap());
        drop(SparqlStore::new(dir.path().to_str()).unwrap());
        std::fs::remove_file(path.join("AD4M_FORMAT")).unwrap();
        let old = Store::open(&path).unwrap();
        old.update("INSERT DATA { <urn:s> <rdf:type> <urn:t> }")
            .unwrap();
        drop(old);
        for version in [None, Some("0"), Some("1"), Some("2")] {
            if let Some(v) = version {
                std::fs::write(path.join("AD4M_FORMAT"), v).unwrap();
            }
            assert!(SparqlStore::new(dir.path().to_str())
                .err()
                .unwrap()
                .to_string()
                .contains("export with the old executor and import into a new data directory"));
        }
    }
    #[test]
    fn import_reads_a_compact_export_file() {
        let signer = TestSigner::generate();
        let file = tempfile::NamedTempFile::new().unwrap();
        let snapshot = crate::types::domain::Perspective {
            links: vec![(
                make_link(&signer, "ad4m://s", "ad4m://p", "ad4m://t"),
                LinkStatus::Shared,
            )
                .into()],
        };
        std::fs::write(file.path(), serde_json::to_string(&snapshot).unwrap()).unwrap();

        let svc = new_service();
        let stats = svc
            .import_links_file(file.path(), &ImportSigners::default())
            .unwrap();
        assert_eq!((stats.imported, stats.skipped), (1, 0));
        assert_eq!(svc.get_all_links(&EvalStop::none()).unwrap().len(), 1);
    }

    /// Manual timing check, run by hand:
    /// `cargo test --release -p ad4m-executor --lib -- --ignored --nocapture import_one_million`
    #[test]
    #[ignore]
    fn import_one_million_links_timing() {
        use rayon::prelude::*;
        let signer = TestSigner::generate();
        let n = 1_000_000usize;
        let t = Instant::now();
        let links: Vec<DecoratedLinkExpression> = (0..n)
            .into_par_iter()
            .map(|i| {
                let signed = signer.sign_at(
                    Link {
                        source: format!("ad4m://m/{i}"),
                        predicate: Some("ad4m://p".to_string()),
                        target: format!("ad4m://t/{i}"),
                    }
                    .normalize(),
                    "2026-01-01T00:00:00Z".parse().unwrap(),
                );
                DecoratedLinkExpression {
                    author: signed.author,
                    timestamp: signed.timestamp,
                    data: signed.data,
                    proof: DecoratedExpressionProof {
                        key: signed.proof.key,
                        signature: signed.proof.signature,
                        valid: None,
                        invalid: None,
                        anchor: signed.proof.anchor,
                    },
                    status: Some(LinkStatus::Shared),
                    verdict: None,
                    person: None,
                    by_bot: None,
                }
            })
            .collect();
        eprintln!("signed {n} links in {:?}", t.elapsed());
        let file = export_file(links);
        eprintln!(
            "export file: {} MB",
            file.as_ref().metadata().unwrap().len() / 1_000_000
        );

        let dir = tempfile::tempdir().unwrap();
        let svc = SparqlStore::new(Some(dir.path().to_str().unwrap())).unwrap();
        let t = Instant::now();
        let stats = svc
            .import_links_file(file.path(), &ImportSigners::default())
            .unwrap();
        let elapsed = t.elapsed();
        eprintln!(
            "imported {} (skipped {}, covered {}) in {:?} — {:.0} links/s",
            stats.imported,
            stats.skipped,
            stats.covered,
            elapsed,
            stats.imported as f64 / elapsed.as_secs_f64()
        );
        assert_eq!(stats.imported, n);
    }

    /// Manual timing check of the type index rebuild after a bulk import, which
    /// the perspective runs right after the load. Sizes (subjects) come from
    /// `TYPE_REBUILD_SIZES`, comma separated; the default is 10000,50000,100000:
    /// `cargo test --release --lib -- --ignored --nocapture type_rebuild_after_import_timing`
    #[test]
    #[ignore]
    fn type_rebuild_after_import_timing() {
        use rayon::prelude::*;
        let signer = TestSigner::generate();
        crate::identity::cache::global_key_map().note_no_log(&signer.multikey());
        let rules = TypeRules {
            classes: vec![type_index::ClassRule {
                class: "t://Message".into(),
                flags: vec![("t://entry_type".into(), "t://message".into())],
                required: vec!["t://body".into()],
                single: ["t://body", "t://edited"]
                    .map(|p| current::SingleProperty {
                        predicate: p.into(),
                        local: false,
                    })
                    .to_vec(),
            }],
            abstracts: vec![("t://Entry".into(), vec!["t://Message".into()])],
            ..Default::default()
        };
        let sizes = std::env::var("TYPE_REBUILD_SIZES").unwrap_or("10000,50000,100000".into());
        for n in sizes.split(',').map(|s| s.trim().parse::<usize>().unwrap()) {
            assert!(n > 0, "TYPE_REBUILD_SIZES: every size must be above 0");
            let links: Vec<DecoratedLinkExpression> = (0..n * 3)
                .into_par_iter()
                .map(|i| {
                    let (subject, predicate, target) = match i % 3 {
                        0 => (i / 3, "t://entry_type", "t://message".to_string()),
                        1 => (i / 3, "t://body", format!("literal:string:body {i}")),
                        _ => (i / 3, "t://edited", format!("literal:string:edit {i}")),
                    };
                    let signed = signer.sign_at(
                        Link {
                            source: format!("t://m/{subject}"),
                            predicate: Some(predicate.to_string()),
                            target,
                        }
                        .normalize(),
                        "2026-01-01T00:00:00Z".parse().unwrap(),
                    );
                    (
                        LinkExpression {
                            author: signed.author,
                            timestamp: signed.timestamp,
                            data: signed.data,
                            proof: signed.proof,
                            status: Some(LinkStatus::Shared),
                        },
                        LinkStatus::Shared,
                    )
                        .into()
                })
                .collect();
            let file = export_file(links);
            let dir = tempfile::tempdir_in(std::env::var("HOME").unwrap()).unwrap();
            let svc = SparqlStore::new(Some(dir.path().to_str().unwrap())).unwrap();
            svc.set_type_rules(rules.clone()).unwrap();
            let t = Instant::now();
            svc.import_links_file(file.path(), &ImportSigners::default())
                .unwrap();
            let ssts = sst_file_count(&dir.path().join("sparql_store")).unwrap();
            eprintln!(
                "import: {n} subjects in {:?}, {ssts} SST files",
                t.elapsed()
            );
            assert!(svc.types_dirty());
            // The rebuild in one transaction, as the republish did before it read the
            // committed store: the reference the bulk path is measured against.
            if std::env::var("TYPE_REBUILD_TX").is_ok() {
                let t = Instant::now();
                let mut tx = svc.store.start_transaction().unwrap();
                type_index::rebuild(&mut tx, None, &rules).unwrap();
                let built = t.elapsed();
                tx.commit().unwrap();
                eprintln!(
                    "type rebuild in a transaction: {n} subjects, build {built:?}, with commit {:?}",
                    t.elapsed()
                );
            }
            let t = Instant::now();
            svc.publish_types(svc.invalidate_types(), Ok(rules.clone()))
                .unwrap();
            eprintln!("type rebuild: {n} subjects in {:?}", t.elapsed());
            assert_eq!(
                type_index::types_of(&svc, type_index::ALL_GRAPH, &format!("t://m/{}", n - 1)),
                vec!["t://Entry", "t://Message"]
            );
        }
    }

    /// Manual timing check of the type index rebuild after a bulk import of `Local` links into
    /// the private store of their owner: `messages * 8` links each. Sizes (messages) come from
    /// `TYPE_REBUILD_SIZES`, comma separated; the default is 12500,50000,100000 (100k, 400k and
    /// 800k links):
    /// `cargo test --release --lib -- --ignored --nocapture private_type_rebuild_after_import_timing`
    #[test]
    #[ignore]
    fn private_type_rebuild_after_import_timing() {
        use rayon::prelude::*;
        let signer = TestSigner::generate();
        crate::identity::cache::global_key_map().note_no_log(&signer.multikey());
        let rules = TypeRules {
            classes: vec![type_index::ClassRule {
                class: "t://Message".into(),
                flags: vec![("t://entry_type".into(), "t://message".into())],
                required: vec!["t://body".into()],
                single: ["t://body", "t://edited"]
                    .map(|p| current::SingleProperty {
                        predicate: p.into(),
                        local: false,
                    })
                    .to_vec(),
            }],
            abstracts: vec![("t://Entry".into(), vec!["t://Message".into()])],
            ..Default::default()
        };
        let predicates = [
            "t://entry_type",
            "t://body",
            "t://edited",
            "t://author",
            "t://channel",
            "t://reply_to",
            "t://reaction",
            "t://seen",
        ];
        let sizes = std::env::var("TYPE_REBUILD_SIZES").unwrap_or("12500,50000,100000".into());
        for n in sizes.split(',').map(|s| s.trim().parse::<usize>().unwrap()) {
            let links: Vec<DecoratedLinkExpression> = (0..n * 8)
                .into_par_iter()
                .map(|i| {
                    let message = i / 8;
                    let predicate = predicates[i % 8];
                    let target = match i % 8 {
                        0 => "t://message".to_string(),
                        1 | 2 => format!("literal:string:text {i}"),
                        _ => format!("t://value/{}", i % 97),
                    };
                    let signed = signer.sign_at(
                        Link {
                            source: format!("t://m/{message}"),
                            predicate: Some(predicate.to_string()),
                            target,
                        }
                        .normalize(),
                        "2026-01-01T00:00:00Z".parse().unwrap(),
                    );
                    (
                        LinkExpression {
                            author: signed.author,
                            timestamp: signed.timestamp,
                            data: signed.data,
                            proof: signed.proof,
                            status: Some(LinkStatus::Local),
                        },
                        LinkStatus::Local,
                    )
                        .into()
                })
                .collect();
            let owner = links[0].author.clone();
            let file = export_file(links);
            let dir = tempfile::tempdir_in(std::env::var("HOME").unwrap()).unwrap();
            let svc = SparqlStore::new(Some(dir.path().to_str().unwrap())).unwrap();
            svc.set_type_rules(rules.clone()).unwrap();
            svc.view_for(&owner)
                .import_links_file(file.path(), &ImportSigners::default())
                .unwrap();
            assert!(svc.types_dirty());
            let t = Instant::now();
            svc.publish_types(svc.invalidate_types(), Ok(rules.clone()))
                .unwrap();
            eprintln!(
                "private type rebuild: {n} messages, {} links in {:?}",
                n * 8,
                t.elapsed()
            );
            assert!(!svc.types_dirty());
            let private = svc.private.get(&owner).expect("the owner's private store");
            assert_eq!(
                type_index::types_of(&private, type_index::ALL_GRAPH, "t://m/7"),
                vec!["t://Entry", "t://Message"]
            );
        }
    }
}

#[cfg(test)]
mod table_cache_files_tests {
    use super::{
        table_cache_allowance, table_cache_extra_pool, table_cache_files, TableCachePool,
        SPARQL_STORE_MAX_OPEN_FILES, SPARQL_STORE_TABLE_CACHE_CEILING,
    };

    #[test]
    fn table_cache_files_clamps_one_and_a_half_times_the_sst_count() {
        assert_eq!(SPARQL_STORE_MAX_OPEN_FILES, 266);
        assert_eq!(SPARQL_STORE_TABLE_CACHE_CEILING, 4106);
        // 0 and 100: 10 and 160, both under the floor.
        assert_eq!(table_cache_files(0), 266);
        assert_eq!(table_cache_files(100), 266);
        // 170 * 3/2 + 10 = 265, still the floor. 172 * 3/2 + 10 = 268.
        assert_eq!(table_cache_files(170), 266);
        assert_eq!(table_cache_files(172), 268);
        // 200 * 3/2 + 10 = 310. 201 * 3/2 + 10 = 311 (integer division).
        assert_eq!(table_cache_files(200), 310);
        assert_eq!(table_cache_files(201), 311);
        // 2730 * 3/2 + 10 = 4105. 2731 * 3/2 + 10 = 4106. 3000 is past the ceiling.
        assert_eq!(table_cache_files(2730), 4105);
        assert_eq!(table_cache_files(2731), 4106);
        assert_eq!(table_cache_files(3000), 4106);
        assert_eq!(table_cache_files(u64::MAX), 4106);
    }

    /// 1500 SSTs derive 2260. A 1024 soft limit reserves all of it (half is
    /// 512, and 8192 is larger, so the pool is `1024 - 1024`).
    #[test]
    fn a_constrained_limit_leaves_every_store_at_the_floor() {
        assert_eq!(table_cache_files(1500), 2260);
        assert_eq!(table_cache_extra_pool(Some(1024)), 0);
        assert_eq!(table_cache_extra_pool(Some(8192)), 0);
        assert_eq!(table_cache_allowance(2260, Some(1024), 0), (266, 0));
    }

    #[test]
    fn a_startup_limit_grants_one_store_its_derived_ceiling() {
        assert_eq!(table_cache_extra_pool(Some(65_536)), 32_768);
        assert_eq!(table_cache_allowance(4106, Some(65_536), 0), (4106, 3840));
    }

    /// Eight full ceilings use 30720 of the 32768 pool. The ninth takes the
    /// leftover 2048 (allowance 2314). The tenth finds the pool empty. Dropping
    /// one full grant returns 3840, so the next store gets 4106 again.
    #[test]
    fn ten_stores_share_one_pool_and_a_drop_returns_its_extra() {
        let pool = TableCachePool::new();
        let limit = Some(65_536);
        let mut grants = Vec::new();
        for _ in 0..10 {
            grants.push(pool.claim(SPARQL_STORE_TABLE_CACHE_CEILING, limit));
        }
        let allowances: Vec<u32> = grants.iter().map(|grant| grant.allowance()).collect();
        assert_eq!(&allowances[..8], &[4106; 8]);
        assert_eq!(allowances[8], 2314);
        assert_eq!(allowances[9], 266);
        drop(grants.remove(0));
        let next = pool.claim(SPARQL_STORE_TABLE_CACHE_CEILING, limit);
        assert_eq!(next.allowance(), 4106);
    }

    #[test]
    fn an_unreadable_limit_stays_at_the_floor() {
        assert_eq!(table_cache_allowance(4106, None, 0), (266, 0));
        assert_eq!(table_cache_allowance(2260, None, 0), (266, 0));
        assert_eq!(table_cache_extra_pool(None), 0);
    }

    /// Drop of the inner value, standing in for RocksDB closing its files.
    struct RecordClose {
        events: std::sync::Arc<std::sync::Mutex<Vec<&'static str>>>,
        pool: std::sync::Arc<TableCachePool>,
        extra: u64,
    }

    impl Drop for RecordClose {
        fn drop(&mut self) {
            let held = self.pool.extras.load(std::sync::atomic::Ordering::Acquire);
            assert!(
                held >= self.extra,
                "store closed after the grant returned ({held} still held, this grant is {})",
                self.extra
            );
            self.events.lock().unwrap().push("store closed");
        }
    }

    /// `HeldStore` drops the database and then returns the grant.
    #[test]
    fn the_store_closes_before_the_grant_returns() {
        let pool = TableCachePool::new();
        let grant = pool.claim(SPARQL_STORE_TABLE_CACHE_CEILING, Some(65_536));
        let extra = grant.extra;
        assert!(extra > 0, "the ceiling takes extras from a 65536 limit");
        let events = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
        let hook_events = std::sync::Arc::clone(&events);
        let _guard = super::set_grant_drop_hook(move || {
            hook_events.lock().unwrap().push("grant returned");
        });
        drop(super::HeldStore::new(
            RecordClose {
                events: std::sync::Arc::clone(&events),
                pool: std::sync::Arc::clone(&pool),
                extra,
            },
            grant,
        ));
        assert_eq!(
            events.lock().unwrap().as_slice(),
            ["store closed", "grant returned"]
        );
        assert_eq!(pool.extras.load(std::sync::atomic::Ordering::Acquire), 0);
    }

    /// A second store, at another path, claims while the first is inside its
    /// close. The pool can fund exactly one ceiling. The claim made while the
    /// first database is still open sees that ceiling still taken; a claim
    /// after the drop gets the full share back.
    #[test]
    fn a_claim_while_the_store_is_closing_sees_the_pool_still_taken() {
        let ceiling_extra =
            u64::from(SPARQL_STORE_TABLE_CACHE_CEILING - SPARQL_STORE_MAX_OPEN_FILES);
        // `reserve = max(limit/2, 8192)`, so `8192 + one ceiling` leaves a pool
        // of exactly that ceiling while `limit/2` stays under the reserve floor.
        let limit = Some(super::TABLE_CACHE_NON_STORE_RESERVE + ceiling_extra);
        assert!(
            ceiling_extra <= super::TABLE_CACHE_NON_STORE_RESERVE,
            "half of this limit must stay under the reserve, or the pool funds more than one ceiling"
        );
        assert_eq!(table_cache_extra_pool(limit), ceiling_extra);
        let pool = TableCachePool::new();
        let grant = pool.claim(SPARQL_STORE_TABLE_CACHE_CEILING, limit);
        assert_eq!(grant.allowance(), SPARQL_STORE_TABLE_CACHE_CEILING);
        let during = std::sync::Arc::new(std::sync::atomic::AtomicU32::new(u32::MAX));
        let during_probe = std::sync::Arc::clone(&during);
        let pool_probe = std::sync::Arc::clone(&pool);

        struct ClaimWhileOpen {
            pool: std::sync::Arc<TableCachePool>,
            limit: Option<u64>,
            during: std::sync::Arc<std::sync::atomic::AtomicU32>,
        }

        impl Drop for ClaimWhileOpen {
            fn drop(&mut self) {
                // The files are still open until this drop returns. A store at
                // another path claims now.
                let claim = self
                    .pool
                    .claim(SPARQL_STORE_TABLE_CACHE_CEILING, self.limit);
                self.during
                    .store(claim.allowance(), std::sync::atomic::Ordering::Relaxed);
            }
        }

        drop(super::HeldStore::new(
            ClaimWhileOpen {
                pool: pool_probe,
                limit,
                during: during_probe,
            },
            grant,
        ));
        assert_eq!(
            during.load(std::sync::atomic::Ordering::Relaxed),
            SPARQL_STORE_MAX_OPEN_FILES,
            "a claim while the first store is still closing sees the ceiling still taken"
        );
        let after = pool.claim(SPARQL_STORE_TABLE_CACHE_CEILING, limit);
        assert_eq!(
            after.allowance(),
            SPARQL_STORE_TABLE_CACHE_CEILING,
            "after the drop the full share is back"
        );
    }

    /// A grant that already holds an extra widens against the pool with its own extra
    /// counted as free, as an open would: a pool of exactly one ceiling funds the full
    /// ceiling for a store that holds part of it.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn a_grant_widens_with_its_own_extra_counted_as_free() {
        let ceiling_extra =
            u64::from(SPARQL_STORE_TABLE_CACHE_CEILING - SPARQL_STORE_MAX_OPEN_FILES);
        let limit = Some(super::TABLE_CACHE_NON_STORE_RESERVE + ceiling_extra);
        assert_eq!(table_cache_extra_pool(limit), ceiling_extra);
        let pool = TableCachePool::new();
        let mut grant = pool.claim(1000, limit);
        assert_eq!(grant.allowance(), 1000);

        assert!(grant.widen(SPARQL_STORE_TABLE_CACHE_CEILING, limit));
        assert_eq!(grant.allowance(), SPARQL_STORE_TABLE_CACHE_CEILING);
        assert_eq!(
            pool.extras.load(std::sync::atomic::Ordering::Acquire),
            ceiling_extra
        );
        assert!(!grant.widen(SPARQL_STORE_TABLE_CACHE_CEILING, limit));
        drop(grant);
        assert_eq!(pool.extras.load(std::sync::atomic::Ordering::Acquire), 0);
    }

    /// A store opened at the floor, whose directory then holds more SST files than the
    /// floor covers, gets the table cache that an open would give it now. The swap
    /// returns the old grant, so the pool holds only the new extra. A second call with
    /// no new files changes nothing.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn new_sst_files_widen_the_table_cache_of_the_open_store() {
        use oxigraph::model::{GraphName, NamedNode, Quad};
        use oxigraph::store::{Store, StoreOptions};

        let dir = tempfile::tempdir().unwrap();
        let pool = TableCachePool::new();
        let limit = Some(65_536);
        let grant = pool.claim(super::table_cache_files(0), limit);
        assert_eq!(grant.allowance(), SPARQL_STORE_MAX_OPEN_FILES);
        let store = Store::open_with_options(
            dir.path(),
            StoreOptions::default().with_max_open_files(grant.allowance()),
        )
        .unwrap();
        let held = super::HeldStore::new(store, grant);
        let subjects: Vec<NamedNode> = (0..64)
            .map(|i| NamedNode::new(format!("urn:s:{i}")).unwrap())
            .collect();
        let mut loader = held.bulk_loader();
        loader
            .load_quads(subjects.iter().map(|s| {
                Quad::new(
                    s.clone(),
                    NamedNode::new("urn:p").unwrap(),
                    NamedNode::new("urn:o").unwrap(),
                    GraphName::DefaultGraph,
                )
            }))
            .unwrap();
        loader.commit().unwrap();
        // RocksDB compacts small loads, so a test cannot cheaply reach 200 real SSTs.
        // Names RocksDB does not parse as its own table files (`000123.sst`): the
        // counter still sees the `.sst` suffix, as in `sparql_store_fd_tests`.
        for i in 0..200 {
            std::fs::write(dir.path().join(format!("extra-{i}.sst")), b"").unwrap();
        }

        let derived = table_cache_files(super::sst_file_count(dir.path()).unwrap());
        assert!(derived > SPARQL_STORE_MAX_OPEN_FILES);
        assert_eq!(held.widen_table_cache(dir.path(), limit).unwrap(), derived);
        assert_eq!(
            pool.extras.load(std::sync::atomic::Ordering::Acquire),
            u64::from(derived - SPARQL_STORE_MAX_OPEN_FILES)
        );
        let options = std::fs::read_dir(dir.path())
            .unwrap()
            .filter_map(|entry| {
                let path = entry.unwrap().path();
                let name = path.file_name()?.to_string_lossy().into_owned();
                name.starts_with("OPTIONS-")
                    .then(|| std::fs::read_to_string(path).unwrap())
            })
            .collect::<Vec<_>>();
        assert!(
            options
                .iter()
                .any(|o| o.contains(&format!("max_open_files={derived}"))),
            "RocksDB holds the wider limit"
        );

        assert_eq!(held.widen_table_cache(dir.path(), limit).unwrap(), derived);
        assert_eq!(
            pool.extras.load(std::sync::atomic::Ordering::Acquire),
            u64::from(derived - SPARQL_STORE_MAX_OPEN_FILES)
        );
        for subject in &subjects {
            assert!(held
                .quads_for_pattern(Some(subject.as_ref().into()), None, None, None)
                .next()
                .is_some());
        }
    }

    /// RocksDB resizes the table cache before it writes the OPTIONS file. A read-only
    /// store directory makes that write fail after the resize, so the call errors with
    /// the wider cache in force: the pool must still count the wider grant.
    #[cfg(unix)]
    #[test]
    fn a_failed_options_write_keeps_the_wider_grant() {
        use oxigraph::store::{Store, StoreOptions};
        use std::os::unix::fs::PermissionsExt;

        // SAFETY: geteuid has no preconditions.
        assert_ne!(
            unsafe { libc::geteuid() },
            0,
            "run this test as a non-root user: root writes a read-only directory"
        );
        let dir = tempfile::tempdir().unwrap();
        let pool = TableCachePool::new();
        let limit = Some(65_536);
        let grant = pool.claim(super::table_cache_files(0), limit);
        let store = Store::open_with_options(
            dir.path(),
            StoreOptions::default().with_max_open_files(grant.allowance()),
        )
        .unwrap();
        let held = super::HeldStore::new(store, grant);
        for i in 0..200 {
            std::fs::write(dir.path().join(format!("extra-{i}.sst")), b"").unwrap();
        }
        let derived = table_cache_files(super::sst_file_count(dir.path()).unwrap());
        assert!(derived > SPARQL_STORE_MAX_OPEN_FILES);

        let set_mode = |mode| {
            std::fs::set_permissions(dir.path(), std::fs::Permissions::from_mode(mode)).unwrap()
        };
        set_mode(0o555);
        let result = held.widen_table_cache(dir.path(), limit);
        set_mode(0o755);

        assert!(
            result.is_err(),
            "the OPTIONS write fails in a read-only directory"
        );
        assert_eq!(
            held.grant.lock().unwrap().allowance(),
            derived,
            "the store keeps the wider grant"
        );
        assert_eq!(
            pool.extras.load(std::sync::atomic::Ordering::Acquire),
            u64::from(derived - SPARQL_STORE_MAX_OPEN_FILES),
            "the pool counts the wider grant"
        );
    }
}

#[cfg(all(test, target_os = "linux"))]
#[path = "sparql_store_fd_tests.rs"]
mod fd_tests;

#[cfg(test)]
#[path = "sparql_store_routing_tests.rs"]
mod routing_tests;

#[cfg(test)]
mod expression_data_tests {
    use super::{expression_data_fn, RDF_JSON};
    use oxigraph::model::{Literal, NamedNode, Term};

    fn data_of(term: Term) -> String {
        match expression_data_fn(&[term]) {
            Some(Term::Literal(l)) => l.value().to_string(),
            other => panic!("expected a literal, got {other:?}"),
        }
    }

    #[test]
    fn a_signed_expression_gives_only_its_data_not_the_author() {
        // A mention query that matches on the data never wakes on the author DID
        // that sits beside the content (the self-wake path).
        let envelope =
            r#"{"author":"did:key:zAgentDID","timestamp":"t","data":"weekly harvest report"}"#;
        let term = Literal::new_typed_literal(envelope, NamedNode::new_unchecked(RDF_JSON));
        let out = data_of(term.into());
        assert_eq!(out, "weekly harvest report");
        assert!(!out.contains("zAgentDID"), "{out}");
    }

    #[test]
    fn other_json_and_typed_literals_give_their_lexical_form() {
        let json = Literal::new_typed_literal(r#"{"a":1}"#, NamedNode::new_unchecked(RDF_JSON));
        assert_eq!(data_of(json.into()), r#"{"a":1}"#);
        let n = Literal::new_typed_literal(
            "42",
            NamedNode::new_unchecked("http://www.w3.org/2001/XMLSchema#integer"),
        );
        assert_eq!(data_of(n.into()), "42");
        assert_eq!(
            data_of(Literal::new_simple_literal("hello world").into()),
            "hello world"
        );
    }

    /// Each wire form is stored as the matching standard datatype and reads back as it was.
    #[test]
    fn a_target_is_stored_with_its_standard_datatype() {
        use super::{storage_term_to_target_string, target_to_storage_term};
        let datatype = |target: &str| match target_to_storage_term(target) {
            Term::Literal(l) => l.datatype().as_str().to_string(),
            other => panic!("not a literal: {other:?}"),
        };
        let xsd = "http://www.w3.org/2001/XMLSchema#";
        assert_eq!(datatype("literal:string:hi"), format!("{xsd}string"));
        assert_eq!(datatype("literal:number:42"), format!("{xsd}integer"));
        assert_eq!(datatype("literal:number:3.5"), format!("{xsd}decimal"));
        assert_eq!(datatype("literal:number:1e3"), format!("{xsd}double"));
        assert_eq!(datatype("literal:boolean:true"), format!("{xsd}boolean"));
        assert_eq!(datatype("literal:json:%7B%22a%22%3A1%7D"), RDF_JSON);
        for target in [
            "literal:number:1e3",
            "literal:number:3.5",
            "literal:json:%7B%22a%22%3A1%7D",
        ] {
            assert_eq!(
                storage_term_to_target_string(&target_to_storage_term(target)),
                target
            );
        }
    }

    #[test]
    fn a_node_passes_through() {
        let node: Term = NamedNode::new_unchecked("ad4m://x").into();
        assert_eq!(expression_data_fn(&[node.clone()]), Some(node));
    }
}
