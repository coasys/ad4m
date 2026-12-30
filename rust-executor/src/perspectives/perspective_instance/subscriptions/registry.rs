//! The live queries of a perspective and what each one reads.
//!
//! A committed write is matched against the read patterns of every query
//! ([`Registry::wake`]). A match makes the query due [`DEBOUNCE`] later, so the
//! links of one save are read together; later writes do not push the time out.

use std::collections::{BTreeSet, HashMap, HashSet};
use std::iter::Peekable;
use std::sync::Arc;
use std::time::Duration;

use anyhow::Error as AnyError;
use sparql_reads::{ReadIndex, ReadPattern, ReadSet};

use crate::perspectives::model_query::{ModelQueryInput, QueryClasses};
use crate::perspectives::sparql_store::reads::Written;
use crate::perspectives::sparql_store::SparqlStore;
use crate::rt::time::TimerInstant as Instant;

/// How long after the first matching write a live query runs again.
pub(crate) const DEBOUNCE: Duration = Duration::from_millis(100);

/// The most writes kept to match against the reads a running model query does
/// not know yet. Past it the query runs again whatever they are.
const MAX_DURING_RUN: usize = 1_000;

/// What a live query evaluates.
#[derive(Clone)]
pub(super) enum Target {
    /// A `SELECT` or `ASK`.
    Rows(Arc<str>),
    /// A `CONSTRUCT` or `DESCRIBE`.
    Graph(Arc<str>),
    /// A `CONSTRUCT` that copies the dataset (`local`: the viewer's `Local`
    /// links alone). A write changes its result without a run of the query.
    Copy { query: Arc<str>, local: bool },
    Model {
        classes: QueryClasses,
        query: Arc<ModelQueryInput>,
    },
}

impl Target {
    pub(super) fn is_model(&self) -> bool {
        matches!(self, Target::Model { .. })
    }

    /// Queries with one key and one viewer have one result.
    pub(super) fn evaluation_key(&self) -> String {
        match self {
            Target::Rows(query) | Target::Graph(query) | Target::Copy { query, .. } => {
                format!("sparql\0{query}")
            }
            Target::Model { classes, query } => {
                format!("model\0{classes:?}\0{}", serde_json::json!(**query))
            }
        }
    }
}

/// The result of a live query, as its subscriber holds it.
#[derive(Clone, PartialEq)]
pub(super) enum Held {
    /// No result yet.
    Nothing,
    /// A `SELECT`, `ASK` or model result, as JSON.
    Text(String),
    /// A result graph: the JSON of each triple.
    Triples(BTreeSet<String>),
    /// A dataset copy, which the subscriber alone holds.
    Copy,
}

impl Held {
    pub(super) fn bytes(&self) -> usize {
        match self {
            Held::Nothing | Held::Copy => 0,
            Held::Text(text) => text.len(),
            Held::Triples(triples) => triples.iter().map(String::len).sum(),
        }
    }
}

/// The rows or triples of a result, read as they are sent.
pub(super) type Items = Box<dyn Iterator<Item = Result<serde_json::Value, AnyError>> + Send>;

/// The rest of a result that is sent in parts, as it was at `revision`.
pub(super) struct Parts {
    pub(super) revision: u64,
    /// How many items the parts so far carried: where the next one starts.
    pub(super) sent: u64,
    pub(super) items: Peekable<Items>,
}

pub(super) struct SubscribedQuery {
    pub(super) target: Target,
    pub(super) held: Held,
    /// Number of updates sent so far; 0 = the subscribe reply.
    pub(super) revision: u64,
    /// The RPC connection (`RequestContext::connection_id`) that opened it.
    /// Only that connection receives its updates, and the subscription ends
    /// when that socket closes.
    pub(super) connection: String,
    /// The agent that subscribed: a managed agent's DID, or `None` for the
    /// main agent. Its updates go to that agent's sessions only, and only while
    /// it owns the perspective (`send_delta_update`).
    pub(super) subscriber: Option<String>,
    /// The agent whose view of the perspective the query runs on: the shared
    /// links and the agent's own `Local` links. `None` reads the shared links
    /// alone.
    pub(super) viewer: Option<String>,
    /// The subscriber's `includeUnverified`: `Some(true)` adds the links that are
    /// not admitted to the dataset, `Some(false)` reads the admitted links alone,
    /// and `None` follows `includeUnverifiedByDefault` on every run.
    pub(super) include_unverified: Option<bool>,
    /// Moves when the query is replaced: a run of the old query is dropped.
    pub(super) generation: u64,
    /// The last replacement asked for; an earlier one that finishes later is
    /// dropped.
    pub(super) replacement: u64,
    pub(super) parts: Option<Parts>,
    due: Option<Instant>,
    /// Writes a [`Target::Copy`] has not sent yet. `None`: a change that is not a
    /// link write (an import), or a failed run, left no writes to send.
    pending: Option<Vec<Written>>,
    /// Writes committed while a model query runs, to match against what that
    /// run turns out to read.
    during_run: Option<Vec<Written>>,
}

impl SubscribedQuery {
    pub(super) fn new(
        target: Target,
        connection: String,
        subscriber: Option<String>,
        viewer: Option<String>,
    ) -> Self {
        SubscribedQuery {
            target,
            held: Held::Nothing,
            revision: 0,
            connection,
            subscriber,
            viewer,
            include_unverified: None,
            generation: 0,
            replacement: 0,
            parts: None,
            due: None,
            pending: Some(Vec::new()),
            during_run: None,
        }
    }

    /// Whether the query reads the links that are not admitted too, given the
    /// perspective's `includeUnverifiedByDefault`.
    pub(super) fn widened(&self, default: bool) -> bool {
        self.include_unverified.unwrap_or(default)
    }

    /// The dataset the query reads, as `store` serves it.
    pub(super) fn view(&self, store: &SparqlStore, default: bool) -> SparqlStore {
        let view = store.viewed_as(self.viewer.as_deref());
        if self.widened(default) {
            view.with_unadmitted()
        } else {
            view
        }
    }

    /// Make the query due, unless it is. Returns whether it was not.
    fn arm(&mut self, now: Instant) -> bool {
        let woke = self.due.is_none();
        self.due.get_or_insert(now + DEBOUNCE);
        woke
    }
}

/// One due query, taken to be run.
pub(super) struct Due {
    pub(super) id: String,
    pub(super) generation: u64,
    pub(super) target: Target,
    pub(super) viewer: Option<String>,
    pub(super) include_unverified: Option<bool>,
    /// For a [`Target::Copy`]: the writes to send. `None` runs the query.
    pub(super) writes: Option<Vec<Written>>,
}

#[derive(Default)]
pub(in crate::perspectives::perspective_instance) struct Registry {
    queries: HashMap<String, SubscribedQuery>,
    index: ReadIndex<String>,
}

/// The reads of a query that any write may change.
pub(super) fn open_reads() -> ReadSet {
    let mut reads = ReadSet::default();
    reads.insert(ReadPattern::open());
    reads
}

impl Registry {
    /// Add `query` under `id`. Until its first run says what it reads, it reads
    /// everything.
    pub(super) fn insert(&mut self, id: String, query: SubscribedQuery) {
        self.index.set(&id, &open_reads());
        self.queries.insert(id, query);
    }

    pub(super) fn get(&self, id: &str) -> Option<&SubscribedQuery> {
        self.queries.get(id)
    }

    pub(super) fn get_mut(&mut self, id: &str) -> Option<&mut SubscribedQuery> {
        self.queries.get_mut(id)
    }

    pub(super) fn set_reads(&mut self, id: &str, reads: &ReadSet) {
        if self.queries.contains_key(id) {
            self.index.set(&id.to_string(), reads);
        }
    }

    pub(super) fn remove(&mut self, id: &str) -> bool {
        self.index.remove(&id.to_string());
        self.queries.remove(id).is_some()
    }

    pub(super) fn retain(&mut self, keep: impl Fn(&str, &SubscribedQuery) -> bool) -> usize {
        let gone: Vec<String> = self
            .queries
            .iter()
            .filter(|(id, q)| !keep(id, q))
            .map(|(id, _)| id.clone())
            .collect();
        for id in &gone {
            self.remove(id);
        }
        gone.len()
    }

    pub(in crate::perspectives::perspective_instance) fn len(&self) -> usize {
        self.queries.len()
    }

    pub(super) fn values(&self) -> impl Iterator<Item = &SubscribedQuery> {
        self.queries.values()
    }

    /// Make every query due that reads a quad of `writes`, as its viewer reads
    /// the `store`. Returns whether any is due that was not.
    pub(super) fn wake(&mut self, writes: &[Written], store: &SparqlStore, now: Instant) -> bool {
        let Registry { queries, index } = self;
        let default = store.include_unverified_by_default();
        let mut views: HashMap<(Option<String>, bool), SparqlStore> = HashMap::new();
        for query in queries.values() {
            views
                .entry((query.viewer.clone(), query.widened(default)))
                .or_insert_with(|| query.view(store, default));
        }
        let mut woke = false;
        let mut hit: HashSet<String> = HashSet::new();
        for write in writes {
            for query in queries.values_mut() {
                if !write.seen_by(query.viewer.as_deref()) {
                    continue;
                }
                if let Some(during) = &mut query.during_run {
                    if during.len() < MAX_DURING_RUN {
                        during.push(write.clone());
                    } else {
                        query.during_run = None;
                        woke |= query.arm(now);
                    }
                }
            }
            hit.clear();
            for quad in &write.quads {
                index.affected(
                    quad,
                    |pattern, id| {
                        let Some(query) = queries.get(id) else {
                            return false;
                        };
                        // A query already due runs anyway; a copy needs every
                        // write it reads.
                        (query.due.is_none() || matches!(query.target, Target::Copy { .. }))
                            && write.seen_by(query.viewer.as_deref())
                            && pattern.admits(
                                quad,
                                &views[&(query.viewer.clone(), query.widened(default))],
                            )
                    },
                    &mut hit,
                );
            }
            for id in &hit {
                let Some(query) = queries.get_mut(id) else {
                    continue;
                };
                if let (Target::Copy { .. }, Some(pending)) = (&query.target, &mut query.pending) {
                    pending.push(write.clone());
                }
                woke |= query.arm(now);
            }
        }
        woke
    }

    /// Make every query due that `which` picks, to read its whole result
    /// again: something changed that its reads cannot be matched against.
    /// Returns whether any is due that was not.
    pub(super) fn wake_where(
        &mut self,
        which: impl Fn(&str, &SubscribedQuery) -> bool,
        now: Instant,
    ) -> bool {
        let mut woke = false;
        for (id, query) in &mut self.queries {
            if which(id, query) {
                query.pending = None;
                woke |= query.arm(now);
            }
        }
        woke
    }

    /// When the first due query is due.
    pub(super) fn next_due(&self) -> Option<Instant> {
        self.queries.values().filter_map(|q| q.due).min()
    }

    /// Take the queries due at `now`.
    pub(super) fn take_due(&mut self, now: Instant) -> Vec<Due> {
        let mut due = Vec::new();
        for (id, query) in &mut self.queries {
            if query.due.is_none_or(|at| at > now) {
                continue;
            }
            query.due = None;
            let writes = query.pending.replace(Vec::new());
            if query.target.is_model() {
                query.during_run = Some(Vec::new());
            }
            due.push(Due {
                id: id.clone(),
                generation: query.generation,
                target: query.target.clone(),
                viewer: query.viewer.clone(),
                include_unverified: query.include_unverified,
                writes: writes.filter(|_| matches!(query.target, Target::Copy { .. })),
            });
        }
        due
    }

    /// The run of `id` read `reads`. A write that landed meanwhile and that
    /// they cover makes it due again.
    pub(super) fn ran(&mut self, id: &str, reads: &ReadSet, store: &SparqlStore, now: Instant) {
        let Some(query) = self.queries.get_mut(id) else {
            return;
        };
        if let Some(during) = query.during_run.take() {
            let view = query.view(store, store.include_unverified_by_default());
            if during
                .iter()
                .flat_map(|w| &w.quads)
                .any(|quad| reads.matches(quad, &view))
            {
                query.arm(now);
            }
        }
        self.index.set(&id.to_string(), reads);
    }

    /// The run of `id` failed: the next write runs it again, whatever it is.
    pub(super) fn failed(&mut self, id: &str) {
        let Some(query) = self.queries.get_mut(id) else {
            return;
        };
        query.during_run = None;
        query.pending = None;
        self.index.set(&id.to_string(), &open_reads());
    }
}
