# perspectives/ — agent guide

A Perspective = one local graph of links (+ optional neighbourhood sync). This
module owns the registry, the instance type, storage, and everything that queries
or writes the graph. Split plan: spec items 3, 7, 8.

## Files

| File | Role |
|---|---|
| `mod.rs` | Global registry `PERSPECTIVES` (uuid → `PerspectiveInstance`), `add/update/remove_perspective`, `get_perspective(uuid)`, `all_perspectives()`, link-language signal routing (`handle_*_from_link_language`), telepresence publish, import/export |
| `perspective_instance.rs` (7.6k) | **The** instance: link CRUD + batches, neighbourhood sync/commit loops, SDNA/SHACL registration, subject create/update/read, `execute_commands`, query subscriptions, notifications, telepresence signals, Prolog facade, auto-processor tick. One `impl`; being split into `perspective_instance/` |
| `sparql_store/` | `facts.rs`: the typed terms of the facts on a link's reifier (author IRI, `xsd:dateTime`, `xsd:boolean`, `wireTimestamp`). `type_index.rs`: the derived `rdf:type` graphs and each member's `since` of a class (the one time the scope index and the compiled creation-time order both use). `current.rs`: the derived current-value graphs and the rule that selects a value (`supersedes`, also used by `model_query/rows.rs`). Both derived graphs change in the same transaction as the links; after a bulk import `type_index::rebuild_committed` rebuilds them and the scope index (shared and private stores, admitted and wide view, one `derive` path) from the committed store in parallel chunks, one transaction per chunk, and `types_dirty` stays set until it commits; a shape change without an import uses the transactional `rebuild`. `private.rs`: `PrivateStores`, one store per agent for its `Local` links under `{perspective}/private/{agent-key}/sparql_store` (opened on the agent's first Local write); `overlay.rs`: the dataset a read runs on, shared plus the viewer's private store. `SparqlStore::view_for(did)` is a caller's handle, `shared_only()` the background readers' and the link language's. `write_link`, `apply_diff` and the file import route by status: Shared to the shared store, Local to the private store of the agent that stores it (`local_owner`: the handle's viewer, whoever signed the link; with no viewer the signer if it is an agent of this executor, else the main agent); a removal or update acts in the shared store and that private store. A reader made for a caller goes through `PerspectiveInstance::for_caller`; an instance without a viewer reads the shared store only. No query reaches `ad4m://graph/unadmitted` by name: only a `with_unadmitted` handle reads those links, as part of the default graph |
| `sparql_store.rs` | Per-perspective oxigraph store. Links stored as reified triples. `add_link/remove_link`, `query_links`, `query_terms` (read-only SPARQL from callers: each binding a typed term, `sparql_store/terms.rs`), `query` / `query_arbitrary` (the executor's own readers: each binding as text), custom SPARQL fns (`expression_data`, `strip_html`), named-graph → reifier migration |
| `types/prefixes.rs` | (in `src/types/`) The prefix table. Write entry points expand link terms before they sign; every SPARQL parser and evaluator declares the prefixes. Use `prefixes::sparql_parser()`, not `SparqlParser::new()` |
| `write_log.rs` | The store's log of recent writes by generation: the links each one only added, or `Other` (`SparqlStore::additions_since`) |
| `model_query/` | Typed queries over SHACL shapes. `types.rs` holds the wire type `ModelQueryInput`: the RPC parameter and what every Rust caller builds, strict at every level (`deny_unknown_fields`), generated to TypeScript. `shape.rs` loads `ModelShape` from SHACL triples → `lower.rs` makes the read (`ir.rs`, `read_shape.rs`) → `compile/` makes one SPARQL query (page sub-select, a `LATERAL` branch for the fields, each include to any depth, each count) → `rows.rs` makes the instances. `read.rs` runs it (`read_model`; `union.rs`: `read_union`) and adds the queries that one cannot express; `late.rs` filters, sorts and pages in Rust only for values that a Language resolves. A getter is a `LATERAL` subquery of the compiled query (`getter_query.rs`). `mod.rs` has the pipeline diagram. A query reads the dataset that `SparqlStore::for_query` builds from its `linkStatus`: the default graph holds admitted links only (a link that is not `valid` lives in `ad4m://graph/unadmitted`), and a `local` property reads `GRAPH <ad4m://graph/local>`. No pattern tests `proofValid` or the status. The page and total sub-selects are answered from `scope_index/` by `sparql_store/ordered.rs` when their algebra is one the index answers exactly (its module docs list the shapes); `ordered_index_tests.rs` and `ordered_compiled_tests.rs` check the answers equal plain SPARQL |
| `scope_index/` | Ordered lists in the store's auxiliary key space (coasys/oxigraph#1), written in the same transaction as the quads (`SparqlStore::commit_indexed`; the type index's `refresh` and `rebuild` keep the class lists). Scopes: the members of a class (the members of the [type index](../../../mental-models/perspectives/querying/type-index.md)), a class under one parent, and the links of one `(source, predicate)`. `mod.rs`: keys (`E` entry, `R` member record, `C` counter, `V` version and rules fingerprint), `Scope`, `ScopeReader`, `parse_time_ns`. `writer.rs`: `Upkeep`, `Record`. `links.rs`: the link scope. `compact.rs`: head-removal tracking. The index is ready (`ScopeIndex::is_ready`) except while a bulk import loads; a new or empty index is filled by one `type_index::rebuild` transaction, or after a bulk import by `type_index::rebuild_committed` in chunks (`SparqlStore::set_type_rules`, which skips the rebuild when the store was built from these rules and the index is ready). `sparql_store/ordered.rs` recognises, in the algebra of a `SELECT` or `CONSTRUCT`, the page of a class (alone or under a parent), the links of a source and predicate by time, and the counts of both; `sparql_store/ordered_rewrite.rs` writes the index's answer into the algebra (a page of links is evaluated from the candidates out, under `LATERAL`, or Oxigraph's planner reads the whole list); `sparql_store/candidates.rs` reads the lists of the shared and private stores and merges them. `SparqlStore::run_query` calls it for raw SPARQL and model queries alike. The web executor uses the index too: no write of it needs a thread, and a compaction that cannot start one is skipped |
| `shacl_parser.rs` | Writer side: a class's links (`shape_links`; `parse_shacl_to_links` from JSON), which links on a class node are its own (`is_own_link`), links → shape (`shape_from_links`), `canonical_json`; flow JSON ↔ links (`parse_flow_to_links`, `parse_flow_from_links`). Types `SHACLShape`, `SHACLFlow`, `AD4MAction` |
| `perspective_instance/shapes.rs` | Class registration: `register_shapes` (all-unchanged fast path over the cached registry link sets, otherwise a diff under `sdna_change_mutex`) and `shapes` / `class_names` over the cached registry |
| `instances/` | Validated instance writes (create, update, remove, collection items) against a class's SHACL shape: the shared core of the MCP `instance_*` tools and the `perspective.mutate` RPC method. See `instances/AGENTS.md` |
| `subject_classes_of.rs` | Which classes a URI is an instance of: the membership rule of a class (`membership_triples`, `class_rules`) and the reads of the type index (`sparql_store/type_index.rs`) |
| `sdna.rs` | Prolog fact generation from links. Only used when Prolog mode ≠ Disabled |
| `flow_classes.rs`, `flow_evaluator.rs`, `flow_spawn.rs`, `flow_semantic_check.rs`, `flow_context/` | SHACLFlow state machines: hard-wired classes, deterministic transition evaluation, spawn candidates, LLM flow context. Moving to `agentic/` (spec item 7) |
| `interpretation/` | LLM interpretation: text → typed subjects. `run.rs` orchestrates, `prompt.rs`, `parse.rs`, `dedup.rs`, `graph/{read,write}.rs`, `overlay/` (provenance + human accept). Depends on `ai_service::harness` |
| `agent_session.rs` | `perspective.runAgent`: a conversation with a model in one perspective over the static MCP tools in `SESSION_READS`, plus the writes the caller names from `SESSION_WRITES`. Both lists are explicit and perspective-scoped (a tool joins only by being added there), and `perspective_id` is forced. Same harness as interpretation, neutral prompt. Tests with a scripted model in `agent_session_tests.rs` |
| `auto_processor/` | Runs interpretation automatically over neighbourhood conversations: `config.rs`, `watcher.rs` (debounce/batch), `cursor.rs`, `claim.rs` (multi-agent claim), `events.rs` (pubsub step signals), `delta_read.rs` (a scope query's read of what added links gain it) |
| `ordering/` | CRDT ordering for `@HasMany`. Parsed into `ModelShape.ordering` but **not wired** into hydration/writes yet (spec D2) |
| `hardwired_class.rs` | Registration of hard-wired subject classes (used by flows and overlay) |
| `migration.rs` | rusqlite → SPARQL link migration and other one-shot data migrations |
| `memory_diagnostics.rs` | Periodic memory stats |
| `utils.rs` | Misnamed: Prolog `Term` → JSON marshalling only. Moving to `prolog_service/term_json.rs` (spec item 1) |
| `*_e2e.rs`, `interpretation_test_support.rs` | Real-LLM e2e tests and their scaffolding. Not `#[ignore]`d yet |

## Invariants

- Handle reads use `persisted.load()` (shared immutable value) or `persisted.snapshot()`
  (owned clone), never the writer mutex. Keep related fields on one snapshot. Handle writes
  use `persisted.update(...)`: its synchronous closure serializes mutations and ordered DB/cache
  writes. Lock order: `batch_store` → handle writer. `prolog_update_mutex` write is held across
  `PrologService` awaits on purpose.
- Every link write goes: persist to `SparqlStore` → Prolog facts (no-op when disabled) →
  typed event (`Topic::LinkAdded/LinkRemoved/LinkUpdated`, one event to all owners via
  `publish_to_owners`, the main agent if unowned) → commit to
  link language if `LinkStatus::Shared`. Use the same sequence; a helper `apply_diff` is planned.
  The persist step (`persist_link_diff`) writes the whole diff in one store transaction
  (`SparqlStore::apply_diff`); a write the store refuses fails the call with nothing written,
  and the later steps do not run. A peer's diff goes through `ingest::persist_remote_diff`
  instead, which writes link by link and publishes only the links it wrote.
- `SparqlStore::reload` clears and rewrites
  the links, with the type index and the scope index, in one transaction under the writer lock
  (the receipts stay): a read in one SPARQL
  query or one store call never sees the store empty or half written, and a failed reload leaves
  the old contents. A read of several store calls (`for_each_matched_link`: a triple scan, then a
  reifier scan per triple) takes a snapshot per call and can see both sides, as with any write.
- SHACL triples are the source of truth for shapes. A class is its target class IRI; the name
  index is two links on it: `http://www.w3.org/1999/02/22-rdf-syntax-ns#type ad4m://SubjectClass` and `ad4m://shape <shape URI>`.
  Links from older versions (`ad4m://has_subject_class`, `ad4m://sdna`, `ad4m://has_shacl`,
  `ad4m://shacl_shape_uri`) are not read and not written. `shape_cache` is keyed by the key
  the caller passed (a target class IRI or a name); it and the registry are cleared whole
  (`clear_shape_cache`) by every store write that touches a shape own link (`touches_shape`).
  The clear sits in the write itself (`write_link_diff`, and `persist_remote_diff` for synced
  diffs), right after the store write and before it returns, with no await in between: a caller
  cancelled after the write cannot leave the link stored and the cache stale. No caller clears
  after its write (`register_shapes`, `import_perspective`, the publish path); a reload that
  rebuilds the store clears too. So an IRI key and a name key never hold a stale or crossed shape.
  The clear also gives the store the type rules (`refresh_type_index`), which it holds in memory
  only (what it built from them is stored; see "Built-from fingerprint" below). A start-up that keeps the stored data calls it itself (`initialize_from_db`), after the
  sweep and the migrations and before the perspective is registered.
  `get_shape(class)` → `Arc<ModelShape>`, `class` a target class IRI or a name.
- A shape holds no link-write program: the executor derives the links from its declarations
  (`perspective_instance/derived_writes.rs`). A create writes each flag (`sh:hasValue` with
  `sh:minCount` 1) and each default (`sh:defaultValue`; left out when the caller gives that
  writable property a value), a set replaces a property's link or a collection's members, and a
  delete removes the links on every declared predicate that is not a reverse relation. The only
  action a shape may hold is `interact` (alias `call`: a language interaction); registration
  refuses any other (`refuse_write_programs`).
- An action link (`ad4m://constructor` and `ad4m://destructor` on the shape, `ad4m://setter`,
  `ad4m://adder` and `ad4m://remover` on a property shape) targets a literal that holds a JSON
  array of `interact` `Command`s (read by `parse_actions_from_literal`): `action`, `source`,
  `predicate`, `target`, optional `local`. A declared list takes the place of the derived write:
  no link is derived for that operation. `execute_commands` puts the instance address in
  place of `this` and each parameter's value in place of its name (`value`).
  They run through `interaction_commands.rs` as the writer; a write that can
  invoke one needs the caller's `expression:update` capability, required at the API boundary
  (`perspective.mutate`, the MCP write tools) when `write_runs_interactions` says the write
  reaches an `interact` command — executor-internal writes are never refused. Constructor
  interactions return the new instance URL. Caller-owned batches refuse them.
- `register_shapes` compares the own links a shape gives with the own links stored, as
  triples. Equal sets write nothing (`unchanged`); otherwise one Shared diff adds what is
  missing and removes every copy of each stale own link. Copies of an expected triple stay
  (two peers that registered the same shape agree); links other apps put on the class, shape
  or property nodes stay. It answers once the registry and the shape cache hold the new shape.
  The registry caches each class's own-link triple set beside its `ShapeSummary`
  (`abstract_cache.own_links`, same generation, lifetime and clearing): an
  all-unchanged call answers from those sets before `sdna_change_mutex`, with only the
  shape-URI holder check left to run, so registering on every start is cheap. The
  comparison is of the stored triples, never a shape hash — a stale `ad4m://shape` link
  changes the set where `shape_from_links` still parses the least URI to the same shape.
  The answer can come from the state just before a concurrent write commits, as a
  slow-path call that took the mutex first could.
- A class is addressed by its target class IRI; the SDK sends it on every call. Many classes
  may share a name (`class_name_of`, the IRI's local name): `we://Topic` and `flux://Topic`
  coexist. `model_query::shape::find_class` matches an IRI exactly; a bare name (MCP tools,
  old callers) reads the least target class IRI of that name. A class with two `ad4m://shape`
  links reads the least shape URI (`shacl_parser::current_shape_uri`), in the registry and
  in `load_shape` alike. `register_shapes` refuses, writing nothing, one target class twice
  in one call, a shape URI another class holds, and a shape URI not ending in `{Name}Shape`.
  A relation resolves through `ShapeRelation::target_class` (the class owning its
  `sh:class` shape), the name only when that shape is not stored.
- Every answer names a class by IRI: `RegisterResult`, `__subjectClass`/`__subjectClasses`
  (polymorphic hydration, unions, abstract reads; a union asked by name echoes the name as
  `__subjectClass`), `abstract_classes::Resolution` (classes, views) and its aliases, the
  containment edges, stored auto-processor `interpretation_classes` and signed flow
  `OutputRef`s (resolved by `get_shape` before storing/signing; a class not registered yet is
  kept as given). Abstract reads walk `concrete_subject_classes` and writes intersect
  `indexed_class_iris_of` with the resolution, so two classes of one name read and write
  apart. MCP `describe_perspective` and the CLI list `class_keys` (the name, the IRI when
  shared); the per-class MCP tools are named by `class_names`, so a shared name gets tools
  for its least IRI only. `subject_classes_of` (the `subjectClassesOf` RPC, and flow spawn
  matching a flow's `inputTypes`) still answers names; `indexed_class_iris_of` the IRIs.
  Both read the type index. `subject_classes_of_with_pending` applies the rule to staged links.
- The executor's own paths address the six hard-wired classes by IRI (`ad4m://FlowInstance`,
  `flow_classes::FLOW_INSTANCE_CLASS` and the like), so an app's `app://FlowInstance` is
  stored beside them and never read in their place.
- Hard-wired classes (`hardwired_class::ensure_subject_classes`) are upgrade-only: written when
  missing or when the stored shape lacks the newest path / declares a removed one
  (`HardwiredClass`), never over a newer stored shape. Only the executor registers them:
  `create_subject_raw` registers one not stored yet before its first instance
  (`hardwired_class::ensure_before_write`), and a model query of one not stored yet reads as
  empty without waiting or writing. A stored revision of it (an app's `@Model` copy, a
  newer executor's) is used as it is. The SDK's `@Model` copies (`FlowModels.ts`,
  `InterpretationModels.ts`) read them and are never registered by the SDK.
- `get_subject_data` currently routes through Prolog and, while Prolog is disabled, returns only
  `author`/`timestamp` with no other properties. Migrating it to `model_query` is planned (spec
  item 1). Prefer `model_query` for reads.
- `commit`: holds `commit_order` from its pending-queue check until the diff is sent or queued,
  so a commit whose language call fails is queued ahead of every later one. It sends directly
  only a diff of at most `MAX_COMMIT_BYTES` (or one link, `split_off_commit_batch` returns `None`);
  a larger diff is queued at once, and the queue splits it. The immediate-commit
  counter has its own short lock: `set_immediate_commits` never waits for a language call.
- `pending_diffs_loop`: a failed `commit_pending_diffs` is logged at warn and retried after
  100 ms doubling to 30 s, reset on success (tests: `perspective_instance_pending_diffs_tests.rs`).
  A tick reads only row ids (`pending_diff_ids`), and `get_pending_diffs_by_size` picks the rows
  by their stored length, so a commit parses only the rows it sends, not the whole queue.
  A batch is one diff, and a receiver applies its removals before its additions, so the rows are
  never concatenated: `merge_pending_diffs` (db.rs) keeps only the last operation on each link
  expression (`link_identity`: author, timestamp, source, target, and the predicate normalised
  as the store keeps it, `Some("")` = `None`) in queue order, a row's removals before its
  additions. A later removal drops the earlier addition and stays; a later addition drops the
  earlier removal; a repeated `+x` or `-x` is sent once.
  One commit per batch still.
  When a batch of several diffs fails, the oldest diff is sent alone, then the rest, merged from
  the rest's own rows (`get_pending_diffs_among`). A row the size cap selects alone (above
  `MAX_COMMIT_BYTES`, or too large to go with the next) that fails is sent once more, then
  followed by the next row alone (`send_pending_row`, a batch of it when it is above the cap
  too). A failed database write after the language accepted is not a failure of the row: the
  tick stops there. The older row is parked before the next row's checkpoint (`checkpoint_pending_row`). A diff that
  fails while the language accepts the rest or the next row is parked: its `perspective_diff` row stays with
  `is_pending = 0` (`Ad4mDb::park_pending_diffs`; the export lists it), logged at
  error level by row id (its links stay local). The failure may have been transient, so the row
  is kept, but it is never sent again after its successors: that would reorder it behind newer diffs.
  Only a refusal parks: when the second failure is an `httpFetch` timeout or network error
  (`is_transport_failure`, matched on the text of js_core/host.js), the tick returns it without
  trying the later rows, so the diff stays first and the loop backs off. A diff that always times
  out therefore holds the queue.
  The fallback sync (`ensure_public_links_are_shared`) skips every unsent addition, queued or
  parked: the queue owns them. `fallback_sync_loop` runs no pass while a row is queued
  (`has_queued_diffs`): a pass then would ask the language about every link sent so far while
  the queue waits for the lock. The commit loop
  holds `share_links_mutex` from its first send of a batch until the clear or the park, so a
  fallback sync runs either before the batch is sent or after it is cleared or parked. The lock
  spans up to three `link_language.commit` calls, and a language commit has no timeout on this
  path: a language whose commit hangs also holds up the fallback pass and the queueing of
  the shared links after a publish (`queue_unsent_shared_links`). Immediate sends from `commit` are
  outside this lock, so a fallback sync can run while an immediate send is in flight and submit
  the same link again.
- The fallback sync asks a language with `perspectiveSyncMissing` (`Capability::PerspectiveMissing`)
  which Shared links it lacks, in calls of `MISSING_BATCH` (500) links, leaving out the queued
  and parked ones (`ask_missing` in `ensure_public_links_are_shared`, `fallback_sync.rs`). A null
  or failed answer to any call commits nothing and returns false. Before the commit it asks
  again about the links it found and commits only those still missing. It never calls
  `current_revision` or `render` then. A language without the capability is compared with its
  whole `render()`. On both paths, a link no longer Shared in the store when the answers are in
  (removed during the asks) is not committed: the link server keeps no tombstone, so a commit
  would bring it back for every member. Nor is a link that a commit queued during the asks: the
  queue sends it.
- The fallback sync never pushes most of the shared set (`fallback_sync.rs`,
  `fallback_push_refused`, over the whole answer, not per call): more than 20 links and more
  than half of the Shared links missing remotely means the language's view of the remote is
  short (a partial or empty mirror), so it logs an error, commits nothing and returns false.
  A language that does not know the remote returns null from `render()` or `missing` (skip).
  Every false return of `ensure_public_links_are_shared` is logged.
- After a publish nothing asks the language which links it lacks: the new room is empty. The
  links made before the neighbourhood existed were never sent, so `attach_link_language`, when
  it finds the state `NeighbourhoodCreationInitiated`, queues every Shared link no queued or
  parked diff holds (`queue_unsent_shared_links`). The pending-diffs loop sends them. That
  state is the persisted record that the links are not queued yet: it stays until the attach
  has queued them, and nothing else moves it out (`update_perspective_state` holds back every
  other state, a failed install and the language's own `Synced` included), so a restart reads
  it again. When the store or the queue fails, the attach retries with the
  `ensure_link_language` backoff (0.5 s, doubling up to 30 s): once the state has moved on,
  `fallback_push_refused` blocks most of the shared set, so a link not queued here is never
  sent. The attach queues before it sets the link language: while a retry waits, the
  pending-diffs loop and the fallback sync (both send only through the language) send no row
  that the retry would queue again. It writes `LinkLanguageInstalledButNotSynced` after it sets
  the language, as callers read that state as "the language is usable". In between, the sync
  loop for a language without `PerspectiveSync` (it writes `Synced` once and stops) skips its
  turn while the state is `NeighbourhoodCreationInitiated`, and runs again on the attach's wake.
  `publish` itself
  sends nothing: the link language attaches later, in the perspective's own task. The queueing
  holds `share_links_mutex` until the rows are written, so a fallback pass never finds the
  links neither sent nor queued.
- The fallback push and the queued rows go in batches of at most `MAX_COMMIT_BYTES`, a larger
  link alone (`crate::db::commit_batches`): no commit and no row holds a large set whole. Each
  batch drops the links the store no longer holds as Shared (`still_shared`, one
  `holds_shared` lookup per link, so the check costs the batch, not the store): a removed link
  sent or queued after its removal comes back for every member. The check and the queue write
  of the queued rows hold `persist_lock` (`queue_still_shared`): a local removal writes the
  store under that lock and queues its removal after it, so it lands before the check (the
  link is dropped) or after the write (its removal is the newest queued operation). The
  fallback reads the queue once more before its first batch; a link queued during its
  commits is sent twice, which the link server takes once.
- Background loops (`nh_sync_loop`, `pending_diffs_loop`, `fallback_sync_loop`,
  `subscribed_queries_loop`, `notification_check_loop`, auto-processor supervisor) exit on
  `is_teardown`; `teardown_background_tasks` must be called on remove.
- Live queries (`perspective_instance/subscriptions/`): a committed link write is matched against
  each query's read set (`record_write` → `wake_subscriptions`, patterns from the `sparql-reads`
  crate, rewritten by `sparql_store/reads.rs`); a match makes the query due `DEBOUNCE` (100 ms)
  later and `subscribed_queries_loop` runs the due ones. A write path that does not go through
  `record_write` must call `wake_subscriptions`, or for a change that is not a link write
  `wake_all_subscriptions` (an import) or `wake_shape_subscriptions` (new shapes), or live queries
  go stale. A dataset copy (`subscriptions/copy.rs`) is never run: it holds no result, and a
  write is sent from the written links alone. A read that the rewrite cannot
  express must stay open (`ReadPattern::open`): a missed wake is a wrong result, an extra one only
  costs a run. A new derived graph needs its arm in `sparql_store/reads.rs`.
- Every model query runs through the runner (`perspective_instance/runner.rs`): a
  `perspective.modelQuery`, a model subscription's first run and its re-check after a write.
  Identical runs in flight share one store run, keyed by the classes, the query text as the
  caller sent it (never normalised: a multi-key `order` ranks by key order, so another key order
  is another query; the SDK sends one text per call), the shape-wait budget,
  `SparqlStore::write_generation` and `shapes_generation` (a shape change alters a result without a link write; a peer diff and a
  local commit both advance the write generation through `note_write`). The run is spawned under
  its own deadline gate and takes one of `RECHECK_SLOTS`, so store reads never block async
  workers; the entry leaves the map when the run settles. A waiter's own gate (deadline, cancel,
  closed socket) ends its wait only; the last waiter to leave stops the run, and a run still
  queued for a slot leaves the queue without running (the permit is acquired against the run's
  cancel token, and the shape wait observes the run's stop). The connection's
  running-query slot is held by the waiter, not the run. The agent is not in the key: a model
  query's result does not depend on who asks (nothing under `model_query/` reads `AgentContext`),
  so two agents' identical queries share one run. A re-check pass groups its subscriptions by
  classes and query (`evaluation_key`), so N identical subscriptions, of any agents, cost one run
  per write. A new way to run a model query must call
  `PerspectiveInstance::run_model_query`, not `model_query_classes_within`. A read made *inside*
  a run (a `producedByFlow` filter reads each output back) already holds a slot and the run's
  stop, so it must not go back through the runner (a second slot deadlocks when every slot is
  held by such runs): it goes through `runner::InRun`, a `RequiresQueryable` that calls
  `model_query_classes_within` with the run's stop. The filter's other reads run under that
  stop too: `flow_valid_outputs_reading` hands it to `load_shacl_flows` and
  `load_flow_receipts`, which read links with `get_links_stopped` and check
  `stop.stopped_err` per flow and per receipt entry, so an abandoned run frees its slot
  instead of finishing a catalogue or receipt-index scan nobody waits on. Receipt verification
  (`valid_outputs`, `produced_by_flow`, `first_produced_at`) takes the stop too and ends at the
  next receipt once it fires, leaving a partial result, so `flow_valid_outputs_reading` returns
  the stop error right after `valid_outputs` instead of a partial list. The carried signers'
  key-index and log reads (`prepare_receipt_signers`) race the stop through `EvalStop::race`
  (polled every 25 ms): a stalled store ends the run at the stop, not when it answers. Callers with no
  eval bound (flow passes, role gates, `flow_valid_outputs`, `mint_flow_receipt`,
  `verify_flow_receipt`) pass `EvalStop::none()`.
- `SparqlStore` bumps a write generation after every committed write (`write_generation`,
  `watch_writes`). The auto-processor watch loop sleeps on it while idle (60 s fallback); a
  write-woken idle tick still waits out the old idle back-off (doubling 0.5 s to 4 s) since the
  last tick that read the store, so writes that add no turn never read more often than the poll
  did. It keeps its config, transcript and cursor reads in `WatcherState` (`TickReads`) while the
  generation is unchanged; the transcript keeps text only for turns that may still be queued
  (consumed or out-of-window turns are id + timestamp), one copy per processor per loop (one loop
  per perspective and per online managed user). After writes that only added links, the tick
  reads only what they add to the kept transcript (`SparqlStore::additions_since`,
  `auto_processor/delta_read.rs`: the scope query with one triple pattern at a time restricted
  by `VALUES` to the added terms) and merges it where a fresh read puts each turn (`ORDER BY
  ?timestamp` transcripts are kept sorted by timestamp, then turn id; any other `ORDER BY` is read
  whole: `delta_read::transcript_order`); a removal, a log that no longer reaches
  back (1024 links or 1024 writes; an `Other` write drops everything before it), or a scope query that is not monotone (`OPTIONAL`, `MINUS`, `EXISTS`,
  `LIMIT`, aggregates, paths) reads it whole. A new store write path must call
  `note_write(WriteDelta)`, `Added` only when it removed nothing and every reifier is new, or the
  loop misses that change until some other write lands. With turns pending but no default
  LLM set and spawned (`watcher::model_available`), a tick drains nothing and returns
  `TickOutcome::NoModel`, and the loop backs off as if idle, waiting on writes and on
  `AIService::watch_llm_readiness` (bumped by `set_default_model` and by every LLM worker
  `spawn_llm_model` registers), so a model configured while turns wait is used at once.
- **File descriptors.** Every perspective keeps one RocksDB store open
  (`SparqlStore::new`), and only `PerspectiveInstance` holds it: the store's descriptors close
  when the last clone of the removed instance drops, i.e. once its background loops have seen
  `is_teardown`. A store holds 17 fixed descriptors (LOCK, LOG, MANIFEST, WAL, one directory
  handle per column family) plus the SSTs its table cache keeps open. `SparqlStore::new`
  derives a cap with `table_cache_files`: `clamp(sst_count * 3/2 + 10, 266, 4106)`, from the
  `*.sst` files in the store directory at open, then `table_cache_allowance` may lower it.
  The extra above 266 comes from one process-wide pool: the soft `RLIMIT_NOFILE` read at
  open, minus a reserve (the larger of half that limit and 8192, kept for Deno runtimes,
  Holochain, sockets and sqlx), minus extras already granted to live stores. A store's
  allowance is `266 + min(derived - 266, pool remaining)`. The number stays for that open,
  except after a bulk import: each 8 MB segment's load writes its own SSTs, so a new
  perspective opened at 266 can hold thousands after the import and reopen a file on almost
  every read. `import_segmented` then calls `HeldStore::widen_table_cache`, which derives the
  cap again from the SSTs now present, claims the wider grant, sets it on the open database
  (`Store::set_max_open_files`, RocksDB `SetDBOptions`) and returns the old grant.
  A limit of 8192 or below (including the old 1024 default) leaves an empty pool, so every
  store stays at 266. A 65536 limit leaves a pool of 32768, about eight stores at the 4106
  ceiling. An unreadable limit, a non-unix target and wasm32 grant no extra. The grant is
  a field of the store handle, after the RocksDB `Store`, so Drop closes the database and
  then returns the extra. A scope-index build or compaction holds that handle and keeps the
  grant until it drops the store. An open that never produces a store returns its claim
  before it sleeps and tries again. A same-path re-open that claims while the old store is
  still closing sees a pool that still counts it and may get less than its derived value;
  the store keeps that allowance until its next open or import. Oxigraph's default (the process fd limit
  minus 48, per store) applies only when `max_open_files` is left unset; passing it
  explicitly skips that logic. RocksDB splits the table cache over 64
  shards (oxigraph exposes `max_open_files` and `fd_reserve`, not the shard bits). 266 (the
  floor, `SPARQL_STORE_MAX_OPEN_FILES`) gives four SSTs per shard. 4106 (the ceiling,
  `SPARQL_STORE_TABLE_CACHE_CEILING`) gives 64 per shard. One per shard (74) made SSTs in the
  same shard evict each other, and lookups ran up to 8× slower. The cap is still not a
  reservation of a descriptor per slot: a store holds one descriptor per open SST, not one
  per cache slot. The extras above the floor are a shared budget of cache slots. A typical
  store holds about 70 SSTs and a small one 20-30. `SPARQL_STORE_FD_BUDGET` = 274 is a full
  cache at the floor (256 SSTs plus the fixed files and one SST being written). N stores
  cost the sum of the SST files they hold open, plus 17 fixed each, not N times the cap.
  The soft fd limit
  must be raised at startup (`fd_limit`, #1462). `sparql_store_fd_tests.rs` (Linux,
  `/proc/self/fd`) pins the allowance through the OPTIONS file (the derived cap when the
  pool can fund the extra above 266), measures a typical store
  against the floor budget, and checks the release on drop. Never open a second `SparqlStore`
  on a path that is already open: RocksDB's LOCK refuses it, and `PerspectiveInstance::new` panics.
- **Write-ahead log bound.** `SparqlStore::new` opens the store with
  `StoreOptions::with_max_total_wal_size(MAX_TOTAL_WAL_BYTES)` (256 MiB, RocksDB
  `max_total_wal_size`). RocksDB deletes a WAL file only when every column family with data in
  it has flushed, and its default bound (4 times all write buffers, tens of GiB) lets a family
  that is rarely written keep every WAL alive; each shape-rule change rewrites all derived
  quads in one transaction, so the log outgrew the data many times over. Past the
  bound RocksDB flushes the families that hold the oldest WAL and deletes it. The option also
  turns on atomic flush: flushed one by one, concurrent flushes left the oldest WAL marked as
  needed and the bound never freed it. The bound is on the sum of the store's WAL files, and
  RocksDB checks it only when a write arrives. One transaction is never split across files,
  so a transaction larger than the bound leaves one file above it, and a store that only
  reads keeps its logs until its next write. An existing store needs
  no step: RocksDB's recovery flushes the old log at open and drops it. Tests:
  `the_write_ahead_log_stays_bounded_over_link_writes_and_rule_changes`,
  `reopening_a_store_with_a_large_write_ahead_log_shrinks_it` (`sparql_store.rs`).
- **Scope index writes.** Every store write path ends in `SparqlStore::commit_indexed`, under
  the writer lock, so the index commits with the quads. `E` keys are put only when absent and
  removed only with `aux_single_delete`; `R`/`C`/`V` keys only with `aux_delete` (a single delete
  over a key put twice leaves the older value). A class member is a member of the type index
  (admitted evidence): its `E` key is its earliest evidence time in nanoseconds, with ties by
  name; its `R` record holds that time and the author. A link in the default graph is in the
  link scope of its source and predicate, keyed by its time and reifier. The reader needs no
  readiness: the index is the type index's data. A verdict re-check that changes `proofValid`
  (`SparqlStore::rejudge_link`) writes through `commit_indexed`, so membership follows it.
  `SparqlStore::clear` empties the default graph, never the receipts graph, then the index. The
  one write that skips `commit_indexed` is the file import (`import_links_file`, the bulk
  loader): it writes no entry, so `import_links_file` marks the index not ready (queries run as
  written), loads, then rebuilds the type index and the scope index from the stored links in one
  transaction and marks it ready (`an_import_rebuilds_the_index_of_its_links`). It rebuilds after
  every load, one that failed or added no link too
  (`an_import_that_adds_no_link_leaves_the_index_built`). A store whose index
  has another layout version loses its index keys when it opens, and the next rebuild fills it.
  The import reads its signers' logs before the load (`import_file_signers`), so an unanchored
  shared link of a signer that reading got no answer for is stored `cantCheck` and makes no
  member until the `CantCheck` re-check judges it valid
  (`a_rechecked_verdict_moves_the_scope_index_membership`).
  The file's `Local` links go through one bulk loader per private store (`private::PrivateLoads`),
  never a transaction per link; they commit after the shared load, and the re-check does not read
  them, so they are judged as a write judges them.
  A store this executor opened has the auxiliary column
  family: an executor without it cannot open the store.
- **Built-from fingerprint.** `V 1` holds `TypeRules::fingerprint` of the last rebuild, written
  by `type_index::rebuild` in the rebuild's own transaction (`rebuild_committed`: its last
  transaction), in the shared store and in each
  private store. Installing rules with that fingerprint into a ready index rebuilds nothing, so
  an executor start reads one key per store. The record says the derived state agrees with the
  links under those rules: a write that does not keep it so removes the record **before** or
  **with** its quads. `commit_touched` removes it in a store that has no rules yet (start-up
  sweep and migrations); `clear` and `import_links_file` remove it first (the import's rebuild
  writes it again); a shared commit that
  changes what a private store's rules read removes the private record first and puts it back in
  the transaction that refreshes that store. A new write path must go through `commit_touched`
  or remove the record. Change `type_index::DERIVATION` when a rebuild would write something
  else from the same rules and links (new derived triples or keys, another membership or
  current-value rule): the fingerprint covers it, so every store rebuilds once. `backup` holds
  the writer lock over all its checkpoints, so a restored shared and private store agree.

## Do / don't

- Don't add methods to `perspective_instance.rs`; add a new file with `impl PerspectiveInstance`.
- Don't decode `literal://` payloads by hand: several copies exist (spec item 8 unifies them);
  reuse `model_query::utils::parse_literal_value` until then.
- Tests that need a real instance: `interpretation_test_support.rs` (`pub(crate)`, `cfg(test)`).
- `shape_links` is the only SHACL shape writer: the SDK's `registerShapes` and `@Model`
  registration both send `SHACLShape.toJSON()` to `perspective.registerShapes`. Every JSON
  literal is canonical (sorted keys) on both sides, so the same shape gives the same links
  and the same hash. A property node is `{ns}{Class}.{name}`. A new shape field needs the
  Rust field, a link here, and `SHACLShape.fromLinks` in core; `fixtures/shacl_writer_golden.json`
  pins the links and the SDK test decodes the same file, so update it in the same change.
- Flow transition URIs are `{ns}{flow}.transition/{from}/{to}/{action}`, each part
  percent-encoded; `SHACLFlow.transitionUri` in core builds the same string.

- Merge-up gotcha: a branch made before the `PersistedHandle` migration
  (`perspective_instance/persisted_handle.rs`) still calls `persisted.lock()`.
  That call is now `load()`, `snapshot()` or `update(|h| ...)`. After a merge-up the
  tests fail with `E0599`. Port the call sites.

## Evidence selection

Caller queries inherit `includeUnverifiedByDefault` (initially false) unless
`includeUnverified` explicitly overrides it (`PerspectiveInstance::admitting`).
A subscription stores the caller's choice, not the resolved one, so it follows
a change of the setting. Change the setting through
`PerspectiveInstance::set_include_unverified_by_default`, which runs the
subscriptions again. Keep the admitted and all-evidence
membership/current graphs separate. Use `processing_view()` for interpretation
and processor inputs: shared only, following the perspective setting, never
a caller override. Keep provenance checks, flows and governance admitted-only.
