# perspectives/perspective_instance/ — agent guide

Child modules of `perspective_instance.rs`. New `impl PerspectiveInstance` code goes here
instead of growing `perspective_instance.rs` (split plan: spec item 3). Being children of
that module, files here can use the instance's private fields.

| File | Role |
|---|---|
| `overlays.rs` | Independent per-owner `SparqlStore`s and their `perspective_overlay` records. The main agent's resolved DID may use an unowned perspective; other DIDs must be owners. Clones share the open-store map. Teardown refuses new stores, removal cleans records/files even when closed, and re-key installs an open RocksDB checkpoint at the new DID before moving the handle owner. Old/new collisions fail without overwriting either store, and a failed move retains the retired handle owner |
| `subscriptions.rs` | Live query subscriptions: delta updates, resync state (`perspective.resyncSubscription`), disposal per subscription or per connection |
| `runner.rs` | `run_model_query`: the one path of every model query (call, subscription's first run, re-check); identical in-flight runs share one store run on a `RECHECK_SLOTS` slot. See `../AGENTS.md` |
| `status.rs` | `perspective.status` and `perspective.languageLog`: the in-memory records of the sync loop (`record_sync`), the commit path (`commit_to_language`, which every commit to the link language goes through) and the inbound path (`record_inbound_diff`); `status` reads them with the queue, the store (`SparqlStore::link_counts`, one scan per write) and the language (storage bytes kept for `STORAGE_SIZE_MAX_AGE`, under the read's stop). Tests in `status_tests.rs`; queue counts in `../perspective_instance_pending_diffs_tests.rs` |
| `commit_pending_row.rs` | One queued pending-diff row, a batch of at most `MAX_COMMIT_BYTES` at a time: `send_pending_row` (to the link language) and `checkpoint_pending_row` (the row keeps only what is not sent yet). The queue loop (`commit_pending_diffs`) stays in the parent |
| `local_agents.rs` | Registering this executor's owners with the link language (`peersSetLocal`), one registration at a time |
| `expected_links.rs` | `commit_batch_if` (`commit_batch` delegates to it): a batch commits only if the links it expects (`expect_links`) still stand, checked and written under `persist_lock`; else `LinksChanged` and nothing is written. Also `has_batch` |
| `batch_view.rs` | A batch's effective graph: `get_links_effective` (committed + staged additions − staged removals, one `EffectiveLink` per link identity with `committed`/`staged` presences kept apart — `addLinkExpression` can restage the stored expression verbatim — for the validated write core's reads inside a caller's batch) and `cancel_batch_addition` (drop staged additions — the removal of a link that exists only inside the batch; a committed copy's removal is `remove_link`'s) |
| `write_barrier.rs` | `wait_for_write_in_progress`: a re-check of a key's or a log's links (`recheck_links_paged`, scopes `Signers` and `Logged`; not `CantCheck`) waits once for `persist_lock` before its first page, so a write that judged its links before the re-check's cause and has not committed yet (a long bulk import) is in the pages |

Invariants: same lock order as the parent (`batch_store` → `persisted`); never hold
`subscribed_queries` across an await that takes another instance lock.
`local_agents_mutex` is held across `peersSetLocal`; take it before `persisted`.
