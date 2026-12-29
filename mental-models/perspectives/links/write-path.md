# Link write path

Every link write, local or arriving from a neighbourhood, runs the same steps inside `PerspectiveInstance`: store the change, flag live queries and notifications, emit link events, and, for a local shared write, start a commit to the link language. The order of the last steps differs per path (below). A **batch** collects writes in memory and runs the sequence once on commit.

**Why:** One sequence keeps the store, the subscribers and the neighbourhood consistent, whatever path the write came in by. A batch lets an instance with many properties reach readers and peers as one change, not as a burst of partial states.

**Parent:** [Links and store](README.md)

<details><summary>How it works</summary>

Local write (`add_link` → `add_link_expression`):

1. For a managed agent, check compute credits (see [Billing and hosting](../../agents/executor/services/billing-and-hosting.md)).
2. `Link::validate`, then sign as the caller's `AgentContext`.
3. `check_consensus_rule_links`: refuse a flow consensus rule this executor could not read back.
4. With a `batch_id`: append to the batch's `PerspectiveDiff` in `batch_store` and return.
5. `persist_link_diff` → `SparqlStore` (removals first, then additions), in one transaction: a diff the store refuses fails the call with nothing written, and the later steps do not run. `retraction_effects` applies `ad4m://retracted` tombstones in every store write: it removes the link a tombstone names and does not write an addition a stored tombstone names. A write that touches a shape's own links drops the shape cache and registry in the same step, before it returns (`clear_shape_cache`).
6. `update_prolog_engines(diff)` → `spawn_prolog_facts_update`: in a spawned task, set the notification and live-query flags and record the changed predicates.
7. If `Shared`: `spawn_commit_and_handle_error` starts `commit` in a spawned task and does not wait for it. A commit that fails becomes a pending diff ([Neighbourhood sync](../neighbourhoods/sync.md)).
8. `pubsub_publish_diff`: queue a flow pass if a flow definition changed, seed bookkeeping for newly minted flow instances, then emit one `link-added` / `link-removed` event to all owners (`publish_to_owners`; the main agent for an unowned perspective) ([Events](../../agents/interfaces/events.md)).

`link_mutations` (also behind `addLinks` and `removeLinks`) runs the same steps for many links, emits events before it commits, and commits only the shared part. `update_link` keeps the stored status on both links and emits one `link-updated` event in place of step 8; a batch commit does the same for each update it holds.

A removal of a stored `Shared` link under a **monotonic predicate** (everything under `ad4m://flow/`, `ad4m://acceptedBy`, `ad4m://retracted`, `ad4m://monotonic`) fails before anything is written (`refuse_monotonic_removal` in `remove_link(s)`, `update_link`, `link_mutations`; `commit_batch` checks again). A link under `ad4m://retracted`, `ad4m://monotonic` or `ad4m://flow/role_grant_revoked` never ends. A link under `ad4m://acceptedBy` or any other predicate under `ad4m://flow/` ends only by its author's tombstone (`is_retractable`; [Flows](../social-dna/flows/README.md)). Local links are not affected.

Inbound write (`diff_from_link_language`): de-duplicate, drop removals under a monotonic predicate (`drop_monotonic_removals`), read the signers' key logs (`prepare_link_signers`), drop additions and removals whose [link verdict](verdicts.md) is `invalid` (`retain_ingestible`; `cantCheck` and `flagged` additions are stored, and such removals are applied, so a link stored with that verdict can be removed by its own proof), set status `Shared`, persist on a blocking thread, not a runtime worker (`persist_remote_diff`: a link this executor stores as `Local` is not added, changed or removed; a diff that touches a shape's own links drops the shape cache in the same step), then step 6, `schedule_flow_consensus_pass` and step 8. Only what the store applied is published. A removal must carry a proof of the link it removes that holds; who sent the diff is not checked, so a removal that carries a link with its genuine proof is applied.

Batch: `perspective.createBatch` → writes with `batchId` → `perspective.commitBatch` signs the added links again, splits the diff into shared and local, persists both, starts the commit of the shared part when a link language is attached (step 7), and runs steps 6 and 8. `create_batch` drops batches older than `BATCH_TIMEOUT_SECS` (300 s). Batches live only in memory: an executor restart loses an open batch, and the next call with its id fails with "Batch not found" or "No batch found with given UUID". `commit_batch` is `commit_batch_if` with no expected links. `commit_batch_if` takes the links a caller read (`expect_links`: the links from one source along one predicate) and checks them under `persist_lock`, which `persist_link_diff` also takes, right before it writes. If one changed, it drops the batch unwritten, commits nothing to the link language and fails with `LinksChanged`.

</details>

<details><summary>Where in the code</summary>

- [perspectives/perspective_instance.rs](../../../rust-executor/src/perspectives/perspective_instance.rs): `add_link`, `add_link_expression`, `add_links`, `link_mutations`, `update_link`, `remove_link(s)`, `persist_link_diff`, `update_prolog_engines`, `spawn_prolog_facts_update`, `pubsub_publish_diff`, `diff_from_link_language`, `create_batch`, `commit_batch`, `discard_batch`.
- [perspectives/ingest.rs](../../../rust-executor/src/perspectives/ingest.rs): `retain_ingestible`, `persist_remote_diff`.
- [perspectives/monotonic.rs](../../../rust-executor/src/perspectives/monotonic.rs): `MONOTONIC_PREDICATES`, `Ending`, `refuse_monotonic_removal`, `drop_monotonic_removals`, `retraction_effects`.
- [perspectives/perspective_instance/expected_links.rs](../../../rust-executor/src/perspectives/perspective_instance/expected_links.rs): `commit_batch_if`, `expect_links`, `ExpectedLinks`, `LinksChanged`.
- [events.rs](../../../rust-executor/src/events.rs): `Topic`, `Audience`, `Event`; events reach clients through `api/events_ws.rs` ([Events](../../agents/interfaces/events.md)).
- [api/perspectives_ws.rs](../../../rust-executor/src/api/perspectives_ws.rs): the RPC handlers and their credit checks (`check_credits`, `reserve_credits`).
- [billing.rs](../../../rust-executor/src/billing.rs): `check_compute_credits`, `bill_compute`.
- Guide: [docs-src/pages/developer-guides/batch-operations.mdx](../../../docs-src/pages/developer-guides/batch-operations.mdx).

</details>
