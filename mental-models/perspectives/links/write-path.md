# Link write path

Every link write, local or arriving from a neighbourhood, runs the same steps inside `PerspectiveInstance`: store the change, wake live queries, flag notifications, emit link events, and, for a local shared write, start a commit to the link language. The order of the last steps differs per path (below). A **batch** collects writes in memory and runs the sequence once on commit.

**Why:** One sequence keeps the store, the subscribers and the neighbourhood consistent, whatever path the write came in by. A batch lets an instance with many properties reach readers and peers as one change, not as a burst of partial states.

**Parent:** [Links and store](README.md)

<details><summary>How it works</summary>

A client writes links with the `addLink`, `addLinkExpression`, `updateLink` and `removeLink` ops of `perspective.mutate`, next to its instance ops. The executor stages the ops of a call in a batch of its own and commits it once, so all of them are written or none (with a `batch`, they join that batch instead). A call that only adds links of one status is written by `add_links` as one diff. An `addLinkExpression` link keeps its author and proof through the commit, and the store judges it as a peer's link, in the same transaction as the links the commit signs. Each link result of the call is the link its op wrote: an added link as the commit stored it, a removed link as it was stored.

The executor's own writes of one link (`add_link` → `add_link_expression`) take these steps; staging an op takes steps 1 to 4:

1. For a managed agent, check compute credits (see [Billing and hosting](../../agents/executor/services/billing-and-hosting.md)).
2. `Link::validate`, then sign as the caller's `AgentContext`.
3. `check_consensus_rule_links`: refuse a flow consensus rule this executor could not read back.
4. With a `batch_id`: append to the batch's `PerspectiveDiff` in `batch_store` and return.
5. `persist_link_diff` → `SparqlStore` (removals first, then additions), in one transaction: a diff the store refuses fails the call with nothing written, and the later steps do not run. `retraction_effects` applies `ad4m://retracted` tombstones in every store write: it removes the link a tombstone names and does not write an addition a stored tombstone names. A write that touches a shape's own links drops the shape cache and registry in the same step, before it returns (`clear_shape_cache`).
6. `update_prolog_engines(diff)` → `record_write`: wake the live queries that read a link of the diff ([Live queries](../querying/live-queries.md)), then, in a spawned task, request a notification check.
7. If `Shared`: `spawn_commit_and_handle_error` starts `commit` in a spawned task and does not wait for it. A commit that fails becomes a pending diff ([Neighbourhood sync](../neighbourhoods/sync.md)).
8. `pubsub_publish_diff`: queue a flow pass if a flow definition changed, seed bookkeeping for newly minted flow instances, then emit one `link-added` / `link-removed` event to all owners (`publish_to_owners`; the main agent for an unowned perspective) ([Events](../../agents/interfaces/events.md)).

`link_mutations` (also behind `add_links` and `remove_links`) runs the same steps for many links, emits events before it commits, and commits only the shared part. `update_link` keeps the stored status on both links and emits one `link-updated` event in place of step 8; a batch commit does the same for each update it holds.

A removal of a stored `Shared` link under a **monotonic predicate** (everything under `ad4m://flow/`, `ad4m://acceptedBy`, `ad4m://retracted`, `ad4m://monotonic`) fails before anything is written (`refuse_monotonic_removal` in `remove_link(s)`, `update_link`, `link_mutations`; `commit_batch` checks again). A link under `ad4m://retracted`, `ad4m://monotonic` or `ad4m://flow/role_grant_revoked` never ends. A link under `ad4m://acceptedBy` or any other predicate under `ad4m://flow/` ends only by its author's tombstone (`is_retractable`; [Flows](../social-dna/flows/README.md)). Local links are not affected.

Inbound write (`diff_from_link_language`): de-duplicate, drop removals under a monotonic predicate (`drop_monotonic_removals`), read the signers' key logs (`prepare_link_signers`), drop additions whose [link verdict](verdicts.md) is `invalid` (`retain_ingestible`; `cantCheck` and `flagged` links are stored), set status `Shared`, persist on a blocking thread, not a runtime worker (`persist_remote_diff`: a link its author stores as `Local` is not added, and no `Local` link is changed or removed; a diff that touches a shape's own links drops the shape cache in the same step), then step 6, `schedule_flow_consensus_pass` and step 8. Only what the store applied is published. Removals of `Shared` links are not checked for authorship.

Batch: `perspective.createBatch` → writes with `batch` → `perspective.commitBatch` signs the added links again (except supplied expressions), splits the diff into shared and local, persists both, starts the commit of the shared part when a link language is attached (step 7), and runs steps 6 and 8. `create_batch` drops batches older than `BATCH_TIMEOUT_SECS` (300 s). Batches live only in memory: an executor restart loses an open batch, and the next call with its id fails with "Batch not found" or "No batch found with given UUID". `commit_batch` is `commit_batch_if` with no expected links. `commit_batch_if` takes the links a caller read (`expect_links`: the links from one source along one predicate) and checks them under `persist_lock`, which `persist_link_diff` also takes, right before it writes. Every commit also checks there that each link the batch removes or replaces is still stored, and before that, that no link is replaced twice. If a check fails, it drops the batch unwritten, commits nothing to the link language and fails with `LinksChanged`.

</details>

<details><summary>Where in the code</summary>

- [perspectives/perspective_instance.rs](../../../rust-executor/src/perspectives/perspective_instance.rs): `add_link`, `add_link_expression`, `add_links`, `link_mutations`, `update_link`, `remove_link(s)`, `persist_link_diff`, `update_prolog_engines`, `record_write`, `pubsub_publish_diff`, `diff_from_link_language`, `create_batch`, `commit_batch`, `discard_batch`.
- [perspectives/ingest.rs](../../../rust-executor/src/perspectives/ingest.rs): `retain_ingestible`, `persist_remote_diff`.
- [perspectives/monotonic.rs](../../../rust-executor/src/perspectives/monotonic.rs): `MONOTONIC_PREDICATES`, `Ending`, `refuse_monotonic_removal`, `drop_monotonic_removals`, `retraction_effects`.
- [perspectives/perspective_instance/expected_links.rs](../../../rust-executor/src/perspectives/perspective_instance/expected_links.rs): `commit_batch_if`, `expect_links`, `ExpectedLinks`, `LinksChanged`.
- [events.rs](../../../rust-executor/src/events.rs): `Topic`, `Audience`, `Event`; events reach clients through `api/events_ws.rs` ([Events](../../agents/interfaces/events.md)).
- [perspectives/instances/mutate.rs](../../../rust-executor/src/perspectives/instances/mutate.rs) and [api/perspective_instances_ws.rs](../../../rust-executor/src/api/perspective_instances_ws.rs): `perspective.mutate` and its credit check.
- [billing.rs](../../../rust-executor/src/billing.rs): `check_compute_credits`, `bill_compute`.
- Guide: [docs-src/pages/developer-guides/batch-operations.mdx](../../../docs-src/pages/developer-guides/batch-operations.mdx).

</details>
