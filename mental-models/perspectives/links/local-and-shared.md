# Local and shared links

Visibility and admission are independent. Setting `includeUnverified` widens the evidence within a query’s visibility, never the set of agents whose private links it can read. Interpretation and auto-processing have no private viewer.

Every stored link has a **link status**: `Shared` (the default) or `Local`. In a neighbourhood, the executor commits a shared link to the link language, so it reaches other agents; a local link stays in this executor, in the private store of the agent that stores it. Status decides whether a link leaves the executor and who reads it: a local link is that agent's alone, whoever signed it, even when several agents own the perspective on one executor.

**Why:** Apps need private notes, drafts and per-agent state next to shared data, and one graph lets one query read both. A per-link flag gives this at the lowest cost.

**Parent:** [Links and store](README.md)

<details><summary>How it works</summary>

| Path | Status used |
|---|---|
| `perspective.addLink`, `addLinks`, `linkMutations` additions | the `status` parameter (`parse_link_status`): missing means `Shared`; `"shared"` or `"local"` in any casing means that status; any other value is refused (400) |
| `perspective.removeLinks`, `linkMutations` removals, `perspective.updateLink` | the status the link was stored with, not the call's |
| Model property declared `local: true`, SHACL action with `local` | `Local` (`execute_commands`) |
| Links that arrive from the link language | always `Shared` (`diff_from_link_language`); a diff does not add a link its author stores as `Local`, and relabels or removes no `Local` link (`persist_remote_diff`) |
| SDNA and SHACL links (`register_shapes`) | always `Shared` |
| Built-in `InterpretationRun.debugPrompt` / `debugResponse` | `Local` ([LinkStatus](../../../rust-executor/src/types/domain.rs)); the setters carry `local` ([hardwired_sdna/interpretation_run.json](../../../rust-executor/src/perspectives/hardwired_sdna/interpretation_run.json)) |

1. A shared link is written to the perspective's shared store; a local link to the private store of the agent that stores it (`SparqlStore::write_link`, `apply_diff`), which opens on that agent's first local write. That agent is the caller, not the signer, so a link signed elsewhere (`addLinkExpression`) stays with the agent that added it. A write for no caller (a store rebuild or migration) files the link under its signer when that is an agent of this executor, else under the main agent (`SparqlStore::local_owner`). Operator backups preserve private partitions by owner. A file import must name the owner of Local links; no signer fallback applies. A removal or update acts in the shared store and the caller's private store. The status is also stored as the literal `"Local"` or `"Shared"` on the link's reifier (`ad4m://ontology/status`).
2. After the store write, only shared links go to `spawn_commit_and_handle_error`, which commits them to the link language ([Neighbourhood sync](../neighbourhoods/sync.md)). A perspective without a neighbourhood commits nothing.
3. A read made for a caller (model query, `querySparql`, `queryLinks`, snapshot, subscription, link event, MCP tool) is one dataset: the shared store plus the caller's private store. A background reader (auto-processor, flow fold, the link language) reads the shared store only, and so does [interpretation](../social-dna/interpretation/README.md), including the MCP tools its LLM calls. The query's options pick the dataset, not a filter on each pattern: `linkStatus: shared` reads the shared store only, `linkStatus: local` the caller's private store only (`SparqlStore::for_query`). A model property declared `local: true` is read through `GRAPH <ad4m://graph/local>`, the caller's private store, so a shared link on its predicate never gives it a value.

</details>

<details><summary>Where in the code</summary>

- [types/domain.rs](../../../rust-executor/src/types/domain.rs): `LinkStatus`.
- [api/perspectives_ws.rs](../../../rust-executor/src/api/perspectives_ws.rs): `parse_link_status`, `add_link`, `remove_links_bulk`.
- [perspectives/perspective_instance.rs](../../../rust-executor/src/perspectives/perspective_instance.rs): `add_link_expression` (the `Shared` check), `link_mutations` (a removal keeps the stored status), `commit_batch`.
- [perspectives/perspective_instance/expected_links.rs](../../../rust-executor/src/perspectives/perspective_instance/expected_links.rs): `commit_batch_if` (splits a batch into shared and local).
- [perspectives/sparql_store/private.rs](../../../rust-executor/src/perspectives/sparql_store/private.rs) and [overlay.rs](../../../rust-executor/src/perspectives/sparql_store/overlay.rs): the private stores and the read over shared plus private.
- [model_query/sparql_builder.rs](../../../rust-executor/src/perspectives/model_query/sparql_builder.rs): `hydrated_links` (reads a `local` property from the local graph). [perspectives/sparql_store.rs](../../../rust-executor/src/perspectives/sparql_store.rs): `for_query`, `private_only`, `shared_only`.
- SDK: `local` option in [core/src/model/decorators.ts](../../../core/src/model/decorators.ts).

</details>

A model in an agent's own AI session or harness sees what that agent sees (shared plus the agent's own Local links). Processes whose output becomes shared data (interpretation, flows, the auto-processor) read shared links only.
