# Publishing and joining

**Publishing** turns an existing perspective into a neighbourhood. The executor installs the chosen link language, stores a neighbourhood expression through the neighbourhood language, and records the resulting `neighbourhood://` URL on the perspective. **Joining** goes the other way: fetch the neighbourhood expression by URL and create a new perspective bound to it. The perspective then installs the link language in the background. If another agent on the same executor already joined that neighbourhood, the joining agent instead becomes a **co-owner** of the existing perspective.

**Why:** Publishing from an existing perspective lets an agent start alone and share later; the executor pushes shared links written before publishing to the link language. Co-owners on one executor share one perspective, so one store and one link-language isolate serve every local agent in the same space, not one of each per agent. Local links are a layer in that same store, on top of the shared links.

**Parent:** [Neighbourhoods](README.md)

<details><summary>How it works</summary>

Publish (`neighbourhood.publish(perspectiveUuid, linkLanguage, meta)`):

0. A perspective that already has a `shared_url` (published or joined) is refused with an error and left unchanged: its link language attaches once, so a second neighbourhood would get no attach and no shared links. The handle write in step 3 checks `shared_url` again, so of two racing publishes one fails with the same error and changes nothing.
1. `LanguageController::install_language(linkLanguage)`. The client normally creates a unique link language from a template first ([Language trust and templates](../../languages/runtime/installing/trust-and-templates.md)).
2. `create_neighbourhood_with_context` stores `Neighbourhood { link_language, meta }`, signed as the caller's agent.
3. Set `shared_url`, `neighbourhood`, state `NeighbourhoodCreationInitiated`; add the caller's DID to `owners`.
4. In the background, the state update wakes `ensure_link_language`, which attaches the link language. While the state is `NeighbourhoodCreationInitiated`, `attach_link_language` queues every shared link that no queued or parked diff holds (`queue_unsent_shared_links`), without asking the language which links it lacks: the new room is empty. The pending-diffs loop sends them (batches, queue and retry: [Neighbourhood sync](sync.md) loop 1 and step 4).

Join (`neighbourhood.join(url)`):

1. One lock per neighbourhood address covers the whole join, so two joins of one address share one perspective. If a perspective in memory already has this `shared_url`, the caller is added to its `owners` (memory and SQLite) and that handle is returned. A background task (`register_owners_in_background`) calls `update_local_agents`, which reads the owners when it sends. That owner update and that task run only when the perspective is open. A `shared_url` only in SQLite waits until start-up has opened the registry (`open_at_start`). The web executor does not wait: it never runs `open_at_start`. When the perspective is open after that, it is returned and the same owner update and background task run. A perspective `failed_to_open` names gets the caller as an owner in SQLite only, and that stored handle is returned. That path does not update an in-memory instance and does not call `register_owners_in_background`. No second perspective is created.
2. Otherwise fetch the `Neighbourhood` and create a new perspective with name and `shared_url` = the URL, `owners` = [caller], state `NeighbourhoodJoinInitiated`. The join returns here. `ensure_link_language` installs the link language in the background. The state then moves to `LinkLanguageInstalledButNotSynced` and `Synced`, or to `LinkLanguageFailedToInstall`.
3. The background loops take over ([Neighbourhood sync](sync.md)).

</details>

<details><summary>Where in the code</summary>

- [neighbourhoods.rs](../../../rust-executor/src/neighbourhoods.rs): `neighbourhood_publish_from_perspective_with_context`, `install_neighbourhood_with_context`.
- [api/neighbourhoods_ws.rs](../../../rust-executor/src/api/neighbourhoods_ws.rs): `publish_neighbourhood`, `join_neighbourhood`.
- [types/domain.rs](../../../rust-executor/src/types/domain.rs): `PerspectiveHandle` (`owners`, `add_owner`, `is_owned_by`), `Neighbourhood`, `DecoratedNeighbourhoodExpression`.
- [db.rs](../../../rust-executor/src/db.rs): `add_owner_to_neighbourhood`, `get_neighbourhood_owners`.
- [perspectives/fallback_sync.rs](../../../rust-executor/src/perspectives/fallback_sync.rs): `queue_unsent_shared_links`.
- [perspectives/perspective_instance.rs](../../../rust-executor/src/perspectives/perspective_instance.rs): `attach_link_language`, `update_local_agents`.
- SDK: [core/src/neighbourhood/NeighbourhoodClient.ts](../../../core/src/neighbourhood/NeighbourhoodClient.ts).

</details>
