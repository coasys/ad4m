# Publishing and joining

**Publishing** turns an existing perspective into a neighbourhood. The executor installs the chosen link language, stores a neighbourhood expression through the neighbourhood language, and records the resulting `neighbourhood://` URL on the perspective. **Joining** goes the other way: fetch the neighbourhood expression by URL and create a new perspective bound to it. The perspective then installs the link language in the background. If another agent on the same executor already joined that neighbourhood, the joining agent instead becomes a **co-owner** of the existing perspective.

**Why:** Publishing from an existing perspective lets an agent start alone and share later; the executor pushes shared links written before publishing to the link language. Co-owners on one executor share one perspective, so one store and one link-language isolate serve every local agent in the same space, not one of each per agent. Local links are a layer in that same store, on top of the shared links.

**Parent:** [Neighbourhoods](README.md)

<details><summary>How it works</summary>

Publish (`neighbourhood.publish(perspectiveUuid, linkLanguage, meta)`):

1. `LanguageController::install_language(linkLanguage)`. The client normally creates a unique link language from a template first ([Language trust and templates](../../languages/runtime/installing/trust-and-templates.md)).
2. `create_neighbourhood_with_context` stores `Neighbourhood { link_language, meta }`, signed as the caller's agent.
3. Set `shared_url`, `neighbourhood`, state `NeighbourhoodCreationInitiated`; add the caller's DID to `owners`.
4. `share_links_after_publish`: commit every existing shared link the link language lacks, in batches of up to 3 MB; a link larger than 3 MB goes alone in its batch. If a commit fails, that batch and the ones after it are queued, without the links removed meanwhile. If the language cannot render yet, or any other step of the push fails (that queueing too), `queue_unsent_shared_links` queues every shared link that no queued or parked diff holds, in pending diffs of the same size; a batch the room took may be sent again, and the link server takes each hash once. `attach_link_language` does it again when the link language attaches, if `ensure_link_language` saw the state `NeighbourhoodCreationInitiated` at any point before. It records what the loop iteration observes — a Synced callback from the language can arrive before the first read and overwrite the state, so the flag is not a guaranteed pre-empt, and it is memory-only and lost on a restart — and keeps it across install retries. Without this, server-link-language's fallback sync (it has `perspectiveSyncMissing`) would ask which links the room lacks; but when more than 20 links and more than half are missing remotely the fallback refuses, treating the gap as an incomplete mirror rather than a missing set. p-diff-sync sends them 30 s to 5 min late when the refusal does not apply. The normal recovery in both cases is the pending queue from `share_links_after_publish` itself.

Join (`neighbourhood.join(url)`):

1. If any perspective already has this `shared_url`: add the caller's DID to its `owners` (memory and SQLite), and return that handle. A background task (`register_owners_in_background`) calls `update_local_agents`, which reads the owners when it sends.
2. Otherwise fetch the `Neighbourhood` and create a new perspective with name and `shared_url` = the URL, `owners` = [caller], state `NeighbourhoodJoinInitiated`. The join returns here. `ensure_link_language` installs the link language in the background. The state then moves to `LinkLanguageInstalledButNotSynced` and `Synced`, or to `LinkLanguageFailedToInstall`.
3. The background loops take over ([Neighbourhood sync](sync.md)).

</details>

<details><summary>Where in the code</summary>

- [neighbourhoods.rs](../../../rust-executor/src/neighbourhoods.rs): `neighbourhood_publish_from_perspective_with_context`, `install_neighbourhood_with_context`.
- [api/neighbourhoods_ws.rs](../../../rust-executor/src/api/neighbourhoods_ws.rs): `publish_neighbourhood`, `join_neighbourhood`.
- [types/domain.rs](../../../rust-executor/src/types/domain.rs): `PerspectiveHandle` (`owners`, `add_owner`, `is_owned_by`), `Neighbourhood`, `DecoratedNeighbourhoodExpression`.
- [db.rs](../../../rust-executor/src/db.rs): `add_owner_to_neighbourhood`, `get_neighbourhood_owners`.
- [perspectives/fallback_sync.rs](../../../rust-executor/src/perspectives/fallback_sync.rs): `share_links_after_publish`.
- [perspectives/perspective_instance.rs](../../../rust-executor/src/perspectives/perspective_instance.rs): `attach_link_language`, `update_local_agents`.
- SDK: [core/src/neighbourhood/NeighbourhoodClient.ts](../../../core/src/neighbourhood/NeighbourhoodClient.ts).

</details>
