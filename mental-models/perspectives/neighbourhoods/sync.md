# Neighbourhood sync

On the perspective side, sync is four background loops on each neighbourhood `PerspectiveInstance`. They load the link language, call its `sync()`, flush the queue of commits that could not go out, and commit again the shared links the link language is missing. Peer diffs arrive through a callback, routed by link language address. The perspective's `PerspectiveState` reports where sync stands.

**Why:** A link language can be slow, offline or not yet installed, but local writes must never wait for it. So the executor stores a write first and commits it in the background. A failed commit goes to a queue in SQLite and is retried. A diff can still miss the link language, so a fallback loop compares the store with the language's rendered state and commits what is missing.

**Parent:** [Neighbourhoods](README.md)

<details><summary>How it works</summary>

| `PerspectiveState` | Set when |
|---|---|
| `Private` | no neighbourhood |
| `NeighbourhoodCreationInitiated` | after publish, until the shared links are queued (loop 1); no other write moves it |
| `NeighbourhoodJoinInitiated` | after a join, until the link language loads or its install fails |
| `LinkLanguageFailedToInstall` | install failed (not after a publish); retried after 0.5 s, doubling up to 30 s |
| `LinkLanguageInstalledButNotSynced` | language loaded, or the last `sync()` failed |
| `Synced` | `sync()` succeeded, or the language lacks the `PerspectiveSync` language capability |

Loops (`start_background_tasks`):

1. `ensure_link_language`: a private perspective waits, without a timer, until a publish sets its neighbourhood (`update_perspective_with` calls `link_language_changed`, which wakes the loop). A neighbourhood handle that restored without its `neighbourhood` refetches the expression its `shared_url` names through the neighbourhood language (`recover_neighbourhood`) and writes it back: at most one read is outstanding — a pass waits on it up to 5 s, and a read still running keeps running for later passes until teardown ends it — retrying on the same backoff as installs. Then `language_by_address`, else `install_language`; a failed install retries after 0.5 s, doubling up to 30 s. Once loaded, `attach_link_language` first, after a publish, queues the shared links for loop 3 (`queue_unsent_shared_links`, [Publishing and joining](publishing-and-joining.md)); when the store or the queue fails, it retries after 0.5 s, doubling up to 30 s. The state stays `NeighbourhoodCreationInitiated` until the links are queued: `update_perspective_state` holds back every other state, so a restart reads it again. Only then does the attach set the language, tell it the local owners (`register_local_agents` → `set_local_agents`, one registration at a time), register the address → perspective mapping, and write `LinkLanguageInstalledButNotSynced` (callers read that state as "the language is usable"). While the queueing retries, no sender (loop 3, the fallback sync) has the language. Loop 2 skips the one `Synced` write of a language without `PerspectiveSync` while the state is still `NeighbourhoodCreationInitiated`, and runs again on the attach's wake.
2. `nh_sync_loop`: the first `sync()` runs as soon as the link language attaches; then every 3 s, doubling up to 5 min after failures.
3. Outbound: `commit(diff)` sends at once while the queue is empty, the diff is up to 3 MB or one link, and "immediate commits" are left (20, refilled after each queue flush). One commit at a time makes this choice: `commit_order` is held until the diff is sent or queued, so a diff whose language call fails is queued ahead of every later one. Otherwise the diff goes to `perspective_diff` in SQLite. `pending_diffs_loop` (100 ms tick) flushes the queue after 1 s without new diffs, 3 s after a burst began, or at 150 diffs; one commit carries up to 3 MB (`MAX_COMMIT_BYTES`, under the 4 MB Holochain entry that p-diff-sync stores a diff in), or one larger link alone. A tick reads only the row ids. A flush picks candidate rows by their stored length and parses them; while the merged diff is above 3 MB and holds more than one row, it drops the newest. The retries below can read the next row. A single queued diff above 3 MB goes in batches of up to 3 MB, a larger link alone (`split_off_commit_batch`, removals first); after each sent batch its row keeps only the rest, so a failure resends one batch at most. A failed flush waits 100 ms, doubling up to 30 s. When a batch of several diffs fails, `commit_pending_diffs` sends the oldest diff alone. A diff the 3 MB limit selects alone (above 3 MB, or too large to go with the next) that fails is sent once more, then followed by the next diff alone. If the language fails the first diff but accepts the rest, or the next diff, the first diff is parked (`park_pending_diffs`): its row stays with `is_pending = 0` and is never sent again, so its links (still stored as `Shared`) stay on this executor.
4. `fallback_sync_loop` (when `Synced`; the loop checks every 30 s at first and runs as soon as it finds the perspective `Synced`; then every 5 min after a success, doubling from 30 s up to 5 min after failures): `ensure_public_links_are_shared` asks the language which local shared links it lacks (`missing()`, with the `PerspectiveMissing` language capability; else it compares them with `render()`) and commits the missing ones, except the additions of a queued or parked diff (`get_unsent_additions`): the queue owns them. It skips a pass while a diff is queued (`has_queued_diffs`): the queue sends its own links. It sends nothing when more than 20 links are missing and they are more than half the shared links (`fallback_push_refused`): the language's view of the remote is then incomplete. It commits in batches of up to 3 MB, a larger link alone (`commit_batches`); before each batch it drops the links the store no longer holds as Shared (`still_shared`, one lookup per link), as a removed link sent again comes back for every member. The publish queueing (loop 1) writes pending diffs of the same size, checked the same way.
5. Inbound: the link language calls back; `handle_perspective_diff_from_link_language` finds the perspective by language address and calls `diff_from_link_language` ([Link write path](../links/write-path.md)).
6. The link language can also set the state: its `emitSyncStateChange` callback reaches `handle_sync_state_changed_from_link_language`, which calls `update_perspective_state` on the perspective.

</details>

<details><summary>Where in the code</summary>

- [perspectives/perspective_instance.rs](../../../rust-executor/src/perspectives/perspective_instance.rs): `ensure_link_language`, `attach_link_language`, `LoopWakes`, `nh_sync_loop`, `commit`, `spawn_commit_and_handle_error`, `pending_diffs_loop`, `commit_pending_diffs`, `fallback_sync_loop`, `diff_from_link_language`, `update_perspective_state`, the `commit_order` lock; constants `IMMEDIATE_COMMITS_COUNT`, `MAX_PENDING_DIFFS_COUNT`, `MAX_PENDING_SECONDS`, `MAX_COMMIT_BYTES`, `LINK_LANGUAGE_RETRY_MIN`, `LINK_LANGUAGE_RETRY_MAX`.
- [perspectives/fallback_sync.rs](../../../rust-executor/src/perspectives/fallback_sync.rs): `ensure_public_links_are_shared`, `queue_unsent_shared_links`, `still_shared`, `has_queued_diffs`, `fallback_push_refused`, `FALLBACK_ALWAYS_SENDS`.
- [db/commit_batches.rs](../../../rust-executor/src/db/commit_batches.rs): `commit_batches`, `split_off_commit_batch`.
- [perspectives/perspective_instance/local_agents.rs](../../../rust-executor/src/perspectives/perspective_instance/local_agents.rs): `register_local_agents`.
- [perspectives/perspective_instance/recover_neighbourhood.rs](../../../rust-executor/src/perspectives/perspective_instance/recover_neighbourhood.rs): the restored handle's one outstanding read, `RECOVER_READ_WAIT`.
- [perspectives/mod.rs](../../../rust-executor/src/perspectives/mod.rs): `handle_perspective_diff_from_link_language`, `handle_sync_state_changed_from_link_language`, `register_link_language_perspective`.
- [db.rs](../../../rust-executor/src/db.rs): `add_pending_diff`, `pending_diff_ids`, `get_pending_diffs`, `get_pending_diffs_by_size`, `clear_pending_diffs`, `park_pending_diffs`, `get_unsent_additions`.
- [types/domain.rs](../../../rust-executor/src/types/domain.rs): `PerspectiveState`.

</details>
