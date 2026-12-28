# Perspective diff sync

**Perspective diff sync** (`p-diff-sync`, package `@coasys/perspective-diff-sync`) is a link language backed by a Holochain DNA. Each commit is a `PerspectiveDiffEntryReference` entry that points to its parent revisions, so the shared links form a revision graph. Agents exchange their current revision over signals and pull the diffs they do not have.

**Why:** A distributed hash table (DHT) needs no server: every member holds the data and can keep syncing when others are offline. The revision graph lets agents merge concurrent changes. Only one agent, the **scribe**, makes merge commits, so two agents do not create competing merges.

**Parent:** [Link languages](README.md)

<details><summary>How it works</summary>

1. `init()` reads `agentDid()` (the main agent) into `myDid` and calls `holochainRegisterDnas` with the DNA bundled in `build/happ.js`. Templating sets the DNA `network_seed` from `uid`, so each neighbourhood is its own DHT. Every agent on the executor shares one Holochain agent key, so one cell per DNA ([Holochain service](../../agents/executor/services/holochain.md)).
2. `perspectiveCommit(diff)`: zome `commit` with `my_did`, up to 5 attempts. Returns the new revision. `my_did` is the `myDid` set at `init()`, also in a neighbourhood that a managed agent owns. The zome's own revision is the newest private `LocalHashReference` on the source chain, found by a query over a window of chain sequence numbers back from the chain head (the window doubles until it holds one). The commit's remote signal names the revision the call started from, never the one it just wrote: a signal leaves before the call's actions are flushed, and a flush that finds the chain head moved drops them, which would leave receivers with a revision nobody serves. The cost: other agents learn the commit's own revision later, from the next commit (which announces the revision it starts from) or the next zome `sync` (its `broadcast_current`), whichever comes first. After a burst, the last revision waits for the next sync. A failed zome `sync` is logged and announces nothing; the sync after it announces the revision from the flushed chain. The window search reads each action at most once, so a chain without the record costs one full scan.
3. `perspectiveSyncSync()`: `create_did_pub_key_link` for each local agent, one `get_online_status` read of the election key (once per tick), zome `sync`, then gossip:
   - collect peers from `get_online_agents` and from received broadcasts (dropped after 30 s);
   - scribe = the lowest key in `[peer keys…, own key]`, sorted. The key of an agent is the DID its cell names in `get_online_status` (fallback `myDid`), the same value in `get_online_agents`, in `broadcast_author` and in the agent's own election, so every agent holds one key per peer ([election.ts](../../../bootstrap-languages/p-diff-sync/election.ts)). On a multi-user executor the cell names a member's DID, not `myDid`;
   - with peers but no known peer revision, zome `latest_revision` gives one;
   - for each peer revision that differs, zome `pull({hash, is_scribe})`. A fast-forward applies at once; a merge only on the scribe, and only when `theirs` and its own head are valid on the DHT (`must_get_valid_record`): the merge entry fails to commit while a parent is not, after the pull signalled the diff, so the pull fails first and the next tick retries. A followed revision that is not valid yet stays pending. A non-scribe that cannot fast-forward (its head moved on) applies the new diffs once, keeps its head and records the revision as `pending` in its private head entry. Its next `commit` takes the head and the pending revisions as parents, so the scribe fast-forwards to it and no merge-only entry comes from a non-scribe. `render` and the scribe's merge count pending revisions too. Each revision entry carries a `generation` (0 for a root, else 1 + the highest parent generation; the integrity zome validates it). A pull walks the entries of `theirs` and of our head and the pending revisions newest generation first and stops when no entry that only `theirs` reaches is left, so its cost follows the new entries, not the history ([walk.rs](../../../bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync/src/link_adapter/walk.rs));
   - report `Synced` or `LinkLanguageInstalledButNotSynced` (more distinct peer revisions differ from its own than match it).
4. Pulled diffs go to the executor through `linkSyncAddCallback`.
5. The newest status is not searched for: `set_online_status` writes the `PrivateOnlineStatus` entry and a copy of the head entry (`LocalHashReference`) whose `status` field names it, every later head write carries the field forward, and `get_online_status` reads the head and then that one record, so its cost does not follow the commits since the status was set. Without a head yet it scans the short chain.
6. Telepresence (`set_online_status`, `get_active_agents` then `get_agents_status`, `send_signal`, `send_broadcast`) uses Holochain remote signals; `recv_remote_signal` in the zome forwards them to the language.

</details>

<details><summary>Where in the code</summary>

- [bootstrap-languages/p-diff-sync/index.ts](../../../bootstrap-languages/p-diff-sync/index.ts): the language (gossip, scribe choice, exports).
- [bootstrap-languages/p-diff-sync/online-agents.ts](../../../bootstrap-languages/p-diff-sync/online-agents.ts): online agent list.
- [bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync/src/lib.rs](../../../bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync/src/lib.rs): zome externs.
- [bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync/src/link_adapter/](../../../bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync/src/link_adapter): `commit`, `pull`, `render`, `revisions`, `snapshots`, `chunked_diffs`, `walk`, `workspace`.
- [bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync_integrity/src/lib.rs](../../../bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync_integrity/src/lib.rs): entry types (`PerspectiveDiffEntryReference`, `Snapshot`, `HashReference`, `LocalHashReference`, `LocalTimestampReference`, `Anchor`, `PrivateOnlineStatus`) and the `HashBroadcast` signal payload.
- [Holochain service](../../agents/executor/services/holochain.md): the conductor this language runs on.

</details>