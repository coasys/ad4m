# Perspective diff sync

**Perspective diff sync** (`p-diff-sync`, package `@coasys/perspective-diff-sync`) is a link language backed by a Holochain DNA. Each commit is a `PerspectiveDiffEntryReference` entry that points to its parent revisions, so the shared links form a revision graph. Agents exchange their current revision over signals and pull the diffs they do not have.

**Why:** A distributed hash table (DHT) needs no server: every member holds the data and can keep syncing when others are offline. The revision graph lets agents merge concurrent changes. Only one agent, the **scribe**, makes merge commits, so two agents do not create competing merges.

**Parent:** [Link languages](README.md)

<details><summary>How it works</summary>

1. `init()` reads `agentDid()` (the main agent) into `myDid` and calls `holochainRegisterDnas` with the DNA bundled in `build/happ.js`. Templating sets the DNA `network_seed` from `uid`, so each neighbourhood is its own DHT. Every agent on the executor shares one Holochain agent key, so one cell per DNA ([Holochain service](../../agents/executor/services/holochain.md)).
2. `perspectiveCommit(diff)`: zome `commit` with `my_did`, up to 5 attempts. Returns the new revision. `my_did` is the `myDid` set at `init()`, also in a neighbourhood that a managed agent owns.
3. `perspectiveSyncSync()`: `create_did_pub_key_link` for each local agent, zome `sync`, then gossip:
   - collect peers from `get_online_agents` and from received broadcasts (dropped after 30 s);
   - scribe = the lowest DID in `[peers…, myDid]`, sorted. Each agent computes this from the peers it sees;
   - with peers but no known peer revision, zome `latest_revision` gives one;
   - for each peer revision that differs, zome `pull({hash, is_scribe})`. `pull` does not move the agent's revision: it returns the links this agent has not stored, the revision it reaches once they are stored, and the base it started from. Where `theirs` descends from ours the result is that revision; otherwise only the scribe merges (a new merge action, so a retried merge gives a new revision with the same links);
   - `storeAndConfirm` awaits the executor storing the links (the callback resolves only when `perspectiveDiffApplied` stored them), then calls zome `confirm_revision({base, revision})`. That is a compare-and-set: the revision moves only if it is still `base`. A local commit between the pull and the confirm makes it refuse, the local sibling is kept, and the remote links come back through the scribe's merge;
   - if storing fails (the executor rejects, a store write fails, the call passes its deadline), nothing is confirmed, and the next gossip pulls the same links again. Delivery is at-least-once; a replay does not duplicate rows (reifier ids are deterministic);
   - report `Synced` or `LinkLanguageInstalledButNotSynced` (more distinct peer revisions differ from its own than match it).
4. A broadcast (`HashBroadcast`) is only an advertisement: it records the sender's revision as a peer revision and does not apply links or move the revision. The links come with the next gossip pull, so the cost is up to one sync interval (3 s).
5. Telepresence (`set_online_status`, `get_active_agents` then `get_agents_status`, `send_signal`, `send_broadcast`) uses Holochain remote signals; `recv_remote_signal` in the zome forwards them to the language.

</details>

<details><summary>Where in the code</summary>

- [bootstrap-languages/p-diff-sync/index.ts](../../../bootstrap-languages/p-diff-sync/index.ts): the language (gossip, scribe choice, exports).
- [bootstrap-languages/p-diff-sync/online-agents.ts](../../../bootstrap-languages/p-diff-sync/online-agents.ts): online agent list.
- [bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync/src/lib.rs](../../../bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync/src/lib.rs): zome externs.
- [bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync/src/link_adapter/](../../../bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync/src/link_adapter): `commit`, `pull`, `render`, `revisions`, `snapshots`, `chunked_diffs`, `topo_sort`, `workspace`.
- [bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync_integrity/src/lib.rs](../../../bootstrap-languages/p-diff-sync/hc-dna/zomes/perspective_diff_sync_integrity/src/lib.rs): entry types (`PerspectiveDiffEntryReference`, `Snapshot`, `HashReference`, `LocalHashReference`, `LocalTimestampReference`, `Anchor`, `PrivateOnlineStatus`) and the `HashBroadcast` signal payload.
- [Holochain service](../../agents/executor/services/holochain.md): the conductor this language runs on.

</details>