# Neighbourhood status

`perspective.status` reports where one perspective's sync stands and what its link language costs. `perspective.languageLog` returns the recent log lines of its link language. Both read only what the executor holds in memory and on disk: neither waits for the network.

**Why:** A member asks "is my neighbourhood syncing?" and an operator asks "which neighbourhood costs what?". The executor already holds the answers (the sync loop's last result, the commit queue, the runtime's counters and log), so it reports them, and the client does not infer sync from link counts. Each local agent sees only its own perspectives; the operator sees all.

**Parent:** [Neighbourhoods](README.md)

<details><summary>How it works</summary>

| Field | Source |
|---|---|
| `sync` | `nh_sync_loop`: the last good `sync()`, the last failed one and its error, the next run (`record_sync`) |
| `outbound` | the pending-diff table (queued diffs and bytes, parked diffs); the last accepted commit and the last commit error (`commit_to_language`, the one path every commit takes) |
| `inbound` | the last diff the language delivered (`diff_from_link_language`) |
| `store` | the links the perspective's store holds, and how many of them are shared: one scan per store write, which concurrent reads share (`SparqlStore::link_counts`); links added and removed since the executor started, by local writes and inbound diffs (a link the store held already, as the room's echo of an own commit, does not count, nor a removal of a link it did not hold) |
| `language` | the link language: `loaded`, its V8 heap and its report (each waits at most 1 s), storage bytes (measured at most once a minute, one walk at a time; absent when the read's deadline or cancel comes first), calls, errors, calls in flight, mean call time (the report's own call not counted) |
| `sharedWith` | the local agents that own the perspective |
| `lastActivityAt` | the last client query, local link write or inbound diff; the status read itself does not count |

1. Both methods are read methods with the `query()` guard: the owners and the operator get an answer; any other caller gets "not found". `status` takes a query slot, the query deadline and the caller's cancel (`read_gate`), but is not a client query.
2. A language report is optional: a link language that exports `perspectiveSyncStatus` returns named values (the [server link language](../../languages/link-languages/server-link-language.md) reports its cursor, room head, held entries, last pull, socket and `waitingForKey`, which is 0 or 1). A client shows nothing when a language gives no `waitingForKey`. A report past 16 KB of JSON, 64 values or 1,024 bytes in a name or a text value is left out; the size check runs in the language, so a large report does not reach the executor.
3. The records are in memory and start empty at every executor start.
4. **The link language's log** is a ring in each language runtime: at most 2,000 lines or 512 KB, the oldest dropped; a line longer than the ring's bytes keeps only its start. Each line is `{seq, at, level, text}`; `seq` rises across every ring of the executor process and from one process to the next (it starts at the process's start time in microseconds), and a new ring takes one `seq` of its own before its first line, so the lines of a restarted runtime come after the earlier runtime's. The language's `console.*` calls feed it, through a thread-local set when the runtime's thread starts, so a line reaches only its own language's ring. The executor adds its own lines about that language: an operation that failed, a long wait in the queue, a call past its deadline, a call refused (the running call is past its deadline, or the request channel is closed), an event-loop error, a failed bootstrap, a stop at the heap limit. The log is not written to disk: a restart or an unload empties it.
5. The [web executor](../../agents/executor/web/README.md) runs no language: `language` holds only the address with `loaded` false, and the log has no lines.
6. `languageLog({uuid, after?, minLevel?})` returns the lines after `after`, at `minLevel` or more severe, with `next` (the cursor of the next call) and `dropped` (lines after `after` that the ring no longer holds, or an `after` from an earlier runtime or executor process: the lines are the new ring's from its start). It answers only for a neighbourhood's link language; a private perspective has none. Access follows perspective ownership alone (the guard in step 1): the ring belongs to the language address the neighbourhood names, and no rule limits which language's ring an owner reads.

</details>

<details><summary>Where in the code</summary>

- [perspective_instance/status.rs](../../../rust-executor/src/perspectives/perspective_instance/status.rs): `PerspectiveStatus`, `status`, `language_log`, `record_sync`, `record_inbound_diff`, `commit_to_language`.
- [languages/language_log.rs](../../../rust-executor/src/languages/language_log.rs): `LanguageLogRing`, `set_thread_ring`, `push_on_thread`.
- [languages/report.rs](../../../rust-executor/src/languages/report.rs): `LanguageHeap`, `SyncReport`, `LanguageLog`, `LanguageLogLine`, `LanguageLogLevel`.
- [languages/language.rs](../../../rust-executor/src/languages/language.rs): `sync_status` (`perspectiveSyncStatus`); [language_runtime_handle.rs](../../../rust-executor/src/languages/language_runtime_handle.rs): `heap`.
- [api/perspectives_ws.rs](../../../rust-executor/src/api/perspectives_ws.rs): `perspective.status`, `perspective.languageLog`.
- SDK: `PerspectiveClient.status`, `PerspectiveClient.languageLog` in [core/src/perspectives/PerspectiveClient.ts](../../../core/src/perspectives/PerspectiveClient.ts).

</details>
