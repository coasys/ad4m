# Auto-processor

An **auto-processor** is an `AutoProcessor` instance in a perspective that makes the executor run interpretation by itself. It watches a scope of messages (a SPARQL source query), collects new turns into batches, and runs interpretation once per batch. In a neighbourhood every member's executor watches the same scope. So the executors elect **one** member to run each batch, and the winner writes a **processing claim** so the others back off.

**Why:** If app UI code ran interpretation, every open client could process the same messages, which doubles LLM cost and writes duplicate instances. In the executor the loop runs whether or not a UI is open. The elected runner is the first online author of the batch, so the pass runs as a participant and the written instances carry a participant's DID.

**Parent:** [Interpretation](README.md)

<details><summary>How it works</summary>

1. `perspective.addAutoProcessor` stores an `AutoProcessorConfig` as an `AutoProcessor` instance: `processorId`, `sourceScopeQuery`, `interpretationClasses` (class URIs; `perspective.runInterpretation` takes class names), `flows`, `basePrefix`, `debounceMs`, `batchMin`, `batchMax`, claim TTL, source window, scopes (`mintScopes` is a list), and an optional tool-call budget for the harness path.
2. Each perspective runs `auto_processor_supervisor`. It runs one watch loop as the main agent. In multi-user mode it also runs one loop per managed agent whose `last_seen` is inside the online window (`MANAGED_USER_ONLINE_WINDOW_S`, 600 s: three times `LAST_SEEN_WRITE_THROTTLE_S`), re-checked every 5 s. This covers every such managed agent, also one that does not own the perspective; a non-owner stands down at election.
3. Each tick (`run_auto_processor_tick`): load processors, gather turns from the source query minus turns already in an `InterpretationRun.sources` (the cursor), then batch them (`WatcherState`). The quiet window (`debounceMs` with no new turn) must elapse and the queue must meet `batchMin`, unless the `maxWaitMs` deadline expires. A processor created through `addAutoProcessor` without `maxWaitMs` gets 60 000 ms (`DEFAULT_MAX_WAIT_MS`); an explicit value, including `0`, is kept. Only a stored processor without `maxWaitMs` has no deadline. That deadline is the oldest pending turn's enqueue time plus `maxWaitMs`. A later turn resets the quiet window. It does not move the deadline. After a partial drain or a prune the deadline is the oldest turn still queued, at that turn's original enqueue time plus `maxWaitMs`.
4. For a ready batch: `elect_author` picks the first batch author, in message order, who is this agent or online (`online_agents`, where a co-owner managed agent counts as online for the same 600 s window; [Presence and signals](../../neighbourhoods/presence-and-signals.md)). If that is someone else, stand down.
5. The winner writes a `ProcessingClaim` (shared link) for the batch key, then reads every live claim for that batch: the lowest DID goes on, the others back off (`try_claim`). Claims sync like any link, so a claim that has not arrived yet is not counted. A local win therefore waits up to `CLAIM_SETTLE_MS` (8 s) for a smaller DID's claim before the pass starts (`settle_claim`), and reads the claims again after the pass, before it emits `Processed` (`confirm_claim`). A claim that has not synced by then is still not counted, and both peers run the batch.
6. Run interpretation (single shot, or the harness when `max_tool_calls > 0`) and its flow passes; emit step events (`auto-processor-event`).

</details>

<details><summary>Where in the code</summary>

- [perspectives/auto_processor/](../../../../rust-executor/src/perspectives/auto_processor): [config.rs](../../../../rust-executor/src/perspectives/auto_processor/config.rs) (`AutoProcessorConfig`, `load_processors`), [watcher.rs](../../../../rust-executor/src/perspectives/auto_processor/watcher.rs) (`WatcherState`, `elect_author`, `select_online_managed_users`), [cursor.rs](../../../../rust-executor/src/perspectives/auto_processor/cursor.rs), [claim.rs](../../../../rust-executor/src/perspectives/auto_processor/claim.rs) (`ProcessingClaim`, `try_claim`, `settle_claim`, `confirm_claim`, `batch_key`), [events.rs](../../../../rust-executor/src/perspectives/auto_processor/events.rs).
- [perspectives/perspective_instance.rs](../../../../rust-executor/src/perspectives/perspective_instance.rs): `auto_processor_supervisor`, `managed_user_auto_processor_supervisor`, `auto_processor_watch_loop`, `run_auto_processor_tick`.
- [hardwired_sdna/auto_processor.json](../../../../rust-executor/src/perspectives/hardwired_sdna/auto_processor.json); SDK [core/src/perspectives/AutoProcessor.ts](../../../../core/src/perspectives/AutoProcessor.ts).

</details>
