# Space shards

A **space shard** is one local perspective that a hosted fleet places, routes to and moves on its own, apart from the instance that created it: the perspective's store folder, its handle row and its owner rows. The [directory](directory.md) records `perspective → instance` beside `instance → node`; the [gateway](gateway.md) in shard mode routes each call by the perspective it names; `Mover` moves one shard between two instances with a write gate on that perspective alone.

**Why:** A member's perspectives differ in size and heat, and an instance (one executor, one folder) is too coarse a unit to balance them. A perspective is already a closed folder with a checkpoint and restore path, so the move reuses it and leaves the other perspectives of the instance running.

**Parent:** [Tenant directory](directory.md)

<details><summary>How it works</summary>

**What a shard is.** The perspective's RocksDB store folder, plus the rows an executor needs to open it: the handle row (`PerspectiveHandle`: uuid, name, state, shared URL), the `perspective_owners` row, and the shapes (they live in the store, so they travel with the folder). A neighbourhood perspective also needs its link language and its sync state; only local perspectives move (`shard.export` refuses the rest).

**What a member needs on the node that holds a shard.** The executor authenticates a call and signs as the caller from the caller's managed-agent row and wallet key on that node. So a member exists on every node that holds one of their shards: `host.join` runs on each, with the same `did:scid`, and a [key login](../identity/key-login.md) opens a session per node. A shard of one member does not carry the key: the key never leaves the node that holds it ([wallet and keys](../identity/wallet-and-keys.md)), and the owner row names the DID.

**Placement.** `directory_shards` holds one row per perspective: `home` (the member's instance), `instance`, `state` (`placed` or `moving`), `epoch` and `moving_to`. `PlaceShard` records a perspective the gateway saw created; a perspective with no row lives on its home instance. `BeginShardMove` and `FinishShardMove` are conditional updates of the one row (no lock), one move per perspective at a time, the epoch raised on begin and on finish.

**Routing.** A client keeps one socket to the gateway. The gateway opens one socket per backend instance on demand, reads each call's JSON, and takes the perspective uuid from the call by the same table the guards use (`HandlerMap::perspective_of`). A call that names one goes to the instance that holds it; any other call goes to the member's home instance. `events.watch` goes to every backend, `perspective.all` merges the lists of the home instance and of every instance the directory lists for the member, and subscription updates from every backend reach the one client socket.

**Shared metadata row.** With the shared database backend, `add_perspective` writes one row per perspective that names the holder (`creator_did`: the DID of the executor that created, joined or imported it). An executor does not rehydrate a perspective whose row names another holder, and `remove_perspective` leaves such a row alone: after a move the import on the target has written it, and the release on the source must not delete it.

**Move.** `Mover::move_shard`: `BeginShardMove`; `shard.export` on the source (closes the write gate of that perspective, waits for writes in flight, checkpoints the store, returns a tar.gz); `shard.import` on the target (restores the folder, adds the perspective); `FinishShardMove`; `shard.release` on the source (removes the perspective, ends its background tasks and live queries, waits until its store is closed, then reopens the gate: the perspective may come back to this instance at once). The gate stays closed on the source from export to release, so a gateway with an old route is refused (`503 perspective-moving`, then `404`) and asks the directory again. A failure before `FinishShardMove` reopens the gate and abandons the move. Calls of the moving perspective wait in the gateway; calls of other perspectives are not held.

**Subscriptions.** On a move the gateway subscribes again on the new instance and sends the client one `query-subscription-update` with the full result at the next revision, then the target's updates, renumbered so the client's revisions have no gap. The client sees no close. When a backend socket ends (its executor died or restarts), the gateway keeps the client's socket, dials that instance again on the next call and subscribes its live queries again the same way.

**Size.** The archive travels in one WebSocket frame, base64, so a move fails (and is abandoned: the gate reopens) once the frame passes the 16 MiB message limit of `ShardRpc`: about 10,000 links (an archive is about 1.1 KB per link).

</details>

<details><summary>Where in the code</summary>

- [shard/gate.rs](../../../rust-executor/src/shard/gate.rs): the per-perspective write gate, checked by `dispatch` in [api/ws_handler.rs](../../../rust-executor/src/api/ws_handler.rs).
- [shard/transfer.rs](../../../rust-executor/src/shard/transfer.rs): `export`, `import`, `release`, on `checkpoint_stores`, `create_snapshot` and `restore_snapshot` of [perspective_snapshot.rs](../../../rust-executor/src/perspective_snapshot.rs).
- [api/shard_ws.rs](../../../rust-executor/src/api/shard_ws.rs): `shard.export`, `shard.import`, `shard.release`, `shard.reopen` (operator only).
- [shard/mover.rs](../../../rust-executor/src/shard/mover.rs), [shard/rpc.rs](../../../rust-executor/src/shard/rpc.rs): `Mover::move_shard` and the socket it calls the executors on.
- [directory/shards.rs](../../../rust-executor/src/directory/shards.rs), [db/directory.rs](../../../rust-executor/src/db/directory.rs): the shard requests and the `directory_shards` table.
- [gateway/shard.rs](../../../rust-executor/src/gateway/shard.rs): the per-call router (`Front`, `Sess`).
- [cli/tests/space_shard.rs](../../../cli/tests/space_shard.rs): the move under load, with real executors.

</details>
