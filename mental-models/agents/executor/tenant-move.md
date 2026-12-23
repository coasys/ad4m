# Tenant move

A **tenant move** takes a hosted tenant from one node agent to another by a directory transition with an epoch: mark, drain, snapshot, restore, cut over, clean up. A **failover** takes it to another node when its node stopped renewing, from the last periodic snapshot.

**Why:** The directory already holds the leases, the per-tenant lock and the node clients, so the mover lives in it and needs no API of its own. The source keeps its copy until the target answered a call, so a move that fails loses nothing and the tenant runs on the source again.

**Parent:** [Tenant directory](directory.md)

<details><summary>How it works</summary>

1. `MoveTenant` (gateway token) runs `run_move` under the tenant's lock. It marks the tenant `moving` with `BeginMove` (epoch raised, source and target recorded). The [gateway](gateway.md) holds new calls while the placement is `moving`.
2. **Drain:** the source node stops its executor and uploads the whole-folder snapshot (`Drain`). The executor refuses calls that change state (`503`) from the start of its graceful stop, waits for those in flight (up to 2 s), then flushes. So every acknowledged write is in the snapshot. The node keeps the folder.
3. **Restore:** the directory sends the target `Ensure` with the new epoch and the `SnapshotRef`; the target downloads, checks the hash, extracts and starts the executor.
4. **Cut over:** once the target answers a call through its proxy, `FinishMove` makes it the owner (`running`, data version raised). The gateway releases the held calls and its sessions resubscribe.
5. **Clean up:** only then the directory sends the source `Release`, which deletes its folder. Data is never deleted before the target answered.
6. A move that fails, or runs past `--move-deadline-ms`, is abandoned: the epoch is raised again and the source runs the tenant again from its kept folder. When the source cannot, the tenant is failed over.
7. A node that comes back from a partition with an older epoch is refused by its own [fence](node-agent.md): its proxy checks the epoch on every chunk, and it stops its executor.
8. **Periodic snapshots:** a node started with `--snapshot-interval-secs` has each executor write a live snapshot every interval, without stopping: a RocksDB checkpoint of each perspective store (hard links, so the writer is not paused), a `VACUUM INTO` copy of `ad4m_db.sqlite`, and the other state files. The node uploads it. After a failover the tenant restores from the last one, so a private perspective loses at most one interval of writes. A space loses nothing, because its link language holds the log.
9. **Unlock:** a restored executor starts with a locked agent and the node holds no passphrase (its only credential is the operator one), so the client unlocks again. The passphrase could come from the client (as now), from a node-derived passphrase file (custodial), from the gateway, or from the identity custody service.

</details>

<details><summary>Where in the code</summary>

- [directory/mover.rs](../../../rust-executor/src/directory/mover.rs): `move_tenant`, `run_move`, `abandon_move`.
- [directory/server.rs](../../../rust-executor/src/directory/server.rs): `begin_move_locked`, `finish_move_locked`, the overdue sweep.
- [directory/node_client.rs](../../../rust-executor/src/directory/node_client.rs): `ensure_from`, `drain`, `release`.
- [node/supervisor.rs](../../../rust-executor/src/node/supervisor.rs): `upload_live`, `receive`, `release`.
- [perspective_snapshot.rs](../../../rust-executor/src/perspective_snapshot.rs): `write_live_folder_snapshot`.
- [exit.rs](../../../rust-executor/src/exit.rs): the write gate of the graceful stop.

</details>
