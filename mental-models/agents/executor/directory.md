# Tenant directory

The **tenant directory** (`ad4m-executor directory`) is the one place that says which node agent runs which hosted instance (called a tenant in its requests and its code). It holds a **lease** for each node and an **epoch** for each instance, places instances on nodes, and moves them to another node when a lease ends. It knows only the instances that were registered: it never places an unknown one. It runs only when its command runs, as one process with one SQLite file.

**Why:** One process with one file gives one answer to "where is this tenant" without a consensus protocol. The cost is that it is not replicated. The node-side [fence](node-agent.md) makes the move safe without clock sync: a node stops serving before the directory moves its tenants.

**Parent:** [Executor](README.md)

## Parts
- [Tenant move](tenant-move.md): `MoveTenant` and failover from the last periodic snapshot.
- [Space shards](space-shards.md): `perspective → instance` placement, and moving one perspective between instances.
- [Shard balancer](balancer.md): a timer in this process that moves a shard off a hot instance (off by default).

<details><summary>How it works</summary>

1. A node agent started with `--directory-url` sends `NodeHeartbeat` (its `NodeStatus`, its control address and its proxy address) to `POST /directory` every renewal interval. The reply is the lease time and the tenants the directory places on that node. The directory counts the lease from the moment it received the heartbeat. The node counts it from the moment it sent it, so the node's lease ends first.
2. An instance has a placement (`unplaced`, `starting`, `running`, `moving`, `failed_over`), a node and an epoch. Every change of where the tenant is raises the epoch: a placement, a failover and `BeginMove`. The store refuses to lower an epoch.
3. `Register` (the hosting backend creates an instance) adds it to the directory and does what `Activate` does; an instance that is already known keeps the need it has. `Activate` for a known instance that has no live node asks the placer for a node, stores the placement at the next epoch, and calls the node's `ensure` with that epoch. `Activate` and `Resolve` for an instance that was never registered answer `notFound` and store nothing. A `Register` that finds no node stores nothing either, so it can be sent again. **Repeats are safe without request keys:** one lock for each tenant makes two calls one placement, `Activate` of an instance that runs returns its placement unchanged, and a stale epoch is refused by the node. When the node fails, the instance goes back to its old state.
4. The placer takes the node with the most free memory (a tie goes to the lower node name). A node's free memory is its last heartbeat minus what the directory placed on it since.
5. A node whose lease ends is taken out, and its tenants get a new epoch. A tenant that ran is placed on another node at once and reported as a `failover` line on stdout with the times of detection, placement and readiness. An instance that was `starting` is placed again. An instance that finds no node is tried again every second. `NodeLeaving` (sent by a node after it stopped its tenants) does the same without the wait.
6. `BeginMove` raises the epoch and keeps both nodes owned: the tenant stays on its source, and the target may `ensure` it. `FinishMove` with the current epoch makes the target the owner and stores the new data version. `Resolve` answers the source during a move. `MoveTenant` runs the whole move in the directory ([tenant move](tenant-move.md)). A placement the directory returns carries the node's proxy address (`proxyUrl`, from the node's last heartbeat; it is not stored), which the [gateway](gateway.md) dials.
7. Two tokens tell the callers apart: the node token may only send `NodeHeartbeat` and `NodeLeaving`, the gateway token may send the other requests. 
8. After the directory restarts, every node it knew gets one lease time to heartbeat.

</details>

<details><summary>Where in the code</summary>

- [directory/mod.rs](../../../rust-executor/src/directory/mod.rs): `DirectoryRequest`, `DirectoryReply`, `TenantPlacement`.
- [directory/server.rs](../../../rust-executor/src/directory/server.rs): the socket, `Activate`, moves, failover.
- [directory/lease.rs](../../../rust-executor/src/directory/lease.rs): leases and reserved memory.
- [directory/placer.rs](../../../rust-executor/src/directory/placer.rs): the one placement rule.
- [directory/store.rs](../../../rust-executor/src/directory/store.rs) and [db/directory.rs](../../../rust-executor/src/db/directory.rs): the SQLite rows.
- [directory/client.rs](../../../rust-executor/src/directory/client.rs): the client and the node's heartbeat loop. [directory/node_client.rs](../../../rust-executor/src/directory/node_client.rs): the directory's call to a node. [directory/mover.rs](../../../rust-executor/src/directory/mover.rs): `MoveTenant`.
- [svc_kit/](../../../rust-executor/src/svc_kit/mod.rs): the call, retry, backoff and caller-token parts that the clients and the directory share.
- [directory_cmd.rs](../../../cli/src/directory_cmd.rs): the `directory` command.

</details>
