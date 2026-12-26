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
2. An instance has a placement (`unplaced`, `starting`, `running`, `moving`, `failed_over`, `held`), a node and an epoch. Every change of where the tenant is raises the epoch: a placement, a failover and `BeginMove`. The store refuses to lower an epoch.
3. `Register` (the hosting backend creates an instance) adds it to the directory and does what `Activate` does; an instance that is already known keeps the need it has. `Activate` for a known instance that has no live node asks the placer for a node, stores the placement at the next epoch, and calls the node's `ensure` with that epoch. `Activate` and `Resolve` for an instance that was never registered answer `notFound` and store nothing. A `Register` that finds no node stores nothing either, so it can be sent again. **Repeats are safe without request keys:** one lock for each tenant makes two calls one placement, `Activate` of an instance that runs returns its placement unchanged, and a stale epoch is refused by the node. When the node fails, the instance goes back to its old state.
   **Hold and release (billing).** `Hold` stops an instance and keeps its data: the directory raises the epoch and sends the node a `drain` at it. The node stops the executor, stores a snapshot, keeps the folder and does not restart the instance. The record is `held` and keeps its node, so the node's lease still lists the instance and the fence keeps the folder. A held instance is not failed over, not moved and not placed, and the gateway answers its calls `423 held`. `Release` sends `ensure` at the next epoch to the same node, which clears the drain and starts the executor from that folder, and answers when the executor is ready. When that node is gone, the instance is placed on any node with room and starts from its last snapshot. `Release` of an instance that is not held makes sure it runs. `Hold` of a held instance and `Release` of a running one answer `ok`; an unknown instance answers `notFound`; a `Hold` of an instance with an open `BeginMove` is `refused`, and a `Hold` during a `MoveTenant` waits for it and then holds the instance where it landed. The platform sends both with the gateway token.
4. The placer takes the node with the most free memory (a tie goes to the lower node name). A node's free memory is its last heartbeat minus what the directory placed on it since.
5. A node whose lease ends is taken out, and its tenants get a new epoch. A tenant that ran is placed on another node at once and reported as a `failover` line on stdout with the times of detection, placement and readiness. An instance that was `starting` is placed again. An instance that finds no node is tried again every second. `NodeLeaving` (sent by a node after it stopped its tenants) does the same without the wait. The instance restores its newest snapshot, and the shard rows do not roll back with it: the node that starts it reports each shard the directory places there and the restored executor lacks (`LoseShard`), and the shard turns `lost` ([space shards](space-shards.md)).
6. `BeginMove` raises the epoch and keeps both nodes owned: the tenant stays on its source, and the target may `ensure` it. `FinishMove` with the current epoch makes the target the owner and stores the new data version. `Resolve` answers the source during a move. `MoveTenant` runs the whole move in the directory ([tenant move](tenant-move.md)). A placement the directory returns carries the node's proxy address (`proxyUrl`, from the node's last heartbeat; it is not stored), which the [gateway](gateway.md) dials.
7. Two tokens tell the callers apart: the node token may only send `NodeHeartbeat` and `NodeLeaving`, the gateway token may send the other requests (`Hold` and `Release` among them). 
8. After the directory restarts, every node it knew gets one lease time to heartbeat.

</details>

<details><summary>Where in the code</summary>

- [directory/mod.rs](../../../rust-executor/src/directory/mod.rs): `DirectoryRequest`, `DirectoryReply`, `TenantPlacement`.
- [directory/server.rs](../../../rust-executor/src/directory/server.rs): the socket, `Activate`, moves, failover.
- [directory/hold.rs](../../../rust-executor/src/directory/hold.rs): `Hold` and `Release`.
- [directory/lease.rs](../../../rust-executor/src/directory/lease.rs): leases and reserved memory.
- [directory/placer.rs](../../../rust-executor/src/directory/placer.rs): the one placement rule.
- [directory/store.rs](../../../rust-executor/src/directory/store.rs) and [db/directory.rs](../../../rust-executor/src/db/directory.rs): the SQLite rows.
- [directory/client.rs](../../../rust-executor/src/directory/client.rs): the client and the node's heartbeat loop. [directory/node_client.rs](../../../rust-executor/src/directory/node_client.rs): the directory's call to a node. [directory/mover.rs](../../../rust-executor/src/directory/mover.rs): `MoveTenant`.
- [svc_kit/](../../../rust-executor/src/svc_kit/mod.rs): the call, retry, backoff and caller-token parts that the clients and the directory share.
- [directory_cmd.rs](../../../cli/src/directory_cmd.rs): the `directory` command.

</details>
