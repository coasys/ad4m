# Node agent

The **node agent** (`ad4m-executor node`) supervises one executor process per hosted tenant on one machine. It starts, restarts, limits, suspends and wakes those executors, and proxies client connections to them. It runs only when its command runs.

**Why:** One process per tenant keeps tenants apart by the operating system, not by the executor. A tenant that nobody uses costs no memory: it is a snapshot until a client connects.

**Parent:** [Executor](README.md)

**Used by:** the [gateway](gateway.md) dials the proxy (`/t/<tenant>/<path>`); the node heartbeat tells the directory where that proxy listens.

<details><summary>How it works</summary>

1. A placement layer sends `NodeRequest` (`ensure`, `suspend`, `drain`, `release`, `status`) with the tenant and an epoch to the control socket (`POST /node`, bearer token). A request with an epoch below the one held for the tenant is refused (409 `staleEpoch`). The node keeps epochs, the last snapshot and drains in `node-state.json`.
2. The node starts a tenant through the tenant unit (`hosting::tenant_unit`), in a `systemd-run --user --scope` cgroup with `MemoryMax`, `TasksMax` and `prlimit --nofile` when the machine delegates cgroups v2. Otherwise the limit is reported as `not enforced` in `status`. A child that systemd reports as `oom-kill` makes the tenant `limited`: it stays down until an `ensure`. Any other death restarts the tenant with a backoff, and `failed` after too many in a row.
3. A client connects to the proxy with `/t/<tenant>/<path>`. The proxy wakes a suspended tenant (restore or start), holds the connection until the executor is ready, then relays bytes both ways. Bytes and open connections are the tenant's activity.
4. The idle sweep suspends a tenant after `IdlePolicy` seconds without activity: stop, then snapshot. `AfterUnlessTriggers` keeps a tenant that holds a live query subscription or a granted notification, read from its `GET /metrics`. A tenant that cannot say what it holds is kept.
5. A woken executor has a locked agent: whoever holds the passphrase unlocks it.
6. A node started with `--directory-url` joins a [tenant directory](directory.md) and is **fenced** by its lease. It serves nothing before its first renewal. It renews with a heartbeat every `--directory-renew-ms`; a lease counts from the moment the heartbeat was sent. A node with no valid lease, or with a tenant the directory does not place on it, refuses that tenant's proxy and `ensure` (421 `fenced`) and kills its executor with no snapshot, so it cannot overwrite the new owner's data. A lapsed lease keeps the tenant's folder; a tenant the directory placed elsewhere loses its folder. `ensure` makes the node own the tenant at once. The proxy checks the fence on every relayed chunk, so a connection open when the lease ends is cut. With `--snapshot-interval-secs` the node has each executor write a live snapshot and uploads it ([tenant move](tenant-move.md)); `ensure` with a snapshot reference restores from another node, and `drain` keeps the folder until `release`. A planned stop stops the tenants, snapshots them and then tells the directory that the node leaves.

</details>

<details><summary>Where in the code</summary>

- [node/mod.rs](../../../rust-executor/src/node/mod.rs): requests, replies, config, the control socket.
- [node/supervisor.rs](../../../rust-executor/src/node/supervisor.rs): phases, epochs, restart, wake, suspend, drain.
- [node/limits.rs](../../../rust-executor/src/node/limits.rs): cgroup and `prlimit` launch, capability probe, OOM classification.
- [node/fence.rs](../../../rust-executor/src/node/fence.rs): the lease fence.
- [node/idle.rs](../../../rust-executor/src/node/idle.rs): `IdlePolicy`, activity, trigger read.
- [node/proxy.rs](../../../rust-executor/src/node/proxy.rs): the wake-and-hold relay.
- [node_cmd.rs](../../../cli/src/node_cmd.rs): the `node` command; the `node` section of the config file.
- [tenant_unit.rs](../../../rust-executor/src/hosting/tenant_unit.rs): one tenant's executor process and its snapshot.

</details>
