# Node agent

The **node agent** (`ad4m-executor node`) supervises one executor process per hosted instance on one machine. It starts, restarts, limits and unlocks those executors, and proxies client connections to them. It runs only when its command runs.

**Why:** One process per instance keeps instances apart by the operating system, not by the executor. An instance is a multi-user host: one process, one data folder, a whole team. A paid instance never suspends, so a client never waits for a start. (In code and in the wire the unit the node places is still called a "tenant"; here it means the instance. The multi-user host's own "tenant", a person in an instance, is another thing.)

**Parent:** [Executor](README.md)

**Used by:** the [gateway](gateway.md) dials the proxy (`/t/<instance>/<path>`); the node heartbeat tells the directory where that proxy listens.

<details><summary>How it works</summary>

1. A placement layer sends `NodeRequest` (`ensure`, `drain`, `release`, `status`) with the instance and an epoch to the control socket (`POST /node`, bearer token). A request with an epoch below the one held for the instance is refused (409 `staleEpoch`). The node keeps epochs, the last snapshot and drains in `node-state.json`, and starts every instance of that file when the node starts.
2. The node starts an instance through the tenant unit (`hosting::tenant_unit`), in a `systemd-run --user --scope` cgroup with `MemoryMax`, `TasksMax` and `prlimit --nofile` when the machine delegates cgroups v2. Otherwise the limit is reported as `not enforced` in `status`. A child that systemd reports as `oom-kill` makes the instance `limited`: it stays down until an `ensure`. Any other death restarts the instance with a backoff, and `failed` after too many in a row. A reconcile loop (every 100 ms) starts an instance that is `stopped` (its executor gone, its record kept) and enforces the fence.
3. A client connects to the proxy with `/t/<instance>/<path>`. The proxy relays to a running instance and holds the connection while it starts. It never starts an instance: an instance the node does not run is `404`, a drained one `410`, one that is not running `421`. Bytes and open connections are not counted.
4. **Unlock.** The node unlocks every instance itself, at first start, restart, move and failover. The passphrase is HMAC-SHA256 of the node secret over `ad4m-instance-unlock:<instance>` (as `tenant_admin_credential` derives the operator credential). The node writes it to `<data root>/.run/<instance>.unlock` (folder `0700`, file `0600`) before each start and gives the child only the file's path (`AD4M_UNLOCK_PASSPHRASE_FILE`), so it is in no argv and no environment and is never logged. The executor unlocks its agent from that file at start; on an instance's first start there is no agent yet, so the node calls `agent.generate` with the passphrase over loopback. The node then waits until the agent is unlocked (a child that does not settle in 30 s is killed). The file is removed when the child stops, is fenced or fails to start, and `.run` is swept at node start. Members never see the passphrase.
5. **Security property.** Whoever holds the node secret can unlock every instance the node can run. Coasys operates the nodes, so Coasys can read every instance's data. The alternative is a passphrase fetched from sealed storage in the production hosting backend, one secret for each instance and never derived from a secret the node holds; it is not built.
6. A node started with `--directory-url` joins a [tenant directory](directory.md) and is **fenced** by its lease. It serves nothing before its first renewal. It renews with a heartbeat every `--directory-renew-ms`; a lease counts from the moment the heartbeat was sent. A node with no valid lease, or with an instance the directory does not place on it, refuses that instance's proxy and `ensure` (421 `fenced`) and kills its executor with no snapshot, so it cannot overwrite the new owner's data. A lapsed lease keeps the instance's folder; an instance the directory placed elsewhere loses its folder. `ensure` makes the node own the instance at once. The proxy checks the fence on every relayed chunk, so a connection open when the lease ends is cut. With `--snapshot-interval-secs` the node has each executor write a live snapshot and uploads it ([tenant move](tenant-move.md)); `ensure` with a snapshot reference restores from another node, and `drain` keeps the folder until `release`. A planned stop stops the instances, snapshots them and then tells the directory that the node leaves.

</details>

<details><summary>Where in the code</summary>

- [node/mod.rs](../../../rust-executor/src/node/mod.rs): requests, replies, config, the control socket.
- [node/supervisor.rs](../../../rust-executor/src/node/supervisor.rs): phases, epochs, restart, the reconcile loop, the unlock file, drain.
- [node/limits.rs](../../../rust-executor/src/node/limits.rs): cgroup and `prlimit` launch, capability probe, OOM classification.
- [node/fence.rs](../../../rust-executor/src/node/fence.rs): the lease fence.
- [node/proxy.rs](../../../rust-executor/src/node/proxy.rs): the relay.
- [node_cmd.rs](../../../cli/src/node_cmd.rs): the `node` command; the `node` section of the config file.
- [tenant_unit.rs](../../../rust-executor/src/hosting/tenant_unit.rs): one instance's executor process, its snapshot and `settle_agent`.

</details>
