# Shard balancer

The **balancer** moves one perspective off an instance that is too hot, by itself. It runs inside the [directory](directory.md) process, on a timer, and uses the same `Mover` as an operator does. It is off unless the directory is started with `--balancer-interval-ms`.

**Why:** A fleet of [space shards](space-shards.md) has no request-level load balancing. A space is a small group, so where a perspective lives is the balance. A move of one shard is cheap and does not stop the other perspectives of the instance, so a balancer only has to choose which shard goes where.

**Parent:** [Space shards](space-shards.md)

<details><summary>How it works</summary>

**The signal.** One number per perspective, its **heat**: the writes it took per second since the last look. The write gate counts each write it admits, by perspective (`admitted_writes`). The executor answers `shard.stats` (operator only) with one entry for each perspective it holds: `uuid`, `bytes` (the size of its store folder), `writes` (the count since the executor started) and `movable` (`false` for a neighbourhood). The balancer keeps the last count of each (instance, perspective) and divides the difference by the time between two reads. The **load** of an instance is the sum of the heat of its perspectives. Its **capacity** is one configured number of writes per second, the same for each instance.

**What the signal leaves out.** Reads, subscriptions and query cost are not counted; the process memory and CPU of the instance are not read (the node's `NodeStatus` carries only the RSS of a whole instance, which cannot tell which perspective to move). A write that does not pass the RPC dispatch (a link language, a flow pass) is not counted. The count starts again at zero when an executor restarts; the balancer takes a lower count as a restart. The size of a perspective is read only to prefer the cheaper move.

**The policy.** `choose_move` is a pure function. It takes the instances (capacity, perspectives with bytes, heat, `moving`, `movable` and the time since the balancer moved it) and the two marks, and answers at most one move.

1. Nothing moves while any shard is `moving`: one move at a time in the fleet.
2. A **source** is an instance whose load is at or above the high mark (a share of its capacity). The hottest source goes first.
3. A shard may move if it is movable, is not `moving`, has heat above zero and did not move within the **cooldown**.
4. Its **target** is the other instance with the lowest load after the move, and only if that load stays *below the low mark*. A tie goes to the name that sorts first. No such instance: the shard stays.
5. Of the shards that bring the source under the high mark alone, the one with the fewest bytes goes (then the hotter, then the name). If none does, the hottest goes, which gives partial relief; the next look continues, with the cooldown on the moved shard.

The low mark is below the high mark. A shard that moved leaves its source under the high mark and sits on a target under the low mark, so neither is a source at the next look and the shard does not move back. The cooldown (kept in the balancer's memory, so it starts again on a restart) covers a shard whose heat changes by itself.

**The loop.** `Balancer::run` looks at the fleet every interval. A look reads the running instances and the shards from the directory (`Directory::fleet`), asks every instance for `shard.stats` through the node's proxy, computes the heat, calls `choose_move` and runs `Mover::move_shard` for the move. The move runs inside the loop, so the next look follows it. A look where any instance cannot be read decides nothing. A shard that stays `moving` at the same epoch for the **stale time** has no mover any more (the directory with the balancer in it died during the move): the look then calls `Mover::end_stale_move`, which opens the source's gate, drops the target's copy and abandons the move in the directory, and the shard stays where it was (result `recovered: …`). The first look at a perspective has no earlier count, so its heat is zero.

Each look is one `Decision`: the load of each instance, the chosen shard with its bytes and heat, the result (`none`, `moved`, `recovered: …`, `failed: …` or `skipped: …`), the time to read the stats and the time of the move, and the `ShardMoveReport`. The directory logs it as one line and prints it as `balancer <json>` on its output.

**Configuration.** `ad4m-executor directory --balancer-interval-ms N --balancer-capacity W` turns it on; `--balancer-high` (0.8), `--balancer-low` (0.5) `--balancer-cooldown-ms` (600000) and `--balancer-stale-move-ms` (2700000, longer than any move) set the rest. A setting that is absent does nothing. It needs `AD4M_NODE_SECRET`: the balancer calls an instance as its operator with the credential derived from it.

**Gaps.**
- The balancer assumes that each owner of a perspective has an account on every instance. It does not check; a move to an instance without the account would leave the member without the perspective ([what a member needs](space-shards.md)).
- One capacity for all instances; the load is write rate only.
- One move at a time in the whole fleet, and only local perspectives.
- It never moves instances between nodes; the placer and `MoveTenant` do that.
- The cooldown is not stored: a restart of the directory forgets it.
- A move by an operator that runs longer than the stale time is ended by the balancer.

</details>

<details><summary>Where in the code</summary>

- [shard/balancer.rs](../../../rust-executor/src/shard/balancer.rs): `choose_move` (the policy), `Balancer` (the loop), `Decision`.
- [shard/stats.rs](../../../rust-executor/src/shard/stats.rs), [shard/gate.rs](../../../rust-executor/src/shard/gate.rs), [api/shard_ws.rs](../../../rust-executor/src/api/shard_ws.rs): `shard.stats`, the write count at the gate.
- [directory/shards.rs](../../../rust-executor/src/directory/shards.rs): `Directory::fleet`.
- [shard/mover.rs](../../../rust-executor/src/shard/mover.rs): `Mover::stats_of` and `Mover::move_shard`.
- [cli/src/directory_cmd.rs](../../../cli/src/directory_cmd.rs): the flags and the start of the loop.
- [cli/tests/space_shard.rs](../../../cli/tests/space_shard.rs): `the_balancer_moves_a_shard_off_a_hot_instance_and_does_not_move_it_back`, `the_balancer_ends_a_move_whose_mover_died`.

</details>
