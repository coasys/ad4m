# Bot activity log

The **activity log** is the executor's record of what a [bot](README.md) did: each write and join that passed the [bot grant](grant.md) check, and each call that the check of a dispatched call or of `events.watch` refused. An entry holds the time, the method, the action, the space, the bot's reason and the outcome.

**Why:** The person can see what the bot did and why. The executor writes the entry before a write or a join runs, so a write or a join never runs without one.

**Parent:** [Bots](README.md)

<details><summary>How it works</summary>

1. The reason is `meta.reason` of an RPC request, or the `reason` argument of an [MCP](../../../interfaces/mcp-server.md) tool call. The executor keeps its first 280 characters. A write or a join without a reason is refused. Of the space, the executor keeps the first 512 characters: a join names the URL the call gives.
2. For a write or a join, the executor writes the entry with the outcome `started`. If it cannot write the entry, the call does not run (`503 log-unavailable`).
3. When the call answers, the outcome becomes `allowed`, or `failed:<status>`. A call that gives no answer (cancelled or a panic) becomes `interrupted`. The outcome is that of the answer, and a write is not a transaction: a part of the work of a `failed` or `interrupted` write can be applied.
4. For a refused call, the outcome is the code of the refusal. If the executor cannot write this entry, the call stays refused.
5. Allowed reads and calls on the bot's own session get no entry. The refusal of an MCP tool that a bot cannot call gets no entry.
6. An entry names a perspective by its neighbourhood URL when it has one, else by its UUID.
7. The executor keeps the newest 10 000 entries of each bot, for 30 days at most. It removes older entries once each hour.
8. `bot.log { bot, before?, limit? }` answers the entries, newest first: 50 by default, 200 at most. It needs the operator, or `agent` `READ` on the main agent, with the same bot ownership rule as `bot.setGrant` ([Bot grant](grant.md)).
9. A revoke of the bot keeps its log. A database export does not include the bots or their logs.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/bots/log.rs](../../../../../rust-executor/src/bots/log.rs): `Pending`, `record`, `sweep`, `KEEP_PER_BOT`, `MAX_AGE`.
- [rust-executor/src/bots/mod.rs](../../../../../rust-executor/src/bots/mod.rs): `admit`, `admit_watch`, `as_logged`.
- [rust-executor/src/mcp/tools/mod.rs](../../../../../rust-executor/src/mcp/tools/mod.rs): `get_logged_writable_perspective` (the entry of an MCP write with no method).
- [rust-executor/src/bots/service.rs](../../../../../rust-executor/src/bots/service.rs): `activity`.
- [rust-executor/src/db/bots.rs](../../../../../rust-executor/src/db/bots.rs): the activity log table.

</details>
