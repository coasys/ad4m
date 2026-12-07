# Bot grant

A **bot grant** is the limit that the hosting executor keeps on a [bot](README.md): its spaces, the actions `read`, `write` and `join`, an optional expiry, and a state (`active`, `paused` or `revoked`). The executor checks each call and event of the bot against the grant, then against the bot's key in its owner's key log.

**Why:** The person changes the bot grant on one executor, and the change applies at once with no change to the key log. The key log stays the upper limit, so a grant cannot give an action that the log does not give the key.

**Parent:** [Bots](README.md)

<details><summary>How it works</summary>

```
call of a bot's session
  1 grant: state, expiry, action, space   ──► 403 bot-revoked, bot-grant, bot-paused, bot-expired, not-in-can
  2 owner's log: bot mark, verdict, scope ──► 403 bot-unbound, bot-revoked, bot-expired, not-in-can
                                              503 store-unavailable
  3 write or join: meta.reason            ──► 400 reason-required
  4 method guard (the same as for any session)
  5 handler
```

1. A new bot grant is `active` and empty: no space and no action. A space is a perspective UUID or a neighbourhood URL.
2. `bot.setGrant` replaces the spaces, the actions, the expiry and the state. It names the version that it changes, and another version is refused (`409`). A revoked bot grant never changes. A grant holds at most 100 spaces. When the executor can read the key, it refuses an action that the key's scope does not hold (`not-in-can`).
3. Every caller but the operator sees only the bots whose owner is the person of the agent that it acts as. `bot.grant` and `bot.list` need `agent` `READ`, and `bot.setGrant` needs `agent` `UPDATE`, so a [managed agent](../../../executor/managed-agents.md) of the owner calls them too. `bot.createAgent` needs the operator, or `agent` `UPDATE` on the main agent. No `bot.*` method is in a grant, so a bot never sets its own grant.
4. An app may narrow and pause. A change that **widens** (`widens`: a new space, a new action, a later or removed expiry, or `paused` to `active`) and a revoke, which is final, need the operator or a [user's login](../../../access/sessions.md); an [app grant](../../../access/app-grants.md) gets `403 login-required`.
5. **Reach** (`reach`) says what a call does. A call of `agent.get`, `agent.status` or a method with the [guard](../../../access/checks.md) `Open` is the bot's own: unless the grant is revoked, it skips steps 1 to 3 of the diagram. A read or a write of one perspective is an action in that space. `neighbourhood.join` is `join` on the URL. A bot reads an [expression](../../signing-and-verification.md) only with `perspective.getLinkedExpression`, a `read` in that space. It answers when a link of the space that has a valid signature names the address as its source or target. The predicate does not matter, so each such link also lets the bot read what it names, and a bot with `write` can add one for any address that it knows. The reads that name no space (`expression.get`, `getMany`, `getRaw`, `interactions`) are outside each grant. Every other method is outside each grant (`bot-grant`), including the methods that change a perspective itself or run work on it.
6. A perspective is in the grant when its UUID or its neighbourhood URL is.
7. For a `read`, the log check reads the owner's log from the identity store first when the cached copy is older than 5 minutes (`BOT_KEY_MAX_AGE`). For a `write` or a `join` it reads the store on each call. When the store does not answer, it takes the cached copy only if the store gave it less than 30 seconds ago (`BOT_WRITE_GRACE`), else it answers `503`.
8. The bot grant check runs before the [method guard](../../../access/checks.md). It does not replace the guard: the bot also needs the capability and the ownership that the method asks for. An [MCP](../../../interfaces/mcp-server.md) tool that reaches a perspective with no method runs the same two checks. The HTTP routes are outside each grant. While the bot registry has not loaded, the executor cannot tell a bot from a person, so it refuses every managed agent's session on the HTTP routes too (`503`), as it does on RPC.
9. **Events.** A bot's `events.watch` names its perspectives, and each one is checked as a `read`. A watch of every perspective is refused. The executor then checks each [event](../../../interfaces/events.md) before it sends it, except `subscription-ended`. It drops an event of a perspective that the bot may not read now. When the dropped event is a [live query](../../../../perspectives/querying/live-queries.md) update, it also ends the bot's live queries on that perspective on that connection. A revoked bot grant or a revoked key ends the stream.
10. **End.** `bot.setGrant` ends the bot's live queries on the perspectives that the old or the new spaces name. A revoke also ends the bot's [sessions](../../../access/sessions.md).
11. When the owner's log revokes or unlinks the bot's key, the executor ends the bot's sessions: when it sees the verdict change, and else at its next check of each bot key (every 5 minutes). When that check finds an expired key, it ends the bot's live queries. For [link verdicts](../../../../perspectives/links/verdicts.md), an unlink of a bot key takes back no link that anchors below the unlink, also one that the key signs later.
12. The executor loads the bot grants from its database at start. If it cannot, it refuses each managed agent's session (`503 bots-unavailable`).

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/bots/mod.rs](../../../../../rust-executor/src/bots/mod.rs): `reach`, `widens`, `decide_grant`, `decide_key`, `decide_reason`, `admit`, `admit_watch`, `delivery`, `init`, `classify`.
- [rust-executor/src/bots/service.rs](../../../../../rust-executor/src/bots/service.rs): `set_grant`.
- [rust-executor/src/api/expressions_ws.rs](../../../../../rust-executor/src/api/expressions_ws.rs): `get_linked_expression`.
- [rust-executor/src/api/ws_handler.rs](../../../../../rust-executor/src/api/ws_handler.rs): `admit_guarded`.
- [rust-executor/src/mcp/tools/mod.rs](../../../../../rust-executor/src/mcp/tools/mod.rs): `admitted_perspective`.
- [rust-executor/src/api/auth.rs](../../../../../rust-executor/src/api/auth.rs): the refusal of a bot on an HTTP route.
- [rust-executor/src/api/ws_rpc.rs](../../../../../rust-executor/src/api/ws_rpc.rs), [rust-executor/src/api/events_ws.rs](../../../../../rust-executor/src/api/events_ws.rs): the check of a watch and of each event.
- [rust-executor/src/identity/key_login.rs](../../../../../rust-executor/src/identity/key_login.rs): `end_revoked_bot`, `recheck_bot_keys`.
- [rust-executor/src/identity/bot_key.rs](../../../../../rust-executor/src/identity/bot_key.rs): `bot_key`, `bot_key_now`, `BOT_KEY_MAX_AGE`, `BOT_WRITE_GRACE`.

</details>
