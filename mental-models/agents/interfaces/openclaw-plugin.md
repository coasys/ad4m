# OpenClaw plugin

The **OpenClaw plugin** (`@coasys/openclaw-ad4m`) connects an OpenClaw gateway, a host for AI agents, to one executor. It offers the executor's MCP tools to the gateway's agents, and wakes them on mentions. Its command `/ad4m_bot` joins a person's identity as a [bot](../identity/person-identity/bots.md).

**Why:** The offer link holds a secret, and the join needs the operator. The gateway runs a command without the model, so the link reaches no prompt, and it refuses a command with `requiredScopes: operator.admin` to everyone but an owner.

**Parent:** [Executor interfaces](README.md)

<details><summary>How it works</summary>

The plugin starts its own executor (managed mode) or uses a running one (external mode). In external mode the tools and the waker use `token`, and only `/ad4m_bot` reads the admin credential, from `adminCredentialFile`.

| Command | Effect |
|---|---|
| `/ad4m_bot <link>` | shows whose identity the link names; claims nothing |
| `/ad4m_bot yes` | claims the offer ([Joining](../identity/person-identity/joining.md)) and answers the match code |
| `/ad4m_bot no` | ends it: nobody follows the claim any more; if the executor could not cancel it, it can still bind |
| `/ad4m_bot status` | says whose bot the agent is, or that a claim waits |

1. **Loopback only.** One function (`BotJoin.open`) reads the admin credential and connects. It refuses an `executorUrl` that is not on loopback, for a command and for a saved claim.
2. **One conversation.** A link and its claim belong to their asker (`askerOf`): the gateway's agent, session, channel, account, chat, thread and sender. Only the same asker confirms, cancels or sees the match code. The command does nothing when the gateway leaves out the agent, session, channel or sender. A gateway client with the scope `operator.admin` needs no sender.
3. **One agent.** The claim adds the executor's main agent. The DID that the tool `get_my_did` answers must be that agent's DID, when the link comes and again at `yes`. So a `token` of a managed agent is refused.
4. **Saved claim.** The plugin saves the claim (offer id, identity, asker, agent DID, match code, state) in its state folder before it asks the executor. The file holds neither the link nor the credential.
5. **Restart.** A stop ends all work and drops a link without a `yes`. The next start follows a saved claim that waits for the person, if the executor is on loopback and the agent is the same. Otherwise the claim stays saved. It does not follow a claim that got no answer from the executor, or one after `no`; `no` can still cancel both. If it can not write a `no` down, it removes the saved claim.
6. To follow a claim is to ask `identity.joinStatus`, the call that binds the agent. When the offer is spent and the log lists the key with the bot mark, the plugin wakes the gateway's agent that was asked. It keeps the result until the gateway takes the wake.
7. **Cancel.** The executor saves a claim before it asks the identity store, so the plugin cancels a claim that was refused. A cancel that did not reach the executor does not stop a `joinStatus` the executor already runs, which can still bind. Then the plugin asks `identity.status`, which binds nothing, until the offer ends, and wakes the agent if it joined.

</details>

<details><summary>Where in the code</summary>

- [plugins/ad4m/botJoin.ts](../../../plugins/ad4m/botJoin.ts): `registerBotCommand`, `askerOf`, `BotJoin`, `stopBotJoin`.
- [plugins/ad4m/index.ts](../../../plugins/ad4m/index.ts): the plugin: tools, services, wiring of the command.
- [plugins/ad4m/wakerHelpers.ts](../../../plugins/ad4m/wakerHelpers.ts): `sendWake`.
- [plugins/ad4m/README.md](../../../plugins/ad4m/README.md): setup, config keys, the steps for the person.

</details>
