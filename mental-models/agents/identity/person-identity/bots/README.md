# Bots

A **bot** is a managed agent that acts for a person under a **bot grant** that the person controls. The person's key log lists the bot's `did:key` with the **bot mark** (the actions it may take, and until when), so the bot signs with its own key and never speaks for the person. The [web executor](../../../executor/web/stubs.md) runs no bots.

**Why:** A person can let a program act for them and give it no key that speaks for them. The key log gives every executor the same limit on the key. The bot grant lets the person pause, narrow or revoke the bot on its executor with no change to the log.

**Parent:** [Person identity](../README.md)

## Parts
- [Bot grant](grant.md): the limit that the executor keeps on a bot, and the check of each call and event.
- [Bot activity log](activity-log.md): what the executor records about a bot's calls.

<details><summary>How it works</summary>

```
 holder's app            identity store              executor of the bot
 open_bot (BotScope) ──► offer ◄──── claim ───────── bot.createAgent { name, offer }
 same match code ◄────── operator or app ◄────────── did, token, match code
 confirm ──────────────► log: add with the bot mark
                         operator or owner ────────► bot.setGrant (spaces, can, state)
                         bot (its token) ──────────► each call: grant, then log, then method guard
```

1. A holder opens a bot offer with `LinkFlow::open_bot`. Its `BotScope` holds `can` (`read`, `write`, `join`) and `expires`. `LinkFlow::open` refuses the offer kind `bot`.
2. The operator, or an app on the main agent, calls `bot.createAgent { name, offer }`. The name has 1 to 64 characters. The call needs no multi-user mode, and it also works on a `--custody-channel` executor.
3. The executor takes at most 16 bots of one owner and 256 in all (`MAX_BOTS_PER_OWNER`, `MAX_BOTS_PER_EXECUTOR`), revoked bots not counted; over a bound it answers `403 bot-limit` and leaves the offer open. Then it makes a [managed agent](../../../executor/managed-agents.md) with a user account `bot-<uuid>@bots.ad4m` and a random password, and claims the offer with the new agent's key (`claim_for_agent`). A bot's claim writes no join row and needs no accept. The offer string names no kind, so only the store's answer to the claim says whether the offer is a bot offer.
4. If the claim fails, or the offer is not a bot offer (`not-a-bot-offer`), the executor removes the user account and the key and answers the error. Else it adds the bot with an empty bot grant.
5. The answer holds the bot's DID and key, the owner, the offer id and expiry, the match code and a token. The token is an [app grant](../../../access/app-grants.md) on the bot's agent with `get_user_default_capabilities()`.
6. The holder sees the same match code and confirms. The `add` lists the key with the bot mark ([Joining](../joining.md)). Until then, the [bot grant](grant.md) check refuses each action, and an action that the grant allows is refused with `bot-unbound`.
7. A bot key does not speak for the person. The executor binds no identity to the bot's agent, and a [key login](../../key-login.md) with a bot key is refused.
8. A bot's link has an anchor: a seq in the key log of its owner. A reader gives a `valid` link of a bot the owner as `person`, and `byBot` ([Link verdicts](../../../../perspectives/links/verdicts.md)). In a [flow](../../../../perspectives/social-dna/flows/consensus.md), a bot counts under its own DID.
9. `bot.list` and `bot.grant` answer each bot with its grant and the state of its key in the owner's log (key id, verdict, `can`, `expires`; `null` when the executor cannot read it).

The SDK calls are `Ad4mClient.bot` ([TypeScript SDK](../../../interfaces/typescript-sdk/README.md)).

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/bots/](../../../../../rust-executor/src/bots): `mod.rs` (the registry and the checks), `service.rs` (`create`, `set_grant`, `list`, `activity`), `log.rs`; rules in its [AGENTS.md](../../../../../rust-executor/src/bots/AGENTS.md).
- [rust-executor/src/api/bots_ws.rs](../../../../../rust-executor/src/api/bots_ws.rs): the `bot.*` methods and their guards.
- [rust-executor/src/db/bots.rs](../../../../../rust-executor/src/db/bots.rs): `BotRow`, `BotGrantRow`, the activity log table.
- [rust-executor/src/identity/claim.rs](../../../../../rust-executor/src/identity/claim.rs): `claim_for_agent`.
- [rust-executor/src/identity/bot_key.rs](../../../../../rust-executor/src/identity/bot_key.rs): `IdentityService::bot_key`, `bot_key_now`.
- [ad4m-identity-client/src/flows/link.rs](../../../../../ad4m-identity-client/src/flows/link.rs): `LinkFlow::open_bot`.
- [core/src/bot/BotClient.ts](../../../../../core/src/bot/BotClient.ts): `BotClient`.

</details>
