# Bots

A **bot** is a device key with the **bot mark** in a person's key log. It joins and leaves the log like any device. Links it signs carry `person` and `byBot`, and flows read `byBot`.

**Why:** A bot needs no rules of its own to act for a person: the key log already says which keys a person has and which no longer count. The mark lets a reader tell what the person's bot did from what the person did.

**Parent:** [Person identity](README.md)

<details><summary>How it works</summary>

1. A holder (an app, or a web page with the master key) opens a `bot` offer. An agent claims it, and the holder confirms ([Joining](joining.md)). The agent can be the main agent of its own executor or a managed agent.
2. The `add` lists the key with the bot mark (`kind: "bot"`). The DID document lists the key under `capabilityInvocation` only, with `coasys:bot: true`. The key has no `keyAgreement` entry and no device inbox.
3. The bot's agent does not speak for the person: it has no `identity`, writes no person profile and cannot log in to an executor with this key ([Key login](../key-login.md)).
4. The executor judges its links as the links of any device key ([Link verdicts](../../../perspectives/links/verdicts.md)).
5. In a flow, a bot's vote counts under the bot's own `did:key`, not as the person's ([Consensus](../../../perspectives/social-dna/flows/consensus.md)).
6. A `revoke` of the key removes the bot.
7. An agent that reads through MCP is told whose key each author's is: `identity`, `bot` and `same_identity_as_you` (**author facts**). They come from the key logs and hold now: a removed key is not the same identity, whatever the age of the message. `same_identity_as_you` is `true` by the rule that admits a link ([Link verdicts](../../../perspectives/links/verdicts.md)): the store confirmed the reader's log less than 60 seconds ago and no fork of it is recorded. When no log of the key could be read, it is `"unknown"`. For a key in the reader's own log, it is also `"unknown"` when the confirmation is older or the log has forked. A key in another identity's log is `false` even then.

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-core/src/state.rs](../../../../ad4m-identity-core/src/state.rs): `KeyState::is_bot`.
- [ad4m-identity-core/src/holder.rs](../../../../ad4m-identity-core/src/holder.rs): `open_bot_offer`, `check_bot_claim`, `sign_bot_add`, the steps of a page through `@coasys/identity-wasm`.
- [rust-executor/src/identity/resolver.rs](../../../../rust-executor/src/identity/resolver.rs): `key_speaks_for`, `CheckedLink::by_bot`.
- [rust-executor/src/identity/authors.rs](../../../../rust-executor/src/identity/authors.rs): `authors_of`, `AuthorFacts`.
- [rust-executor/src/perspectives/flow_instance/atom/mod.rs](../../../../rust-executor/src/perspectives/flow_instance/atom/mod.rs): `flow_person`.

</details>
