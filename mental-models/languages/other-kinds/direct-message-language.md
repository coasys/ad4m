# Direct message language

The **direct message language** is a language template for one agent's inbox. Applying it with `recipient_did` gives that agent a language, and a Holochain network, of its own. A sender leaves message links in it with `perspectiveCommit`, or signals them with `telepresenceSendSignal` while the recipient is online; the recipient reads them with `perspectiveSyncSync` and `perspectiveSyncRender` and sets its status with `telepresenceSetOnlineStatus`. Every message is sealed to the recipient's DID before it leaves the sender.

**Why:** An inbox is a write-only drop box for everyone but its owner, which the commit, sync and telepresence capabilities already express, so it needs no capability of its own. Sealing in the language keeps message text off the network and lets only the recipient's executor, acting as the recipient, open it.

**Parent:** [Other language kinds](README.md)

<details><summary>How it works</summary>

1. A message is one link: `<recipient DID> ad4m://message <literal:json:…>`, signed by the sender; the target is the message as its sender signed it (a `PerspectiveExpression`). `sealMessage` seals the link's JSON to the recipient's DID in the host's sealed-box format.
2. `perspectiveCommit` stores each box as a public `InboxMessage` linked from the recipient's anchor; `telepresenceSendSignal` signals it to the recipient's registered agents, whose zome keeps it as a private `StoredMessage`.
3. The recipient's Holochain agent is not in the template: each language and each local user get their own key. The recipient registers its agent (`RecipientAgent`), signed with its DID key, the first time it reads or sets its status; validation checks that signature.
4. `perspectiveSyncSync` copies new inbox messages onto the recipient's private chain and opens them with `agentOpenSealed`; `perspectiveSyncRender` opens all of them. Both refuse any acting agent but the recipient.
5. A signalled message reaches the language as the recipient, which opens it and passes the message to the runtime with `emitTelepresenceSignal`.
6. No entry or link of the network is ever updated or deleted.
7. The executor templates an inbox itself from the seed's template and the recipient's DID, for its own agents and for the agents they write to: the address is the same on every executor. An agent's own inbox is also named in its profile (`directMessageLanguage`).

</details>

<details><summary>Where in the code</summary>

- [bootstrap-languages/direct-message-language/index.ts](../../../bootstrap-languages/direct-message-language/index.ts): the capabilities.
- [bootstrap-languages/direct-message-language/src/messages.ts](../../../bootstrap-languages/direct-message-language/src/messages.ts), [src/seal.ts](../../../bootstrap-languages/direct-message-language/src/seal.ts): message links and sealing.
- [bootstrap-languages/direct-message-language/hc-dna/](../../../bootstrap-languages/direct-message-language/hc-dna): the DNA, its validation and its sweettest.
- [rust-executor/src/direct_messages/](../../../rust-executor/src/direct_messages): the runtime calls on it (`runtime.sendFriendMessage`, `runtime.inbox`, status).
- [docs-src/ad4m-social-conventions.md](../../../docs-src/ad4m-social-conventions.md): the inbox pattern it follows.

</details>
