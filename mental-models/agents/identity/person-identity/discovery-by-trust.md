# Discovery by trust

**Discovery by trust** answers "who do my friends' friends know in context C?" by asking contacts, hop by hop, with no index of people. A person asks the contacts they hold a [relationship credential](relationship-credentials.md) with in that context. A contact passes the ask on, or offers itself, only when its person turned that on for the context.

**Why:** A list of everyone would be a global index. Asking along credentials shows a person only people that someone they trust chose to show, and each person who is asked can say no without the asker learning why.

**Parent:** [Person identity](README.md)

<details><summary>How it works</summary>

1. Three messages carry it, as bodies of the [device inbox](store-data/device-inbox.md): `DiscoveryAsk` (context, hops left, a nonce, a fresh key of the asker, `reply_to`, and the route back, `ret`), `DiscoveryAnswer` (sealed offers) and `DiscoveryRoute` (a hop's own sealed note). A device key of the sender signs each, and the receiver checks the key against the sender's log.
2. The executor makes the sealed text and the app carries it to the executor it names (`out: [{to, sealed}]`): no store route and no neighbourhood joins a person and a contact's contact. The app passes the person's own credentials (`vrcs`, read from the [private record](store-data/private-record.md)) to both calls, because the executor keeps none: it picks the contacts of the context from them and checks each one it uses against both logs before it seals to that contact. `identity.discoveryAsk` starts it, `identity.discoveryReceive` opens a message and returns what to send next and, for the asker, the introductions.
3. A contact answers only a sender it holds a valid credential with in the asked context. With `relay` on for the context and hops left, it asks its other contacts of the context with one hop less. With no hops left and `introduce` on, it opens a relationship offer and seals it to `reply_to`, so the far end does not learn who asked. In every other case it sends nothing: a refusal looks like having no contacts.
4. A hop that passes an ask on seals, to its own device key, who asked it, and puts that text in `ret`. The far end's answer carries `ret` back, and the hop opens it and sends the answer on with its own hint. A hop keeps nothing between the two messages. Only the asker keeps the ask (its key, nonce and contacts, in memory, for 1 hour), and it opens an answer only from a contact it asked.
5. The asker gets `intros` (the offers, which neither the contacts between nor the store read) and passes one to `identity.vrcPropose`. The credential is made as by [QR code](relationship-credentials.md); the far end consented first.
6. `relay` and `introduce` are links of the source `discovery://consent` in the local perspective `discovery-consent`, which the executor makes on first use and which has no neighbourhood: a preference of this device that never leaves it. They are set by `identity.discoverySetConsent` and read by `identity.discoveryConsent`; both are off until set. `identity.discoveryAsks` lists the open asks of the agent.

The design note, with what each hop learns and its limits, is [`docs-src/identity/discovery.md`](../../../../docs-src/identity/discovery.md).

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-core/src/discovery.rs](../../../../ad4m-identity-core/src/discovery.rs): the messages, `check_discovery_payload`, `seal_intro`, `via_hint`.
- [ad4m-identity-core/src/inbox.rs](../../../../ad4m-identity-core/src/inbox.rs): `InboxBody::DiscoveryAsk`, `DiscoveryAnswer`, `DiscoveryRoute`.
- [rust-executor/src/identity/discovery.rs](../../../../rust-executor/src/identity/discovery.rs): the calls, the consent and the open asks.
- [core/src/identity/IdentityClient.ts](../../../../core/src/identity/IdentityClient.ts): the client methods.

</details>
