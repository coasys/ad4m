# Discovery by trust

"Who do my friends' friends know in context C?" An executor answers it with no global index, no score and no ranking. A person asks the contacts they hold a relationship credential (VRC, `identity.vrcOffer`, `vrcPropose`, `vrcReceive`) with. A contact passes the ask on to its own contacts only when its person allowed it, and the far end is introduced only when it allowed that. Each introduction is sealed to the asker.

This note says how it is carried, what each person decides, what each hop stores and learns, and where it stops.

## The messages

All three are bodies of the device inbox (`ad4m_identity_core::inbox::InboxBody`), signed by a device key of the sender and sealed to a device key of the receiver. The types are in `ad4m-identity-core/src/discovery.rs`.

| Body | Fields | Use |
|---|---|---|
| `DiscoveryAsk` | `context`, `hops_left`, `nonce`, `reply_to`, `ret` | Asks a contact. `reply_to` is a fresh X25519 key made for this ask. `ret` is the route back (below). |
| `DiscoveryAnswer` | `nonce`, `offers`, `ret` | Gives introductions back. Each `IntroOffer` is `{via_hint, sealed}`. |
| `DiscoveryRoute` | `upstream`, `context`, `nonce`, `ret` | A hop signs it with its own device key and seals it to its own `enc` key. It never leaves the hop except inside `ret`. |

The plan named `DiscoveryAsk {context, hops_left, nonce}` and `DiscoveryAnswer {nonce, offers}`. Two fields are added, and the reason is the same for both: no hop may need a table of asks.

- `reply_to` lets the far end seal an introduction to the asker without learning who the asker is. Only the asker holds the secret half.
- `ret` is the way back. A hop that passes an ask on puts a *route* in it: who asked the hop, and the route that person gave, sealed to the hop's own key. The far end copies `ret` into its answer. The hop opens it, sends the offers to the contact that asked it, and keeps nothing between the two messages. No other hop can open or forge a route, because it is sealed to one hop's key and signed by that key.

`IntroOffer.sealed` is base64url text, not bytes, because the seal functions return text.

## How it is carried

The executor makes the sealed text and **the app carries it** to the contact's executor: `identity.discoveryAsk` and `identity.discoveryReceive` return `out: [{to, sealed}]`, where `to` is the DID of the executor that opens it. This is how the relationship credential exchange already works (`vrcPropose` returns text that the app hands over).

The choice follows from what exists today:

- The identity store's joined inbox takes writes from the identity's own master key only (`identity-store/src/inbox.rs`). A message from a contact cannot use it. A route that took writes from other identities would also change the store's trait, the agent-language backend and the centralized agent language.
- A person and a contact of a contact share no neighbourhood, and executors have no addresses of each other.
- A store route would show the store who writes to whom for each ask. App-carried text does not.

The seal, the address (`Joined`) and the payload are those of the device inbox, so a later store route can carry the same texts without a change of format.

## What each person decides

Two switches per context, both off until the person turns them on: `relay` (pass asks of my contacts on to my other contacts) and `introduce` (offer a relationship to the far end of an ask). `identity.discoverySetConsent` sets them, `identity.discoveryConsent` reads them. They are links of source `discovery://consent` in the local perspective `discovery-consent`, which the executor makes the first time a person sets a switch. The perspective has no neighbourhood. The consent is a preference of this device: it never leaves the device and is not in the identity's private record, so a second device of the identity has its own consent.

**Where the credentials come from.** The executor keeps no credential. A person's credentials are in the private record of the identity, and the app reads them (`vouch::credentials`). `identity.discoveryAsk` and `identity.discoveryReceive` each take `vrcs`, the caller's own credentials. The executor picks the contacts of the context from them (the credentials in that context, the other end of each, the newest for each person) and checks each one it uses against both key logs before it seals to that contact. A credential that fails the check, or that is not the caller's, makes no contact.

A contact answers only when it holds a valid credential with the sender in the asked context, checked against both key logs. Nobody else is answered. A refusal and a missing credential look the same to the sender: no answer.

**Why a setting for each context, and not an approval for each ask.** Hops are relayed one after the other, and the asker and the far end are usually not online together. An approval for each ask needs a queue of pending asks in each executor and a screen to decide them, and the middle hop would need to keep the ask while it waits. A setting keeps no state and lets a person decide once, for a context they chose. The cost is real: the far end consents to *being offered* in the context, not to the one person who asks. The far end does keep the last word, because the introduction is only an open relationship offer. The credential exists only if both sign, and the far end's executor can end consent at any time (`discoverySetConsent` with both flags off). A later change could add a per-ask approval for the far end only, as a third flag that makes `introduce` wait for the person.

## The flow

A asks, B is a contact of A, C is a contact of B, all in context `X`. `hops` is 1.

1. **A** calls `identity.discoveryAsk(X, 1, vrcs)`. The executor makes a fresh key for the ask, seals `DiscoveryAsk {hops_left: 1, reply_to}` to each contact of `X` and keeps `{nonce, secret, contacts, expires}` for one hour: the only discovery state any executor keeps.
2. **B** calls `identity.discoveryReceive` with its credentials. It checks the sender's key in the sender's log, and that it holds a credential with A in `X`. With `relay` on and `hops_left > 0`, it makes a route, and sends `DiscoveryAsk {hops_left: 0, ret: route}` to each other contact of `X`. B keeps nothing.
3. **C** does the same checks. With `hops_left == 0` and `introduce` on, it opens a relationship offer (`vrcOffer`), seals `{context, offer}` to `reply_to` and answers B. The offer is the far end's consent: it names C's key and lives 300 seconds.
4. **B** gets the answer. It opens `ret`, checks that C holds a credential with it in `X`, writes its own `via_hint` on each offer and sends the answer to A. B cannot read the offer. B never hears whether A uses it.
5. **A** gets the answer. It takes only an answer from a contact it asked, with the hint it expects for that contact, opens each offer with the ask's secret, and drops offers that name A or someone A already knows in `X`. The result is `intros: [{nonce, via, context, offer}]`.
6. A passes `offer` to `identity.vrcPropose`. The credential exchange continues as for a QR code.

Each hop reduces `hops_left` by one. An ask names 1 to 3 hops. With more hops the route nests: each hop seals the route it got inside its own.

## What each hop stores and learns

| Executor | Stores | Learns |
|---|---|---|
| A (asker) | The open ask in memory: nonce, the ask's secret, context, the contacts asked, expiry. Nothing in a perspective. | The far end's offer, and which contact sent it. A does not learn the contacts between. |
| B (middle) | Nothing about the ask. Its credentials (in its private record, passed by the app) and its consent settings (in `discovery-consent`) are what it had. | The two neighbours of the ask, A and C. It has a credential with each, so it knew them. It does not learn who asked beyond A, and it cannot read the offer or whether A accepts. |
| C (far end) | An open relationship offer (the usual 300 seconds, in memory). | That B asked, in context `X`. It does not learn A: `reply_to` is a key made for the ask. |

No executor stores the path A - B - C. A credential names two people, and it is in the private record of each. The integration test reads every perspective of the three executors and checks that none holds the nonce or the path.

## Limits

- **The middle hop is not blind to its neighbours.** B holds credentials with A and C, so it knows both exist and that it passed an ask between them. Discovery adds nothing to what B knew, and stores nothing of it.
- **A far end learns that one of its contact's contacts asked, in a context.** It does not learn who.
- **Replay.** A message is accepted for one hour. A replayed ask makes a hop answer again, and each answer opens one offer. The open offers are capped at 64 for an executor. A replay cannot give the replayer an introduction, because only the asker's key opens it.
- **A hop that lies.** A relay can drop an answer. A relay knows `reply_to`, so it can also add an offer of its own; the asker sees it as coming from that relay (`via`). An offer cannot name another person without that person's executor: it makes a credential only when it holds an open offer with the same nonce, key and log head (`vrcReceive`).
- **One device.** An answer goes to the device key named in the credential. A contact that lost that key gives no answer until a new credential is made.
- **The app carries the text.** If the app does not deliver, nothing happens. An ask that gets no answer ends after one hour.
- **The context is text a person chose.** Two people who use `friends` for different groups share the setting by name.
- **No ranking.** An answer is a list of people, and the order says nothing.
- **Custody mode.** An executor that does not hold the `enc` key of its device (custody mode) cannot open a message, so it cannot be asked or relay.

## Where in the code

- `ad4m-identity-core/src/discovery.rs`: the types, `check_discovery_payload`, `seal_intro`, `open_intro`, `via_hint`.
- `ad4m-identity-core/src/inbox.rs`: `InboxBody::DiscoveryAsk`, `DiscoveryAnswer`, `DiscoveryRoute`.
- `rust-executor/src/identity/discovery.rs`: the executor side.
- `rust-executor/src/api/identity_ws.rs`: `identity.discoveryAsk`, `discoveryReceive`, `discoverySetConsent`, `discoveryConsent`, `discoveryAsks`.
- `core/src/identity/IdentityClient.ts`: the client methods.
- `tests/js/tests/identity-discovery.test.ts`: three executors in a line (`cd tests/js && pnpm run test-identity-discovery`).
