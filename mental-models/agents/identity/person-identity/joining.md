# Joining an identity

**Joining** makes a device's key a device key of a person's identity, after a holder of that identity confirms the device's claim of its offer. The device is an agent of an executor, or an app without one, such as a phone. The offer arrives as an offer link, or, for an executor's main agent or an app without an executor, as a ticket in the pre-join inbox of its **device string**.

**Why:** On an executor with an operator record, the operator names the identity before the first link. A desktop executor can lack that record at its first link, and a phone has none, so the person accepts the claim before the device binds.

**Parent:** [Person identity](README.md)

<details><summary>How it works</summary>

```
 holder's device            identity store                 joining device (executor, or ViaStore)
 open offer ─────────────►  offer ◄──── claim ───────────  identity.claimOffer (offer link)
 scan device string, send ► ticket in pre-join inbox ───►  identity.prepareDevice: open, check, claim
 add the key (log) ───────► log, offer spent ◄──── read ── identity.joinStatus: bind
```

1. Every claim of an executor goes through one path (`claim_with_r`), with the wallet key of the claiming agent: the main agent, or a managed agent (a host's tenant claims with its device key: [Tenants](../../executor/tenants.md)). It refuses an agent whose key is still valid in the log of its identity (`already-linked`).
2. First-link rule (`first_link_check`): the offer must name the identity of the operator record (`first-link`). Without a record the claim is refused (`no-operator`), except at a **desktop first run**: a `--custody-channel` executor whose main agent has no identity. The rule and the accept step below are for the main agent only. `identity.joinStatus` answers each agent for its own claims.
3. **Device string** (`identity.prepareDevice`): the main key, an X25519 key, a random value, the store URL and an expiry 300 s ahead. The executor reads the pre-join inbox of the string until the string expires, `identity.endPrepared`, `identity.acceptJoin`, or a claim that needs no accept. A new string ends the reads of earlier ones. The random value `r` is the secret that the QR code shares with the holder that scans it: the device never sends it to the store, the ticket's seal covers it (a ticket from anyone without the QR code does not open, and is dropped), and so does the match code. It claims a ticket that passes the checks and sends the `link-ticket` event, with the match code. It drops a master key that it finds there.
4. The claim of a desktop first run is **held** (`needsAccept`): `identity.joinStatus` answers `awaiting-accept` and binds nothing until `identity.acceptJoin`. That binding also records the operator. A held claim does not end the pre-join read, so a ticket from someone else who saw the string does not stop the person's own: up to 3 claims of a read are held at once, each with its own match code. A held claim that is cancelled, or whose offer ends unspent, frees its place. `identity.acceptJoin` ends the read and cancels the other held claims of the reads. One claim is accepted at a time: `identity.acceptJoin` refuses another until the offer of the accepted claim ends at the store, or that claim is cancelled. An accepted claim whose offer ended is cancelled at that check, so the store cannot revive it later.
5. `identity.cancelJoin` and `identity.endPrepared` cancel a claim that has not bound the agent. The executor does not tell the store.
6. When the offer is spent, `identity.joinStatus` reads the log and binds the agent (`bind_agent_if_listed`). `identity.publish` of the key's `add` follows the same claim: a held or cancelled claim binds nothing.
7. CLI: `ad4m-executor claim <offer>` claims an offer link and accepts a held claim itself. `ad4m-executor link-code` shows the device string as text and QR code, asks the person to accept a held claim, and waits for the confirmation. A rejected claim is cancelled, and the command waits for the next one until the string expires.
8. The holder's side is one `LinkFlow`, under one unlock of the vault. `open` opens an offer that the current master key signs. `scan` refuses a device string that is expired or names another store. Then it opens an offer bound to the string's signing key and puts the offer ticket into that pre-join inbox ([Device inbox](store-data/device-inbox.md)).
9. `wait_for_claim` checks that the device's co-signature covers the claim, and gives the match code. The code covers a value the store never sees, so the store cannot find a key of its own that shows the device's code: for an offer link, the link's secret `s` (the claim carries only a hash of it, and the holder checks `s` against the offer it opened); for a device string, `r` and the claim's step of the string's code chain. After the person sees the same code, `confirm` does these steps in order: publish the `add`; write the device's entry in the [Private record](store-data/private-record.md) with `holdsMaster: false` (never over an entry that says `true`); send the master key, if the person chose it.
10. The person can choose it only for a `device` offer whose claim says `canKeepMaster` (`may_keep`). If the entry write fails, `confirm` tries it once more, and a master key that was to be sent waits on the retry list. A later `confirm` does not write the entry: the store refuses the spent offer. The `add` stays when a later step fails. If the store took the `add` but the holder got no answer, a second `confirm` publishes nothing and runs the later steps.
11. A device without an executor claims with its own keys ([ViaStore](client-flows/via-store.md)). No operator record applies, so each of its claims is held (`needsAccept`) until the person on it accepts. The claim refuses a key that speaks for an identity (`already-linked`), an offer for another store (`offer-store`) and a held offer id under another identity (`offer-held`). While its device string is valid, `identity.inbox` claims each ticket that passes the checks and drops a master key that it finds. While 3 claims wait for an accept, it takes no further ticket. `identity.acceptJoin` keeps one claim, drops the others and ends the device string. `identity.joinStatus` takes the identity when that claim's offer is spent and the log lists the key. A claim cancelled while a call waits for the store binds nothing. The claims are in memory, and one that nobody accepted is dropped after the offer's lifetime plus the store's confirm grace.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/identity/claim.rs](../../../../rust-executor/src/identity/claim.rs): `ClaimService::claim`, `claim_with_r`, `join_status`, `accept_join`, `cancel_join`.
- [rust-executor/src/identity/inbox.rs](../../../../rust-executor/src/identity/inbox.rs): `prepare_device`, `take_ticket`, `end_prepared`, `end_reads_for_accept`.
- [rust-executor/src/identity/operator.rs](../../../../rust-executor/src/identity/operator.rs): `first_link_check`, `record_operator_at_init`.
- [rust-executor/src/identity/service.rs](../../../../rust-executor/src/identity/service.rs): `bind_agent_if_listed`.
- [rust-executor/src/db/identity.rs](../../../../rust-executor/src/db/identity.rs): the `identity_joins` table.
- [cli/src/identity.rs](../../../../cli/src/identity.rs): `claim`, `link_code`.
- [ad4m-identity-client/src/flows/link.rs](../../../../ad4m-identity-client/src/flows/link.rs): `LinkFlow`, `Linked`.
- [ad4m-identity-client/src/store.rs](../../../../ad4m-identity-client/src/store.rs): `ViaStore`'s claim, accept, device string and join status.
- [docs-src/identity/did-scid-coasys-1.md](../../../../docs-src/identity/did-scid-coasys-1.md): the specification.

</details>
