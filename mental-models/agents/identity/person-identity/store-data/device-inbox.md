# Device inbox

A **device inbox** holds sealed messages for one device of a person's identity in the identity store. A master key signs each message, and the sender seals it to the device's X25519 key.

**Why:** A message waits in the store until the device reads it. The seal lets the store carry a message that it cannot read. The signature lets the device check the sender against its own copy of the key log.

**Parent:** [Store data](README.md)

<details><summary>How it works</summary>

```
sender                              identity store                    device
 sign the payload (master key)
 seal it to the device's key ─────► check the writer, keep ◄───────── list
                                                                       open it, check it against the log
                                    delete the message ◄───────────── acknowledge
```

1. A message carries one of seven bodies (`InboxBody`): `OfferTicket`, an offer for the device to claim; `Master`, a master key for a device that keeps it; `VrcProposal` and `VrcAccept`, the two sealed texts of a relationship credential; or `DiscoveryAsk`, `DiscoveryAnswer` and `DiscoveryRoute`, the texts of a discovery ask. A joined inbox takes writes from the current master key of its own identity only, so the texts of two people do not pass through it ([Relationship credentials](../relationship-credentials.md), [Discovery by trust](../discovery-by-trust.md)).
2. An inbox has one of two addresses (`InboxAddress`):

| Address | Writer | Reader | The store drops a message |
|---|---|---|---|
| pre-join `pre:<a>`, a hash of the device's signing key and a random value (`pre_address`) | the current master key that opened an `open` offer bound to the device key | the device key, with the `X-Coasys-Inbox` header (`PreInboxAuth`) | when the offer expires or leaves `open`, or sooner at the writer's TTL |
| joined `<scid>/<keyId>`, for a device key valid at the head without the bot mark | the current master key | a signed request of that key | after the writer's TTL, at most 30 days; when that key is revoked or unlinked, or when a `rotate` rotates out the master key that wrote it |

3. A pre-join inbox holds at most 2 messages per writing identity, and one offer backs at most 2 messages. A joined inbox holds at most 16. A sealed message is at most 8 KiB and longer than the framing of a seal.
4. A list request deletes nothing. It can wait for a message (`?wait=`). It returns one page of at most 4 MiB, by a rising `seq`; the device continues with `?after=<last seq>` until a page is empty.
5. The device opens a message (`open`) and checks it against its replayed log (`check_payload`). The result is `ClaimOffer`, `KeepMaster`, or `Stale` for a master key that is not the current one. A message older than the TTL of its body is refused: 24 hours for `Master`, which its sender writes with that TTL, and 30 days for `OfferTicket`. A message signed past the head of the device's log cannot be checked yet (`InboxError::Behind`): the device keeps it for a later read.
6. An executor reads the inboxes of its main agent's key. A read is a round of pages: it continues with `after` from the last `seq` until a page is empty or a small page bound is met, and the next round starts again from the first message, so a message kept for a retry hides none behind it. While a device string is valid, it opens the pre-join messages with the wallet key (`open_sealed`) ([Joining](../joining.md)). A pre-join read names a key of `identity.storeKeys`; when the store refuses that name (403 `store`), the next read names the next key. Once the agent has a device position, it reads the joined inbox at start, at unlock, at binding, every 15 minutes (`run_pull`) and on `identity.inbox`, and opens no message there. With the [custody channel](../client-flows/custody-channel.md) it keeps each message and sends `inbox-message` once per run: it remembers the announced ids in memory, so after a restart it announces a kept message again. Without it, it deletes each message and logs an error. `identity.inboxPut` passes a sender's write, with its `ttl`, through the agent language.
7. A holder sends the current master key only to a device key that is valid at the head, has an encryption key and no bot mark, and may keep it by the log (`may_keep_master`). That is a standing key of the `incept`, or a standing key whose `add` co-signs a claim with `canKeepMaster`. The private record does not decide this. The log comes from an executor or from the store, which can serve an old one, so a holder uses the master key only on a log that holds, at its seq, the highest head at which its vault used the key (`head_used`, a seq and an event hash) and an event that the key signed and no log showed yet (`pending_publish`). The vault stores a higher head only when the holder's log holds the head it marked before. The holder also stops when the vault marked a head that its log does not hold at that seq (`mark_head_used` answers `false`). The holder sends that event again when the log ends before it, but not after a refusal of the event itself (400), which the vault records (`mark_publish_refused`); it sends a kept `rotate` only while its vault keeps or stages the key that the `rotate` names, and never from a rotation. A `revoke` or `unlink` also does not send it when the vault cannot say whether it was refused. When that event cannot reach the log, the holder forgets it if nothing is left for it to do (an `add`, a `revoke` of keys the log all revokes, an `unlink` of an ended key, a `rotate` to a master that the log already rotated to), and else replaces it only with one that ends the keys it has left to end, at least as far: an `unlink` does not replace a `revoke`, and a `revoke` without a `since` does not replace one with a `since`. Only another `rotate` replaces a `rotate`. When another event took the seq of a kept `rotate` and the log has not rotated to its key, the holder does not forget it: only a plain `revoke` or `unlink` goes past it, and the holder keeps the `rotate`. It forgets a kept event only after the log passed this check and the mark holds the head of that log.
8. A holder sends it at a link ([Joining](../joining.md)), when the person chooses it (`send_master`), to answer a `send-master` request ([Request box](request-box.md)), and after a rotation or a restore ([Rotation](../master-key/rotation.md)). The master key seals itself to the encryption key that the log lists for the device (`seal_self`). The holder sends it only after the [Private record](private-record.md) lists the device. After the store takes it, the holder marks the device `holdsMaster: "offered"` in the [Private record](private-record.md).
9. The vault puts each send on a **retry list** before the write. A send leaves the list when the store takes it or refuses it for good (not 5xx or 429), or when the device may keep the key no longer. Each failure before the write keeps it there. The app calls `retry_pushes`, which sends what is left to the devices that may still keep the key.
10. On the device, the app opens the messages with its own key (`take_master`), through the [Custody channel](../client-flows/custody-channel.md) or [ViaStore](../client-flows/via-store.md). It checks the oldest current master key against the log, applies the check of item 7 to that log, which raises the vault's mark to its head, stores the key in its vault ([Master key](../master-key/README.md)), marks its device `holdsMaster: true` with the master key's index and its vault id ([Copies](../master-key/copies.md)) and then acknowledges the message. [Copies](../master-key/copies.md), item 7, says what a take does when the vault keeps a newer key, and when it is repeated. A message whose record write fails stays for the next take, and so does one whose mark followed a vault that no longer keeps the key, or cannot say which key it keeps. While the record's recovery key waits for a new attestation, that mark fails and the take answers it owed (`record_pending`). `complete_taken` then writes it with the master key and the holder fact the take proved, and acknowledges, without taking again; the message stays until then. The app also acknowledges each message before that one that does not open, is stale or fails the check, except one signed past the head of its log (`InboxError::Behind`, item 5). A locked key drops nothing. A removal of the master key from the device (`remove_master`) also acknowledges each waiting `Master` message, before the vault forgets the key.

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-core/src/inbox.rs](../../../../../ad4m-identity-core/src/inbox.rs): `InboxPayload`, `seal`, `open`, `check_payload`, `Accept`, `PreInboxAuth`.
- [ad4m-identity-core/src/seal.rs](../../../../../ad4m-identity-core/src/seal.rs): the HPKE seal.
- [identity-store/src/inbox.rs](../../../../../identity-store/src/inbox.rs): `inbox_put_pre`, `inbox_put_joined`, `check_pre_reader`, `check_joined_reader`, `purge_ended`.
- [ad4m-identity-core/src/link.rs](../../../../../ad4m-identity-core/src/link.rs): `may_keep_master`.
- [ad4m-identity-client/src/flows/master.rs](../../../../../ad4m-identity-client/src/flows/master.rs): `send_master`, `retry_pushes`, `take_master`, `complete_taken`, `remove_master`.
- [ad4m-identity-client/src/enc.rs](../../../../../ad4m-identity-client/src/enc.rs): `take_from`.
- [rust-executor/src/identity/inbox.rs](../../../../../rust-executor/src/identity/inbox.rs): `pull_inbox`, `run_pull`, `take_ticket`, `inbox_put`.
- [docs-src/identity/did-scid-coasys-1.md](../../../../../docs-src/identity/did-scid-coasys-1.md): section 17.

</details>
