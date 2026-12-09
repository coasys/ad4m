# Rotation

A **rotation** replaces the current master key with the next one, which the same 12 words derive. It is a `rotate` event in the key log, and the same event can **unlink** device keys.

**Why:** The person replaces a master key and keeps the identity. The new key is in the vault before the log names it, so a run that stops halfway can still keep it.

**Parent:** [Master key](README.md)

<details><summary>How it works</summary>

```
holder, with the 12 words                 identity store
stage master n+1 in the vault
publish rotate ─────────────────────────► key log   (409: read it, build again)
promote master n+1
write the record, signed by n+1 ────────► private record
send n+1 to the other holders ──────────► their device inboxes
write who holds it ─────────────────────► private record
```

1. The next master key signs the `rotate` event, which commits to the one after it. The old master key is revoked from that event. A device key in its `unlink` list is unlinked there, not revoked: what it linked before stays valid. The log refuses a `rotate` that lists a key which is unknown, revoked or unlinked.
2. `rotate` needs this device's key to be a device key of the identity. It refuses its own key in the list, a key that the log does not hold, and words that do not derive the current master key (`NotTheseWords`). It leaves an already revoked or unlinked key out of the event.
3. Before it signs, the flow asks `identity.keyOwner` for the next master key. When the index lists it for the identity, the log that the flow read is short, and the flow signs nothing (`LogBehind`). It also refuses a log that is older than the one at which the vault saw a master key used ([Person identity](../README.md)), also when another flow raised the vault's mark meanwhile to a head that its log does not hold. After the publish it forgets the kept `rotate` only when the mark is that `rotate`. The flow stages the new key in the vault before each publish, and the vault keeps the `rotate` itself before it goes out. After a `409` or a lost answer it reads the log. If an event that it sent is there, the publish is done. Else it builds the event again, at most 3 builds in total (`LogBusy`). On an error it discards its staged key only when every publish was answered and the error is not `SignedMeanwhile` (another flow of the vault signed first, and can need that key). Else the key stays for `refresh_master` ([Master key](README.md)). A kept `rotate` that did not land is replaced by the next rotation. It is forgotten when the log already rotated to its key. When another event holds its seq, which may be a fork, only a plain `revoke` or `unlink` goes past it, and leaves it kept.
4. After the publish the vault keeps the new key. The vault promotes it between an intent and a receipt on this device's custody note ([Copies](copies.md)); a promote that another app on the vault made first counts as kept and leaves no receipt. When the staged key is gone and the custody epoch moved during the publish, the vault stores it again only if it still keeps that key or a later one. After a removal it stores nothing: the flow answers `Rotated` with an error in `kept`, and the key stays removed. When another app kept a later key, the vault keeps that one, and `kept` names its index. A later failure does not fail the rotation: the answer (`Rotated`) reports it. When the vault cannot say which key it keeps, the flow writes no record and sends nothing.
5. The flow first writes the [Private record](../store-data/private-record.md), signed by the new master key. This attests the recovery key again and marks what this device holds, from the vault and the custody note, with a holder fact that the new key proves. When the vault refused that fact, the write can list this device as holding none ([Private record](../store-data/private-record.md)). When that write fails, the flow sends the key to no device.
6. Then it reads the log and the record again, so a device that was revoked or unlinked, or that removed its master key, during the write gets nothing. It sends the new key to each other device that the record lists with `holdsMaster` `true` or `"offered"`, whose own **holder fact** says, with that master's signature, that it keeps a master key ([Private record](../store-data/private-record.md)), whose key is valid at the head and that the log lets keep it (`kept_holders`). A second write marks each one `"offered"` when the store took the send, or when a later try may change the answer (the store or the executor is busy or cannot be reached, or the served log lacks what the master key signed). It marks it `false` after any other failure, unless the record says the device holds that key or a later one, also when the send stays on the retry list ([Device inbox](../store-data/device-inbox.md)).
7. `revoke_and_rotate` also revokes device keys. The `rotate` comes first: it unlinks the keys, and the new key goes to none of them. Then a `revoke` follows, signed by the new master key, with the person's `since`. A key that is already revoked stays out of the `revoke`.
8. The `rotate` is first for one more reason: after a rival event by the current master key, the store takes only a `rotate`.
9. When the `revoke` fails after the rotation, the log cannot be read for it, or the log moved to another master key first, the answer of `revoke_and_rotate` is `RotatedNotRevoked` with the keys left to revoke (`PendingRevoke`, which names its identity). `finish_revoke` publishes only that revoke, for that identity, while the master key of that rotation is still current. The vault records the `revoke`, as it records the `rotate`, although the words sign both.

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-client/src/flows/rotate.rs](../../../../../ad4m-identity-client/src/flows/rotate.rs): `rotate`, `publish_rotation`, `hand_over`, `kept_holders`.
- [ad4m-identity-client/src/flows/revoke.rs](../../../../../ad4m-identity-client/src/flows/revoke.rs): `revoke_and_rotate`, `finish_revoke`.
- [ad4m-identity-core/src/policy.rs](../../../../../ad4m-identity-core/src/policy.rs): the rules of `rotate`.

</details>
