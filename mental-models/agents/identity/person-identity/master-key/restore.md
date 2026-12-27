# Restore

A **restore** gets a person's identity back on a device from the 12 words. It rotates the master key, locks out the device keys that the person picks, and links that device.

**Why:** A person who lost every device still has the words. The rotation ends the master key that a lost device can still keep.

**Parent:** [Master key](README.md)

<details><summary>How it works</summary>

```
12 words ──► master #0 ──► identity.keyOwner ──► the identity
read the log and the record ──► the person picks the devices to lock out
rotate ──► revoke the picked keys ──► link this device ──► write the record
```

1. `RestoreFlow::start_of` takes the identity's DID instead, for the new words of a [Social recovery](social-recovery.md): they are not master #0, so the flow skips the key owner lookup and requires only that they derive the log's current master key. Otherwise `RestoreFlow::start` derives master #0 and asks `identity.keyOwner` which log lists it. The answer comes from the store's key index, so the flow checks the log: it lists that key as master #0, and the words derive its current master key. Else the answer is `NotTheseWords`. The log read is the master-key read, so the vault's used-head mark rises before the record GET.
2. The flow reads the [Private record](../store-data/private-record.md) with the recovery key. When it cannot, it shows the devices by key id (`record_error`).
3. The list holds the device keys that are valid at the head, without the executor's own (a phone's: this device's own). Each shows what the log says (key id, the seq that added it, whether it may keep the master key) beside the record's name and kind. Every one starts ticked for the lock-out, because any linked device can write the record.
4. `finish` refuses an executor or a phone that speaks for another identity (`HasIdentity`), and one whose device key the log ended, before it publishes anything. Then it publishes a [Rotation](rotation.md) that unlinks the picked keys. It checks the device key again on the log of each build. Like each rotation, it refuses a log that ends before a master key that the key index lists (`LogBehind`). Then it publishes their `revoke`, signed by the new master key, with the person's `since` (`None` is the revoke's own append time). A `since` later than now is refused before the rotation.
5. After a revoke that failed (`RotatedNotRevoked`), `revoke_locked_out` publishes it. A log that cannot be read then is `RotatedNotRevoked` again. Until the revoke is published the flow does not link this computer. `Restored::revoked_before` names the picked keys that another revoke had already ended with another `since`; `Restored::revoked` names the rest.
6. The flow then keeps the new key in the vault, under the same removal rule as a [Rotation](rotation.md). When the log does not list the executor's device key, the flow links it: a `device` offer bound to that key, which the executor claims with `canKeepMaster`, signed by the new master key from the words, so the vault stays locked ([Joining](../joining.md), [Custody channel](../client-flows/custody-channel.md), [ViaStore](../client-flows/via-store.md)). A key that the log lists but that is no longer valid cannot join again. When the log lists the key and the executor records no identity, the flow publishes the listing event again, which the store holds, so the executor records it. When the claim is held (a desktop first run, a phone), the flow calls `identity.acceptJoin` before it publishes the `add`. A listed device gets its custody note intent before the vault keeps the key; a device that links here gets its receipt after the link ([Copies](copies.md)).
7. Last, it writes the record with this device and sends the new key to the other holders, as a rotation does, but to no revoked key.
8. A failure after the revoke is in `Restored::enrolled`. `enrol` runs these steps again without a second rotation, while the master key of the restore is still current. Every enrolment of the flow, `revoke_locked_out`'s too, judges the custody against the epoch `finish` read before it published, so a removal during the publish is not undone by a retry. When an accepted claim's `add` did not get through (the store or the executor did not answer, or another flow of the vault signed first), `enrol` confirms the same offer while it runs, because the executor accepts no other claim. The flow keeps that offer until its confirmation succeeds or the offer is past its expiry plus the confirm grace, also when the `enrol` call is dropped. When the flow is dropped, the seed of the words is wiped.

9. A **coasys.id page** has no vault and no executor. It takes the same steps with its own functions (`WordsRotation`), with these differences:
   - The `rotate` and the `revoke` go out in one append, which the store takes whole or not at all.
   - Each valid device key is in the list to keep or in the list to lock out. A key in neither list (`NewDevices`) stops the rotation, because the lost phone can add a key until the rotation lands.
   - The page seals the new key beside the old one before the publish, with the signed events (`Pending`). At the next visit `settle` reads the log and says if the rotation landed, must be sent, or must be built again with the words.
   - When another event took the place of a sent `rotate`, the store records that `rotate` as a fork by the next master key. That key would be frozen when it becomes current, so the next build rotates twice in one append.
   - A record that the words do not open is only replaced when the person asks for it (`start_over`).

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-client/src/flows/restore.rs](../../../../../ad4m-identity-client/src/flows/restore.rs): `RestoreFlow`, `ListedDevice`, `Restored`.
- [ad4m-identity-core/src/site_rotation.rs](../../../../../ad4m-identity-core/src/site_rotation.rs): `WordsRotation`, `settle`, `send_master` (a coasys.id page).
- [rust-executor/src/identity/service.rs](../../../../../rust-executor/src/identity/service.rs): `key_owner` (`identity.keyOwner`).

</details>
