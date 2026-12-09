# Master key

The **master key** is the key that signs the key log of a person's identity. The 12 words derive each master key in turn, by its index. A holder keeps one in its **vault**, and only the one that the log names as current counts.

**Why:** The person chooses which devices keep it. The words derive the next one, so the person can replace a master key that leaked and keep the identity.

**Parent:** [Person identity](../README.md)

## Parts
- [Rotation](rotation.md): replaces the master key with the next one from the 12 words, and can revoke device keys.
- [Restore](restore.md): gets an identity back from the 12 words on one device.
- [Copies](copies.md): which vaults keep the key, how the record marks them, and how a device removes it.

<details><summary>How it works</summary>

```
12 words ──► master #0, #1, #2, …      the key log names the current one

vault:  kept key (signs)      staged key (signs nothing until promoted)
```

1. `CreateFlow::finish` writes its intent on the custody note ([Copies](copies.md)), stores master #0 in the vault and makes the intent the receipt, then publishes the `incept`. A vault that cannot keep the key and the note publishes nothing. Then it writes the first [Private record](../store-data/private-record.md), signed by master #0, with the recovery key and this device marked with what the vault keeps then (`holdsMaster: true` on its vault id), with its holder fact, proven by master #0. When the vault refuses to keep that proof, the entry can say `holdsMaster: false` instead ([Private record](../store-data/private-record.md)). A failure after the publish is `Created.record`: the identity stands, and `resume` has nothing left to publish. After a failed record write, a failed step before it, or a publish that `resume` finished, the next `refresh_master` repairs the record from that receipt: it writes the first version when there is no record, and else adds what a record made meanwhile lacks, this device's entry included. After a write that landed with its answer lost, the refresh finds the entry, writes it again and clears the receipt ([Copies](copies.md)). The executor signs a holder fact for the [Custody channel](../client-flows/custody-channel.md) only, so another caller's writes carry none.
2. The apps on a computer can share one vault (`Vault`), which has a **vault id** for each identity. For each identity it keeps at most one **kept** key and one **staged** key. A rotation stages the next key before it publishes. A stage never replaces a staged key of a later index. The kept key never goes back to a lower index. Each flow that signs with the kept key opens the vault once (`unlock`).
3. The log decides which devices may keep the key. A holder sends it to such a device, and the device takes it from its [Device inbox](../store-data/device-inbox.md). The [Private record](../store-data/private-record.md) says which devices hold it.
4. `refresh_master` brings a vault to the current master key, in this order:
   - A staged key at the current index is promoted, and this device is marked holding it with a holder fact that the key proves. Where the vault refuses that proof (custody moved) and keeps the key with no proven fact, the mark lists this device `holdsMaster: false` and signs no fact. One ahead of the log stays, because its `rotate` can still land. One behind the log, or of an ended identity, is discarded.
   - A kept key at the current index changes nothing (`Current`): no other key is needed. It does not confirm the record mark. A take that still owes its mark and acknowledgement is finished by `complete_taken`, the mark alone by `complete_pending_mark` or from this device's custody note ([Copies](copies.md)), which also proves the holder fact when the vault keeps no usable one of this device (a promote whose own mark failed, another app's proof on a shared vault, a newer "keeps none").
   - In an ended identity no key is current: the vault forgets the kept key (`Ended`), and nothing is taken or asked.
   - A current key that waits in the device inbox is taken (`take_master`). Its message is acknowledged only after the record says that this device holds the key. A take that finds a newer key already in the vault (`Stored::AlreadyNewer`) marks nothing, because it acquired nothing, and acknowledges. A mark from a vault that no longer keeps it, or cannot say which key it keeps, or that a removal denies, leaves the message (`CustodyMoved`).
   - For a kept key that the vault knows to be replaced, a `send-master` request asks a holder for the current one ([Request box](../store-data/request-box.md)), and then the vault forgets the old key, so a failed post leaves it for the next refresh. When the vault cannot tell the index of its key, it keeps the key.
   - A vault that keeps no key, with none waiting, takes this device off the list of holders ([Copies](copies.md); `unlist_lost_master` does this step alone).
   - Before it promotes, forgets or discards a key, it refuses a log that does not hold what the vault says the master key was used at or signed ([Device inbox](../store-data/device-inbox.md), item 7). A signed sibling branch then replaces and destroys no key.
5. `remove_master` removes the key from this device. It is refused (`OnlyCopy`) unless the record lists a copy in a different vault, signed earlier by that device and the master key; another device on this vault is no copy ([Copies](copies.md) has the check). The check runs on the record version that the write builds on, so two removals at once cannot take both of the last two listed copies. This does not prove that the copy still exists ([Copies](copies.md) has the limits). The recovery words remain the way back.
6. It first reserves the removal in the vault, puts a release on this device's custody note ([Copies](copies.md)), then writes `holdsMaster: false`, with this device's holder fact that it keeps none. Then it acknowledges each master-key message that waits in this device's [Device inbox](../store-data/device-inbox.md), so a later take cannot bring the removed key back. Then the vault forgets the key. A failed acknowledgement is an error, the vault keeps the key, and the app removes it again. After the forget, it marks this device again from what the vault keeps. When the vault cannot tell which key it keeps, if any, nothing is forgotten: the removal is an error, after the same discard of the staged key and emptying of the retry list as below, so a removal whose forget landed and whose later step failed is finished by its retry. A key stored after the release reads its epoch stays, and the app removes it again. When a take or another acquisition of this device put its note over the release before the record write, the removal writes and forgets nothing and answers `CustodyNoteMoved`: that acquisition owns the mark. When the forget itself keeps the key (`Forgot::Kept`), the removal marks the entries from the vault again and, when those writes succeed, answers `CustodyMoved`. A key stored before that read belongs to the epoch that the forget takes, so the forget removes it when the only-copy check passes. The removal also discards a staged key that is not ahead of the log, and empties the retry list of the identity; a removal that kept the key does neither.
7. The vault's **custody epoch** changes with each store, promote and forget of the kept key, and with each removal's reservation (`reserve_removal`). A removal forgets the key only at the epoch that its release read after the reservation. A holder mark reads the epoch again after its record read: when it moved, the mark writes nothing from that read and decides again from what the vault keeps ([Copies](copies.md), item 6).

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-client/src/vault.rs](../../../../../ad4m-identity-client/src/vault.rs): `Vault`, `Stored`, `Forgot`, `MasterUse`.
- [ad4m-identity-client/src/flows/create.rs](../../../../../ad4m-identity-client/src/flows/create.rs): `CreateFlow`.
- [ad4m-identity-client/src/flows/master.rs](../../../../../ad4m-identity-client/src/flows/master.rs): `refresh_master`, `unlist_lost_master`, `complete_taken`, `remove_master`, `hold_mark`.
- [ad4m-identity-core/src/words.rs](../../../../../ad4m-identity-core/src/words.rs): `master_key`.

</details>
