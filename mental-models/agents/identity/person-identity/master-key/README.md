# Master key

The **master key** is the key that signs the key log of a person's identity. The 12 words derive each master key in turn, by its index. A holder keeps one in its **vault**, and only the one that the log names as current counts.

**Why:** The person chooses which devices keep it. The words derive the next one, so the person can replace a master key that leaked and keep the identity.

**Parent:** [Person identity](../README.md)

## Parts
- [Rotation](rotation.md): replaces the master key with the next one from the 12 words, and can revoke device keys.
- [Restore](restore.md): gets an identity back from the 12 words on a computer.

<details><summary>How it works</summary>

```
12 words ──► master #0, #1, #2, …      the key log names the current one

vault:  kept key (signs)      staged key (signs nothing until promoted)
```

1. `CreateFlow::finish` stores master #0 in the vault and publishes the `incept`. Then it writes the first [Private record](../store-data/private-record.md), signed by master #0, with the recovery key and this device as `holdsMaster: true` with its holder fact. A failure of that record write, or of the custody-epoch read after the publish, is `Created.record`; the identity stands and `resume` has nothing left to publish. The executor signs a holder fact for the [Custody channel](../custody-channel.md) only, so another caller's writes carry none.
2. The apps on a computer can share one vault (`Vault`). For each identity it keeps at most one **kept** key and one **staged** key. A rotation stages the next key before it publishes. The kept key never goes back to a lower index. Each flow that signs with the kept key opens the vault once (`unlock`).
3. The log decides which devices may keep the key. A holder sends it to such a device, and the device takes it from its [Device inbox](../store-data/device-inbox.md). The [Private record](../store-data/private-record.md) says which devices hold it.
4. `refresh_master` brings a vault to the current master key, in this order:
   - A staged key at the current index is promoted. One ahead of the log stays, because its `rotate` can still land. One behind the log, or of an ended identity, is discarded.
   - A kept key at the current index needs nothing.
   - A current key that waits in the device inbox is taken (`take_master`). Its message is acknowledged only after the record says that this device holds the key.
   - While the identity has a current master, a kept key that the vault knows to be replaced asks a holder for the current one with a `send-master` request, and is forgotten only after that post ([Request box](../store-data/request-box.md)). A failed post leaves the key. When the identity has ended, that kept key is forgotten and nothing is asked. When the vault cannot tell the index of its key, it keeps the key.
5. `remove_master` removes the key from this device. It is refused (`OnlyCopy`) unless another device holds a copy: its key is valid at the head, the log lets it keep the master key, the record lists it as `holdsMaster: true` with the current index, and its own holder fact says the same ([Private record](../store-data/private-record.md)). The check runs on the record version that the write builds on, so two removals at once cannot take both of the last two copies.
6. It writes `holdsMaster: false`, with this device's holder fact that it keeps none. Then it acknowledges each master-key message that waits in this device's [Device inbox](../store-data/device-inbox.md), so a later take cannot bring the removed key back. Then the vault forgets the key. A failed acknowledgement is an error, the vault keeps the key, and the app removes it again. After the forget, it marks this device again from what the vault keeps. A vault that cannot tell the index of its key keeps it. The removal also discards a staged key that is not ahead of the log, and empties the retry list of the identity.
7. The vault's **custody epoch** changes with each store, promote and forget of the kept key. A removal forgets the key only while the epoch is the one it read before its check. A `holdsMaster: true` write is repeated from what the vault keeps while the epoch changes under it.

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-client/src/vault.rs](../../../../../ad4m-identity-client/src/vault.rs): `Vault`, `Stored`, `Forgot`, `MasterUse`.
- [ad4m-identity-client/src/flows/create.rs](../../../../../ad4m-identity-client/src/flows/create.rs): `CreateFlow`.
- [ad4m-identity-client/src/flows/master.rs](../../../../../ad4m-identity-client/src/flows/master.rs): `refresh_master`, `remove_master`, `hold_mark`.
- [ad4m-identity-core/src/words.rs](../../../../../ad4m-identity-core/src/words.rs): `master_key`.

</details>
