# Copies

A **copy** of the master key is the key that one vault keeps. The private record names the vault of each device that holds the key, and the vault keeps a **custody note** of what each device key owes the record.

**Why:** Two apps can share one vault, so two devices can rely on one key. A count of vaults, not of devices, keeps a removal from taking the last copy. A flow can stop between the vault and the record, so the vault keeps what is still owed.

**Parent:** [Master key](README.md)

<details><summary>How it works</summary>

```
            intent ──► store or promote ──► receipt ──► record: true + vault id ──► receipt cleared
remove:     release ──► record: false ──► ack waiting keys ──► vault forgets the key
```

1. A vault draws one **vault id** per identity (`VaultId`, 16 random bytes, not secret) and keeps it when it forgets the key. A write of `holdsMaster: true` to the [Private record](../store-data/private-record.md) names it. An entry without a vault id proves no copy.
2. The vault's **custody epoch** changes with each store, promote and forget of the kept key.
3. The **custody note** (`CustodyNote`), one per identity and device key, is a stack of layers. A flow adds a layer with a random token, writes the note by compare-and-swap, and takes back only its own layer on a failure. A removal also writes to the notes of the other apps on its vault (item 11).

| Layer | A flow writes it | Meaning |
|---|---|---|
| intent (`MarkOwed`, not acquired) | before a store or a promote | proves nothing |
| receipt (`MarkOwed`, acquired) | after its own store or promote kept the key | the record is owed `true` for that index; a `create`'s also carries the attested recovery key |
| release (`Released`) | before a removal | the device gave up its copy |

4. The first release or receipt from the top decides (`standing`). A receipt removes a release above it that read no later epoch than its intent.
5. The **holder mark** (`hold_mark`) writes the device's entry from the vault. A receipt for the kept index gives `true` with the vault id, and the same write carries the other `true` entries of that vault to a newer index. A release, or a vault with no key, gives `false`. Else the entry stays. The write carries the device's holder fact that says the same ([Private record](../store-data/private-record.md)). While a removal of the vault is pending, no mark writes `true`. A receipt is cleared only when the entry also has the holder fact that proves it for that index and vault, except for a caller that the executor signs no fact for. A `create`'s receipt also stays while the record has no recovery pair. The recovery key it carries goes only into a record that names none, with a write that the master signs. That write also adds the device's entry to a record that does not list it. No other repair lists a device in a stored record. A flow clears a receipt only after a record write of its own, even when the entry says so already, so that a `false` still on its way (item 8 or 11) meets a newer version.
6. A mark reads the note and the custody epoch again on the record version that it builds on, and writes again while the epoch moves.
7. A take (`take_master`) writes the intent, stores the key, marks and then acknowledges the message. A repeat take after a failed acknowledgement stores the same key again, marks again and acknowledges. A mark that fails stays owed and the message stays: `refresh_master` takes the key again while its message still waits, or else makes the mark. While the record's recovery key waits for a new attestation, `complete_pending_mark` makes it with the master key.
8. For a kept current key without a note, `refresh_master` writes again only an entry that already says `true` for this vault, has a stale recovery pair or another index, and carries the device's own holder fact that it keeps a key in this vault. When the vault keeps no key (`Vault::keeps_master`; a vault that cannot tell answers an error) and none waits in the inbox, `refresh_master` of a live identity writes `false` on this device's `true` entry, whichever vault it names, with its holder fact that it keeps none, and on the other entries of this vault. A caller that the executor signs no fact for writes the `false` alone, and the device's older fact stays; a later `refresh_master` that gets a fact writes it, on the `false` entry. It writes nothing while the device's note holds an intent or a receipt, or a removal of the vault is pending. A read that must not acquire a key or prompt, such as a device list, calls `unlist_lost_master`: it makes this write and nothing else, also while a key waits in the inbox, and none while the vault has a staged key.
9. `remove_master` is refused (`OnlyCopy`) unless the record lists a copy in another vault, signed earlier by that device and the master key: another device, valid at the head and let keep the key by the log, is listed `true` with the current index and another vault id, and its own holder fact says that it keeps that key in that vault. The check runs on the record version that the write builds on. This does not prove that the copy still exists: a device counts while the record keeps a qualifying positive holder fact of it (a rename keeps the old fact, a rotation ends it). A device whose vault lost the key writes a fact that it keeps none only at its next `refresh_master` or `unlist_lost_master` that gets one signed, a device that can no longer sign counts until it is revoked, and a rolled-back store can show a removed copy. The recovery words remain the way back.
10. A removal writes a release to the device's note and to the vault's own note (`VAULT_NOTE`), which every device key on the vault reads. One record write marks this device and the other entries of the vault `false`, with this device's holder fact that it keeps none. Then each master-key message that waits in this device's [Device inbox](../store-data/device-inbox.md) is acknowledged, so a later take cannot bring the removed key back. Then the vault forgets the key, only at the epoch that the removal read before its check, and the removal marks this device again from the vault. A vault that cannot tell the index of its key keeps it.
11. The boundary is the last custody-epoch read in `release`, after the release is on the note. A key stored after that read moves the epoch and stays. A key stored before it can still be forgotten. A removal whose forget keeps it marks the entries again from the vault. A removal whose record write, acknowledgement or forget fails takes back its own releases and tries at once to mark the entries again from the vault, which keeps the key (a failed write may have landed). That attempt is best effort: an entry whose device has no receipt (below) can stay `false` when it fails. It marks its own entry again only when that entry said `true` for this vault and carried this device's own holder fact that it keeps a key there; that mark waits for the next `refresh_master` when the vault's proof is older than the removal's "keeps none". Before its record write, a removal whose vault can tell the index of its key puts a receipt on the note of each other device whose entry it clears and whose own holder fact says that it keeps, in this vault, that index or an earlier one, except a device whose note already stands released. When the removal releases nothing and cannot mark that entry again, or stops before the forget, the receipt stays, the vault keeps the key and that device's `refresh_master` makes the mark, unless the key rotated first. A removal that stops after the forget can leave the receipt too, but the vault keeps no key, so `refresh_master` marks nothing. A removal that stops can leave its release on the vault; the mark then waits until the custody epoch moves. That mark's write also makes a removal's write that is still on its way stale. The removal too takes a receipt out only after its own mark, since any linked device can write `true`. A removal that forgets the key takes these receipts out.
12. A removal also discards a staged key that is not ahead of the log, and empties the retry list of the identity.

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-client/src/vault.rs](../../../../../ad4m-identity-client/src/vault.rs): `Vault::vault_id`, `custody_note`, `swap_custody_note`, `CustodyNote`, `NoteToken`, `Standing`, `VAULT_NOTE`.
- [ad4m-identity-client/src/flows/master.rs](../../../../../ad4m-identity-client/src/flows/master.rs): `take_master`, `hold_mark`, `refresh_master`, `unlist_lost_master`, `complete_pending_mark`, `remove_master`, `another_copy`.
- [ad4m-identity-core/src/record.rs](../../../../../ad4m-identity-core/src/record.rs): `VaultId`, `DeviceEntry`.
- [ad4m-identity-client/src/record.rs](../../../../../ad4m-identity-client/src/record.rs): `Change::Holds`, `Change::VaultEmptied`.

</details>
