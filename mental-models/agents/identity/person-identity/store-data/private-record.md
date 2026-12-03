# Private record

The **private record** is the encrypted description of the devices of a person's identity. The identity store holds one per identity and cannot open it.

**Why:** Device names, addresses and the devices that hold the master key stay out of the key log. A writer takes the device keys from the log, so it encrypts to every device without an old copy of the record. Revoking a device removes its wrap from later versions. A later version stays sealed to the recovery key when one counts.

**Parent:** [Store data](README.md)

<details><summary>How it works</summary>

```
PrivateRecord ── encrypt, fresh record key per version ──► SealedRecord (signed by the writer)
                 record key sealed to each reader                 │
                                                                  ▼
reader ◄── record and receipt ── identity store: check, keep, sign a receipt
```

1. The plaintext (`PrivateRecord`) holds, per device key, its name, kind, place and address, whether it runs an executor, its operator (a bare `did:scid`), whether it holds the master key, and the index of that master key (`masterIndex`). It also holds the time of the last check of the 12 words and the pending revocations.
2. The record key is sealed to every device key that is valid at the head, has an encryption key and carries no bot mark. It is also sealed to the **recovery key** when the record names one (`readers`). The log admits each encryption key once, for good: it refuses one that any of its keys has held, revoked and unlinked keys included, because their holder may still keep the secret. A device that is linked again, a custody service included, makes a new encryption key. Each X25519 key has one accepted text (`decode_x25519_multikey`), so comparing texts compares keys. The signed envelope names the hash of the record key, so all readers of one envelope read the same record.
3. The writer signs the whole envelope: a device key without the bot mark that is valid at the head, or the current master key.
4. The store keeps a write only when the signature verifies at the head, the record key is sealed to exactly the readers (at least one), no reader's key (the recovery key included) is the encryption key of another key of the log, every wrap and the ciphertext decode, and the version is the stored one plus one. It answers a repeated write of the stored envelope with the stored receipt.
5. The recovery key derives from the 12 words. It counts only with an attestation by the current master key, and the attestation carries a counter that rises with each new one of that master. A device write must keep the recovery key that counts, and carries none when none counts. Only a master write installs, replaces or drops it. After a `rotate`, it counts again when the new master key attests it. Until then the client library refuses a device write (`RecoveryNeedsReattest`), because that write would drop the recovery key. A write that the master key signs attests it again (`reattest_recovery`).
6. The store signs a **record receipt** with its head key: the version, the envelope hash, the log seq of the write, the hash of the log event there and the store time. A reader checks the receipt, that its own log holds that event, then the writer and the recovery attestation at that seq (`open_record`, or `decrypt_record` with an unwrapped record key). So the record stays readable after its writer is revoked or the master key rotates, unless the `since` of the revocation is at or before the store time. A reader also keeps what it has accepted (`Seen`). It refuses a lower version, a receipt seq below the last one for a writer that can no longer write at the head, a lower attestation counter of a master, and a lower holder fact counter of a device (item 13).
7. A signed request of a device key without the bot mark, or of the current master key, reads and writes the record.
8. `identity.record` and `identity.recordPut` pass through the agent language, with the signed request that the caller passes, else one that the agent's device key signs. A caller's request names the identity, so `identity.record`, and `identity.recordPut` of a signed envelope, also serve an agent that is bound to no identity (a restore). The executor refuses a caller's request for another path or method (`400`). The executor never decrypts a record. On the main agent only the operator and the custody service may call them, never an app.
9. A holder reads and writes the record as the device of its executor. The app decrypts the record with the record key of that device's entry. A custody service opens that record key with its own key when the log lists that key for the device ([Custody channel](../custody-channel.md)). Where the log lists the wallet's key, `identity.unwrapRecordKey` (the operator on this machine, or the custody service) opens the main agent's entry in the wallet.
10. The app writes an envelope that names the device key as writer and has an empty `sig`. `identity.recordPut` signs it with that key, and refuses an unsigned envelope that names another writer.
11. The client library reads and writes the record in one module (`read`, `write`). Its vault keeps the `Seen` of each identity. `read` and `write` refuse a record older than it (item 6), and raise it when a record opens or the store takes a write. `write` applies its changes to the newest version and drops the entries and pending revocations of keys that are not valid at the head. After a stale version or a change of readers it reads and merges again, in at most 4 attempts. `read_as` and `write_as` take a `Reader`. `Reader::Executor` is the device. `Reader::Master` reads as the device and signs the write with the master key. `Reader::Recovery` signs the read and the write with the master key, and opens the record with the recovery key, else with the device's entry. When the writer of the newest version is refused by a `since` (item 6), a read refuses the record, and a write writes the next version from an empty record that lists its own device and keeps the recovery key that counts. When the recovery key of that version no longer counts after a `rotate`, only a write that the master key signs, with the recovery key from the 12 words, passes.
12. A holder writes the record when it creates the identity, and after a link, a revocation, an unlink, a rotation, a restore and a removal of the master key. `holdsMaster` is `false`, `"offered"` (a holder sent the key) or `true` (the device stored it). A `true` carries `masterIndex`. A write of `"offered"` keeps a `true` that names the sent master key or a later one.
13. Every writer can rewrite every entry. So each device also signs its own **holder fact** with its device key (`holderFact`: identity, key id, whether it keeps the master key, which index, a counter; domain `coasys:holder-fact`) at creation, when it takes or promotes a master key, in a rotation it makes, and when it removes the key. The executor signs it (`identity.signHolderFact`) for the [Custody channel](../custody-channel.md) only. Another caller's entry carries no fact, so that device is sent no master key and counts as no copy. `held_master` counts only a fact that the entry's own device key signed, so a device can speak only for itself. The counter rises with each fact of the device: the writer takes it above the entry's fact and its own mark. So a reader that saw a newer fact refuses a record with an older one. Only a fact that counts raises a mark.

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-core/src/record.rs](../../../../../ad4m-identity-core/src/record.rs): `PrivateRecord`, `SealedRecord`, `readers`, `seal_unsigned`, `unwrap_key`, `open_record`, `decrypt_record`, `check_sealed`, `RecordReceipt`, `recovery_of`, `HolderFact`, `own_fact`, `held_master`, `Seen`.
- [ad4m-identity-core/src/words.rs](../../../../../ad4m-identity-core/src/words.rs): `recovery_secret`.
- [identity-store/src/private.rs](../../../../../identity-store/src/private.rs): `get_record`, `put_record`.
- [rust-executor/src/identity/record.rs](../../../../../rust-executor/src/identity/record.rs): the executor's calls, `DevicePosition`.
- [rust-executor/src/wallet.rs](../../../../../rust-executor/src/wallet.rs): `unwrap_record_key`.
- [ad4m-identity-client/src/record.rs](../../../../../ad4m-identity-client/src/record.rs): `read`, `write`, `read_as`, `write_as`, `write_if`, `Reader`, `Change`.
- [ad4m-identity-client/src/flows/revoke.rs](../../../../../ad4m-identity-client/src/flows/revoke.rs), [unlink.rs](../../../../../ad4m-identity-client/src/flows/unlink.rs): `revoke`, `unlink_key`.
- [ad4m-identity-client/src/flows/master.rs](../../../../../ad4m-identity-client/src/flows/master.rs): `reattest_recovery`.
- [docs-src/identity/did-scid-coasys-1.md](../../../../../docs-src/identity/did-scid-coasys-1.md): section 17.

</details>
