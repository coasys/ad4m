# Private record

The **private record** is the encrypted description of the devices of a person's identity. The identity store holds one per identity and cannot open it.

**Why:** Device names, addresses and the devices that hold the master key stay out of the key log. A writer takes the device keys from the log, so it encrypts to every device without an old copy of the record. Revoking a device removes its wrap from later versions. A later version stays sealed to the recovery key when one counts.

**Parent:** [Person identity](README.md)

<details><summary>How it works</summary>

```
PrivateRecord ── encrypt, fresh record key per version ──► SealedRecord (signed by the writer)
                 record key sealed to each reader                 │
                                                                  ▼
reader ◄── record and receipt ── identity store: check, keep, sign a receipt
```

1. The plaintext (`PrivateRecord`) holds, per device key, its name, kind, place and address, whether it runs an executor, its operator (a bare `did:scid`), and whether it holds the master key. It also holds the time of the last check of the 12 words and the pending revocations.
2. The record key is sealed to every device key that is valid at the head, has an encryption key and carries no bot mark. It is also sealed to the **recovery key** when the record names one (`readers`). The log admits each encryption key once, for good: it refuses one that any of its keys has held, revoked and unlinked keys included, because their holder may still keep the secret. A device that is linked again, a custody service included, makes a new encryption key. Each X25519 key has one accepted text (`decode_x25519_multikey`), so comparing texts compares keys. The signed envelope names the hash of the record key, so all readers of one envelope read the same record.
3. The writer signs the whole envelope: a device key without the bot mark that is valid at the head, or the current master key.
4. The store keeps a write only when the signature verifies at the head, the record key is sealed to exactly the readers (at least one), no reader's key (the recovery key included) is the encryption key of another key of the log, every wrap and the ciphertext decode, and the version is the stored one plus one. It answers a repeated write of the stored envelope with the stored receipt.
5. The recovery key derives from the 12 words. It counts only with an attestation by the current master key, and the attestation carries a counter that rises with each new one of that master. A device write must keep the recovery key that counts, and carries none when none counts. Only a master write installs, replaces or drops it. After a `rotate`, it counts again when the new master key attests it.
6. The store signs a **record receipt** with its head key: the version, the envelope hash, the log seq of the write, the hash of the log event there and the store time. A reader checks the receipt, that its own log holds that event, then the writer at that seq (`open_record`, or `decrypt_record` with an unwrapped record key). So the record stays readable after its writer is revoked or the master key rotates, unless the `since` of the revocation is at or before the store time. A reader also keeps what it has accepted (`Seen`). It refuses a lower version, a receipt seq below the last one for a writer that can no longer write at the head, and a lower attestation counter of a master.
7. A signed request of a device key without the bot mark, or of the current master key, reads and writes the record.
8. `identity.record` and `identity.recordPut` pass through the agent language, with the signed request that the caller passes, else one that the agent's device key signs. The executor never decrypts a record. On the main agent only the operator and the custody service may call them, never an app.
9. A holder reads and writes the record as the device of its executor. The app decrypts the record with the record key of that device's entry. A custody service opens that record key with its own key when the log lists that key for the device ([Custody channel](custody-channel.md)). Where the log lists the wallet's key, `identity.unwrapRecordKey` (the operator on this machine, or the custody service) opens the main agent's entry in the wallet.
10. The app writes an envelope that names the device key as writer and has an empty `sig`. `identity.recordPut` signs it with that key, refuses an unsigned envelope that names another writer, and answers the version, the signature and the receipt.
11. The client library reads and writes the record in one module (`read`, `write`). Its vault keeps the `Seen` of each identity. `read` and `write` refuse a record older than it (item 6). Both raise its version, receipt seq and attestation counter when a record opens. `write` also raises all three from its own write, only when the answer names the version written and its receipt holds for the envelope written (checked as item 6); else `write` fails and raises nothing from the answer. `write` applies its changes to the newest version, drops the entries of keys that are not valid at the head and drops the pending revocations of keys that are revoked. Right before it puts, after its last read, `write` refuses a log that does not hold what the vault says the master key was used at or signed ([Device inbox](device-inbox.md), item 7). A receipt past the head of the log makes the client read the log once more. After a stale version or a change of readers it reads and merges again, in at most 4 attempts. Before the first version, `write` starts from an empty record that lists its own device. When the writer of the newest version is refused by a `since` (item 6), `read` refuses the record, and `write` writes the next version, started in the same way, with the recovery key that counts.
12. A holder writes the record after a link, a revocation and an unlink that the master key signs. `holdsMaster` is `false`, `"offered"` (a holder sent the key) or `true` (the device stored it). The flows never write `"offered"` over `true`.

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-core/src/record.rs](../../../../ad4m-identity-core/src/record.rs): `PrivateRecord`, `SealedRecord`, `readers`, `seal_unsigned`, `unwrap_key`, `open_record`, `decrypt_record`, `check_sealed`, `RecordReceipt`, `recovery_of`.
- [ad4m-identity-core/src/words.rs](../../../../ad4m-identity-core/src/words.rs): `recovery_secret`.
- [identity-store/src/private.rs](../../../../identity-store/src/private.rs): `get_record`, `put_record`.
- [rust-executor/src/identity/record.rs](../../../../rust-executor/src/identity/record.rs): the executor's calls, `DevicePosition`.
- [rust-executor/src/wallet.rs](../../../../rust-executor/src/wallet.rs): `unwrap_record_key`.
- [ad4m-identity-client/src/record.rs](../../../../ad4m-identity-client/src/record.rs): `read`, `write`, `write_if`, `Change`.
- [ad4m-identity-client/src/flows/revoke.rs](../../../../ad4m-identity-client/src/flows/revoke.rs), [unlink.rs](../../../../ad4m-identity-client/src/flows/unlink.rs): `revoke`, `unlink_key`.
- [docs-src/identity/did-scid-coasys-1.md](../../../../docs-src/identity/did-scid-coasys-1.md): section 17.

</details>
