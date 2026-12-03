# Device inbox

A **device inbox** holds sealed messages for one device of a person's identity in the identity store. A master key signs each message, and the sender seals it to the device's X25519 key.

**Why:** A message waits in the store until the device reads it. The seal lets the store carry a message that it cannot read. The signature lets the device check the sender against its own copy of the key log.

**Parent:** [Person identity](README.md)

<details><summary>How it works</summary>

```
sender                              identity store                    device
 sign the payload (master key)
 seal it to the device's key ─────► check the writer, keep ◄───────── list
                                                                       open it, check it against the log
                                    delete the message ◄───────────── acknowledge
```

1. A message carries one of two bodies (`InboxBody`): `OfferTicket`, an offer for the device to claim; or `Master`, a master key for a device that keeps it.
2. An inbox has one of two addresses (`InboxAddress`):

| Address | Writer | Reader | The store drops a message |
|---|---|---|---|
| pre-join `pre:<a>`, a hash of the device's signing key and a random value (`pre_address`) | the current master key that opened an `open` offer bound to the device key | the device key, with the `X-Coasys-Inbox` header (`PreInboxAuth`) | when the offer expires or leaves `open`, or sooner at the writer's TTL |
| joined `<scid>/<keyId>`, for a device key valid at the head without the bot mark | the current master key | a signed request of that key | after the writer's TTL, at most 30 days; when that key is revoked or unlinked, or when a `rotate` replaces the master key that wrote it |

3. A pre-join inbox holds at most 2 messages per writing identity, and one offer backs at most 2 messages. A joined inbox holds at most 16. A sealed message is at most 8 KiB and longer than the framing of a seal.
4. A list request deletes nothing. It can wait for a message (`?wait=`). It returns one page of at most 4 MiB, by a rising `seq`; the device continues with `?after=<last seq>` until a page is empty.
5. The device opens a message (`open`) and checks it against its replayed log (`check_payload`). The result is `ClaimOffer`, `KeepMaster`, or `Stale` for a master key that is not the current one. A message older than the TTL of its body is refused: 24 hours for `Master`, which its sender writes with that TTL, and 30 days for `OfferTicket`.
6. An executor reads the inboxes of its main agent's key. A read is a round of pages: it continues with `after` from the last `seq` until a page is empty or a small page bound is met, and the next round starts again from the first message, so a message kept for a retry hides none behind it. While a device string is valid, it opens the pre-join messages with the wallet key (`open_sealed`) ([Joining](joining.md)). A pre-join read names a key of `identity.storeKeys`; when the store refuses that name (403 `store`), the next read names the next key. Once the agent has a device position, it reads the joined inbox at start, at unlock, at binding, every 15 minutes (`run_pull`) and on `identity.inbox`, and opens no message there. With the [custody channel](custody-channel.md) it keeps each message and sends `inbox-message` once per run: it remembers the announced ids in memory, so after a restart it announces a kept message again. Without it, it deletes each message and logs an error. `identity.inboxPut` passes a sender's write, with its `ttl`, through the agent language.

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-core/src/inbox.rs](../../../../ad4m-identity-core/src/inbox.rs): `InboxPayload`, `seal`, `open`, `check_payload`, `Accept`, `PreInboxAuth`.
- [ad4m-identity-core/src/seal.rs](../../../../ad4m-identity-core/src/seal.rs): the HPKE seal.
- [identity-store/src/inbox.rs](../../../../identity-store/src/inbox.rs): `inbox_put_pre`, `inbox_put_joined`, `check_pre_reader`, `check_joined_reader`, `purge_ended`.
- [rust-executor/src/identity/inbox.rs](../../../../rust-executor/src/identity/inbox.rs): `pull_inbox`, `run_pull`, `take_ticket`, `inbox_put`.
- [docs-src/identity/did-scid-coasys-1.md](../../../../docs-src/identity/did-scid-coasys-1.md): section 17.

</details>
