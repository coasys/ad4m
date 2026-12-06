# ad4m-identity-client — agent guide

The master-key side of `did:scid:coasys:1` for apps.
The executor holds device keys only; an app (the desktop custody service, later the phone and
the auth domain) holds the words and master keys through this crate, builds the events, and
lets its executor co-sign and publish them. No custody key: no service keeps a copy of a
master key for the person.

| File | What |
|---|---|
| `src/lib.rs` | `Clock`, `Random` (the surface passes both: no clock or randomness of its own), `SystemClock` (not wasm32), `OsRandom`, `RandomRng` (a `Random` as the core's seal RNG), `ClientError` |
| `src/secret.rs` | `Secret<T>`: zeroed on drop, `Debug` prints `<redacted>`, no `Serialize`, no `Clone` |
| `src/vault.rs` | `Vault`, `Unlocked` (one unlock per flow, `MasterUse::ttl_s`: a link's lasts `OFFER_TTL_S + CONFIRM_GRACE_S`, so `confirm` works through the store's grace; a revocation's, an unlink's and a master-key push's 300 s; a vault passes `why` to `Unlocked::new`), `MasterSigner` (`Signer` + `index` + `seal_self`: the key seals itself into an inbox `master` body), `KeySigner` (a master key in memory, for a surface's vault too), `MasterUse` (`Link`, `Revoke`, `Unlink`, `SendMaster`), `VaultError`, `PendingPush`; the trait has `store_master`, `unlock`, the pending incept of a `create` (`store_pending_incept`, `pending_incepts`, `incept_published`), the retry list of master-key pushes (`keep_push`, `pending_pushes`, `push_done`) the marks of the identity's record, a `record::Seen` (`record_seen`; `mark_record_seen`, which only raises them; `record_seen_reset`), the mark: the seq and event hash of the highest log head the master key was used at (`head_used`; `mark_head_used`, a compare-and-set that only raises it, to a head whose log holds it: `false` for another hash at its seq and for a higher head whose log does not hold it, `true` and no change for a lower head) and the master-signed event whose publish no log showed yet, one per identity (`keep_publish`, `pending_publish`, `publish_done`), marked when its publish was refused (`mark_publish_refused`, `publish_refused`); `MemoryVault` (tests and feature `test-vault`, never in a release build) |
| `src/executor.rs` | `ExecutorRpc` (one RPC call), `ViaExecutor` (the typed `identity.*` calls the flows make: status (`IdentityStatus`, with the executor's `store: Option<StoreInfo>`), log, cosignIncept, publish, openOffer, offers, inboxPut, takeMaster (`TakenMaster`, its secret a `Secret`; only `WithEncKey` answers it, the executor has no such call), inboxAck, record, recordPut (`RecordStored`: version, the envelope's `sig`, receipt), unwrapRecordKey, requests, postRequest, deleteRequest; claiming is the joining executor's call, `ad4m-executor claim`); feature `ws`: `ExecutorRpc` for `ad4m-client`'s `WsRpcClient` |
| `src/enc.rs` | The custody service's enc key: `EncKey` (`enc`, `open` an inbox message, `unwrap_record_key`; `EncOpenError::Unavailable` when the key is locked, `Sealed` when the text is not for it), `SoftEncKey` (an X25519 key in memory), `SealedInboxMessage` (`identity.inboxSealed`, custody-only, params `{}`: the device's inbox as the store keeps it), `take_from` (crate: oldest first, the first master the device's own fold says holds; drops what is stale, wrongly signed or sealed elsewhere; a message signed past the fold's head stays; a locked key drops nothing), `WithEncKey` (an `ExecutorRpc` adapter: answers `identity.takeMaster`, `identity.inbox` and `identity.unwrapRecordKey` in the app, puts its `enc` into `identity.status` (`deviceEnc`), `custodyStatus`, `prepareDevice` and a `claimOffer` with `canKeepMaster`; the executor sees only sealed text) |
| `src/request.rs` | (crate) the log folded, the store the executor accepted the head from, the master key's position at the head, `master_request` (a store request the master key signs), `master_log_of`, `master_log_ending` and `check_used` (the log refused unless it holds the event the master key was used at, and the one it signed that no log showed, each at its seq), `publish_by_master` (the publish of an event the master signed, `create`'s incept aside) |
| `src/record.rs` | The private details record, the one place that opens, merges and writes it: `read` (the executor's `{record, receipt}` answer, the receipt checked against the store key of the head the executor accepted — `store_of` — and the envelope's writer at the receipt's seq, its entry's key unwrapped by the executor, decrypted here; the vault's `Seen` of the identity goes into every read, which refuses an older record (`ServedRecordVersion` for a lower version, `ClientError::Record` with `Backdated` or `StaleAttestation`, as for `KelHash` or any other receipt that does not hold) and raises it only when the record opens; a write raises the version, receipt seq and attestation `n` once its answer proves it (`proven`: the version written, and `verify_receipt` on the envelope with the answered `sig`, against the log read again when the receipt's seq is past it; else `WriteReceipt` and no mark), and goes over no record older than the marks, a distrusted writer's included; the client makes no attestation, a device write copies the one that counts), `merge` (the `Change`s, then the entries and pending revocations of keys no longer valid at the head go), `write` (newest version + changes, sealed to the log's readers as the next version; a stale version or changed readers read and merge again, at most 4 times, then `RecordBusy`; a `HoldsMaster` for a device the record does not list is refused `NotListed`), `write_if` (`write` while a `Precondition` holds on the version it builds on, checked again on every version read after a stale one); a newest version whose writer a `since` refuses (K17) makes `read` answer `RecordError::Distrusted`, and `write` writes over it (see Rules) |
| `src/flows/create.rs` | `CreateFlow` (words shown, as `CreateScreen::ShowWords(Secret<Vec<String>>)`, zeroed on drop → two typed back → `finish`): master #0, `incept` listing the executor's key as `d1`, `identity.cosignIncept`, fold, the vault keeps master #0 and the co-signed incept, then `identity.publish`; `resume` publishes a kept incept again after a failed or unanswered publish |
| `src/flows/link.rs` | `LinkFlow`: `open` (offer signed by the current master at the head, offer link; with a scanned `DeviceString`, bound to its signing key), `scan` (the holder read a device string: an offer bound to its key, the ticket sealed with its `r` to its `enc` into its pre-join inbox with the ticket's `ttl`, `InboxBody::ttl_s`; refuses a string past `exp` or for another store before any unlock; `open` also refuses a string that is past `exp` once the unlock answered), `wait_for_claim` (master-signed list requests; past the offer's `expires` it answers `OfferEnded("expired")` before any request; `link::verify_claim_view` refuses a claim view by another key than a bound offer's (`LinkError::Bound`) or whose device co-signature does not cover its `encKey` and `canKeepMaster`, before anything is signed; the match code, which covers the device string's `r` when the flow was opened with one; `Claimed::can_keep_master`), `may_keep`, `confirm` (the `add` that spends the claim; the device's `DeviceEntry` into the record (`holdsMaster: false`, never over an entry that says `true`: `Linked::record` is `HoldsMaster` then), then with `keep_master` the master key into the device's inbox and `mark_offered`: the entry goes in before the key, so a device that takes it at once ends `true`; answers `Linked`; takes `&self`, so after a failed publish the flow confirms again while the claim is still `claimed`: the push and the record write run only after the publish succeeded; when the store took the add but its answer or the read after it was lost, or the publish never reached it (the read publishes the kept `add` again), a repeat finds this offer's `add` of this claim's key and co-signature in the refreshed log and runs the push and the record write once without publishing; a repeat after those steps ran, or whose log's add is another key's or offer's, goes to the store and is refused before either) |
| `src/flows/master.rs` | `send_master` (`check_keeper` before the unlock: a device key valid at the head that the log lets keep it, `keeper` over `link::may_keep_master`, never the record's kind; one unlock, `ensure_listed`, the push, `holdsMaster: "offered"`), `mark_offered` (crate: `"offered"` through `write_if`, never over `true`; a device that says `true` is left out, `HoldsMaster` when none is left; a device the record does not list is left out the same way, `NotListed`), `retry_pushes` (the vault's retry list for one identity), `ensure_listed` (private: before each push of `send_master`, a `send-master` request and the retry list, writes the entry a record lacks; when that write fails, nothing is sent), `take_master` (the device's side: `identity.takeMaster`, which `WithEncKey` answers from `identity.inboxSealed` with the custody enc key, checked against its own fold, `store_master`, `holdsMaster: true` (no write when the record says so already), then `inboxAck` only if the record says so; answers `Taken`, with `record` and `ack` apart); `push` (crate): on the retry list from the start, forgotten only on the store's answer to the put (success, or a 4xx but 429); a failure before the put (a log refused by `check_used`, checked again right before the seal, a vault, an expired unlock, a signer the log does not list as current) keeps it; the put carries `ttl` `MASTER_TTL_S` |
| `src/flows/revoke.rs` | `revoke` (a `revoke` signed by the current master, with an optional `since` in ms: the time from which the keys are no longer trusted, within the store's bounds; then the record without the revoked devices; answers `Revoked`; published with `publish_by_master`; the record write reads the newest version with its receipt, so a version the revoked key wrote before the publish still opens and the write keeps what it says, unless `since` refuses that writer), `key_id_of` |
| `src/flows/unlink.rs` | `unlink_self` (a device signs its own `unlink`, no vault; the result, `SelfUnlinked`, names the key the caller must destroy at once: a surviving copy can still sign a link with an old anchor, which only a `revoke` ends; a key the executor holds unlinks itself through `identity.unlinkSelf`, which destroys it), `unlink_key` (the master unlinks another key; one unlock, `MasterUse::Unlink`; then the record without the unlinked device, as after a revoke; answers `Unlinked`) |
| `src/flows/requests.rs` | `check_poster` (the request's signed store request: its device key, valid at the head and at the position it names, over `JCS({body, expires})`), `answer` (refuses an expired request and a `confirm-revoke` naming a key not valid at the head; `send-master` as `send_master`; `confirm-revoke` without `rotate`; then the master-signed delete, whose failure is `Answered`'s `deleted`, not an error; `rotate` is `NeedsWords`) |
| `examples/holder.rs` | the flows over JSON lines against a real executor (features `ws,test-vault`), for `tests/js/tests/identity.test.ts`; `connect` with `custody: true` goes through `WithEncKey` with a fresh `SoftEncKey` (needed for `prepareDevice` and `takeMaster`) |
| `tests/flows.rs` | the flows against a real `identity-store` (router in process) through a test executor, each behind `WithEncKey` as a custody service; the executor's calls are logged, so a test can check no plaintext master key crossed it |

## Rules

- **The words and master keys never reach an executor or a log.** No `ViaExecutor` call takes
  or returns one. Master keys live in a `Vault`; a flow reads one only through `Unlocked`.
- **One unlock per flow** (`Vault::unlock`): linking signs the offer, the list requests, the
  `add` and the ticket push (`LinkFlow::scan`) under one unlock. A callback (`with_unlocked(callback)`) would fit a synchronous flow; the
  flows are async across network calls, so the unlock is a guard the flow holds instead.
- The client re-checks what it reads: every log goes through `fold` here too,
  and a folded log whose DID is not the one asked for is refused (`request::log_of`,
  `WithEncKey`'s `takeMaster`), before anything is signed, kept or acknowledged.
- **The master key is not used on an older log.** The executor may be a host's and serve a
  valid prefix in which a revoked key still stands, also one it made long enough again with an
  event of its own (it holds a device key, which may `unlink` itself at the revoke's seq). The
  vault keeps, per identity, a **mark**: the seq and event hash of the highest head served or
  published for a use of the master key (`Vault::head_used`, raised only, by
  `mark_head_used`). One step under one lock reads the mark, asks whether the new head's log
  holds it and stores the head: it answers `false` to another hash at the mark's seq, and to a
  higher head whose log does not hold the mark. Then another flow of the vault marked another
  branch since the check, and this flow stops with `ForkedLog`, a `revoke` or `unlink` too. A
  head below the mark answers `true` and leaves it. Every flow that uses the master key reads the log with
  `request::master_log_of`, which checks and raises that mark,
  before the unlock; no master signature follows an await without a new check: the flow checks
  its log again with `check_used` before it signs (`LinkFlow::open`, `wait_for_claim`, `push`,
  the deletion of an answered `send-master` request), or reads it again as the last await
  before the signature (the deletion of an answered `confirm-revoke` request). A head below the
  mark is
  `ClientError::ServedLog`; a log with another event at the mark's seq is
  `ClientError::ForkedLog`. A vault that never used the key has no mark, and a revoke made on
  another surface is unknown until a log shows it.
- **A master-signed event is kept before its publish** (`request::publish_by_master`,
  `Vault::keep_publish`): the executor may take it and drop the answer, so it counts as used
  until a served log holds it at its seq. The vault keeps one such event per identity, and
  `keep_publish` is a compare-and-set: it answers `false` when another flow of the vault already
  kept or marked another event at that seq or past it (the kept event the log check chose to
  replace excepted), and that flow publishes nothing (`ClientError::SignedMeanwhile`). Flows on
  separate vaults are not covered: there the store takes one event per seq. A served log that
  ends under that seq gets it
  published again first, which is the way on after a publish that really failed.
- **A refused event is never sent again** (`request::publish_marking_refusal`,
  `Vault::mark_publish_refused`). A publish answered 400 refuses the event itself, and the store
  takes later some of what it refused once (a `since` ahead of its clock): sent again then, it
  would take the seq of the event the person signed instead. The vault marks it and keeps it,
  since the executor's refusal does not prove it never landed, so it still counts as used. A
  new keep (also of the same event, which the person asked for again) is unmarked. A vault that
  cannot mark it leaves it to be sent again. A `revoke` or `unlink` whose vault cannot answer
  `publish_refused` does not send the kept event and does not count it as refused: it stays
  kept, so a log that ends under it stays `ServedLog` until a flow reads the flag.
- **A kept event that cannot land** is one marked refused, one whose publish is refused for good
  (4xx but 429), or one at whose seq the served log holds another event (a device's
  self-`unlink`, or another holder of the master key, was first; the event hash leaves out the proof, so a device's self-`unlink` is the same event as a
  kept `unlink` of its key, which then counts as shown). Then (`master_log_ending`) a kept event
  with nothing left to do (`still_to_end`) is forgotten: an `add` (it ends no key), a `revoke`
  whose every key the served log already revokes (the log takes one `revoke` per key; the kept
  `since` goes with it), an `unlink` whose key is no longer valid at the served head. A
  self-`unlink` does not stand in for a `revoke`. Any other kept `revoke` or `unlink` gives way
  only to a new one on the served head that ends every key it has left to end, at least as far
  (`request::Ending`: an `unlink` never replaces a `revoke`, nor a `revoke` without a `since`
  one with a `since`; a refused `since` is signed again with a `since`; a key another holder
  revoked meanwhile is not named again); until then
  every other use of the key stays refused (`ForkedLog` on a log with the other event). The
  mark never gives way.
- **A kept event is forgotten last** (`master_log_ending`, also one with nothing left to do or
  one the log shows): only after the log passed `check_used` and `mark_head_used` raised the
  mark to its head. A failed check or mark keeps it, so it still refuses an older log.
  `publish_by_master` forgets the event it published only when the mark is that event.
  `Vault::publish_done` names the event (its seq and hash, `ad4m_identity_core::event_hash`)
  and removes nothing else: a publish answer that arrives late leaves a newer kept event.
- **Narrowing trust is best effort, handing out trust is strict** (`request::unless_narrowing`).
  A stolen device must be revocable with a broken vault, so a `revoke` or `unlink` (a
  `master_log_ending` with a non-empty `ends`, and `publish_by_master` of those two ops) goes on
  when the vault cannot keep the event, raise the mark, forget a kept event or be read for
  any of these (an unread refusal flag excepted: the kept event is then not sent): whatever
  head it is built on, it only ends keys. The deletion of an answered
  `confirm-revoke` request is on that path. What the vault does answer is still checked
  (`ServedLog`, `ForkedLog`). Every other use of the key (an offer and its ticket, list
  requests, the `add`, a master-key push) is refused with the vault's error.
- The core (no features) builds for `wasm32-unknown-unknown`; keep `tokio`, sockets and the
  system clock out of it (they sit behind `ws`, in examples and tests).
- **Custody before publish.** `create` stores master #0 and the co-signed incept in the vault
  before `identity.publish`, and forgets the incept only when the publish answers. A vault that
  refuses leaves nothing public; a lost answer is finished by `resume` (or `finish` with the
  same words), which publishes the identical incept again (the executor answers a repeat of a
  held log with the store's head).
- `create` publishes no proof of work: the store has no brake yet and admits a `#0` without
  one; the `pow` step comes with the brake.
- **A master key leaves the vault only sealed.** `MasterSigner::seal_self` builds, signs and
  seals the `master` body inside the signer; the payload's copy of the secret is wiped there.
  It goes only to a device key valid at the head, without the bot mark, that the log lets
  keep it (`ad4m_identity_core::link::may_keep_master`: a standing key of the incept, or an
  `add` whose claim co-signature said `canKeepMaster`), checked by `master::keeper` on every
  push (link, `send_master`, a `send-master` request, the retry list); at a link, only on a
  `device` offer (`LinkFlow::may_keep`). **The record's device kind never decides it**: any
  linked device can write the record, so its kind is for people to read and grants nothing.
  The offer's kind counts only at the link: `keeper` does not read it, so a key that claimed a
  `node` offer with `canKeepMaster` (an executor with the custody channel) gets the master key
  on a later yes of the person (`send_master`, or answering its `send-master` request). That
  is accepted by design: the claim's co-signature says its custody service may keep the key,
  and each send is the holder's decision.
- **One place merges the record** (`record::write`). Every flow that changes it passes
  `Change`s; nothing else seals or writes a record. A step after a publish or a push (the
  record write, the push after a link) reports its own outcome in the answer (`Linked`,
  `Sent`, `Revoked`, `Taken`): the published event, or the kept key, stands either way.
- **With no record to build on, a write starts with this device.** Before the first write,
  and over a distrusted writer's version, `record::write` starts from an empty record that
  lists the executor's device (`generic_entry`), then applies its changes. A `write_if`
  precondition sees `None` there, so it never takes that unwritten entry for a stored one.
- **A distrusted writer does not stick the record.** When a `since` refuses the newest
  version's writer (K17), `record::read` answers `RecordError::Distrusted`, and
  `record::write` writes the next version over it (any other refusal is an error and writes
  nothing): started as above, with the recovery key that counts, since the store keeps only
  the newest version and the client keeps no content. The other entries and pending
  revocations are lost.
- **A record write checks its log** (`record::write`, `check_used`) after its last await and
  right before `recordPut`: a log below the vault's mark or kept event, or on another branch,
  would seal the record key to a device that has since been revoked, and another flow of the
  vault can raise the mark while the write waits. No await goes between that check and the put. Pending revocations leave the record only once their key
  is revoked (an `unlink` keeps them).
- **Custody before the push.** A push is on the vault's retry list before the inbox write and
  forgotten once the store takes it, or refuses it for good (any 4xx but 429), or its device
  key leaves the log; every failure before the put keeps it (a served log below the mark or on
  another branch, a vault that fails or still holds an older master, an expired unlock). The
  caller must call `retry_pushes` at each start and unlock: nothing in this crate does. A key
  goes only after the record lists the device.
- **At least once.** A push whose answer was lost is put again, and a request whose delete
  failed stays in the box and may be answered again: `take_master` and `answer` act
  idempotently (the same key kept again, each message acknowledged; a `confirm-revoke` of a
  key no longer valid refused before anything is signed).
- **The record before the acknowledgement** (`take_master`). The store deletes an acknowledged
  message, and only a take writes `holdsMaster: true`. So the take writes it first and
  acknowledges only a record that says so: after a failed write the next take writes it, and
  after a failed acknowledgement or a crash the next take stores the same key again, skips the record write and acknowledges.
- The match code (30 bits) is for the person to compare two screens, not an authentication:
  a claimer could grind device keys to a code. The offer secret, the single claim and a bound
  offer keep strangers out; never treat a matching code as proof of the key.
- **The custody enc key opens the master-key seal.** The log's `enc` for a device that may
  keep the master key is the custody service's own X25519 key (`WithEncKey` lists it at
  `create`, `prepareDevice` and `claimOffer`); the wallet's enc key stays in device strings
  and pre-join tickets. The executor passes the inbox as sealed text
  (`identity.inboxSealed`) and never answers `identity.takeMaster`.
- The app reads the record as its executor's device (`identity.unwrapRecordKey` opens the
  record key of the executor's entry: `WithEncKey` unwraps it with the custody enc key, and
  passes the call to the executor's wallet when that key does not open it, as for a device
  linked without `canKeepMaster`, whose log `enc` is the wallet's; `decrypt_record` checks the store's receipt
  and the recovery attestation against the log first, the writer at the receipt's seq, and the
  record against the vault's `Seen` of the identity) and writes it as that device:
  `seal_unsigned` names the executor's device key id as `signer`, and `identity.recordPut`
  signs the envelope with the device key in the wallet and answers that `sig` with the
  receipt, so the client checks the receipt for the stored envelope before it raises a mark
  from the write. A write carries
  `Opened::recovery` (`recovery_of` of the version read: the recovery key that the current
  master attested) unchanged; only a master-signed write installs, replaces or drops it, and
  none lives here yet. The phone reads the store directly once that client lands.
- Not here yet: rotation (master *n*+1, its pushes to kept holders, the record rewrite on
  `rotate`), restore with the recovery key, and setting the recovery key at `create`.

## Tests

```bash
cargo test -p ad4m-identity-client --features ws,test-vault
cargo clippy -p ad4m-identity-client --all-targets --features test-vault -- -D warnings
cargo fmt -p ad4m-identity-client --check
cargo build -p ad4m-identity-client --target wasm32-unknown-unknown
cargo build -p ad4m-identity-client --example holder --features ws,test-vault
```

The flows against a real executor: `cd tests/js && pnpm run test-main-identity`.
